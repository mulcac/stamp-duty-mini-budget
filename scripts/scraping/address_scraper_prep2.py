import polars as pl
import pandas as pd
import os
from playwright.sync_api import sync_playwright
import time
import random

start_url = "https://www.tax.service.gov.uk/check-council-tax-band/search-council-tax-advanced"

# --- 1. DATA PREP ---
file_path = "clean_data/3ai_ppd_zoopla.parquet" 
df_in = pl.read_parquet(file_path)

df_simple = df_in.filter(
    (pl.col("unit_id").is_null()) & 
    (pl.col("building_id").is_not_null())
)

n_rows = len(df_simple)
n_chunks = 100

df_chunked = df_simple.with_columns(
    chunk_id = ((pl.arange(0, n_rows) * n_chunks) // n_rows + 1).cast(pl.Int32)
)

# --- 2 OPTIMIZED ADDRESS SCRAPING FUNCTION ---

def scrape_ctb_address(page, number, postcode):
    res = {
        "scraped_address": None,
        "scraped_band": None,
        "n_results": 0,
        "error_flag": 2
    }
    
    try:
        # 1. Faster Navigation: Only wait for the HTML structure
        page.goto(start_url, wait_until="domcontentloaded") 
        page.get_by_label("Property name or number").fill(str(number))
        page.get_by_label("Postcode").fill(str(postcode))
        page.get_by_role("button", name="Search").click()
        
        # 2. THE SPEED FIX: Wait for either the table OR the "No results" message.
        # This prevents the script from waiting for a 5-second timeout on empty searches.
        table_selector = "#search-results-table"
        no_results_text = "No results found"
        
        # Combined selector: "Find the table OR the text 'No results found'"
        combined_selector = f"{table_selector}, :text('{no_results_text}')"
        
        try:
            page.wait_for_selector(combined_selector, timeout=8000)
        except:
            pass # Continue to check visibility if timeout hits

        if page.is_visible(table_selector):
            rows = page.locator(f"{table_selector} tbody tr")
            count = rows.count()
            res["n_results"] = count

            if count == 1:
                # SUCCESS: exactly one result
                cols = rows.nth(0).locator("td")
                address_text = cols.nth(0).locator("a").inner_text().strip()
                band_text = cols.nth(1).inner_text().strip()
                
                res["scraped_address"] = address_text
                res["scraped_band"] = band_text[0] if band_text else None
                res["error_flag"] = 0
            elif count > 1:
                res["error_flag"] = 1
            else:
                res["error_flag"] = 2
        else:
            # Table not visible means either "No results" or a block/error
            res["error_flag"] = 2

    except Exception as e:
        res["error_flag"] = 2
        # print(f"Error on {number}, {postcode}: {e}") # Silent error to keep terminal clean
    
    return res

# --- LOOP FUNCTION ---

def run_scraper_loop(df_to_scrape, output_filename):
    records = df_to_scrape.to_dicts()
    total = len(records)
    
    consecutive_blocks = 0
    MAX_CONSECUTIVE_FLAG_2 = 15
    BLOCK_PAUSE_MINS = 30
    
    print(f"Starting scrape for {total} rows. Output: {output_filename}")
    
    with sync_playwright() as p:
        browser = p.chromium.launch(headless=True)
        # Using a mobile user agent can sometimes bypass stricter desktop rate-limiters
        context = browser.new_context(
            user_agent="Mozilla/5.0 (iPhone; CPU iPhone OS 17_0 like Mac OS X) AppleWebKit/605.1.15 (KHTML, like Gecko) Version/17.0 Mobile/15E148 Safari/604.1"
        )
        page = context.new_page()

        for i, row in enumerate(records):
            start_time = time.time()
            
            # Run the search
            scrape_res = scrape_ctb_address(page, row['building_id'], row['postcode'])

            #b_num = row.get('building_num')
            #search_val = b_num if b_num is not None and str(b_num).strip() != "" else row.get('building_ext')
            
            # Run the search
            #scrape_res = scrape_ctb_address(page, search_val, row['postcode'])
            
            elapsed = time.time() - start_time
            print(f"[{i+1}/{total}] {row['building_id']}, {row['postcode']}... Flag: {scrape_res['error_flag']} ({elapsed:.1f}s)")
            #print(f"[{i+1}/{total}] ID: {row['building_id']} | Search: {search_val}, {row['postcode']}... Flag: {scrape_res['error_flag']} ({elapsed:.1f}s)")

            # Failsafe Check
            if scrape_res["error_flag"] == 2:
                consecutive_blocks += 1
            else:
                consecutive_blocks = 0 

            if consecutive_blocks >= MAX_CONSECUTIVE_FLAG_2:
                print(f"\n[!] {MAX_CONSECUTIVE_FLAG_2} consecutive Flag 2s. Cooling down {BLOCK_PAUSE_MINS}m...")
                time.sleep(BLOCK_PAUSE_MINS * 60)
                consecutive_blocks = 0 

            # Save result
            combined_row = {**row, **scrape_res}
            pd.DataFrame([combined_row]).to_csv(
                output_filename, 
                mode='a', 
                index=False, 
                header=not os.path.isfile(output_filename)
            )

            # JITTER: Set to 4-8s to hit ~9-10 requests per minute total cycle
            time.sleep(random.uniform(4, 8))

        browser.close()
    print(f"Batch complete. Results in {output_filename}")

if __name__ == "__main__":
    test_df = df_chunked.filter(pl.col("chunk_id") == 1).head(5)
    run_scraper_loop(test_df, "local_test_results.csv")