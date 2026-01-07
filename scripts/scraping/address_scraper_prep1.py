import polars as pl
import pandas as pd
import os
from playwright.sync_api import sync_playwright, Playwright
import time
import random

start_url = "https://www.tax.service.gov.uk/check-council-tax-band/search-council-tax-advanced"


# --- 1. DATA PREP ---
file_path = "3ai_ppd_zoopla.parquet" # CHANGE DEPENDING ON VENV
df_in = pl.read_parquet(file_path)

# Filter for the "simple" case (no unit_id, has building_id)
df_simple = df_in.filter(
    (pl.col("unit_id").is_null()) & 
    (pl.col("building_id").is_not_null())
)

# split into n_chunks - this is approx 830k obs in total for the first case
n_rows = len(df_simple)
n_chunks = 100

df_chunked = df_simple.with_columns(
    chunk_id = ((pl.arange(0, n_rows) * n_chunks) // n_rows + 1).cast(pl.Int32)
)


# --- 2 ADDRESS SCRAPING FUNCTION ---

def scrape_ctb_address(page, number, postcode):
   # Performs the search for a single row, using only the primary name/number and postcode
   # Accepts the 'page' object so we don't have to restart the browser.

    res = {
        "scraped_address": None,
        "scraped_band": None,
        "n_results": 0,
        "error_flag": 2
    }
    
    try:
        #page.goto(start_url)
        page.goto(start_url, wait_until="domcontentloaded") # attempt at faster version
        page.get_by_label("Property name or number").fill(str(number))
        page.get_by_label("Postcode").fill(str(postcode))
        page.get_by_role("button", name="Search").click()
        
        #page.wait_for_load_state("networkidle")
        table_selector = "#search-results-table"
        no_results_text = "No results found"

        # Check for results table (timeout shortens the wait if no results)
        table_selector = "#search-results-table"
        if page.is_visible(table_selector, timeout=5000):
            rows = page.locator(f"{table_selector} tbody tr")
            count = rows.count()
            res["n_results"] = count

            if count == 1:
                # SUCCESS: exactly one result
                address_text = rows.nth(0).locator("td").nth(0).locator("a").inner_text().strip()
                band_text = rows.nth(0).locator("td").nth(1).inner_text().strip()
                
                res["scraped_address"] = address_text
                res["scraped_band"] = band_text[0] if band_text else None
                res["error_flag"] = 0

            elif count > 1:
                # ERROR CASE 1: multiple results
                res["error_flag"] = 1
            else:
                # ERROR CASE 2: no results in table
                res["error_flag"] = 2
        else:
            # assign case 2 if no table found
            res["error_flag"] = 2

    except Exception as e:
        res["error_flag"] = 2
        print(f"Error on {number}, {postcode}: {e}")
    
    return res


# --- LOOP FUNCTION ---


def run_scraper_loop(df_to_scrape, output_filename):
    records = df_to_scrape.to_dicts()
    total = len(records)
    
    # Failsafe settings
    consecutive_blocks = 0
    MAX_CONSECUTIVE_FLAG_2 = 10
    BLOCK_PAUSE_MINS = 30
    
    print(f"Starting scrape for {total} rows. Output: {output_filename}")
    
    with sync_playwright() as p:
        # Consider adding a custom User-Agent here for extra stealth
        browser = p.chromium.launch(headless=True)
        context = browser.new_context(
            user_agent="Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/120.0.0.0 Safari/537.36"
        )
        page = context.new_page()

        for i, row in enumerate(records):
            print(f"[{i+1}/{total}] {row['building_id']}, {row['postcode']}...", end=" ", flush=True)
            
            scrape_res = scrape_ctb_address(page, row['building_id'], row['postcode'])
            print(f"Flag: {scrape_res['error_flag']}")

            # Failsafe Check
            if scrape_res["error_flag"] == 2:
                consecutive_blocks += 1
            else:
                consecutive_blocks = 0 # Reset on any success (Flag 0 or 1)

            # Trigger Pause if blocked
            if consecutive_blocks >= MAX_CONSECUTIVE_FLAG_2:
                print(f"\n[!] Detected {MAX_CONSECUTIVE_FLAG_2} consecutive Flag 2 errors.")
                print(f"[!] Likely IP block. Cooling down for {BLOCK_PAUSE_MINS} minutes...")
                time.sleep(BLOCK_PAUSE_MINS * 60)
                consecutive_blocks = 0 # Reset after the nap

            # Save result
            combined_row = {**row, **scrape_res}
            res_df = pd.DataFrame([combined_row])
            file_exists = os.path.isfile(output_filename)
            res_df.to_csv(output_filename, mode='a', index=False, header=not file_exists)

            # Jitter: Increased to 10-25s for better stealth based on recent blocks
            time.sleep(random.uniform(10, 25))

        browser.close()
    print(f"Batch complete. Results in {output_filename}")



 # --- TEST ---
if __name__ == "__main__":
    # Test on a small subset (e.g., first 5 rows of Chunk 1)
    test_df = df_chunked.filter(pl.col("chunk_id") == 1).head(5)
    
    run_scraper_loop(test_df, "local_test_results.csv")