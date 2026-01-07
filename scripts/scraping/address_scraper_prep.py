import polars as pl
import pandas as pd
import os
from playwright.sync_api import sync_playwright
import time
import random

start_url = "https://www.tax.service.gov.uk/check-council-tax-band/search-council-tax-advanced"

# --- 1. DATA PREP ---
file_path = "3ai_ppd_zoopla.parquet" 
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

# --- 2 OPTIMIZED SEARCH FUNCTION ---

def scrape_ctb_address(page, number, postcode):
    res = {"scraped_address": None, "scraped_band": None, "n_results": 0, "error_flag": 2}
    
    try:
        # Use 'load' for stealth; allows site security handshakes to complete
        page.goto(start_url, wait_until="load", timeout=25000) 
        
        # Fill the form using the building_id as the property number/name
        page.get_by_label("Property name or number").fill(str(number))
        page.get_by_label("Postcode").fill(str(postcode))
        
        # Human-like delay before clicking search
        time.sleep(random.uniform(0.7, 1.4))
        page.get_by_role("button", name="Search").click()
        
        table_selector = "#search-results-table"
        no_results_text = "No results found"
        combined_selector = f"{table_selector}, :text('{no_results_text}')"
        
        # Wait for the table or the "No results" message to appear
        try:
            page.wait_for_selector(combined_selector, timeout=12000)
        except:
            pass 

        if page.is_visible(table_selector):
            rows = page.locator(f"{table_selector} tbody tr")
            count = rows.count()
            res["n_results"] = count

            if count == 1:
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

    except Exception:
        res["error_flag"] = 2
    
    return res

# --- 3 ADAPTIVE BATCHED LOOP FUNCTION ---

def run_scraper_loop(df_to_scrape, output_filename, headless=True):
    records = df_to_scrape.to_dicts()
    total = len(records)
    
    # PERFORMANCE SETTINGS
    RESTART_EVERY = 200  
    
    # ADAPTIVE COOLDOWN STATE
    total_blocks_triggered = 0
    consecutive_blocks = 0 
    
    print(f"Starting Scrape for {total} rows. Cycling browser every {RESTART_EVERY} records.")

    i = 0
    while i < total:
        with sync_playwright() as p:
            # Stealth arguments
            browser = p.chromium.launch(
                headless=headless,
                args=["--disable-blink-features=AutomationControlled", "--no-sandbox"]
            )
            context = browser.new_context(
                user_agent="Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/122.0.0.0 Safari/537.36",
                viewport={'width': 1920, 'height': 1080}
            )
            page = context.new_page()
            
            batch_end = min(i + RESTART_EVERY, total)
            
            for j in range(i, batch_end):
                row = records[j]
                start_time = time.time()
                
                search_val = str(row.get('building_id', '')).strip()
                postcode = str(row.get('postcode', '')).strip()

                # Execute Scrape
                scrape_res = scrape_ctb_address(page, search_val, postcode)
                elapsed = time.time() - start_time
                
                print(f"[{j+1}/{total}] {search_val}, {postcode}... Flag: {scrape_res['error_flag']} ({elapsed:.1f}s)")

                # Save immediately to CSV
                combined_row = {**row, **scrape_res}
                pd.DataFrame([combined_row]).to_csv(
                    output_filename, 
                    mode='a', 
                    index=False, 
                    header=not os.path.isfile(output_filename)
                )

                # --- ADAPTIVE BLOCK DETECTION ---
                if scrape_res["error_flag"] == 2:
                    consecutive_blocks += 1
                else:
                    # RESET LOGIC: If we get a 0 or 1, we reset the consecutive count
                    # AND reset block history to go back to "Normal" sensitivity
                    consecutive_blocks = 0
                    if total_blocks_triggered > 0:
                        print("--- Successful request received. Resetting sensitivity to NORMAL. ---")
                        total_blocks_triggered = 0
                
                # Determine thresholds based on block history
                # Sensitivity resets to NORMAL (20) after any success
                error_threshold = 20 if total_blocks_triggered == 0 else 5
                pause_duration = 60 if total_blocks_triggered == 0 else 120
                
                if consecutive_blocks >= error_threshold:
                    total_blocks_triggered += 1
                    print(f"\n[!] ALERT: {consecutive_blocks} consecutive errors.")
                    print(f"[!] Block History: {total_blocks_triggered} blocks detected this session.")
                    print(f"[!] Sensitivity Level: {'PARANOID' if total_blocks_triggered > 0 else 'NORMAL'}")
                    print(f"[!] Cooling down for {pause_duration} minutes...")
                    
                    browser.close()
                    time.sleep(pause_duration * 60)
                    
                    consecutive_blocks = 0 
                    break 

                # Target jitter
                time.sleep(random.uniform(4, 8))
            
            browser.close()
            i = batch_end
            if i < total:
                print(f"--- Batch Reset: Clearing RAM. Continuing... ---")
                time.sleep(5)

if __name__ == "__main__":
    test_df = df_chunked.filter(pl.col("chunk_id") == 1).head(5)
    run_scraper_loop(test_df, "local_test_results.csv", headless=True)