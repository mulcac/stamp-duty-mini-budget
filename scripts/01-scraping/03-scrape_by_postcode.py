import polars as pl
import pandas as pd
import os
from playwright.sync_api import sync_playwright
import time
import random

# --- 1. CONFIGURATION ---
INPUT_FILE = "postcodes_try_again.parquet"
OUTPUT_DIR = "results"
N_CHUNKS = 10
CHUNK_RANGE = (1, 2)  # Set the chunks to process here
START_URL = "https://www.tax.service.gov.uk/check-council-tax-band/search"

os.makedirs(OUTPUT_DIR, exist_ok=True)

# --- 2. PREP LOGIC (Run at start) ---
def prepare_queue():
    print(f"--- [PREP] Loading {INPUT_FILE} ---")
    if not os.path.exists(INPUT_FILE):
        raise FileNotFoundError(f"Could not find input file: {INPUT_FILE}")
        
    df_in = pl.read_parquet(INPUT_FILE)
    df_work = df_in

    # Filter: Keep complex cases (Not Simple)
    # Exclude cases where unit is null AND building is not null
    #is_simple = (pl.col("unit_id").is_null()) & (pl.col("building_id").is_not_null())
    #df_work = df_in.filter(~is_simple)
    
    # Extract Unique Postcodes
    queue = df_work.select("postcode").unique()
    
    # Note: If you have a 'simple_failures.csv', you can concat it here:
    # failed_pc = pl.read_csv("results/simple_failures.csv").select("postcode").unique()
    # queue = pl.concat([queue, failed_pc]).unique()

    n_unique = len(queue)
    print(f"--- [PREP] Found {n_unique} unique postcodes to scrape ---")

    # Assign Chunk IDs
    queue = queue.with_columns(
        chunk_id = ((pl.arange(0, n_unique) * N_CHUNKS) // n_unique + 1).cast(pl.Int32)
    )
    return queue

# --- 3. SCRAPING & PAGINATION LOGIC ---
def extract_table_data(page, pc, results_list):
    """Parses the VOA table and appends to results_list"""
    rows = page.locator(".govuk-table tbody tr")
    count = rows.count()
    for k in range(count):
        cols = rows.nth(k).locator("td")
        if cols.count() >= 2:
            address = cols.nth(0).inner_text().strip()
            band = cols.nth(1).inner_text().strip()
            
            results_list.append({
                "search_postcode": pc,
                "scraped_address": address,
                "scraped_band": band
            })

def scrape_postcode_one_to_many(page, pc, results_list):
    """
    Uses Basic Search and URL-Jump pagination to harvest up to 5 pages.
    """
    # Polite jitter before search
    time.sleep(random.uniform(2.0, 4.0))
    
    page.goto(START_URL, wait_until="load", timeout=30000)
    page.get_by_label("Postcode").fill(str(pc))
    time.sleep(random.uniform(0.5, 1.2))
    page.get_by_role("button", name="Search").click()
    
    table_selector = ".govuk-table"
    no_results_text = "No results found"
    combined_sel = f"{table_selector}, :text('{no_results_text}')"
    
    try:
        page.wait_for_selector(combined_sel, timeout=12000)
    except:
        return {"error_flag": 2} # Timeout/Block

    if page.is_visible(table_selector):
        base_url = page.url # Contains the session token
        
        # Page 1
        extract_table_data(page, pc, results_list)
        
        # Pagination: Look for VOA specific next link to decide if we jump
        # We handle up to 5 pages total (index 1 to 4)
        for p_idx in range(1, 5):
            next_link = page.query_selector("a.voa-pagination__link:has-text('Next')")
            
            if next_link:
                # Intelligible URL jump using the token
                jump_url = f"{base_url}&page={p_idx}"
                time.sleep(random.uniform(1.5, 2.5))
                page.goto(jump_url, wait_until="load")
                
                try:
                    page.wait_for_selector(table_selector, timeout=8000)
                    extract_table_data(page, pc, results_list)
                except:
                    break
            else:
                break # No more pages
        
        return {"error_flag": 0, "n_results": len(results_list)}
    else:
        # Successful search, but 0 results found
        return {"error_flag": 0, "n_results": 0}

# --- 4. MASTER RUNNER ---
def main():
    queue = prepare_queue()
    start_chunk, end_chunk = CHUNK_RANGE
    
    for c in range(start_chunk, end_chunk + 1):
        output_csv = f"{OUTPUT_DIR}/failed_results_chunk_{c}.csv"
        

        chunk_data = queue.filter(pl.col("chunk_id") == c)
        postcodes = chunk_data["postcode"].to_list()
        total = len(postcodes)
        
        print(f"\n--- Starting Chunk {c} | Total: {total} postcodes ---")

        consecutive_blocks = 0
        total_blocks_triggered = 0
        i = 0

        while i < total:
            with sync_playwright() as p:
                browser = p.chromium.launch(
                    headless=True, 
                    args=["--disable-blink-features=AutomationControlled", "--no-sandbox"]
                )
                # Randomize User-Agent slightly
                ua = "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/122.0.0.0 Safari/537.36"
                context = browser.new_context(user_agent=ua, viewport={'width': 1920, 'height': 1080})
                page = context.new_page()

                for j in range(i, total):
                    pc = postcodes[j]
                    pc_results = []
                    
                    status = scrape_postcode_one_to_many(page, pc, pc_results)
                    
                    if status["error_flag"] == 0:
                        consecutive_blocks = 0
                        # Real-time saving to the results/ folder
                        if pc_results:
                            pd.DataFrame(pc_results).to_csv(
                                output_csv, 
                                mode='a', 
                                index=False, 
                                header=not os.path.isfile(output_csv)
                            )
                        print(f"[{j+1}/{total}] {pc}: Scraped {status['n_results']} rows")
                    else:
                        consecutive_blocks += 1
                        print(f"[{j+1}/{total}] {pc}: ERROR/BLOCK DETECTED")

                    # Adaptive Block Detection
                    threshold = 20 if total_blocks_triggered == 0 else 5
                    if consecutive_blocks >= threshold:
                        total_blocks_triggered += 1
                        pause = 900 * total_blocks_triggered # 15 min, then 30 min
                        print(f"[!] Block threshold hit. Cooling down for {pause/60} minutes...")
                        browser.close()
                        time.sleep(pause)
                        break

                browser.close()
                i = j + 1 # Continue from where the loop broke or finished

if __name__ == "__main__":
    main()