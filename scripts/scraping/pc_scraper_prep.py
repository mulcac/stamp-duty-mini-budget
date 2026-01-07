import polars as pl
import os
import time
import random
from playwright.sync_api import sync_playwright

# --- CONFIGURATION ---
FILE_PATH = "clean_data/3ai_ppd_zoopla.parquet"
OUTPUT_DIR = "raw_data"
N_CHUNKS = 100
# If running on one machine: (1, 100). If VM #1: (1, 20). If VM #2: (21, 40)...
CHUNK_RANGE = (1, 2) 

os.makedirs(OUTPUT_DIR, exist_ok=True)

def main():
    # 1. PREP PHASE
    df_in = pl.read_parquet(FILE_PATH)

    df = df_in.filter(
    ~((pl.col("unit_id").is_null()) & 
    (pl.col("building_id").is_not_null()))
    )
    
    # Get unique postcodes from everything that isn't 'simple'
    queue = (
        df.select("postcode")
        .unique()
    )
    
    n_unique = len(queue)
    queue = queue.with_columns(
        chunk_id = ((pl.arange(0, n_unique) * N_CHUNKS) // n_unique + 1).cast(pl.Int32)
    )

    # 2. RUN PHASE
    start_chunk, end_chunk = CHUNK_RANGE
    
    for c in range(start_chunk, end_chunk + 1):
        output_path = f"{OUTPUT_DIR}/pc_results_chunk_{c}.parquet"
        
        if os.path.exists(output_path):
            print(f"Skipping Chunk {c} (Already exists)")
            continue

        chunk_postcodes = queue.filter(pl.col("chunk_id") == c)["postcode"].to_list()
        print(f"--- Processing Chunk {c} | {len(chunk_postcodes)} postcodes ---")

        chunk_results = []

        with sync_playwright() as p:
            # We open the browser once per chunk to keep it stable
            browser = p.chromium.launch(headless=True)
            context = browser.new_context()
            page = context.new_page()

            for pc in chunk_postcodes:
                try:
                    # Your search/scrape logic here
                    # Note: results are appended to chunk_results (One-to-Many)
                    scrape_one_postcode(page, pc, chunk_results)
                except Exception as e:
                    print(f"Error on {pc}: {e}")
                    continue
            
            browser.close()

        # Save the chunk data
        if chunk_results:
            pl.DataFrame(chunk_results).write_parquet(output_path)

def scrape_one_postcode(page, pc, results_list):
    """Encapsulated scraping logic for the target site"""
    page.goto("https://cti.voa.gov.uk/cti/InitS.asp", wait_until="domcontentloaded") # Example URL
    page.fill("#postcode-input", pc)
    page.click("#search-button")
    
    # Inner loop for pagination/one-to-many extraction
    # ... logic to append to results_list ...
    pass

if __name__ == "__main__":
    main()

