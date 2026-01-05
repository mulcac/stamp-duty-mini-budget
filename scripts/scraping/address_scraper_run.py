import polars as pl
import sys
import os

# 1. Tell Python to look in the 'scripts' folder for your prep file
# This assumes you are running the script from your main project folder
#sys.path.append("scripts/scraping")

# 2. Import your data and loop function
from address_scraper_prep import df_chunked, run_scraper_loop

# --- MANUALLY SET CHUNK HERE ---
TARGET_CHUNKS = [91, 92, 93, 94, 95, 96, 97, 98, 99, 100]
OUTPUT_DIR = "raw_data"

os.makedirs(OUTPUT_DIR, exist_ok=True)


if __name__ == "__main__":
    for chunk_id in TARGET_CHUNKS:
        print(f"\n--- Processing Chunk {chunk_id} ---")
        
        # Filter the data for the specific chunk
        workload = df_chunked.filter(pl.col("chunk_id") == chunk_id)
        
        if workload.height == 0:
            print(f"Warning: Chunk {chunk_id} is empty. Skipping...")
            continue
            
        # Define output path inside raw_data
        output_csv = os.path.join(OUTPUT_DIR, f"scraped_results_chunk_{chunk_id}.csv")
        
        # Run the loop
        run_scraper_loop(workload, output_csv)

    print("\nAll selected chunks have been processed.")

# 3. Filter and Run
if __name__ == "__main__":
    # Filter the data for the specific chunk
    workload = df_chunked.filter(pl.col("chunk_id") == TARGET_CHUNK)
    
    # Run the loop (saves to a CSV named after the chunk)
    output_csv = f"scraped_results_chunk_{TARGET_CHUNK}.csv"
    run_scraper_loop(workload, output_csv)

