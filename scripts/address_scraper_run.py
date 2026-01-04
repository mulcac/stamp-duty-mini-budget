import polars as pl
import sys
import os

# 1. Tell Python to look in the 'scripts' folder for your prep file
# This assumes you are running the script from your main project folder
sys.path.append("scripts")

# 2. Import your data and loop function
from address_scraper_prep import df_chunked, run_scraper_loop

# --- MANUALLY SET CHUNK HERE ---
TARGET_CHUNK = 1 

# 3. Filter and Run
if __name__ == "__main__":
    # Filter the data for the specific chunk
    workload = df_chunked.filter(pl.col("chunk_id") == TARGET_CHUNK)
    
    # Run the loop (saves to a CSV named after the chunk)
    output_csv = f"scraped_results_chunk_{TARGET_CHUNK}.csv" # might wanna save these to raw_data
    run_scraper_loop(workload, output_csv)