import polars as pl
import os
import logging
from datetime import datetime

# --- 1. SETUP LOGGING ---
LOG_DIR = "logs"
os.makedirs(LOG_DIR, exist_ok=True)

# Using a consistent filename. 'logging.FileHandler' will append to this file by default.
log_filename = os.path.join(LOG_DIR, "scraper.log")

# Configure the logger
logger = logging.getLogger("scraper_logger")
logger.setLevel(logging.INFO)

# File Handler (Appends to the consistent log file)
file_handler = logging.FileHandler(log_filename)
file_handler.setFormatter(logging.Formatter('%(asctime)s - %(levelname)s - %(message)s'))
logger.addHandler(file_handler)

# Stream Handler (Writes to the console/tmux)
stream_handler = logging.StreamHandler()
stream_handler.setFormatter(logging.Formatter('%(message)s')) # Keep console clean
logger.addHandler(stream_handler)

# --- 2. IMPORT PREP LOGIC ---
from address_scraper_prep import df_chunked, run_scraper_loop

# --- 3. CONFIGURATION ---
TARGET_CHUNKS = [2, 3, 4, 5, 6, 7, 8, 9, 10]
OUTPUT_DIR = "results"
os.makedirs(OUTPUT_DIR, exist_ok=True)

if __name__ == "__main__":
    logger.info(f"=== SCRAPER SESSION STARTED: {datetime.now()} ===")
    logger.info(f"Targeting Chunks: {TARGET_CHUNKS}")
    
    for chunk_id in TARGET_CHUNKS:
        logger.info(f"\n--- Processing Chunk {chunk_id} ---")
        
        workload = df_chunked.filter(pl.col("chunk_id") == chunk_id)
        
        if workload.height == 0:
            logger.warning(f"Chunk {chunk_id} is empty. Skipping...")
            continue
            
        output_csv = os.path.join(OUTPUT_DIR, f"scraped_results_chunk_{chunk_id}.csv")
        
        # Run the loop (logger inside prep will use the configured 'scraper_logger')
        run_scraper_loop(workload, output_csv)

    logger.info("\nAll selected chunks have been processed.")