import polars as pl
import pandas as pd
import os
from playwright.sync_api import sync_playwright, Playwright

# --- 1. DATA PREP ---
file_path = "clean_data/3ai_ppd_zoopla.parquet"
df_in = pl.read_parquet(file_path)

# Filter for the "simple" case (no unit_id, has building_id)
df_simple = df_in.filter(
    (pl.col("unit_id").is_null()) & 
    (pl.col("building_id").is_not_null())
)

n_rows = len(df_simple)
n_chunks = 10

df_chunked = df_simple.with_columns(
    chunk_id = ((pl.arange(0, n_rows) * n_chunks) // n_rows + 1).cast(pl.Int8)
)

# Generate a set of 50 random simple cases to test the scraper with
# SEED_VALUE = 42
# df_test = df_simple.sample(n=50, seed=SEED_VALUE, shuffle=True)
# records = df_test.to_dicts()




output_file = "raw_data/scraped_test_results.parquet"
start_url = "https://www.tax.service.gov.uk/check-council-tax-band/search-council-tax-advanced"

# --- 2. THE SCRAPER FUNCTION ---
def scrape_ctb_row(page, number, postcode):
    """
    Performs the search for a single row. 
    Accepts the 'page' object so we don't have to restart the browser.
    """
    res = {
        "scraped_address": None,
        "scraped_band": None,
        "n_results": 0,
        "error_flag": 0
    }
    
    try:
        page.goto(start_url)
        page.get_by_label("Property name or number").fill(str(number))
        page.get_by_label("Postcode").fill(str(postcode))
        page.get_by_role("button", name="Search").click()
        
        page.wait_for_load_state("networkidle")

        # Check for results table (timeout shortens the wait if no results)
        table_selector = "#search-results-table"
        if page.is_visible(table_selector, timeout=5000):
            rows = page.locator(f"{table_selector} tbody tr")
            count = rows.count()
            res["n_results"] = count

            if count == 1:
                # Successfully loaded data - one or more results
                address_text = rows.nth(0).locator("td").nth(0).locator("a").inner_text().strip()
                band_text = rows.nth(0).locator("td").nth(1).inner_text().strip()
                
                res["scraped_address"] = address_text
                res["scraped_band"] = band_text[0] if band_text else None
            else:
                # Flag if multiple results found
                res["error_flag"] = 1
        else:
            # Flag if no table/no results found
            res["error_flag"] = 1

    except Exception as e:
        res["error_flag"] = True
        print(f"Error on {number}, {postcode}: {e}")
    
    return res

# --- 3. THE LOOP ---
print(f"Starting scrape for {len(records)} records...")

with sync_playwright() as p:
    # Set headless=False if you want to watch the browser work
    browser = p.chromium.launch(headless=True)
    context = browser.new_context()
    page = context.new_page()

    for i, row in enumerate(records):
        postcode = row['postcode']
        number = row['building_id']
        
        print(f"[{i+1}/{len(records)}] Checking: {number}, {postcode}...")
        
        # Scrape data
        scraped_data = scrape_ctb_row(page, number, postcode)
        
        # Combine original data with scraped results
        output_row = {**row, **scraped_data}
        
        # SAVE AS YOU GO (Append mode)
        res_df = pd.DataFrame([output_row])
        file_exists = os.path.isfile(output_file)
        res_df.to_csv(output_file, mode='a', index=False, header=not file_exists)

    browser.close()

print(f"\nFinished! Results saved to {output_file}")