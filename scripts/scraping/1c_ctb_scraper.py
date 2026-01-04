import polars as pl
import os
from playwright.sync_api import async_playwright, Playwright



file_path = "clean_data/3ai_ppd_zoopla.parquet"

df_in = pl.read_parquet(file_path)

# filter to most simple case - should only need postcode + 
df_simple = df_in.filter(
    (pl.col("unit_id").is_null()) & 
    (pl.col("building_id").is_not_null())
)

# generate a set of 50 random simple cases to test the scraper with
SEED_VALUE = 42
df_test = df_simple.sample(
    n=50, 
    seed=SEED_VALUE,
    shuffle=True 
)















start_url = "https://www.tax.service.gov.uk/check-council-tax-band/search-council-tax-advanced"

def scrape_ctb_row(number, postcode):
    url = start_url
    with sync_playwright() as p:
        browser = p.chromium.launch(headless=True)
        page = browser.new_page()
        page.goto(url)

    # fill in address details (hopefully all same format as HMLR PPD)
        page.get_by_label("Property name or number").fill(number)
        page.get_by_label("Postcode").fill(postcode)

        page.get_by_role("button", name="Search").click()
        page.wait_for_load_state("networkidle")

        page.wait_for_selector("#search-results-table")

        rows = page.locator("#search-results-table tbody tr")
        result_count = rows.count()
        print("RESULT COUNT: ", result_count)
        assert result_count == 1, f"expected 1 result, got {result_count}"
        table = page.query_selector("#search-results-table")

        if not table: # if no results table found, return 0 result values rather than stop
            result_count = 0
            ctb_full_address = None
            band = None
            print("RESULT COUNT: 0 (no table found)")

        else: 
            rows = page.locator("#search-results-table tbody tr")
            result_count = rows.count()
            print("RESULT COUNT: ", result_count)

            if result_count == 1:
                ctb_full_address = rows.nth(0).locator("td").nth(0).locator("a").inner_text().strip()
                band_text = rows.nth(0).locator("td").nth(1).inner_text().strip()
                band = band_text[0] if band_text else None
                print("ADDRESS: ", ctb_full_address)
                print("COUNCIL TAX BAND: ", band)

            else:
                ctb_full_address - None
                band = None
                print("RESULT COUNT not equal to 1; address/CTB not extracted")

        browser.close()
        return {"count": result_count, "scraped address": ctb_full_address, "CTB": band}
    

scrape_ctb_row("16", "SE266AB")















