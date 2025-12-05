import sys
import os

# ensure .venv site-packages is on sys.path (fallback if terminal isn't using the venv)
_venv_site = os.path.expanduser("/Users/danielmulcahy/.venv/lib/python3.12/site-packages")
if os.path.isdir(_venv_site) and _venv_site not in sys.path:
    sys.path.insert(0, _venv_site)


from playwright.sync_api import sync_playwright, Playwright
import re
import polars as pl

"""
IMPORT_FILE = "/raw_data/ctb_scraper_test_input.csv"

EXPORT_FILE = "/raw_data/ctb_scraper_test_output.csv""""

IMPORT_FILE = os.path.join(os.path.dirname(__file__), "raw_data", "ctb_scraper_test_input.csv")
EXPORT_FILE = os.path.join(os.path.dirname(__file__), "raw_data", "ctb_scraper_test_output.csv")

start_url = "https://www.tax.service.gov.uk/check-council-tax-band/search-council-tax-advanced"


def scrape_ctb_row(number, street, city, postcode):
    url = start_url
    with sync_playwright() as p:
        browser = p.chromium.launch(headless=True)
        page = browser.new_page()
        page.goto(url)

    # fill in address details (hopefully all same format as HMLR PPD)
        page.get_by_label("Property name or number").fill(number)
        page.get_by_label("Street").fill(street)
        page.get_by_label("Town or city").fill(city)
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
    

scrape_ctb_row("16", "EXETER PLACE", "LONDON", "SE26 6AB")


df = pl.read_csv(IMPORT_FILE)


def main():
    df = pl.read_csv(IMPORT_FILE)  # expects header row with number, street, city, postcode (or variants)
    out_rows = []

    for row in df.iter_rows(named=True):
        number = str(row.get("number") or row.get("Number") or "")
        street = row.get("street") or row.get("Street") or ""
        city = row.get("city") or row.get("City") or ""
        postcode = row.get("postcode") or row.get("Postcode") or ""

        try:
            res = scrape_ctb_row(number, street, city, postcode)
        except Exception as e:
            res = {"count": None, "ctb_full_address": None, "band": None}
            res["error"] = str(e)

        # attach original inputs for traceability
        res.update({
            "in_number": number,
            "in_street": street,
            "in_city": city,
            "in_postcode": postcode,
        })
        out_rows.append(res)

    pl.DataFrame(out_rows).write_csv(EXPORT_FILE)
    print(f"Wrote {len(out_rows)} rows to {EXPORT_FILE}")


if __name__ == "__main__":
    main()


