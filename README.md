# Housing Market Responses to Transaction Taxes: Evidence from the 2022 Mini-Budget

Code accompanying the applied economics dissertation (*EC331: Research in Applied Economics*), investigating the effects of raising the Stamp Duty Land Tax (SDLT) zero-rate threshold from £125,000 to £250,000 in September 2022 on property prices and transaction volumes in England.

## Overview

Using a difference-in-differences (DiD) framework over January 2022 – June 2023 (restricted to transactions between £75,000 and £175,000), the pipeline constructs two main datasets:
- **Volume dataset:** Monthly transaction counts aggregated from HM Land Registry Price Paid Data (PPD) across England.
- **Price dataset:** Transaction-level prices matched to property characteristics from the UBDC Zoopla Generation 2 dataset, scraped Valuation Office Agency (VOA) Council Tax bands, ONS rural-urban classifications, and region-quarter mortgage controls from the FCA.

## Data Sources & Access

Raw data files are **not** included in this repository (due to licensing restrictions, data size, and scraping/lookup workflows):
- **HM Land Registry Price Paid Data (PPD):** Publicly available under the Open Government Licence.
- **Zoopla Property Data (Generation 2):** Accessed via the Urban Big Data Centre (UBDC), University of Glasgow, under licence.
- **VOA Council Tax Bands:** Retrieved via GOV.UK lookup/scraping scripts (`scripts/01-scraping/`).
- **FCA Mortgage Product Sales Data & ONS Rural-Urban Classification:** Publicly available reference/aggregate datasets.

## Repository Structure

```text
.
├── .gitignore
└── scripts/
    ├── 01-scraping/
    │   ├── 01-scrape_by_address_setup.py
    │   ├── 02-scrape_by_address_run.py
    │   └── 03-scrape_by_postcode.py
    ├── 02-cleaning/
    │   ├── 00_master_clean.R
    │   ├── 1a_ppd_import.R
    │   ├── 1b_zoopla_import.R
    │   ├── 1c_ctb_import.R
    │   ├── 2_cleaning_functions.R
    │   ├── 2a_ppd_clean.R
    │   ├── 2b_zoopla_clean.R
    │   ├── 2c_ons_fca_clean.R
    │   ├── 2d_fca_clean.R
    │   ├── 3a_volume_join_all.R
    │   ├── 3b_price_join_all.R
    │   └── 04_gen_data_for_submission.R
    └── 03-analysis/
        ├── 00-master_analysis.R
        ├── 01-sdlt_schedule.R
        ├── 02-volume_main.R
        ├── 03-price_main.R
        ├── 04-volume_checks.R
        ├── 05-price_checks.R
        ├── explore_price.R
        ├── price_tester.R
        └── volume_tester.R
