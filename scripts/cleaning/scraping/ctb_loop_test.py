import sys
import os

from playwright.sync_api import sync_playwright, Playwright
import re

import polars as pl

from ctb_base_test import search_ctb


IMPORT_FILE = "data/raw_data/ctb_scraper_test_input.csv"

EXPORT_FILE = "data/raw_data/ctb_scraper_test_output.csv"



