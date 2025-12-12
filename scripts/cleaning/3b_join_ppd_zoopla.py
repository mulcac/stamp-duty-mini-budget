# parsing full addresses with the libpostal library
    # underlying lib in C must be installed, and the python Python language binding
    # see: https://github.com/openvenues/libpostal
import pandas as pd
import numpy as np

from postal.parser import parse_address
from postal.expand import expand_address


PPD_INPUT_PATH = "clean_data/2a_ppd_prices.parquet"
ZOOPLA_INPUT_PATH = "clean_data/2b_zoopla.parquet"

ADDRESS_COL = "address"

df_ppd = pd.read_parquet(PPD_INPUT_PATH)

df_zoopla = pd.read_parquet(ZOOPLA_INPUT_PATH)


# Test libpostal parsing on a few examples
print("Testing libpostal parsing:\n")

# Test PPD addresses
test_ppd = [
    '78 BOOTH STREET CLECKHEATON KIRKLEES WEST YORKSHIRE BD193QA',
    'GARDEN HOUSE FLAT 19 CALVERLEY STREET TUNBRIDGE WELLS TUNBRIDGE WELLS KENT TN12XN',
    'ROMA COURT 49 FLAT 10 BRADBOURNE VALE ROAD SEVENOAKS SEVENOAKS KENT TN133PX'
]

for addr in test_ppd:
    print(f"Address: {addr}")
    parsed = parse_address(addr)
    print(f"Parsed: {parsed}")
    print()

print("="*70)

# Test Zoopla addresses
test_zoopla = [
    '20 ORIENT CLOSE STALBANS HERTFORDSHIRE AL11AJ',
    'FLAT 15 ALBENY GATE STALBANS HERTFORDSHIRE AL11BH',
    'FLAT 22 ALBENY GATE22 BELMONT HILLALBENY GATE STALBANS HERTFORDSHIRE AL11BH'
]

for addr in test_zoopla:
    print(f"Address: {addr}")
    parsed = parse_address(addr)
    print(f"Parsed: {parsed}")
    print()



# Parse all addresses and extract key components
def parse_and_extract(address):
    """Parse address and return key components as a dict."""
    parsed = parse_address(address.lower())
    
    components = {
        'house_number': '',
        'unit': '',
        'road': '',
        'postcode': ''
    }
    
    for value, label in parsed:
        if label == 'house_number':
            components['house_number'] = value
        elif label == 'unit':
            components['unit'] = value
        elif label == 'road':
            components['road'] = value
        elif label == 'postcode':
            components['postcode'] = value
    
    return components

# Test on a few examples first
print("Testing parser function:\n")

test_addresses = [
    '78 BOOTH STREET CLECKHEATON KIRKLEES WEST YORKSHIRE BD193QA',
    'FLAT 15 ALBENY GATE STALBANS HERTFORDSHIRE AL11BH',
    'ROMA COURT 49 FLAT 10 BRADBOURNE VALE ROAD SEVENOAKS SEVENOAKS KENT TN133PX'
]

for addr in test_addresses:
    result = parse_and_extract(addr)
    print(f"Address: {addr}")
    print(f"Extracted: {result}")
    print()