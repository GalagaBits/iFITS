from pathlib import Path
import numpy as np
from astropy.io import fits

FOLDER = Path(__file__).parent.parent / "iFITSTests"
BEFORE = FOLDER / "test.fits"
AFTER = FOLDER / "test_after.fits"

def test_after_file_is_valid_fits():
    with fits.open(AFTER) as hdul:
        hdul.verify("exception") # fails if any FITS rule is broken or if any FITS standard is broken

def header_cards(path):
    return [str(card) for card in fits.getheader(path).cards if card.keyword != "EXTEND"]

def test_header_is_unchanged():
    assert header_cards(BEFORE) == header_cards(AFTER)

def test_image_is_unchanged():
    assert np.array_equal(fits.getdata(BEFORE), fits.getdata(AFTER), equal_nan=True)

def test_region_was_saved():
    with fits.open(AFTER) as hdul:
        rows = hdul["DS9_REGIONS"].data["REGION"]
    assert any(row.startswith("ellipse") for row in rows)
