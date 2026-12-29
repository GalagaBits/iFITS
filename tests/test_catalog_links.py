import sqlite3
import urllib.request
from pathlib import Path

import pytest

CATALOG = Path(__file__).parent.parent / "iFITS" / "Catalog" / "catalog.sqlite"

def make_catalog_rows():
    """Reads every row from the fitsfiles table."""

    connection = sqlite3.connect(CATALOG)
    rows = connection.execute("SELECT target, download_link FROM fitsfiles").fetchall()
    connection.close()

    return rows


import sqlite3
import urllib.request
from pathlib import Path

import pytest

# The catalog database inside the app.
CATALOG = Path(__file__).parent.parent / "iFITS" / "Catalog" / "catalog.sqlite"


def catalog_rows():
    """Reads (target, download_link) for every row of the fitsfiles table."""
    connection = sqlite3.connect(CATALOG)    # open the database file
    rows = connection.execute(
        "SELECT target, download_link FROM fitsfiles"
    ).fetchall()                             # run the SQL, get every row as a list
    connection.close()
    return rows


# One test per row, so a broken link shows up by name.
@pytest.mark.parametrize("target, link", catalog_rows())
def test_downloading_fits_file(target, link):
    # Ask for only the first 2880 bytes (one FITS block), not the whole file.
    request = urllib.request.Request(link, headers={"Range": "bytes=0-2879"})
    with urllib.request.urlopen(request, timeout=60) as response:
        first_block = response.read(2880)

    # Every real FITS file starts with "SIMPLE  =".
    assert first_block.startswith(b"SIMPLE  ="), f"{target} isn't a FITS file: {link}"