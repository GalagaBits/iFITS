"""Saves each catalog file's size (in bytes) in the size_bytes column of catalog.sqlite.

Run it from the iFITS-master folder whenever you add rows to the catalog:
    python3 scripts/add_file_sizes.py
"""
import sqlite3
import urllib.request
from pathlib import Path

CATALOG = Path(__file__).parent.parent / "iFITS" / "Catalog" / "catalog.sqlite"
connection = sqlite3.connect(CATALOG)

# Add the size_bytes column, but only the first time. (PRAGMA table_info lists a table's columns;
# the column's name is the second value, row[1].)
columns = [row[1] for row in connection.execute("PRAGMA table_info(fitsfiles)")]
if "size_bytes" not in columns:
    connection.execute("")   # ✏️ Practice 3a: add the size_bytes column

for row_id, link in connection.execute("").fetchall():   # ✏️ Practice 3b: get each row's id and link
    # Ask for just the first byte. The server's answer still says how big the whole file is.
    request = urllib.request.Request(link, headers={"Range": "bytes=0-0"})
    with urllib.request.urlopen(request, timeout=60) as response:
        if "html" in response.headers.get("Content-Type", ""):   # an error web page, not a FITS file
            print(f"  skipped (not a FITS file)  {link}")
            continue
        content_range = response.headers.get("Content-Range")   # e.g. "bytes 0-0/59025600"
        if content_range:
            size = int(content_range.split("/")[1])              # the number after the "/"
        else:                                                    # this server ignored Range
            size = int(response.headers["Content-Length"])

    # The ? marks are filled in with (size, row_id), in order. This is the safe way to put
    # values into SQL.
    connection.execute("", (size, row_id))   # ✏️ Practice 3c: save size into this row (use two ? marks)
    print(f"{size / 1_000_000:8.1f} MB  {link}")

connection.commit()     # save the changes to the file
connection.close()
