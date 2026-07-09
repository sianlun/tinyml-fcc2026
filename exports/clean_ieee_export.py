"""
clean_ieee_export.py
--------------------
Pre-processes IEEE Xplore BibTeX exports before loading them into R/bibliometrix.

IEEE Xplore BibTeX files have two structural problems:
  1. Entries are concatenated on the same line: "}@INPROCEEDINGS{NEXTKEY,"
     with no newline between them.  bibliometrix expects each @ to start on
     its own line, so without this fix it reads the whole file as one broken
     entry and convert2df() fails with "object 'M' not found".
  2. Abstracts and titles sometimes contain Unicode typographic characters
     (curly quotes U+201C/201D, en-dash U+2013, em-dash U+2014) that the
     BibTeX parser rejects.

Run this script once whenever you re-download ieee.bib from IEEE Xplore:
    python3 clean_ieee_export.py

It reads  exports/ieee.bib  and writes  exports/ieee_clean.bib.
"""

import re, sys, pathlib

HERE   = pathlib.Path(__file__).parent
IN_BIB = HERE / "ieee.bib"
OUT_BIB = HERE / "ieee_clean.bib"

if not IN_BIB.exists():
    sys.exit(f"ERROR: {IN_BIB} not found")

with open(IN_BIB, encoding="utf-8", errors="replace") as f:
    txt = f.read()

# 1. Normalise line endings
txt = txt.replace("\r\n", "\n").replace("\r", "\n")

# 2. Unicode typographic chars → ASCII / LaTeX equivalents
REPLACEMENTS = [
    ("“", "``"),   # " LEFT DOUBLE QUOTATION MARK
    ("”", "''"),   # " RIGHT DOUBLE QUOTATION MARK
    ("‘", "`"),    # ' LEFT SINGLE QUOTATION MARK
    ("’", "'"),    # ' RIGHT SINGLE QUOTATION MARK
    ("–", "--"),   # – EN DASH
    ("—", "---"),  # — EM DASH
    (" ", " "),    # non-breaking space
]
for src, dst in REPLACEMENTS:
    txt = txt.replace(src, dst)

# 3. Core fix: entries joined as "}@" → split with blank line
txt = txt.replace("}@", "}\n\n@")

with open(OUT_BIB, "w", encoding="utf-8") as f:
    f.write(txt)

# Verify
entries = re.findall(r"^@", txt, re.MULTILINE)
concat  = [l for l in txt.splitlines() if "}@" in l]
nonascii = sum(1 for c in txt if ord(c) > 127)
print(f"Written : {OUT_BIB}")
print(f"Entries : {len(entries)}")
print(f"Residual }}@ on same line : {len(concat)}")
print(f"Non-ASCII chars remaining : {nonascii}")
