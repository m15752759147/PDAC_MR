"""Extract CLPTM1L all-P cis-eQTL rows from the official full eQTLGen file.
Preserves original eQTLGen column names/schema (eqtlgen_CLPTM1L_full.tsv).
"""
import gzip
import os
import sys

PROJ = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
RAW = os.path.join(PROJ, "data", "raw")
FULL = os.path.join(RAW, "2019-12-11-cis-eQTLsFDR-ProbeLevel-CohortInfoRemoved-BonferroniAdded.txt.gz")
OUT = os.path.join(PROJ, "data", "processed", "eqtlgen_CLPTM1L_full.tsv")
EXPECTED_BYTES = 3880187026

if not os.path.exists(FULL):
    sys.exit("Full eQTLGen file missing. Run: python scripts/download_data.py --core")
if os.path.getsize(FULL) != EXPECTED_BYTES:
    sys.exit("Full eQTLGen file byte size mismatch (expected %d). Re-download." % EXPECTED_BYTES)

os.makedirs(os.path.dirname(OUT), exist_ok=True)
OUT_TMP = OUT + ".tmp"
n = 0
with gzip.open(FULL, "rt", encoding="utf-8", errors="replace") as fin, open(OUT_TMP, "w", encoding="utf-8", newline="") as fout:
    header = fin.readline().rstrip("\n").split("\t")
    fout.write("\t".join(header) + "\n")
    i_sym = header.index("GeneSymbol")
    for line in fin:
        parts = line.split("\t", i_sym + 1)
        if len(parts) > i_sym and parts[i_sym] == "CLPTM1L":
            fout.write(line if line.endswith("\n") else line + "\n")
            n += 1
os.replace(OUT_TMP, OUT)
print("Wrote %d CLPTM1L rows to %s" % (n, OUT), flush=True)
