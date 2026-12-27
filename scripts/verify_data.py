"""Verify local raw data integrity against verified official byte sizes and gzip CRC/EOF.

Usage:
  python scripts/verify_data.py           # byte-size check for all + full gzip CRC check on files <400 MB
  python scripts/verify_data.py --full    # additionally stream-test multi-GB gz files to EOF (slow)

Writes results/tables/data_integrity_report.tsv.
"""
import argparse
import csv
import gzip
import os
import sys

PROJ = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
RAW = os.path.join(PROJ, "data", "raw")
OUT = os.path.join(PROJ, "results", "tables", "data_integrity_report.tsv")

# Expected byte sizes verified by HTTP HEAD against official hosts on 2026-12-26
EXPECTED = [
    ("finngen_R12_C3_PANCREAS_ADENO_DUCTAL_EXALLC.gz", 802040381, "FinnGen R12 PDAC (1,130 cases / 378,749 controls)"),
    ("eqtlgen_cis_eqtls.txt.gz", 322775879, "eQTLGen cis-eQTL FDR<0.05 subset (16,923 genes)"),
    ("eqtlgen_snp_af.txt.gz", 240045342, "eQTLGen AssessedAllele frequency file"),
    ("GCST90475570_MVP_pancreatic.h.tsv.gz", 1090245048, "MVP pancreatic cancer (1,880 / 448,753 EUR; GRCh38 harmonised)"),
    ("GCST90011858_PanGenEU_pancreatic.h.tsv.gz", 21616851, "PanGenEU discovery (1,317 / 1,616 EUR; GCST90011858)"),
    ("2019-12-11-cis-eQTLsFDR-ProbeLevel-CohortInfoRemoved-BonferroniAdded.txt.gz", 3880187026, "eQTLGen FULL all-P cis-eQTL (127,341,798 rows)"),
    # Xena uses chunked HTTP; sizes below are observed local downloads, checked for gzip/table EOF
    ("TCGA_PAAD_HiSeqV2.gz", 10065329, "TCGA-PAAD HiSeqV2 expression (UCSC Xena; observed local bytes)"),
    ("TCGA_PAAD_clinicalMatrix.tsv", 215446, "TCGA-PAAD clinical matrix (UCSC Xena PAAD_clinicalMatrix)"),
]

# Optional OneK1K .cc files: checked if present (or when --require-onek1k is given),
# but their absence never blocks the core pipeline (STEP 02/03 treat them as optional).
ONEK1K_OPTIONAL = [
    ("onek1k/QTD000606_B_intermediate.cc.tsv.gz", 95208407, "OneK1K B_intermediate credible-set-filtered summary stats"),
    ("onek1k/QTD000607_B_memory.cc.tsv.gz", 114485743, "OneK1K B_memory credible-set-filtered summary stats"),
    ("onek1k/QTD000609_CD14_Mono.cc.tsv.gz", 87159439, "OneK1K CD14_Mono credible-set-filtered summary stats"),
    ("onek1k/QTD000614_CD4_TEM.cc.tsv.gz", 107551065, "OneK1K CD4_TEM credible-set-filtered summary stats"),
    ("onek1k/QTD000625_Treg.cc.tsv.gz", 86120121, "OneK1K Treg credible-set-filtered summary stats"),
]


def check_gzip(path, test_full):
    if not test_full:
        return "skipped(size>400MB)"
    n = 0
    try:
        with open(path, "rb") as raw:
            with gzip.GzipFile(fileobj=raw) as gz:
                while True:
                    b = gz.read(8 * 1024 * 1024)
                    if not b:
                        break
                    n += len(b)
        return f"OK({n} uncompressed bytes)"
    except Exception as e:
        return f"CORRUPT: {e}"


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--full", action="store_true")
    ap.add_argument("--require-onek1k", action="store_true", help="fail if optional OneK1K files are missing")
    args = ap.parse_args()
    os.makedirs(os.path.dirname(OUT), exist_ok=True)
    rows = []
    all_ok = True
    items = list(EXPECTED)
    for item in ONEK1K_OPTIONAL:
        p_opt = os.path.join(RAW, item[0].replace("/", os.sep))
        if args.require_onek1k or os.path.exists(p_opt):
            items.append(item)
        else:
            rows.append([item[0], "NOT_DOWNLOADED", item[1], "OPTIONAL_SKIP", "SKIPPED", item[2] + " (optional)"])
    for rel, exp, desc in items:
        p = os.path.join(RAW, rel.replace("/", os.sep))
        if not os.path.exists(p):
            rows.append([rel, "MISSING", exp, "NA", "FAIL", desc])
            all_ok = False
            continue
        size = os.path.getsize(p)
        size_ok = (size == exp)
        full = args.full or size < 400_000_000
        gz_status = check_gzip(p, full) if rel.endswith(".gz") else "NA(not gz)"
        ok = size_ok and not gz_status.startswith("CORRUPT")
        all_ok = all_ok and ok
        rows.append([rel, size, exp, "MATCH" if size_ok else "MISMATCH", gz_status, desc])
        print(f"{rel}: size={'MATCH' if size_ok else 'MISMATCH'} ({size}/{exp}), gzip={gz_status}", flush=True)
    # also flag any leftover suspicious file named eqtlgen_cis_FULL_20191211.txt.gz
    legacy = os.path.join(RAW, "eqtlgen_cis_FULL_20191211.txt.gz")
    if os.path.exists(legacy):
        print("[WARN] legacy eqtlgen_cis_FULL_20191211.txt.gz exists in data/raw (was a 734 MB truncated download); move to quarantine.")
    with open(OUT, "w", newline="", encoding="utf-8") as f:
        w = csv.writer(f, delimiter="\t")
        w.writerow(["file", "local_bytes", "expected_bytes", "size_status", "gzip_crc_eof_status", "dataset"])
        w.writerows(rows)
    print("Report written:", OUT, "| ALL_OK =", all_ok)
    sys.exit(0 if all_ok else 1)


if __name__ == "__main__":
    main()
