"""Download public raw data for PDAC_MR from verified official URLs (with resume + byte check).

All URLs and expected byte sizes below were independently verified on 2026-12-26
via HTTP HEAD / Range requests and cross-checked against local files and official
metadata (FinnGen R12 manifest, GWAS Catalog v2 API, eQTL Catalogue release notes).

Usage:
  python scripts/download_data.py --core          # essential for main MR + coloc + TCGA
  python scripts/download_data.py --all           # include OneK1K + GTEx (large)
  python scripts/download_data.py --only eqtlgen_full,mvp

Note: 1000 Genomes EUR LD reference is queried remotely via Rsamtools tabix (no bulk
download needed). Sun 2018 pQTL instruments are fetched from GWAS Catalog v2 API via
scripts/fetch_pqtl_instruments.py. FinnGen Phe-MR / mediation endpoints are queried
remotely via FinnGen public GCS tabix indexes (set FG_BASE in the global config section of PDAC_MR_pipeline.R).
"""
import argparse
import os
import sys
import time
import urllib.request

PROJ = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
RAW = os.path.join(PROJ, "data", "raw")

# key: (relative path under data/raw, official URL, expected bytes or None if chunked)
SOURCES = {
    "fg_pdac": (
        "finngen_R12_C3_PANCREAS_ADENO_DUCTAL_EXALLC.gz",
        "https://storage.googleapis.com/finngen-public-data-r12/summary_stats/release/finngen_R12_C3_PANCREAS_ADENO_DUCTAL_EXALLC.gz",
        802040381,
    ),
    "fg_pan": (
        "finngen_R12_C3_PANCREAS_EXALLC.gz",
        "https://storage.googleapis.com/finngen-public-data-r12/summary_stats/release/finngen_R12_C3_PANCREAS_EXALLC.gz",
        810871731,
    ),
    "eqtlgen_full": (
        "2019-12-11-cis-eQTLsFDR-ProbeLevel-CohortInfoRemoved-BonferroniAdded.txt.gz",
        "https://download.gcc.rug.nl/downloads/eqtlgen/cis-eqtl/2019-12-11-cis-eQTLsFDR-ProbeLevel-CohortInfoRemoved-BonferroniAdded.txt.gz",
        3880187026,
    ),
    "eqtlgen_sig": (
        "eqtlgen_cis_eqtls.txt.gz",
        "https://download.gcc.rug.nl/downloads/eqtlgen/cis-eqtl/2019-12-11-cis-eQTLsFDR0.05-ProbeLevel-CohortInfoRemoved-BonferroniAdded.txt.gz",
        322775879,
    ),
    "eqtlgen_af": (
        "eqtlgen_snp_af.txt.gz",
        "https://download.gcc.rug.nl/downloads/eqtlgen/cis-eqtl/2018-07-18_SNP_AF_for_AlleleB_combined_allele_counts_and_MAF_pos_added.txt.gz",
        240045342,
    ),
    "mvp": (
        "GCST90475570_MVP_pancreatic.h.tsv.gz",
        "https://ftp.ebi.ac.uk/pub/databases/gwas/summary_statistics/GCST90475001-GCST90476000/GCST90475570/harmonised/GCST90475570.h.tsv.gz",
        1090245048,
    ),
    "pangeneu": (
        "GCST90011858_PanGenEU_pancreatic.h.tsv.gz",
        "https://ftp.ebi.ac.uk/pub/databases/gwas/summary_statistics/GCST90011001-GCST90012000/GCST90011858/harmonised/GCST90011858.h.tsv.gz",
        21616851,
    ),
    "tcga_expr": (
        "TCGA_PAAD_HiSeqV2.gz",
        "https://tcga.xenahubs.net/download/TCGA.PAAD.sampleMap/HiSeqV2.gz",
        10065329,  # observed local size (Xena serves chunked, so verify gzip EOF too)
    ),
    "tcga_clin": (
        "TCGA_PAAD_clinicalMatrix.tsv",
        "https://tcga.xenahubs.net/download/TCGA.PAAD.sampleMap/PAAD_clinicalMatrix",
        215446,
    ),
    "gtex_pan": (
        "QTD000266.all.tsv.gz",
        "https://ftp.ebi.ac.uk/pub/databases/spot/eQTL/sumstats/QTS000015/QTD000266/QTD000266.all.tsv.gz",
        2906926368,
    ),
    "onek1k_bi": ("onek1k/QTD000606_B_intermediate.cc.tsv.gz",
                  "https://ftp.ebi.ac.uk/pub/databases/spot/eQTL/sumstats/QTS000038/QTD000606/QTD000606.cc.tsv.gz", 95208407),
    "onek1k_bm": ("onek1k/QTD000607_B_memory.cc.tsv.gz",
                  "https://ftp.ebi.ac.uk/pub/databases/spot/eQTL/sumstats/QTS000038/QTD000607/QTD000607.cc.tsv.gz", 114485743),
    "onek1k_mono": ("onek1k/QTD000609_CD14_Mono.cc.tsv.gz",
                    "https://ftp.ebi.ac.uk/pub/databases/spot/eQTL/sumstats/QTS000038/QTD000609/QTD000609.cc.tsv.gz", 87159439),
    "onek1k_tem": ("onek1k/QTD000614_CD4_TEM.cc.tsv.gz",
                   "https://ftp.ebi.ac.uk/pub/databases/spot/eQTL/sumstats/QTS000038/QTD000614/QTD000614.cc.tsv.gz", 107551065),
    "onek1k_treg": ("onek1k/QTD000625_Treg.cc.tsv.gz",
                    "https://ftp.ebi.ac.uk/pub/databases/spot/eQTL/sumstats/QTS000038/QTD000625/QTD000625.cc.tsv.gz", 86120121),
}

CORE = ["fg_pdac", "eqtlgen_full", "eqtlgen_sig", "eqtlgen_af", "mvp", "pangeneu", "tcga_expr", "tcga_clin"]
ONEK1K = ["onek1k_bi", "onek1k_bm", "onek1k_mono", "onek1k_tem", "onek1k_treg"]


def download_one(key, rel, url, expected):
    dest = os.path.join(RAW, rel.replace("/", os.sep))
    os.makedirs(os.path.dirname(dest), exist_ok=True)
    if expected and os.path.exists(dest) and os.path.getsize(dest) == expected:
        print(f"[skip] {rel} already complete ({expected} bytes)", flush=True)
        return True
    mode = "ab" if os.path.exists(dest) else "wb"
    have = os.path.getsize(dest) if mode == "ab" else 0
    for attempt in range(1, 6):
        try:
            headers = {"Range": f"bytes={have}-"} if have > 0 else {}
            req = urllib.request.Request(url, headers=headers)
            with urllib.request.urlopen(req, timeout=120) as resp:
                # If server ignores Range and restarts from 0, rewrite file cleanly
                if have > 0 and resp.status == 200:
                    mode, have = "wb", 0
                with open(dest, mode) as out:
                    while True:
                        buf = resp.read(1024 * 1024)
                        if not buf:
                            break
                        out.write(buf)
                        have += len(buf)
            if expected is None or os.path.getsize(dest) == expected:
                print(f"[ok] {rel} -> {os.path.getsize(dest):,} bytes", flush=True)
                return True
            print(f"[warn] {rel} size {os.path.getsize(dest)} != expected {expected}, resuming...", flush=True)
            mode, have = "ab", os.path.getsize(dest)
        except Exception as e:
            print(f"[retry {attempt}/5] {rel}: {e}", flush=True)
            time.sleep(5)
            have = os.path.getsize(dest) if os.path.exists(dest) else 0
            mode = "ab"
    return False


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--core", action="store_true", help="download core datasets")
    ap.add_argument("--all", action="store_true", help="download core + OneK1K + GTEx + FinnGen broader PAN endpoint")
    ap.add_argument("--only", default="", help="comma-separated keys: " + ",".join(SOURCES))
    args = ap.parse_args()
    keys = []
    if args.all:
        keys = list(SOURCES.keys())
    elif args.only:
        keys = [k.strip() for k in args.only.split(",") if k.strip() in SOURCES]
    else:
        keys = CORE
    failed = []
    for k in keys:
        rel, url, size = SOURCES[k]
        print(f"[fetch] {k}: {url}", flush=True)
        if not download_one(k, rel, url, size):
            failed.append(rel)
    # Sun 2018 pQTL instruments + 1000G panel + OneK1K instruments + pQTL/FDR-derived tables
    print("\n[next] After downloading, run in order:", flush=True)
    print("  python scripts/fetch_pqtl_instruments.py", flush=True)
    print("  python scripts/fetch_onek1k_instruments.py  # if OneK1K files downloaded", flush=True)
    print("  python scripts/verify_data.py", flush=True)
    if failed:
        print("[FAILED] incomplete downloads:", failed, file=sys.stderr)
        sys.exit(1)


if __name__ == "__main__":
    main()
