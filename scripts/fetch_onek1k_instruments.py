"""Build standardised OneK1K cell-type cis-eQTL instrument table for the 03 cell-type MR step in PDAC_MR_pipeline.R.

Source: eQTL Catalogue release 7 TSV (QTS000038, OneK1K sc-eQTL, PMID 35389779).
Files: data/raw/onek1k/QTD*_*.cc.tsv.gz

IMPORTANT NOTE ON INPUT DATA: `.cc.tsv.gz` files in eQTL Catalogue contain ONLY
lead variants of fine-mapped independent signals (credible-set filtered summary
statistics), NOT full nominal cis-eQTL summary statistics (`.all.tsv.gz`).
Consequently only ~309-408 genes with a fine-mapped signal per cell type are present
(2.7-3.7M rows, ~3-4% at P<5e-8). Donor sample sizes per r7 metadata: B_intermediate 618,
B_memory 726, CD14_Mono 560, CD4_TEM 782, Treg 745 (OneK1K total N=981).
Results from this file set are supportive only and cannot be interpreted as an
unbiased cell-type-wide MR screen. Full-screen MR would require `.all.tsv.gz`.
Output: data/processed/sc_eqtl_onek1k.tsv
  celltype, gene, snp, chr, pos, ea, nea, beta, se, pval, maf
Note: eQTL Catalogue ALT allele is always the effect allele; coordinates are GRCh38,
matching FinnGen R12.
"""
import csv
import glob
import gzip
import os
import sys

PROJ = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
RAW = os.path.join(PROJ, "data/raw/onek1k")
OUT = os.path.join(PROJ, "data/processed/sc_eqtl_onek1k.tsv")
files = sorted(glob.glob(os.path.join(RAW, "QTD*.cc.tsv.gz")))
if not files:
    sys.exit("[ERROR] No OneK1K .cc.tsv.gz files found in " + RAW + ". Download them first (e.g. python scripts/download_data.py --all).")
os.makedirs(os.path.dirname(OUT), exist_ok=True)
P_CIS = 5e-8

# Ensembl ID -> gene symbol from eQTLGen gene positions
ens2sym = {}
GP_PATH = os.path.join(PROJ, "data/processed/gene_positions.tsv")
if not os.path.exists(GP_PATH):
    # Build gene_positions.tsv from eQTLGen FDR<0.05 table (16,923 unique eQTL genes)
    eq_path = os.path.join(PROJ, "data/raw/eqtlgen_cis_eqtls.txt.gz")
    seen = {}
    with gzip.open(eq_path, "rt", encoding="utf-8", errors="replace") as f:
        for row in csv.DictReader(f, delimiter="\t"):
            sym = row.get("GeneSymbol")
            if sym and sym not in seen:
                try:
                    seen[sym] = (row["Gene"], str(row["GeneChr"]), int(float(row["GenePos"])))
                except Exception:
                    pass
    with open(GP_PATH + ".tmp", "w", newline="", encoding="utf-8") as out:
        w = csv.writer(out, delimiter="\t")
        w.writerow(["gene", "ensembl", "chr", "pos"])
        for sym, v in seen.items():
            w.writerow([sym, v[0], v[1], v[2]])
    os.replace(GP_PATH + ".tmp", GP_PATH)
    print("Built gene_positions.tsv:", len(seen), "genes", flush=True)
with open(GP_PATH, encoding="utf-8") as f:
    for r in csv.DictReader(f, delimiter="\t"):
        ens2sym[r["ensembl"]] = r["gene"]

best = {}
print("OneK1K files:", len(files), flush=True)
for path in files:
    base = os.path.basename(path)
    celltype = base.split("_", 1)[1].replace(".cc.tsv.gz", "")
    n_sig = 0
    with gzip.open(path, "rt", encoding="utf-8", errors="replace") as f:
        r = csv.DictReader(f, delimiter="\t")
        for row in r:
            try:
                p = float(row["pvalue"])
            except (ValueError, TypeError):
                continue
            if p >= P_CIS:
                continue
            gid = row["gene_id"]
            sym = ens2sym.get(gid)
            if not sym:
                continue
            beta = float(row["beta"])
            se = float(row["se"])
            if se <= 0 or not (beta > 0 or beta < 0):
                continue
            snp = row.get("rsid") or ""
            if snp == "NA" or not snp:
                snp = row["variant"]
            key = (celltype, sym)
            cur = best.get(key)
            if cur is None or p < cur["pval"]:
                best[key] = dict(
                    celltype=celltype, gene=sym, snp=snp,
                    chr=str(row["chromosome"]), pos=int(row["position"]),
                    ea=row["alt"], nea=row["ref"], beta=beta, se=se,
                    pval=p, maf=float(row["maf"]) if row.get("maf") not in ("NA", "", None) else "NA",
                )
            n_sig += 1
    print(f"  {celltype}: {n_sig} cis-eQTL p<5e-8", flush=True)

cols = ["celltype", "gene", "snp", "chr", "pos", "ea", "nea", "beta", "se", "pval", "maf"]
with open(OUT + ".tmp", "w", newline="", encoding="utf-8") as f:
    w = csv.DictWriter(f, fieldnames=cols, delimiter="\t")
    w.writeheader()
    for v in sorted(best.values(), key=lambda x: (x["celltype"], x["gene"])):
        w.writerow(v)
os.replace(OUT + ".tmp", OUT)
print(f"DONE {OUT}: {len(best)} (celltype, gene) pairs, "
      f"{len(set(v['gene'] for v in best.values()))} unique genes, "
      f"{len(set(v['celltype'] for v in best.values()))} cell types", flush=True)
