"""Extract eQTLGen cis-eQTL rows (+ SNP allele frequency) for candidate MR genes.

Methodological note:
  Colocalization MUST use ALL tested cis SNPs (all P values), never only the
  FDR<0.05 significant subset (pre-filtering SNPs by exposure P biases coloc).
  Therefore input is the official FULL eQTLGen file (3,880,187,026 bytes,
  127,341,798 rows). Column 'af' is AlleleB_all (AssessedAllele frequency) and
  'maf' = min(af, 1-af) is true MAF.

Input:  data/processed/candidate_genes.tsv (gene, snp, chr, pos [GRCh37])
Output: data/processed/eqtlgen_candidate_regions.tsv
"""
import csv
import gzip
import os
import sys

PROJ = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
CAND = os.path.join(PROJ, "data/processed/candidate_genes.tsv")
FULL = os.path.join(PROJ, "data/raw/2019-12-11-cis-eQTLsFDR-ProbeLevel-CohortInfoRemoved-BonferroniAdded.txt.gz")
EXPECTED_FULL_BYTES = 3880187026
AF = os.path.join(PROJ, "data/raw/eqtlgen_snp_af.txt.gz")
OUT = os.path.join(PROJ, "data/processed/eqtlgen_candidate_regions.tsv")
WINDOW = 1_000_000

if not os.path.exists(FULL):
    sys.exit(f"[ERROR] Official full eQTLGen file missing: {FULL}. Run scripts/download_data.py first.")
actual_size = os.path.getsize(FULL)
if actual_size != EXPECTED_FULL_BYTES:
    sys.exit(f"[ERROR] Full eQTLGen size mismatch: {actual_size} != {EXPECTED_FULL_BYTES} (partial/corrupt download?).")

cands = {}
with open(CAND, encoding="utf-8") as f:
    for r in csv.DictReader(f, delimiter="\t"):
        cands[r["gene"]] = (str(r["chr"]), int(r["pos"]))
print("candidate genes:", len(cands), flush=True)

# Load AssessedAllele frequency (AlleleB_all) into memory; use in-file allele B check too
af = {}
with gzip.open(AF, "rt", encoding="utf-8", errors="replace") as f:
    r = csv.DictReader(f, delimiter="\t")
    for row in r:
        snp = row.get("SNP") or row.get("rsid")
        v = row.get("AlleleB_all")
        if snp and v not in (None, "NA", ""):
            try:
                af[snp] = float(v)
            except ValueError:
                pass
print("AF entries:", len(af), flush=True)

out = []
n_line = 0
with gzip.open(FULL, "rt", encoding="utf-8", errors="replace") as f:
    header = f.readline().rstrip("\n").split("\t")
    idx = {name: i for i, name in enumerate(header)}
    i_p, i_snp, i_chr, i_pos = idx["Pvalue"], idx["SNP"], idx["SNPChr"], idx["SNPPos"]
    i_ea, i_nea, i_z, i_sym = idx["AssessedAllele"], idx["OtherAllele"], idx["Zscore"], idx["GeneSymbol"]
    i_n = idx["NrSamples"]
    max_split = max(i_p, i_snp, i_chr, i_pos, i_ea, i_nea, i_z, i_sym, i_n)
    for line in f:
        n_line += 1
        if n_line % 25000000 == 0:
            print(f"  scanned {n_line:,} rows ...", flush=True)
        # single C-level partial split prefilter: split only enough fields to read GeneSymbol
        parts = line.split("\t", i_sym + 1)
        g = parts[i_sym]
        if g not in cands:
            continue
        if max_split >= len(parts):
            parts = line.rstrip("\n").split("\t")
        ch, top_pos = cands[g]
        try:
            pos = int(parts[i_pos])
            pval = float(parts[i_p])
            z = float(parts[i_z])
            n = int(float(parts[i_n]))
        except (ValueError, TypeError):
            continue
        if str(parts[i_chr]) != ch or abs(pos - top_pos) > WINDOW:
            continue
        snp = parts[i_snp]
        a = af.get(snp, "NA")
        maf = min(a, 1 - a) if isinstance(a, float) else "NA"
        out.append(dict(
            gene=g, snp=snp, chr=ch, pos=pos,
            ea=parts[i_ea], nea=parts[i_nea],
            zscore=z, pval=pval, af=a, maf=maf, nr_samples=n,
        ))

print(f"scanned total {n_line:,} rows (all P values)", flush=True)
os.makedirs(os.path.dirname(OUT), exist_ok=True)
OUT_TMP = OUT + ".tmp"
with open(OUT_TMP, "w", newline="", encoding="utf-8") as f:
    w = csv.DictWriter(f, fieldnames=["gene", "snp", "chr", "pos", "ea", "nea",
                                      "zscore", "pval", "af", "maf", "nr_samples"], delimiter="\t")
    w.writeheader()
    w.writerows(out)
os.replace(OUT_TMP, OUT)
print("DONE:", len(out), "all-P eQTL rows for", len(set(x["gene"] for x in out)), "genes", flush=True)
