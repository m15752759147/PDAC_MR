"""Fetch Sun et al. 2018 SomaScan pQTL significant associations from GWAS Catalog v2 API
and build a standardised cis-pQTL instrument table for R MR analysis."""
import csv
import json
import math
import os
import re
import urllib.request

BASE = "https://www.ebi.ac.uk/gwas/rest/api/v2/associations?pubmed_id=29875488&size=200&page={}"
PROJ = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
OUT = os.path.join(PROJ, "data", "processed", "pqtl_sun2018_instruments.tsv")

def norm_ppf(p):
    # Acklam inverse normal CDF approximation
    if p <= 0 or p >= 1:
        return 0.0
    a = [-3.969683028665376e+01, 2.209460984245205e+02, -2.759285104469687e+02,
         1.383577518672690e+02, -3.066479806614716e+01, 2.506628277459239e+00]
    b = [-5.447609879822406e+01, 1.615858368580409e+02, -1.556989798598866e+02,
         6.680131188771972e+01, -1.328068155288572e+01]
    c = [-7.784894002430293e-03, -3.223964580411365e-01, -2.400758277161838e+00,
         -2.549732539343734e+00, 4.374664141464968e+00, 2.938163982698783e+00]
    d = [7.784695709041462e-03, 3.224671290700398e-01, 2.445134137142996e+00,
         3.754408661907416e+00]
    plow, phigh = 0.02425, 1 - 0.02425
    if p < plow:
        q = math.sqrt(-2 * math.log(p))
        return (((((c[0]*q+c[1])*q+c[2])*q+c[3])*q+c[4])*q+c[5]) / ((((d[0]*q+d[1])*q+d[2])*q+d[3])*q+1)
    if p > phigh:
        q = math.sqrt(-2 * math.log(1 - p))
        return -(((((c[0]*q+c[1])*q+c[2])*q+c[3])*q+c[4])*q+c[5]) / ((((d[0]*q+d[1])*q+d[2])*q+d[3])*q+1)
    q = p - 0.5; r = q * q
    return (((((a[0]*r+a[1])*r+a[2])*r+a[3])*r+a[4])*r+a[5])*q / (((((b[0]*r+b[1])*r+b[2])*r+b[3])*r+b[4])*r+1)

rows = []
for page in range(20):
    with urllib.request.urlopen(BASE.format(page), timeout=60) as r:
        d = json.load(r)
    assocs = d.get("_embedded", {}).get("associations", [])
    if not assocs:
        break
    for a in assocs:
        p = a.get("p_value")
        beta_txt = a.get("beta", "")
        m = re.search(r"([0-9.]+)\s*unit\s+(increase|decrease)", beta_txt or "")
        if not m or p is None:
            continue
        beta = float(m.group(1)) * (1 if m.group(2) == "increase" else -1)
        se = None
        rng = a.get("range", "")
        rm = re.match(r"\[([0-9.]+)-([0-9.]+)\]", rng or "")
        if rm:
            lo, hi = float(rm.group(1)), float(rm.group(2))
            se = (hi - lo) / 3.92
        if not se or se <= 0:
            z = abs(norm_ppf(p / 2))
            se = abs(beta) / z if z > 0 else None
        if not se or se <= 0:
            continue
        snp_obj = (a.get("snp_allele") or [{}])[0]
        rsid = snp_obj.get("rs_id")
        ea = snp_obj.get("effect_allele")
        loc = (a.get("locations") or [""])[0]
        chrom, pos = (loc.split(":") + [""])[:2]
        trait = (a.get("reported_trait") or [""])[0]
        # protein name from trailing (XXX.1234.56.3)
        pm = re.search(r"\(([^)]+)\)\s*$", trait)
        protein = pm.group(1) if pm else trait
        gene = protein.split(".")[0]
        rows.append([protein, gene, rsid, chrom, pos, ea, beta, se, p,
                     a.get("risk_frequency", ""), a.get("accession_id", ""), trait])
    if page % 5 == 0:
        print(f"page {page}: {len(rows)} associations", flush=True)
    if len(assocs) < 200:
        break

os.makedirs(os.path.dirname(OUT), exist_ok=True)
OUT_TMP = OUT + ".tmp"
with open(OUT_TMP, "w", newline="", encoding="utf-8") as f:
    w = csv.writer(f, delimiter="\t")
    w.writerow(["protein", "gene", "snp", "chr", "pos", "ea", "beta", "se", "pval", "eaf", "accession", "reported_trait"])
    w.writerows(rows)
os.replace(OUT_TMP, OUT)
print(f"DONE: {len(rows)} pQTL instruments -> {OUT}")
