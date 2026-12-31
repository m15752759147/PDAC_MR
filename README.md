# PDAC_MR: Whole-blood cis-eQTL Mendelian randomization and symmetric locus attribution

Analysis code and derived result tables accompanying the manuscript:

> *Whole-blood cis-eQTL Mendelian randomization and symmetric locus attribution at pancreatic cancer candidate loci* (revised manuscript, December 2026; revision code and derived tables in `revision_2026/`)

Earlier release `v1.0.2` archived the original analysis under the working title *Multi-cohort cis-eQTL Mendelian randomization and locus attribution prioritize candidate effector genes at pancreatic ductal adenocarcinoma susceptibility loci*. The original pipeline (`PDAC_MR_pipeline.R`), derived tables, 42-worksheet workbook and Zenodo archives remain unchanged.

[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.25677655.svg)](https://doi.org/10.5281/zenodo.25677655)

## Overview

This repository reproduces the multi-cohort cis-eQTL Mendelian randomization (MR), locus-wide colocalization, multi-signal fine-mapping, symmetric locus conditioning, tissue/cell-type context analyses, and supplementary tables reported in the paper.

Key features of the design:

- **Multi-cohort MR and meta-analysis**: eQTLGen whole-blood cis-eQTL instruments (n = 31,684) tested against FinnGen R12 pancreatic ductal adenocarcinoma (`C3_PANCREAS_ADENO_DUCTAL_EXALLC`; 1,130 cases / 378,749 controls), Million Veteran Program (MVP; GCST90475570, 1,880 cases / 448,753 controls), and PanGenEU (GCST90011858; 1,317 cases / 1,616 controls). 14,714 gene-instrument units are meta-analysed with fixed-effect IVW and DerSimonian-Laird random-effects IVW, with BH FDR computed across all 14,714 units.
- **Unbiased locus-wide colocalization and fine-mapping**: `coloc.abf` is run on all-P (non-ascertained) SNP sets within locus windows (`p1 = p2 = 1e-4`, primary `p12 = 1e-5`), together with SuSiE / `coloc.susie` (L = 1, 3, 5, 10) and LD allele-direction harmonization.
- **Prior sensitivity analysis**: `p12` is varied across `1e-6`, `5e-6`, `1e-5`, and `5e-5` for the top 40 FinnGen and top 25 MVP candidates on identical aligned SNP sets (`derived_tables/10_coloc_prior_sensitivity.tsv`, supplementary sheet `S5_coloc_prior_sens`).
- **Explicit locus attribution**: pre-specified symmetric COJO-style conditioning at 16q23.1 (CTRB2-region anchor) and 5p15.33 (`rs401681` / `rs2736098` anchors) distinguishes genuine effector candidacy from LD tagging.
- **Contextual and sensitivity analyses**: MR-Egger, weighted/simple median, leave-one-out, Steiger directionality, plasma cis-pQTL MR, OneK1K cell-type MR, GTEx v8 pancreatic cis-eQTL analysis, TCGA-PAAD expression/Cox/purity-adjusted partial correlations (ESTIMATE), mediation MR, and phenome-wide MR.
- **Data integrity verification**: official byte-size checks and full-stream gzip CRC validation of downloaded raw files (`supplementary/data_integrity_report.tsv`).

## Repository structure

| Path | Contents |
|---|---|
| `PDAC_MR_pipeline.R` | Single integrated R pipeline (steps 00-26; 27 sequential steps, deterministic per-step seeds) |
| `scripts/` | 7 helper Python scripts (standard library only; data download, integrity check, instrument fetch, regional extraction) |
| `derived_tables/` | All 41 source TSV files corresponding to the 41 data worksheets in the supplementary Excel workbook |
| `supplementary/` | 42-worksheet Excel workbook (`Supplementary_Tables_S2-S14.xlsx`), STROBE-MR checklist (S1), and `data_integrity_report.tsv` |
| `figures/` | Main Figures 1-4 in PNG and vector PDF formats |
| `revision_2026/` | **December 2026 revision update**: 7 revision R scripts, derived result TSVs, revised 56-worksheet workbook (`Supplemental_Tables.xlsx`), and dedicated README |

## Revision update (December 2026)

The revised manuscript (*Whole-blood cis-eQTL Mendelian randomization and symmetric locus attribution at pancreatic cancer candidate loci*) adds a set of robustness and locus-attribution analyses beyond the archived `v1.0.2` release. Everything for this revision is isolated in `revision_2026/` so that the original release can still be reproduced verbatim.

Key additions in the revision:

- **Threshold and LD-clumping discipline**: full-cis instrument selection at primary (`P < 5e-8`) and exploratory (`P < 1e-5`) thresholds with pairwise `r2 < 0.01` LD clumping in 1000 Genomes EUR, MR-PRESSO, and Radial `Qj` outlier diagnostics.
- **Power and SNP deduplication**: exact Brion non-centrality power / minimum-detectable-OR calculations and SNP-level deduplicated BH FDR (`meta_snp_level_dedup.tsv`).
- **Pleiotropy and confounding**: direct instrument associations with 8 FinnGen confounders, two-step path-a tests, cis-multivariable MR with Sanderson conditional F statistics, and a variant-applicability audit against GWAS Catalog and functional literature.
- **Symmetric conditional MR with bootstrap SEs**: COJO-style conditioning at 5p15.33 and 16q23.1 with 50,000-draw local-LD multivariate normal bootstrap standard errors (`revision_scripts/_05_conditional_bootstrap.R`), alongside delta-method P values. Conditioning is performed only where a reported PDAC GWAS anchor exists (2 anchors at 5p15.33, 1 at 16q23.1); the meta-prioritized FAM120A candidate region at 9q22.31 has no reported genome-wide significant PDAC GWAS anchor and is therefore not anchor-conditioned.
- **Revised workbook**: `revision_2026/Supplemental_Tables.xlsx` (56 worksheets: Index + 55 data sheets, corresponding to Supplemental Tables S2-S19). The archived `supplementary/Supplementary_Tables_S2-S14.xlsx` (42 worksheets) belongs to release `v1.0.2` and is left unchanged.

See `revision_2026/README.md` for run order, `PDAC_MR_ROOT` configuration, and TSV-to-worksheet mapping. No new Zenodo release is required to access these files; they are version-controlled on the `main` branch.

## Software requirements

- **R**: tested on R 4.4.1 (Bioconductor 3.19).
- **R packages** (versions used in the archived results):
  - CRAN: `data.table` (1.18.6), `dplyr` (1.2.1), `tidyr` (1.3.2), `ggplot2` (4.0.4), `patchwork` (1.3.2), `openxlsx` (4.2.9), `survival` (3.8.13), `survminer` (0.5.2), `Matrix` (1.7.6), `ggrepel`, `scales`
  - MR / colocalization / fine-mapping: `TwoSampleMR` (0.6.4), `coloc` (5.2.3), `susieR` (0.14.2)
  - Bioconductor: `GSVA` (1.52.3), `GenomicRanges` (1.56.2), `IRanges` (2.38.1), `Rsamtools` (2.20.0)
  - ESTIMATE tumour purity: `estimate` (1.0.13) — distributed via the ESTIMATE project / R-Forge archive (install from source tarball if unavailable on CRAN)
  - Optional for RStudio users: `rstudioapi`
- **Python**: Python 3.8+ (syntax-verified on Python 3.8.6 and run on 3.13). **Only the Python standard library is required** for all `scripts/*.py` helpers (no `pip install` packages needed).
- **Internet access**: required for remote tabix queries against FinnGen public Google Cloud Storage summary statistics, 1000 Genomes EUR LD reference panels, and HTTP-range / GWAS Catalog v2 API queries.

Install CRAN/Bioconductor packages in R:

```r
install.packages(c("data.table", "dplyr", "tidyr", "ggplot2", "patchwork", "openxlsx",
                   "survival", "survminer", "Matrix", "TwoSampleMR", "coloc", "susieR", "rstudioapi"))
if (!requireNamespace("BiocManager", quietly = TRUE)) install.packages("BiocManager")
BiocManager::install(c("GSVA", "GenomicRanges", "IRanges", "Rsamtools"))
# Install `estimate` (1.0.13) from the ESTIMATE / R-Forge source package if not already installed.
```

## Data sources and local file layout

Place downloaded raw files under `data/raw/` (automatically created by `scripts/download_data.py`). All URLs and expected byte sizes below are hard-coded in `scripts/download_data.py` and checked by `scripts/verify_data.py`.

| Key | Local file under `data/raw/` | Source / accession | Approx. size |
|---|---|---|---|
| `fg_pdac` | `finngen_R12_C3_PANCREAS_ADENO_DUCTAL_EXALLC.gz` | FinnGen R12 ductal adenocarcinoma endpoint (GCS) | 802 MB |
| `fg_pan` | `finngen_R12_C3_PANCREAS_EXALLC.gz` | FinnGen R12 broader pancreatic cancer endpoint (GCS) | 811 MB |
| `eqtlgen_full` | `2019-12-11-cis-eQTLsFDR-ProbeLevel-CohortInfoRemoved-BonferroniAdded.txt.gz` | eQTLGen 2019 full cis-eQTL summary statistics | 3.88 GB |
| `eqtlgen_sig` | `eqtlgen_cis_eqtls.txt.gz` | eQTLGen FDR < 0.05 cis-eQTL subset | 323 MB |
| `eqtlgen_af` | `eqtlgen_snp_af.txt.gz` | eQTLGen SNP allele frequency table (`AlleleB_all`) | 240 MB |
| `mvp` | `GCST90475570_MVP_pancreatic.h.tsv.gz` | GWAS Catalog GCST90475570 (MVP harmonised) | 1.09 GB |
| `pangeneu` | `GCST90011858_PanGenEU_pancreatic.h.tsv.gz` | GWAS Catalog GCST90011858 (PanGenEU harmonised) | 21.6 MB |
| `tcga_expr` | `TCGA_PAAD_HiSeqV2.gz` | UCSC Xena TCGA-PAAD HiSeqV2 expression | 10.1 MB |
| `tcga_clin` | `TCGA_PAAD_clinicalMatrix.tsv` | UCSC Xena TCGA-PAAD clinical matrix | 215 KB |
| `gtex_pan` | `QTD000266.all.tsv.gz` | eQTL Catalogue GTEx v8 pancreas (`QTD000266`) all pairs | 2.91 GB |
| `onek1k_*` | `onek1k/QTD000606_*.cc.tsv.gz` etc. | eQTL Catalogue OneK1K filtered `.cc` subsets (5 cell types: B_intermediate, B_memory, CD14_Mono, CD4_TEM, Treg) | ~86-115 MB each |

Notes on external and restricted resources:

- **Sun et al. 2018 plasma pQTL instruments**: fetched from the GWAS Catalog v2 API by `scripts/fetch_pqtl_instruments.py` (PMID 29875488).
- **1000 Genomes EUR LD reference and remote FinnGen endpoints**: queried remotely via `Rsamtools` tabix / remote HTTPS (no multi-gigabyte 1000 Genomes download required). Set `FG_BASE` in the global configuration of `PDAC_MR_pipeline.R` only if you wish to override the default FinnGen public GCS bucket URL.
- **Data-use licences**: raw datasets remain governed by their original consortia terms (eQTLGen, FinnGen, MVP/GWAS Catalog, PanGenEU, GTEx, OneK1K, TCGA). The MIT licence in `LICENSE` applies only to the analysis code in this repository.

## Quick start

### 1. Download and verify raw data

```bash
# Download core datasets (~6.8 GB; enough for all core MR, colocalization and TCGA analyses)
python3 scripts/download_data.py --core

# Or download all 15 files (~11 GB, including OneK1K .cc and full GTEx pancreas / broader FinnGen files)
# python3 scripts/download_data.py --all

# Optional standalone integrity report (R STEP 00 also runs verify_data.py automatically)
python3 scripts/verify_data.py
```

Notes on downloads and instrument building:

- `download_data.py` is idempotent and resumes partial downloads; pass `--only fg_pdac,mvp,...` to fetch specific keys from the table above.
- Instrument tables for Sun 2018 pQTL (`pqtl_sun2018_instruments.tsv`) and OneK1K cell-type eQTL (`sc_eqtl_onek1k.tsv`) are **built automatically by the R pipeline** (steps 01 and 02) when needed. To build them manually before R runs, run `python3 scripts/fetch_pqtl_instruments.py` (any time) and `python3 scripts/fetch_onek1k_instruments.py` (only after OneK1K `.cc.tsv.gz` files have been downloaded; it exits with a clear error rather than writing an empty table if none are present).
- The full local files `fg_pan` (811 MB) and `gtex_pan` (`QTD000266.all.tsv.gz`, 2.91 GB) included in `--all` are not required for a normal online run: the R pipeline queries the broader FinnGen endpoint and GTEx regions remotely via `Rsamtools` tabix and HTTP-range requests (with local `.rds`/TSV caching under `data/processed/`).

### 2. Run the R pipeline

From the repository root (or set environment variable `PDAC_MR_ROOT` to this folder):

```bash
# Full 27-step workflow (steps 00-26); runtime is dominated by remote tabix / GWAS queries
Rscript PDAC_MR_pipeline.R

# Run specific steps (comma- or space-separated; ranges supported)
Rscript PDAC_MR_pipeline.R 8 9 26
Rscript PDAC_MR_pipeline.R 9-10

# Preview enabled steps without executing analysis bodies
PDAC_MR_DRY_RUN=1 Rscript PDAC_MR_pipeline.R
```

Environment variables:

| Variable | Purpose | Default |
|---|---|---|
| `PDAC_MR_ROOT` | Project root directory (must contain `scripts/`) | Auto-detected from script path / working directory |
| `PYTHON` | Python executable used by `run_py_step` | `python` on Windows, `python3` elsewhere |
| `PDAC_MR_STEPS` | Comma/space separated step list (alternative to CLI args) | All steps |
| `PDAC_MR_DRY_RUN` | Set to `1` to list steps without running them | `0` |
| `PYTHON` | Python executable used by R to run `scripts/*.py` (defaults to `python` on Windows, `python3` elsewhere) | OS-dependent default |

### Reproducing the key manuscript results without raw downloads

> **Note for the December 2026 revision**: the mapping table below refers to the archived `v1.0.2` release and its 42-worksheet workbook. For the revised manuscript, use `revision_2026/Supplemental_Tables.xlsx` (56 worksheets) and the TSV files in `revision_2026/derived_tables/`.

All main-text numerical assertions and supplementary tables can be inspected directly from `supplementary/Supplementary_Tables_S2-S14.xlsx` (42 worksheets: Index + 41 data sheets) or `derived_tables/`:

| Manuscript item | Source TSV(s) in `derived_tables/` | Excel worksheet(s) |
|---|---|---|
| Table 1 / Section 3.2 meta-analysis | `07_eqtl_meta.tsv`, `01_eqtlgen_cis_MR_PDAC.tsv` | `S4_eqtl_meta`, `S2_discovery_MR` |
| TERT weak-instrument MR | `22_tert_cis_eqtls.tsv`, `22_tert_cis_mr.tsv` | `S3_TERT_cis_eQTL`, `S3_TERT_wald_MR` |
| Table 2 colocalization and prior sensitivity | `08_coloc_refined.tsv`, `10_coloc_MVP.tsv`, `10_coloc_prior_sensitivity.tsv` | `S5_coloc_FinnGen`, `S5_coloc_MVP`, `S5_coloc_prior_sens` |
| Tables 3A/3B MR sensitivity and Steiger | `11_sensitivity_steiger.tsv`, `11_steiger_directionality.tsv` | `S6_sensitivity`, `S6_Steiger` |
| Tables 4A-4C TCGA expression, Cox and immune/purity | `12_*.tsv`, `06_TCGA_PAAD_prognosis.tsv`, `22_CLPTM1L_*.tsv`, `22_immune_partial_correlation.tsv` | S7 worksheets (9 sheets) |
| Plasma pQTL, OneK1K, mediation and Phe-MR | `02_pqtl_cis_MR_PDAC.tsv`, `07_pqtl_meta.tsv`, `03_celltype_cis_MR_PDAC.tsv`, `04_mediation_step1.tsv`, `05_phe_mr_safety.tsv` | S4, S8, S9, S10 |
| 16q23.1 and 5p15.33 conditioning (Table 5) | `13_*.tsv`, `15_*.tsv` | `S11_*`, `S12_*` |
| GTEx v8 pancreas validation | `16_GTex_*.tsv`, `14_GTex_pancreas_validation.tsv` | `S13_*` (6 sheets) |
| Dense LD-aligned coloc / SuSiE / SNP Z (Figure 4) | `21_*.tsv` | `S14_*` (6 sheets) |

Supplementary workbook row counts of note: `S5_coloc_prior_sens` = 260 rows (65 cohort-gene combinations x 4 `p12` priors); `S14_snp_Z_FinnGen` = 220 SNPs; `S14_snp_Z_MVP` = 229 SNPs.

## Citation and contact

If you use this code or derived tables, please cite the accompanying paper and this archived repository (Zenodo DOI: [`10.5281/zenodo.25677655`](https://doi.org/10.5281/zenodo.25677655)).

Authors: Jianhua Mao¹, Cenxi Wu¹, Hongji Wang², Ruheng Zhang³

1. School of Medicine, Yuxi Vocational and Technical College, Yuxi, Yunnan, China
2. Department of Oncology, Ward 1, Dali Prefecture People's Hospital (West Yunnan Central Hospital), Dali, Yunnan, China
3. Second Orthopedics Department, People's Hospital of Luxi, Luxi, Yunnan, China

**Corresponding author**: Jianhua Mao, School of Medicine, Yuxi Vocational and Technical College, Yuxi, Yunnan, China. Email: [mrjianhuamao@163.com](mailto:mrjianhuamao@163.com). ORCID: [0009-0000-3306-9264](https://orcid.org/0009-0000-3306-9264).
