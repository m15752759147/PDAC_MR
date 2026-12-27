# Supplementary Table S1. STROBE-MR Checklist

*Reporting checklist for "Multi-cohort cis-eQTL Mendelian randomization and locus attribution prioritize candidate effector genes at pancreatic ductal adenocarcinoma susceptibility loci" — completed per Skrivankova et al., JAMA 2021;326:1614–1621. Section references point to the main text of MANUSCRIPT.md / MANUSCRIPT_ZH.md (version 2026-12-27).*

| No. | Item | Recommendation | Reported (section) |
|---|---|---|---|
| **Title and Abstract** | | | |
| 1 | Title | Indicate Mendelian randomization in the title | Yes — Title |
| 2 | Abstract | Summarise background, objectives, design, data sources, participants, genetic variants, methods, results, limitations | Yes — Abstract |
| **Introduction** | | | |
| 3 | Background | Rationale; current state of evidence | §1 |
| 4 | Objectives | Pre-specified hypotheses | §1 (final paragraph) |
| **Methods** | | | |
| 5 | Study design and data sources | Key elements of design; data sources with links/accessions; setting | §2.1–2.2; Data Availability |
| 6 | Participants | Eligibility criteria; sources and methods of selection; sample sizes | §2.2 (per-dataset n cases/controls; European ancestry) |
| 7 | Variables | Outcomes, exposures, confounders; genetic variants and their functional role | §2.2–2.3 (lead cis-eQTL per gene; cis definition) |
| 8 | Data sources / measurement | Methods of assessment for each variable | §2.2; §2.6 (TCGA/Xena, GTEx/eQTL Catalogue) |
| 9 | Bias | Efforts to address population stratification, pleiotropy, LD confounding | §2.4 (colocalization), §2.3 (MR-Egger/weighted median), §2.5 (symmetric conditioning), §2.2 (European ancestry only) |
| 10 | Study size | How sample sizes were arrived at; power considerations | §2.2 (fixed public sample sizes); §3.1 (discovery power limitation acknowledged) |
| 11 | Quantitative variables | How quantitative variables were handled | §2.3, §2.6 (per-SD expression; median-split KM shown alongside continuous Cox) |
| 12 | Statistical methods | Main methods; MR estimator; instrument selection; software | §2.3 (lead cis-eQTL P<5×10⁻⁸ Wald ratio; clumping strict P<5×10⁻⁸, r²<0.01, 250 kb / relaxed r²<0.10, 100 kb / extended P<1×10⁻⁵, r²<0.01, 100 kb; explicit fixed-effect IVW and DerSimonian–Laird random-effects IVW, MR-Egger, weighted/simple median, LOO, Steiger; two single-SNP SE conventions), §2.4 (unbiased all-P SNP input for coloc.abf, p1=p2=10⁻⁴, p12=10⁻⁵, with prior sensitivity at p12 = 10⁻⁶, 5×10⁻⁶ and 5×10⁻⁵ (§2.4, §3.2); SuSiE/coloc.susie with eQTL-ea-oriented LD), §2.5 (COJO-style symmetric conditioning), §2.6 (ESTIMATE tumour-purity partial Spearman correlations); software versions §2.8 |
| **Results** | | | |
| 13 | Descriptive data | Numbers of variants and individuals at each stage | §3.1 (15,740 screened; 14,714 testable; 858 nominal P<0.05; 15 carried forward) |
| 14 | Main results | Unadjusted and confounder-adjusted estimates with precision | §3.2–3.5; Tables 1–5 (β, SE, P, q_FE/q_RE, I², PP.H3/H4, HR + 95% CI with complete-case n=177/175, purity-adjusted partial correlations) |
| 15 | Other analyses | Sensitivity, subgroup, and secondary analyses | §3.3, §3.6–3.9 |
| **Discussion** | | | |
| 16 | Key results | Summarise key results with reference to objectives | §4.1 |
| 17 | Limitations | Direction and magnitude of potential biases; generalisability | §4.4 (limitations including cohort-specific FinnGen colocalization non-overlap (PP.H3 = 0.846), MVP SuSiE credible sets unavailable, multivariable Cox P = 0.058, FinnGen extended-set IVW heterogeneity I² = 74.4%, tumour purity confounding of bulk immune correlations, .cc OneK1K filtered subset, and cross-scale tumour-prognosis caveat) |
| 18 | Interpretation | Cautious overall interpretation considering objectives, limitations, multiplicity | §4.1–4.5 (no "novel gene" claim; partial-overlap wording; immune correlations interpreted via tumour purity rather than active exclusion) |
| 19 | Generalisability | External validity of study results | §4.4 (European ancestry only) |
| **Other Information** | | | |
| 20 | Funding | Sources of funding and role of funders | Funding section (to be completed by authors) |

**MR-specific notes (assumptions and sensitivity checks):**

- **Relevance (IV1):** Lead instruments for the four FDR-prioritised genes are strong (e.g. CLPTM1L rs13170453 F = 61.0). Instrument counts and clumping parameters are given in §2.3. Weak instruments were explicitly addressed in two settings: relaxed TERT cis-eQTLs (F = 18.9–21.9, §3.7; Wald ratios non-significant in both cohorts) and pancreatic-tissue GTEx instruments (F < 10 at blood leads produced ratio artefacts and were not interpreted, §3.8).
- **Independence (IV2):** Assessed using independent population biobanks, Steiger directionality (§3.3, Table 3A; multi-instrument Steiger tests supported expression-to-disease direction for all 20 gene × cohort × clumping-set combinations, maximum P = 0.0052; the single-lead-SNP Steiger test for CLPTM1L in FinnGen was discordant/non-significant, direction flag FALSE, P = 0.952, so directionality inference relies on multi-instrument tests as stated in §3.3), and a Phe-MR scan for horizontal pleiotropy/off-targets (§3.6).
- **Exclusion restriction (IV3):** Assessed via MR-Egger intercepts (null for CLPTM1L: P = 0.505 in FinnGen, P = 0.954 in MVP extended sets; significant for FAM120A in both cohorts, P = 0.0024 and P = 0.0074; nominally positive for BCAR1 in MVP, intercept = 0.160, P = 0.033 — all reported in Table 3A and discussed as pleiotropy flags), colocalization (§3.2, §3.9), and symmetric conditional attribution (§3.5, §3.7).
- **Standard errors and IVW specification:** Single-SNP Wald ratios report first-order SEs in the primary meta-analysis with delta-method SEs in sensitivity tables (§2.3, Supplementary Table S6). Multi-instrument IVW explicitly computes fixed-effect SE = sqrt(1/Σw) and DerSimonian–Laird random-effects SE (§2.3, Table 3B, Figure 2).
- **Coloc summary indexing and LD alignment:** `coloc` 5.2.3 posterior probability indices (PP.H0–H4) were verified directly; all colocalization inputs use unbiased all-P cis-SNP summaries from the official eQTLGen all-P file (§2.4). LD matrix columns and both effect vectors for SuSiE/coloc.susie are oriented to the eQTL effect allele and matched by exact GRCh37 position (§2.4).
- **Cox categorical coding and sample size:** Stage and grade coded as categorical factors, age as continuous; reported sample sizes are model subject counts (`fit$n`: 177 univariable / 175 fully adjusted), not event counts (§2.6, §3.4).
