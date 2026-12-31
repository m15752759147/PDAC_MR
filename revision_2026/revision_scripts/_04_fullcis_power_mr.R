suppressPackageStartupMessages({
  library(data.table)
  library(TwoSampleMR)
  library(MRPRESSO)
  library(RadialMR)
})
options(timeout = 600)
root <- Sys.getenv("PDAC_MR_ROOT", unset = ".")
outdir <- file.path(root, "rev1_revise")
dir.create(outdir, showWarnings = FALSE, recursive = TRUE)
set.seed(20261231)
t0 <- proc.time()[3]

# 1. Load EUR genotype LD matrix (centered dosages of VCF ALT, rows=chr:pos37)
ld <- readRDS(file.path(outdir, "eur_ld_matrix_store.rds"))
gcenter <- ld$mat
gmeta <- ld$meta
gmaf <- ld$maf
ld_keys <- rownames(gcenter)

# Verified pos37 positions for leads and known local GWAS anchors
named_pos37 <- c(
  rs13170453 = "5:1317481",   # CLPTM1L eQTL lead
  rs401681   = "5:1322087",   # 5p15.33 GWAS anchor 1
  rs2736098  = "5:1294086",   # 5p15.33 GWAS anchor 2
  rs28595463 = "16:75281235", # BCAR1 eQTL lead
  rs72802365 = "16:75246035", # 16q23.1 CTRB2 GWAS anchor
  rs7201989  = "16:75471499", # CFDP1 eQTL lead
  rs564      = "9:96328303"   # FAM120A eQTL lead
)
idx_named <- match(named_pos37, ld_keys)
R_named <- cor(t(gcenter[idx_named, , drop = FALSE]))
rownames(R_named) <- colnames(R_named) <- names(named_pos37)
r2_pairs <- do.call(rbind, lapply(seq_along(named_pos37), function(i) {
  do.call(rbind, lapply(seq_along(named_pos37), function(j) {
    if (i >= j) return(NULL)
    data.table(snp1 = names(named_pos37)[i], snp2 = names(named_pos37)[j],
               signed_r = R_named[i, j], r2 = R_named[i, j]^2)
  }))
}))
fwrite(r2_pairs, file.path(outdir, "lead_anchor_ld_r2.tsv"), sep = "\t")
cat("=== Pairwise LD r2 among leads and GWAS anchors ===\n")
print(r2_pairs[grepl("rs401681|rs2736098|rs72802365", snp2) | grepl("rs401681|rs2736098|rs72802365", snp1) | (snp1 %in% c("rs28595463") & snp2 %in% c("rs7201989"))], row.names = FALSE)

# 2. Load regional eQTL and compute beta/se consistent with pipeline
er <- fread(file.path(root, "data/processed/eqtlgen_candidate_regions.tsv"))
GENES <- c("CLPTM1L", "BCAR1", "CFDP1", "FAM120A")
er <- er[gene %in% GENES]
er[, af_c := pmin(pmax(af, 0.001), 0.999)]
er[, se_exp := 1 / sqrt(2 * af_c * (1 - af_c) * nr_samples)]
er[, beta_exp := zscore * se_exp]
er[, ld_key := paste0(chr, ":", pos)]
er[, maf_eqtl := pmin(af, 1 - af)]
er <- er[!duplicated(ld_key)]
cat("Regional eQTL loaded per gene:\n"); print(er[, .N, by = gene])

full_clump <- function(d, p_cut, r2_cut) {
  cand <- d[pval < p_cut & maf_eqtl >= 0.01 & ld_key %in% ld_keys]
  orient_vec <- ifelse(cand$ea == gmeta$alt[match(cand$ld_key, ld_keys)] & cand$nea == gmeta$ref[match(cand$ld_key, ld_keys)], 1,
                ifelse(cand$ea == gmeta$ref[match(cand$ld_key, ld_keys)] & cand$nea == gmeta$alt[match(cand$ld_key, ld_keys)], -1, 0))
  keep_all <- which(orient_vec != 0)
  cand <- cand[keep_all]
  orient_vec <- orient_vec[keep_all]
  pos_in_store <- match(cand$ld_key, ld_keys)
  n_cand <- nrow(cand)
  if (n_cand == 0) return(list(dt = cand, max_r2_pairwise_final = NA_real_, n_cand = 0L))
  Gsub <- gcenter[pos_in_store, , drop = FALSE] * orient_vec
  storage.mode(Gsub) <- "double"
  sd_row <- apply(Gsub, 1, sd)
  nonzero <- which(is.finite(sd_row) & sd_row > 1e-8)
  cand <- cand[nonzero]
  orient_vec <- orient_vec[nonzero]
  pos_in_store <- pos_in_store[nonzero]
  Gsub <- Gsub[nonzero, , drop = FALSE]
  n_cand <- nrow(cand)
  if (n_cand == 0) return(list(dt = cand, max_r2_pairwise_final = NA_real_, n_cand = 0L))
  R <- cor(t(Gsub))
  R[is.na(R)] <- 0
  R2 <- R^2
  rownames(R2) <- colnames(R2) <- cand$ld_key
  ord <- order(cand$pval, cand$pos)
  keep_pos <- integer(0)
  for (ii in ord) {
    if (length(keep_pos) == 0) { keep_pos <- c(keep_pos, ii); next }
    if (max(R2[ii, keep_pos]) < r2_cut) keep_pos <- c(keep_pos, ii)
  }
  out <- cand[keep_pos]
  max_prior <- sapply(seq_along(keep_pos), function(z) {
    if (z == 1L) 0 else max(R2[keep_pos[z], keep_pos[seq_len(z - 1L)]])
  })
  out[, max_r2_with_prior_kept := max_prior]
  max_r2_final <- if (nrow(out) > 1) max(R2[keep_pos, keep_pos][upper.tri(R2[keep_pos, keep_pos])]) else 0
  list(dt = out, max_r2_pairwise_final = max_r2_final, n_cand = n_cand)
}

clump_specs <- list(
  strict_gwas = list(p = 5e-8, r2 = 0.01),
  exploratory_relaxed = list(p = 1e-5, r2 = 0.01)
)
inst_list <- list(); ld_check_rows <- list()
for (gn in GENES) {
  eg <- er[gene == gn]
  for (sn in names(clump_specs)) {
    sp <- clump_specs[[sn]]
    res <- full_clump(eg, sp$p, sp$r2)
    d <- copy(res$dt)
    d[, `:=`(clumping = sn, F_stat = (beta_exp / se_exp)^2)]
    inst_list[[length(inst_list) + 1]] <- d
    cat(sprintf("%s %s: pre-clump candidates=%d -> clumped SNPs=%d (max pairwise r2=%.4f)\n",
                gn, sn, res$n_cand, nrow(d), res$max_r2_pairwise_final))
    ld_check_rows[[length(ld_check_rows) + 1]] <- data.table(gene = gn, clumping = sn, n_before = res$n_cand,
                                                              n_clumped_exposure_only = nrow(d), max_pairwise_r2 = res$max_r2_pairwise_final)
  }
}
inst_sel <- rbindlist(inst_list, fill = TRUE)
fwrite(inst_sel, file.path(outdir, "fullcis_LDclumped_exposure.tsv"), sep = "\t")
ld_summary <- rbindlist(ld_check_rows)
fwrite(ld_summary, file.path(outdir, "clumping_independence_summary.tsv"), sep = "\t")

# 3. Outcome data: FinnGen local RDS, MVP gz select once (with cache)
all_snps <- unique(inst_sel$snp)
cache_file <- file.path(outdir, "matched_fg_mvp_outcomes.rds")
if (file.exists(cache_file)) {
  cached <- readRDS(cache_file)
  fg_dt <- cached$fg_dt[cached$fg_dt$snp %in% all_snps]
  mvp_dt <- cached$mvp_dt[cached$mvp_dt$snp %in% all_snps]
} else {
  cat("Unique selected SNPs across all sets:", length(all_snps), "\n")
  fg <- readRDS(file.path(root, "data/processed/finngen_R12_PDAC.rds"))
  fg_dt <- as.data.table(fg)[rsids %in% all_snps, .(snp = rsids, chr_out = as.integer(chr), pos_out = as.numeric(pos),
                                                out_ea = alt, out_nea = ref, out_beta = beta, out_se = sebeta, out_p = pval, out_eaf = af_alt)]
  fg_dt <- unique(fg_dt, by = "snp")
  rm(fg); gc(verbose = FALSE)

  mvp_path <- file.path(root, "data/raw/GCST90475570_MVP_pancreatic.h.tsv.gz")
  mvp_hdr <- names(fread(mvp_path, nrows = 2))
  cat("MVP header cols:", paste(mvp_hdr, collapse=","), "\n")
  mvp_cols <- intersect(c("rsid", "effect_allele", "other_allele", "standard_error", "odds_ratio", "ci_upper", "ci_lower", "p_value", "effect_allele_frequency"), mvp_hdr)
  mvp_raw <- fread(mvp_path, select = mvp_cols)
  mvp_raw <- mvp_raw[rsid %in% all_snps]
  mvp_dt <- mvp_raw[, .(snp = rsid, out_ea = toupper(effect_allele), out_nea = toupper(other_allele),
                        out_beta = log(odds_ratio),
                        out_se = if ("standard_error" %in% names(mvp_raw)) as.numeric(standard_error) else rep(NA_real_, .N),
                        se_ci = (log(ci_upper) - log(ci_lower)) / 3.92,
                        out_p = p_value, out_eaf = effect_allele_frequency)]
  mvp_dt[, out_se := ifelse(is.finite(out_se) & out_se > 0, out_se, se_ci)]
  mvp_dt[, se_ci := NULL]
  mvp_dt <- unique(mvp_dt, by = "snp")
  rm(mvp_raw); gc(verbose = FALSE)
  saveRDS(list(fg_dt = fg_dt, mvp_dt = mvp_dt), cache_file)
}
cat("FinnGen matched SNPs:", nrow(fg_dt), "MVP matched SNPs:", nrow(mvp_dt), "\n")

N_EXP <- 31684L
PREV_FG <- 1130 / (1130 + 378749)
PREV_MVP <- 1880 / (1880 + 448753)

harmonise_std <- function(ig, out_dt) {
  m <- merge(ig, out_dt, by.x = "snp", by.y = "snp", all = FALSE)
  m <- m[!is.na(out_beta) & !is.na(out_se) & out_se > 0 & !is.na(beta_exp) & beta_exp != 0]
  m[, `:=`(ea_u = toupper(ea), nea_u = toupper(nea))]
  same <- (m$ea_u == m$out_ea & m$nea_u == m$out_nea)
  flip <- (m$ea_u == m$out_nea & m$nea_u == m$out_ea)
  keep <- same | flip
  m <- m[keep]
  flip <- flip[keep]
  m[, out_beta_aligned := ifelse(flip, -out_beta, out_beta)]
  m[, out_eaf_aligned := ifelse(flip, 1 - out_eaf, out_eaf)]
  m[, eaf_diff_aligned := abs(af - out_eaf_aligned)]
  m[, is_pal := (ea_u %in% c("A","T") & nea_u %in% c("A","T")) | (ea_u %in% c("C","G") & nea_u %in% c("C","G"))]
  m[, drop_pal := is_pal & ((out_eaf_aligned >= 0.4 & out_eaf_aligned <= 0.6) | (!is.na(out_eaf_aligned) & eaf_diff_aligned > 0.2))]
  m[, drop_pal := ifelse(is.na(drop_pal), FALSE, drop_pal)]
  n_pal_drop <- sum(m$drop_pal)
  m <- m[m$drop_pal == FALSE]
  list(m = m, n_pal_drop = n_pal_drop)
}

ivw_calc <- function(b_exp, b_out, se_out) {
  k <- length(b_exp)
  w <- b_exp^2 / se_out^2
  bw <- b_out / b_exp
  bf <- sum(w * bw) / sum(w)
  sef <- sqrt(1 / sum(w))
  Q <- if (k >= 2) sum(w * (bw - bf)^2) else NA_real_
  Qp <- if (k >= 2) pchisq(Q, df = k - 1, lower.tail = FALSE) else NA_real_
  I2 <- if (k >= 2 && Q > 0) max(0, (Q - (k - 1)) / Q) * 100 else if (k >= 2) 0 else NA_real_
  tau2 <- if (k >= 2) max(0, (Q - (k - 1)) / (sum(w) - sum(w^2) / sum(w))) else NA_real_
  if (k >= 2) {
    wr <- 1 / (1 / w + tau2)
    br <- sum(wr * bw) / sum(wr)
    ser <- sqrt(1 / sum(wr))
  } else { br <- NA_real_; ser <- NA_real_ }
  list(k = k, sum_w = sum(w), bf = bf, sef = sef, pf = 2 * pnorm(-abs(bf / sef)),
       Q = Q, Qp = Qp, I2 = I2, tau2 = tau2, br = br, ser = ser, pr = if (is.na(br)) NA_real_ else 2 * pnorm(-abs(br / ser)),
       phi_mult = if (k >= 2) max(1, Q / (k - 1)) else 1)
}

parse_p <- function(x) {
  if (is.null(x) || length(x) == 0 || is.na(x[1])) return(NA_real_)
  s <- as.character(x[1])
  if (grepl("^<", s)) return(as.numeric(sub("^<", "", s)) * 0.5)
  suppressWarnings(as.numeric(s))
}

mr_rows <- list(); harm_rows <- list()

run_mr_for <- function(gn, sn, m_fg, m_mvp, n_pal_fg, n_pal_mvp) {
  cl <- sn
  for (co in c("FinnGen", "MVP")) {
    m <- if (co == "FinnGen") copy(m_fg) else copy(m_mvp)
    npal <- if (co == "FinnGen") n_pal_fg else n_pal_mvp
    if (nrow(m) == 0) next
    m <- m[order(pval)]
    k <- nrow(m)
    lead <- m[1]
    wald_b <- lead$out_beta_aligned / lead$beta_exp
    se_first <- lead$out_se / abs(lead$beta_exp)
    se_delta <- sqrt((lead$out_se / lead$beta_exp)^2 + (lead$out_beta_aligned * lead$se_exp / lead$beta_exp^2)^2)
    r_exp <- TwoSampleMR::get_r_from_bsen(m$beta_exp, m$se_exp, N_EXP)
    n_case <- if (co == "FinnGen") 1130L else 1880L
    n_ctrl <- if (co == "FinnGen") 378749L else 448753L
    prev <- if (co == "FinnGen") PREV_FG else PREV_MVP
    r_out <- pmin(pmax(TwoSampleMR::get_r_from_lor(m$out_beta_aligned, m$out_eaf_aligned, n_case, n_ctrl, prev), 1e-8), 0.5)
    r2_exp_sum <- sum(r_exp^2)
    r2_out_sum <- sum(r_out^2)
    st_multi_p <- NA_real_; st_multi_dir <- NA
    st_lead <- tryCatch(TwoSampleMR::mr_steiger(m$pval[1], lead$out_p, N_EXP, n_case + n_ctrl, r_exp[1], r_out[1]), error = function(e) NULL)
    if (k >= 3) {
      dat_st <- data.frame(SNP = m$snp, beta.exposure = m$beta_exp, se.exposure = m$se_exp,
                           beta.outcome = m$out_beta_aligned, se.outcome = m$out_se,
                           effect_allele.exposure = m$ea_u, other_allele.exposure = m$nea_u,
                           effect_allele.outcome = m$out_ea, other_allele.outcome = m$out_nea,
                           exposure = gn, outcome = paste0("PDAC_", co), id.exposure = gn, id.outcome = co,
                           samplesize.exposure = N_EXP, samplesize.outcome = n_case + n_ctrl,
                           r.exposure = r_exp, r.outcome = r_out, pval.exposure = m$pval, pval.outcome = m$out_p)
      st_res <- tryCatch(TwoSampleMR::directionality_test(dat_st), error = function(e) NULL)
      if (!is.null(st_res)) { st_multi_p <- st_res$steiger_pval; st_multi_dir <- st_res$correct_causal_direction }
    }
    iv <- if (k >= 2) ivw_calc(m$beta_exp, m$out_beta_aligned, m$out_se) else NULL
    wald_se_d <- sqrt((m$out_se / m$beta_exp)^2 + (m$out_beta_aligned * m$se_exp / m$beta_exp^2)^2)
    wd <- 1 / wald_se_d^2
    b_divw <- sum(wd * (m$out_beta_aligned / m$beta_exp)) / sum(wd)
    se_divw <- sqrt(1 / sum(wd))
    eg_b <- eg_se <- eg_p <- eg_int <- eg_int_p <- wmed_b <- wmed_se <- wmed_p <- smed_b <- smed_p <- NA_real_
    if (k >= 3) {
      eg <- tryCatch(TwoSampleMR::mr_egger_regression(m$beta_exp, m$out_beta_aligned, m$se_exp, m$out_se), error = function(e) NULL)
      if (!is.null(eg)) { eg_b <- eg$b; eg_se <- eg$se; eg_p <- eg$pval; eg_int <- eg$b_i; eg_int_p <- eg$pval_i }
      wm <- tryCatch(TwoSampleMR::mr_weighted_median(m$beta_exp, m$out_beta_aligned, m$se_exp, m$out_se), error = function(e) NULL)
      if (!is.null(wm)) { wmed_b <- as.numeric(wm$b)[1]; wmed_se <- as.numeric(wm$se)[1]; wmed_p <- as.numeric(wm$pval)[1] }
      sm <- tryCatch(TwoSampleMR::mr_simple_median(m$beta_exp, m$out_beta_aligned, m$se_exp, m$out_se), error = function(e) NULL)
      if (!is.null(sm)) { smed_b <- as.numeric(sm$b)[1]; smed_p <- as.numeric(sm$pval)[1] }
    }
    # MR-PRESSO if k>=4
    mp_global_rss <- mp_global_p <- mp_outliers <- mp_n_outliers <- mp_dist_p <- mp_outcorr_b <- mp_outcorr_se <- mp_outcorr_p <- NA_real_
    mp_n_outliers <- NA_integer_
    if (k >= 4) {
      dfp <- data.frame(SNP = m$snp, BetaExposure = m$beta_exp, BetaOutcome = m$out_beta_aligned,
                        SdExposure = m$se_exp, SdOutcome = m$out_se)
      mp <- tryCatch(suppressWarnings(MRPRESSO::mr_presso(BetaOutcome = "BetaOutcome", BetaExposure = "BetaExposure",
                     SdOutcome = "SdOutcome", SdExposure = "SdExposure", OUTLIERtest = TRUE, DISTORTIONtest = TRUE,
                     SignifThreshold = 0.05, NbDistribution = 1000, seed = 20261231, data = dfp)), error = function(e) e)
      if (!inherits(mp, "error") && is.list(mp)) {
        res_core <- mp[["MR-PRESSO results"]]
        gt <- if (!is.null(res_core)) res_core[["Global Test"]] else NULL
        if (!is.null(gt)) { mp_global_rss <- as.numeric(gt$RSSobs)[1]; mp_global_p <- parse_p(gt$Pvalue) }
        dt_core <- if (!is.null(res_core)) res_core[["Distortion Test"]] else NULL
        if (!is.null(dt_core)) {
          mp_dist_p <- parse_p(dt_core$Pvalue)
          oidx <- suppressWarnings(as.integer(dt_core[["Outliers Indices"]]))
          oidx <- oidx[!is.na(oidx) & oidx >= 1 & oidx <= k]
          mp_n_outliers <- length(oidx)
          if (length(oidx) > 0) mp_outliers <- paste(m$snp[oidx], collapse = ";")
        }
        main_df <- mp[["Main MR results"]]
        if (!is.null(main_df) && is.data.frame(main_df)) {
          oc <- main_df[main_df[["MR Analysis"]] == "Outlier-corrected", ]
          if (nrow(oc) >= 1) {
            mp_outcorr_b <- as.numeric(oc[["Causal Estimate"]][1])
            mp_outcorr_se <- as.numeric(oc$Sd[1])
            mp_outcorr_p <- as.numeric(oc[["P-value"]][1])
          }
        }
      }
    }
    # Radial MR if k>=3
    rad_q_p <- rad_outliers <- rad_clean_b <- rad_clean_se <- rad_clean_p <- NA_real_
    rad_out_list <- NA_character_
    rad_ivw_b <- rad_ivw_se <- rad_ivw_p <- NA_real_
    if (k >= 3) {
      rr <- tryCatch({
        rinp <- RadialMR::format_radial(BXG = m$beta_exp, BYG = m$out_beta_aligned, seBXG = m$se_exp, seBYG = m$out_se, RSID = m$snp)
        RadialMR::ivw_radial(rinp, alpha = 0.05, weights = 1, tol = 0.0001, summary = FALSE)
      }, error = function(e) NULL)
      if (!is.null(rr) && is.list(rr)) {
        if (!is.null(rr$qstatistic) && !is.null(rr$df)) rad_q_p <- pchisq(rr$qstatistic, df = rr$df, lower.tail = FALSE)
        if (!is.null(rr$outliers) && is.data.frame(rr$outliers) && nrow(rr$outliers) > 0) {
          rad_outliers <- nrow(rr$outliers)
          rad_out_list <- paste(rr$outliers$SNP, collapse = ";")
          keepc <- !(m$snp %in% rr$outliers$SNP)
          if (sum(keepc) >= 2) {
            ivc <- ivw_calc(m$beta_exp[keepc], m$out_beta_aligned[keepc], m$out_se[keepc])
            rad_clean_b <- ivc$bf; rad_clean_se <- ivc$sef; rad_clean_p <- ivc$pf
          }
        } else {
          rad_outliers <- 0
          rad_out_list <- ""
          rad_clean_b <- if (!is.null(rr$it.coef)) rr$it.coef$Estimate[1] else NA
          rad_clean_se <- if (!is.null(rr$it.coef)) rr$it.coef$Std.Error[1] else NA
          rad_clean_p <- if (!is.null(rr$it.coef)) rr$it.coef[["Pr(>|t|)"]][1] else NA
        }
        if (!is.null(rr$coef) && "Effect (1st)" %in% rownames(rr$coef)) {
          rad_ivw_b <- rr$coef["Effect (1st)", "Estimate"]
          rad_ivw_se <- rr$coef["Effect (1st)", "Std.Error"]
          rad_ivw_p <- rr$coef["Effect (1st)", "Pr(>|t|)"]
        }
      }
    }
    mr_rows[[length(mr_rows) + 1]] <<- data.table(
      gene = gn, clumping = cl, cohort = co, k = k, n_pal_excluded = npal,
      lead_snp = lead$snp, min_F = min(m$F_stat), median_F = median(m$F_stat),
      r2_exp_sum = r2_exp_sum, r2_out_sum = r2_out_sum,
      lead_beta_MR = wald_b, lead_se_first = se_first, lead_p_first = 2*pnorm(-abs(wald_b/se_first)),
      lead_se_delta = se_delta, lead_p_delta = 2*pnorm(-abs(wald_b/se_delta)),
      ivw_fe_b = if (is.null(iv)) NA_real_ else iv$bf, ivw_fe_se = if (is.null(iv)) NA_real_ else iv$sef, ivw_fe_p = if (is.null(iv)) NA_real_ else iv$pf,
      ivw_re_b = if (is.null(iv)) NA_real_ else iv$br, ivw_re_se = if (is.null(iv)) NA_real_ else iv$ser, ivw_re_p = if (is.null(iv)) NA_real_ else iv$pr,
      Q = if (is.null(iv)) NA_real_ else iv$Q, Q_p = if (is.null(iv)) NA_real_ else iv$Qp, I2 = if (is.null(iv)) NA_real_ else iv$I2, phi_mult = if (is.null(iv)) NA_real_ else iv$phi_mult,
      divw_delta_b = if (k>=2) b_divw else NA_real_, divw_delta_se = if (k>=2) se_divw else NA_real_, divw_delta_p = if (k>=2) 2*pnorm(-abs(b_divw/se_divw)) else NA_real_,
      egger_b = eg_b, egger_se = eg_se, egger_p = eg_p, egger_int = eg_int, egger_int_p = eg_int_p,
      wmed_b = wmed_b, wmed_se = wmed_se, wmed_p = wmed_p, smed_b = smed_b, smed_p = smed_p,
      mrpresso_global_rss = mp_global_rss, mrpresso_global_p = mp_global_p, mrpresso_outlier_n = mp_n_outliers,
      mrpresso_outlier_snps = mp_outliers, mrpresso_distort_p = mp_dist_p,
      mrpresso_outcorr_b = mp_outcorr_b, mrpresso_outcorr_se = mp_outcorr_se, mrpresso_outcorr_p = mp_outcorr_p,
      radial_outliers_n = rad_outliers, radial_outlier_snps = rad_out_list, radial_q_p = rad_q_p,
      radial_ivw_b = rad_ivw_b, radial_ivw_se = rad_ivw_se, radial_ivw_p = rad_ivw_p,
      radial_clean_ivw_b = rad_clean_b, radial_clean_ivw_se = rad_clean_se, radial_clean_ivw_p = rad_clean_p,
      steiger_lead_dir = if (is.null(st_lead)) NA else st_lead$correct_causal_direction,
      steiger_lead_p = if (is.null(st_lead)) NA_real_ else st_lead$steiger_test,
      steiger_multi_dir = st_multi_dir, steiger_multi_p = st_multi_p
    )
    m[, cohort := co]
    m[, clumping := cl]
    harm_rows[[length(harm_rows) + 1]] <<- m
  }
  m_all <- rbind(m_fg[, .(snp, beta_exp, out_beta_aligned, out_se)][, co := "FinnGen"], m_mvp[, .(snp, beta_exp, out_beta_aligned, out_se)][, co := "MVP"])
  if (nrow(m_all) >= 2) {
    ivp <- ivw_calc(m_all$beta_exp, m_all$out_beta_aligned, m_all$out_se)
    mr_rows[[length(mr_rows) + 1]] <<- data.table(
      gene = gn, clumping = cl, cohort = "Pooled_SNPs", k = ivp$k, n_pal_excluded = n_pal_fg + n_pal_mvp,
      lead_snp = NA_character_, min_F = NA_real_, median_F = NA_real_, r2_exp_sum = NA_real_, r2_out_sum = NA_real_,
      lead_beta_MR = NA_real_, lead_se_first = NA_real_, lead_p_first = NA_real_, lead_se_delta = NA_real_, lead_p_delta = NA_real_,
      ivw_fe_b = ivp$bf, ivw_fe_se = ivp$sef, ivw_fe_p = ivp$pf, ivw_re_b = ivp$br, ivw_re_se = ivp$ser, ivw_re_p = ivp$pr,
      Q = ivp$Q, Q_p = ivp$Qp, I2 = ivp$I2, phi_mult = ivp$phi_mult
    )
  }
}

for (gn in GENES) {
  for (sn in names(clump_specs)) {
    ig <- inst_sel[gene == gn & clumping == sn]
    hf <- harmonise_std(ig, fg_dt)
    hm <- harmonise_std(ig, mvp_dt)
    cat(sprintf("Running MR %s / %s: FinnGen k=%d (pal dropped %d), MVP k=%d (pal dropped %d)\n",
                gn, sn, nrow(hf$m), hf$n_pal_drop, nrow(hm$m), hm$n_pal_drop))
    run_mr_for(gn, sn, hf$m, hm$m, hf$n_pal_drop, hm$n_pal_drop)
  }
}
mr_dt <- rbindlist(mr_rows, fill = TRUE)
harm_dt <- rbindlist(harm_rows, fill = TRUE)
fwrite(mr_dt, file.path(outdir, "revised_multiIV_MR_results.tsv"), sep = "\t")
fwrite(harm_dt, file.path(outdir, "revised_harmonised_instruments_all.tsv"), sep = "\t")

cat("\n=== REVISED MULTI-IV SUMMARY ===\n")
print(mr_dt[cohort %in% c("FinnGen", "MVP"), .(gene, clumping, cohort, k, ivw_fe_b = round(ivw_fe_b,3), ivw_fe_p = signif(ivw_fe_p,3),
      ivw_re_b = round(ivw_re_b,3), ivw_re_p = signif(ivw_re_p,3), I2 = round(I2,1), egger_int_p = signif(egger_int_p,3),
      wmed_b = round(wmed_b,3), wmed_p = signif(wmed_p,3), mrpresso_global_p = mrpresso_global_p, mrpresso_outlier_n = mrpresso_outlier_n,
      radial_outliers_n, steiger_multi_p = signif(steiger_multi_p,3))], row.names = FALSE)

# 4. POWER ANALYSIS (noncentral chi-square on log-OR IVW scale)
power_from_ncp <- function(ncp, alpha) {
  crit <- qchisq(1 - alpha, df = 1)
  pchisq(crit, df = 1, ncp = ncp, lower.tail = FALSE)
}
N_ALPHA <- c(nominal = 0.05, bonferroni_m14714 = 0.05 / 14714)
or_grid <- c(1.1, 1.2, 1.5, 2.0, 3.0)
power_rows <- list()

compute_power_entry <- function(b_exp, se_exp, se_out, alpha, method) {
  w <- b_exp^2 / se_out^2
  sum_w <- sum(w)
  var_base <- if (method == "delta") sum(w^2 * (se_out^2 / b_exp^2)) / sum_w^2 else 1 / sum_w
  var_b2_coef <- if (method == "delta") sum(w^2 * (se_exp^2 / b_exp^4)) / sum_w^2 else 0
  pfun <- function(orv) {
    by <- log(orv)
    v <- var_base + by^2 * var_b2_coef
    power_from_ncp(by^2 / v, alpha)
  }
  grid <- exp(seq(log(1.0001), log(1000), length.out = 8000))
  pv <- sapply(grid, pfun)
  idx80 <- which(pv >= 0.80)
  md_or <- if (length(idx80) == 0) Inf else {
    i1 <- min(idx80)
    if (i1 == 1) grid[1] else exp(uniroot(function(lb) pfun(exp(lb)) - 0.80, interval = c(log(grid[i1 - 1]), log(grid[i1])))$root)
  }
  list(md_or = md_or, powers = sapply(or_grid, pfun))
}

m07 <- fread(file.path(root, "results/tables/07_eqtl_meta.tsv"))
lead_snps <- data.table(gene = GENES, snp = c("rs13170453", "rs28595463", "rs7201989", "rs564"))
for (gi in seq_len(nrow(lead_snps))) {
  gn <- lead_snps$gene[gi]; rs <- lead_snps$snp[gi]
  row7 <- m07[gene == gn & snp == rs][1]
  for (co in c("FinnGen", "MVP")) {
    se_out <- if (co == "FinnGen") row7$se_fg else row7$se_MVP
    for (meth in c("first_order", "delta")) {
      for (an in names(N_ALPHA)) {
        al <- N_ALPHA[an]
        pw <- compute_power_entry(row7$exp_beta, row7$exp_se, se_out, al, meth)
        power_rows[[length(power_rows) + 1]] <- data.table(
          context = "lead_single_Wald", gene = gn, cohort = co, method_se = meth, alpha_label = an, alpha = al,
          n_instruments = 1L, sum_w = (row7$exp_beta^2 / se_out^2), R2_exp_approx = (row7$exp_beta / row7$exp_se)^2 / 31684,
          min_detectable_OR_80pct = pw$md_or,
          power_OR_1.1 = pw$powers[1], power_OR_1.2 = pw$powers[2], power_OR_1.5 = pw$powers[3], power_OR_2.0 = pw$powers[4], power_OR_3.0 = pw$powers[5],
          heterogeneity_phi_IVW = 1
        )
      }
    }
  }
  for (meth in c("first_order", "delta")) {
    for (an in names(N_ALPHA)) {
      al <- N_ALPHA[an]
      se_m <- row7$se_meta
      pw <- compute_power_entry(row7$exp_beta, row7$exp_se, se_m, al, meth)
      power_rows[[length(power_rows) + 1]] <- data.table(
        context = "lead_single_Wald_meta", gene = gn, cohort = "Meta_FinnGen_MVP", method_se = meth, alpha_label = an, alpha = al,
        n_instruments = 1L, sum_w = (row7$exp_beta^2 / se_m^2), R2_exp_approx = (row7$exp_beta / row7$exp_se)^2 / 31684,
        min_detectable_OR_80pct = pw$md_or,
        power_OR_1.1 = pw$powers[1], power_OR_1.2 = pw$powers[2], power_OR_1.5 = pw$powers[3], power_OR_2.0 = pw$powers[4], power_OR_3.0 = pw$powers[5],
        heterogeneity_phi_IVW = 1
      )
    }
  }
}

for (gn in GENES) {
  ig <- inst_sel[gene == gn & clumping == "strict_gwas"]
  hf <- harmonise_std(ig, fg_dt)$m
  hm <- harmonise_std(ig, mvp_dt)$m
  for (co in c("FinnGen", "MVP")) {
    m <- if (co == "FinnGen") hf else hm
    if (nrow(m) == 0) next
    iv <- ivw_calc(m$beta_exp, m$out_beta_aligned, m$out_se)
    for (meth in c("first_order", "delta")) {
      for (an in names(N_ALPHA)) {
        al <- N_ALPHA[an]
        pw <- compute_power_entry(m$beta_exp, m$se_exp, m$out_se, al, meth)
        power_rows[[length(power_rows) + 1]] <- data.table(
          context = "strict_IVW", gene = gn, cohort = co, method_se = meth, alpha_label = an, alpha = al,
          n_instruments = nrow(m), sum_w = sum(m$beta_exp^2 / m$out_se^2), R2_exp_approx = sum((m$beta_exp / m$se_exp)^2 / 31684),
          min_detectable_OR_80pct = pw$md_or,
          power_OR_1.1 = pw$powers[1], power_OR_1.2 = pw$powers[2], power_OR_1.5 = pw$powers[3], power_OR_2.0 = pw$powers[4], power_OR_3.0 = pw$powers[5],
          heterogeneity_phi_IVW = iv$phi_mult
        )
      }
    }
  }
  # Pooled strict IVW (independent cohorts per SNP -> treat as k FG + k MVP independent estimates)
  m_all_b <- c(hf$beta_exp, hm$beta_exp); m_all_seout <- c(hf$out_se, hm$out_se); m_all_seexp <- c(hf$se_exp, hm$se_exp)
  if (length(m_all_b) >= 1) {
    for (meth in c("first_order", "delta")) {
      for (an in names(N_ALPHA)) {
        al <- N_ALPHA[an]
        pw <- compute_power_entry(m_all_b, m_all_seexp, m_all_seout, al, meth)
        power_rows[[length(power_rows) + 1]] <- data.table(
          context = "strict_IVW", gene = gn, cohort = "Pooled_FinnGen_MVP", method_se = meth, alpha_label = an, alpha = al,
          n_instruments = length(m_all_b), sum_w = sum(m_all_b^2 / m_all_seout^2), R2_exp_approx = NA_real_,
          min_detectable_OR_80pct = pw$md_or,
          power_OR_1.1 = pw$powers[1], power_OR_1.2 = pw$powers[2], power_OR_1.5 = pw$powers[3], power_OR_2.0 = pw$powers[4], power_OR_3.0 = pw$powers[5],
          heterogeneity_phi_IVW = NA_real_
        )
      }
    }
  }
}
power_dt <- rbindlist(power_rows, fill = TRUE)
fwrite(power_dt, file.path(outdir, "power_calculations.tsv"), sep = "\t")

cat("\n=== POWER SUMMARY (first_order, nominal alpha=0.05 and Bonferroni) ===\n")
print(power_dt[method_se == "first_order", .(context, gene, cohort, n_instruments, alpha_label, min_detectable_OR_80pct = round(min_detectable_OR_80pct, 3),
               power_OR_1.2 = round(power_OR_1.2, 3), power_OR_1.5 = round(power_OR_1.5, 3), power_OR_2.0 = round(power_OR_2.0, 3))], row.names = FALSE)

saveRDS(list(inst_sel = inst_sel, mr_dt = mr_dt, harm_dt = harm_dt, power_dt = power_dt, r2_pairs = r2_pairs), file.path(outdir, "rev_stepA_results.rds"))
cat(sprintf("\nALL DONE in %.2f min\n", (proc.time()[3] - t0) / 60))
