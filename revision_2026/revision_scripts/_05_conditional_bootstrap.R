suppressPackageStartupMessages({library(data.table)})
root <- Sys.getenv("PDAC_MR_ROOT", unset = ".")
outdir <- file.path(root, "rev1_revise")
dir.create(outdir, showWarnings = FALSE, recursive = TRUE)
set.seed(20261231)
t0 <- proc.time()[3]

ld <- readRDS(file.path(outdir, "eur_ld_matrix_store.rds"))
gcenter <- ld$mat
gmeta <- ld$meta
ld_keys <- rownames(gcenter)
gmeta$ld_key <- ld_keys

er <- fread(file.path(root, "data/processed/eqtlgen_candidate_regions.tsv"))
er[, af_c := pmin(pmax(af, 0.001), 0.999)]
er[, se_exp := 1 / sqrt(2 * af_c * (1 - af_c) * nr_samples)]
er[, beta_exp := zscore * se_exp]
er[, ld_key := paste0(chr, ":", pos)]
er <- er[!duplicated(paste(gene, ld_key))]

get_eqtl_alt <- function(gn, snps) {
  sub <- er[gene == gn & snp %in% snps]
  m <- match(sub$ld_key, gmeta$ld_key)
  keep <- !is.na(m)
  sub <- sub[keep]; m <- m[keep]
  ok_alleles <- (sub$ea == gmeta$alt[m] & sub$nea == gmeta$ref[m]) | (sub$ea == gmeta$ref[m] & sub$nea == gmeta$alt[m])
  sub <- sub[ok_alleles]; m <- m[ok_alleles]
  sign_alt <- ifelse(sub$ea == gmeta$alt[m], 1, -1)
  out <- data.table(snp = sub$snp, ld_key = sub$ld_key, beta_exp_alt = sub$beta_exp * sign_alt, se_exp = sub$se_exp, p_exp = sub$pval, af_exp_alt = ifelse(sign_alt == 1, sub$af, 1 - sub$af))
  out[match(snps, out$snp), ]
}

fg5 <- fread(file.path(root, "data/processed/finngen_R12_PDAC_5p1533_region.tsv"))
mvp5 <- fread(file.path(root, "data/processed/mvp_5p1533_region.tsv"))
mvp16 <- fread(file.path(root, "data/processed/mvp_16q23_region.tsv"))

s5_snps <- c("rs13170453", "rs380145", "rs36115365", "rs35953391", "rs451360")
a5_anchors <- c("rs401681", "rs2736098")
s16_snps <- c("rs1017239", "rs72802365", "rs7190458", "rs28595463", "rs13337397", "rs7201989")

rp5 <- fread(file.path(root, "data/processed/rsid_pos37_5p1533.tsv"))
snp_pos37 <- c()
for (s in c(s5_snps, a5_anchors, s16_snps)) {
  hit <- er[snp == s][1]
  if (nrow(hit) > 0) snp_pos37[s] <- paste0(hit$chr, ":", hit$pos)
  else {
    m5 <- mvp5[snp == s][1]
    if (nrow(m5) > 0) snp_pos37[s] <- paste0("5:", m5$pos - 115)
    else {
      m16 <- mvp16[snp == s][1]
      if (nrow(m16) > 0) snp_pos37[s] <- paste0("16:", m16$pos - 33898)
      else if (s %in% rp5$snp) snp_pos37[s] <- paste0("5:", rp5[snp == s]$pos37[1])
    }
  }
}

# Load FinnGen 16q23 SNPs via local region from full RDS only once (cache 16 rows to avoid slow reloads)
fg16_cache <- file.path(outdir, "fg16_cond_snps_cache.rds")
if (file.exists(fg16_cache)) {
  fg16_sub <- readRDS(fg16_cache)
} else {
  fg_rds <- readRDS(file.path(root, "data/processed/finngen_R12_PDAC.rds"))
  fg16_sub <- as.data.table(fg_rds)[rsids %in% s16_snps]
  rm(fg_rds); gc(verbose = FALSE)
  saveRDS(fg16_sub, fg16_cache)
}

orient_gwas <- function(dt_sub, snps, mode) {
  if (is.null(dt_sub) || nrow(dt_sub) == 0) return(NULL)
  col_rs <- if ("rsids" %in% names(dt_sub)) "rsids" else "snp"
  out <- lapply(snps, function(s) {
    r <- dt_sub[get(col_rs) == s][1]
    if (nrow(r) == 0) return(NULL)
    pos37 <- snp_pos37[s]
    m <- match(pos37, gmeta$ld_key)
    if (is.na(m)) return(NULL)
    alt <- gmeta$alt[m]; ref <- gmeta$ref[m]
    if (mode == "fg") { ea <- r$alt; nea <- r$ref; b <- r$beta; se <- r$sebeta; p <- r$pval; eaf <- r$af_alt }
    else { ea <- toupper(r$ea); nea <- toupper(r$nea); b <- r$beta; se <- r$se; p <- r$pval; eaf <- r$eaf }
    if (is.na(ea) || is.na(nea) || is.na(alt) || is.na(ref) || is.na(b) || is.na(se) || se <= 0) return(NULL)
    if (ea == alt && nea == ref) { sgn <- 1; af_alt <- eaf }
    else if (ea == ref && nea == alt) { sgn <- -1; af_alt <- 1 - eaf }
    else { cat("Allele mismatch for", s, ea, nea, "vs VCF", alt, ref, "\n"); return(NULL) }
    data.table(snp = s, ld_key = pos37, beta_alt = b * sgn, se = se, pval = p, af_alt = af_alt)
  })
  rbindlist(out)
}

check_pal <- function(gw, eq, gene_name) {
  if (is.null(gw) || nrow(gw) == 0) return(list(gw = gw, n_drop = 0L))
  idx <- match(gw$ld_key, gmeta$ld_key)
  ref <- gmeta$ref[idx]; alt <- gmeta$alt[idx]
  is_pal <- (ref %in% c("A","T") & alt %in% c("A","T")) | (ref %in% c("C","G") & alt %in% c("C","G"))
  eaf_exp_alt <- rep(NA_real_, nrow(gw))
  for (i in seq_len(nrow(gw))) {
    e <- eq[snp == gw$snp[i]][1]
    if (nrow(e) > 0) eaf_exp_alt[i] <- e$af_exp_alt
  }
  drop <- is_pal & ((gw$af_alt >= 0.4 & gw$af_alt <= 0.6) | (!is.na(eaf_exp_alt) & abs(gw$af_alt - eaf_exp_alt) > 0.2))
  drop[is.na(drop)] <- FALSE
  list(gw = gw[!drop], n_drop = sum(drop))
}

nearest_psd_cor <- function(R) {
  R <- (R + t(R)) / 2
  eg <- eigen(R, symmetric = TRUE)
  vals <- pmax(eg$values, 1e-5)
  M <- eg$vectors %*% diag(vals, nrow = length(vals)) %*% t(eg$vectors)
  d <- sqrt(diag(M))
  M / outer(d, d)
}

# Single-target-at-a-time conditioning of each candidate SNP j on anchor set A only (COJO partial correlation style, exact raw-beta joint OLS for pair {j, A})
# Avoids artificial variance explosion from jointly regressing mutually collinear cis-eQTLs (r2 up to 0.988) on one another.
cond_map_general <- function(R_sub, se_vec, idx_J, idx_A) {
  n_all <- length(se_vec)
  L_J_full <- matrix(0, nrow = length(idx_J), ncol = n_all)
  L_A_part <- matrix(0, nrow = length(idx_J), ncol = n_all)
  se_raw <- numeric(length(idx_J))
  h_vals <- numeric(length(idx_J))
  for (k in seq_along(idx_J)) {
    jj <- idx_J[k]
    if (length(idx_A) == 0) {
      L_J_full[k, jj] <- 1
      se_raw[k] <- se_vec[jj]
      h_vals[k] <- 0
    } else {
      r_jA <- R_sub[jj, idx_A]
      R_AA <- R_sub[idx_A, idx_A, drop = FALSE]
      w_anc <- as.numeric(solve(R_AA, r_jA)) # r_jA' R_AA^{-1} weights on z_A
      h_j <- as.numeric(sum(r_jA * w_anc)) # multiple R2 of SNP j on anchors
      h_j <- min(h_j, 1 - 1e-6)
      # z_cond_j = (z_j - sum(w_anc * z_A)) / sqrt(1 - h_j)
      # b_cond_j = z_cond_j * se_cond_j, with se_cond_j = se_j / sqrt(1 - h_j)
      # => b_cond_j = se_j * (z_j - sum(w_anc * z_A)) / (1 - h_j)
      # with z = b/se: coeff on b_j = se_j/(1-h_j)/se_j = 1/(1-h_j); coeff on b_a = -se_j*w_anc_a/((1-h_j)*se_a)
      L_J_full[k, jj] <- 1 / (1 - h_j)
      L_A_part[k, idx_A] <- -se_vec[jj] * w_anc / ((1 - h_j) * se_vec[idx_A])
      se_raw[k] <- se_vec[jj] / sqrt(1 - h_j)
      h_vals[k] <- h_j
    }
  }
  list(L_J = L_J_full, L_A = L_A_part, se_cond_analytic = se_raw, min_schur_diag = min(1 - h_vals), h_vals = h_vals)
}

B <- 50000L

run_cond_set <- function(gene, region_label, cohort, snps_all, anchors_gwas, eq_dt, gw_dt, do_symmetric = FALSE, eQTL_lead_snp = NA) {
  pool_snps <- unique(c(snps_all, anchors_gwas, if (do_symmetric && !is.na(eQTL_lead_snp)) eQTL_lead_snp else character(0)))
  common <- pool_snps[pool_snps %in% eq_dt$snp & (length(gw_dt$snp) == 0 & length(anchors_gwas) == 0 | pool_snps %in% gw_dt$snp)]
  # for unconditional GWAS rows still require SNP present in gw_dt
  common <- pool_snps[pool_snps %in% eq_dt$snp & pool_snps %in% gw_dt$snp]
  anchors_in <- anchors_gwas[anchors_gwas %in% common]
  targets <- setdiff(snps_all[snps_all %in% common], anchors_in)
  if (do_symmetric && !is.na(eQTL_lead_snp)) targets <- setdiff(targets, eQTL_lead_snp)
  # LD universe: J (targets) + A_gw (GWAS anchors) + optional eQTL lead
  ord_snps <- unique(c(targets, anchors_in, if (do_symmetric && !is.na(eQTL_lead_snp)) eQTL_lead_snp else character(0)))
  ord_snps <- ord_snps[ord_snps %in% eq_dt$snp]
  targets <- targets[targets %in% ord_snps]
  anchors_in <- anchors_in[anchors_in %in% ord_snps]
  if (length(targets) == 0) return(NULL)
  ord_ld <- eq_dt$ld_key[match(ord_snps, eq_dt$snp)]
  idx_mat <- match(ord_ld, ld_keys)
  keep_m <- !is.na(idx_mat)
  ord_snps <- ord_snps[keep_m]; ord_ld <- ord_ld[keep_m]; idx_mat <- idx_mat[keep_m]
  targets <- targets[targets %in% ord_snps]; anchors_in <- anchors_in[anchors_in %in% ord_snps]
  if (length(targets) == 0) return(NULL)

  R_sub <- nearest_psd_cor(cor(t(gcenter[idx_mat, , drop = FALSE])))
  idx_J <- match(targets, ord_snps)
  idx_A_gw <- match(anchors_in, ord_snps)
  pJ <- length(targets); pA <- length(anchors_in)

  se_gw <- gw_dt$se[match(ord_snps, gw_dt$snp)]
  b_gw <- gw_dt$beta_alt[match(ord_snps, gw_dt$snp)]
  b_eq <- eq_dt$beta_exp_alt[match(ord_snps, eq_dt$snp)]
  se_eq <- eq_dt$se_exp[match(ord_snps, eq_dt$snp)]

  # GWAS conditioning on GWAS anchors (exact Schur joint OLS)
  cm_gw <- cond_map_general(R_sub, se_gw, idx_J, idx_A_gw)
  R_eig <- eigen(R_sub, symmetric = TRUE)
  Lr <- R_eig$vectors %*% diag(sqrt(pmax(R_eig$values, 1e-8)), nrow = nrow(R_sub))
  Zdraw <- matrix(rnorm(B * length(ord_snps)), nrow = B, ncol = length(ord_snps)) %*% t(Lr)
  Zdraw <- sweep(Zdraw, 2, b_gw / se_gw, "+")
  B_gw_draws <- sweep(Zdraw, 2, se_gw, "*")
  b_cond_gw_draws <- B_gw_draws %*% t(cm_gw$L_J) + B_gw_draws %*% t(cm_gw$L_A)
  b_cond_gw_obs <- as.numeric(cm_gw$L_J %*% b_gw) + as.numeric(cm_gw$L_A %*% b_gw)
  se_cond_gw_boot <- apply(b_cond_gw_draws, 2, sd)
  se_cond_gw_use <- (cm_gw$se_cond_analytic + se_cond_gw_boot) / 2 # virtually identical; average for numerical smoothness
  p_gwas_cond <- 2 * pnorm(-abs(b_cond_gw_obs / cm_gw$se_cond_analytic))

  # Exposure conditioning (symmetric) or unconditioned
  b_exp_use <- b_eq[idx_J]
  se_exp_use <- se_eq[idx_J]
  if (do_symmetric && !is.na(eQTL_lead_snp) && eQTL_lead_snp %in% ord_snps) {
    lead_idx <- match(eQTL_lead_snp, ord_snps)
    cm_eq <- cond_map_general(R_sub, se_eq, idx_J, lead_idx)
    b_exp_use <- as.numeric(cm_eq$L_J %*% b_eq + cm_eq$L_A %*% b_eq)
    se_exp_use <- cm_eq$se_cond_analytic
  }
  theta_obs <- b_cond_gw_obs / b_exp_use
  # First-order conditional SE: bootstrap SE of conditional GWAS numerator divided by fixed |beta_exp|
  se_theta_boot_first <- se_cond_gw_boot / abs(b_exp_use)
  # Bootstrap draws of ratio (propagating GWAS sampling noise in numerator with fixed denominator; and joint 2-sample version for symmetric)
  if (do_symmetric && !is.na(eQTL_lead_snp) && eQTL_lead_snp %in% ord_snps) {
    lead_idx <- match(eQTL_lead_snp, ord_snps)
    cm_eq <- cond_map_general(R_sub, se_eq, idx_J, lead_idx)
    Z_eq_draw <- matrix(rnorm(B * length(ord_snps)), nrow = B, ncol = length(ord_snps)) %*% t(Lr)
    Z_eq_draw <- sweep(Z_eq_draw, 2, b_eq / se_eq, "+")
    B_eq_draws <- sweep(Z_eq_draw, 2, se_eq, "*")
    b_exp_draws <- B_eq_draws %*% t(cm_eq$L_J) + B_eq_draws %*% t(cm_eq$L_A)
    theta_joint_draws <- b_cond_gw_draws / b_exp_draws
    p_emp_joint <- sapply(seq_len(pJ), function(j) {
      v <- theta_joint_draws[, j]; v <- v[is.finite(v)]
      min(1, 2 * min(mean(v >= 0), mean(v <= 0)))
    })
  } else {
    p_emp_joint <- rep(NA_real_, pJ)
  }
  se_theta_delta <- sqrt(se_theta_boot_first^2 + (theta_obs * se_exp_use / b_exp_use)^2)
  p_wald_boot_first <- 2 * pnorm(-abs(theta_obs / se_theta_boot_first))
  p_wald_delta <- 2 * pnorm(-abs(theta_obs / se_theta_delta))
  ci_lo <- b_cond_gw_obs / b_exp_use - 1.96 * se_theta_boot_first
  ci_hi <- b_cond_gw_obs / b_exp_use + 1.96 * se_theta_boot_first
  r2_max_anc <- if (pA > 0) sapply(idx_J, function(jj) max(R_sub[jj, idx_A_gw]^2)) else rep(NA_real_, pJ)

  data.table(
    locus = region_label, gene = gene, cohort = cohort,
    conditioning = paste0(if (pA > 0) paste0("GWAS_on_", paste(anchors_in, collapse = "+")) else "GWAS_unconditional",
                          if (do_symmetric) paste0("__eQTL_on_", eQTL_lead_snp) else ""),
    n_anchors_gwas = pA, snp = targets,
    r2_max_with_gwas_anchors = r2_max_anc,
    beta_exp_used = b_exp_use, se_exp_used = se_exp_use,
    beta_gwas_uncond = b_gw[idx_J], se_gwas_uncond = se_gw[idx_J], p_gwas_uncond = gw_dt$pval[match(targets, gw_dt$snp)],
    se_MR_uncond_first = se_gw[idx_J] / abs(b_eq[idx_J]),
    beta_gwas_cond = b_cond_gw_obs, se_gwas_cond_analytic = cm_gw$se_cond_analytic, se_gwas_cond_boot = se_cond_gw_boot,
    se_inflation_ratio = cm_gw$se_cond_analytic / se_gw[idx_J], min_schur_diag = cm_gw$min_schur_diag,
    p_gwas_cond = p_gwas_cond,
    beta_MR = theta_obs, ci95_lo = ci_lo, ci95_hi = ci_hi,
    se_MR_cond_boot_first = se_theta_boot_first, p_MR_cond_boot_first = p_wald_boot_first,
    p_MR_boot_empirical_2sample = p_emp_joint,
    se_MR_cond_delta = se_theta_delta, p_MR_cond_delta = p_wald_delta
  )
}

boot_results <- list()
eq5 <- get_eqtl_alt("CLPTM1L", c(s5_snps, a5_anchors))
gw5_fg_raw <- orient_gwas(fg5, c(s5_snps, a5_anchors), "fg")
gw5_mvp_raw <- orient_gwas(mvp5, c(s5_snps, a5_anchors), "mvp")

for (co in c("FinnGen", "MVP")) {
  gwr <- if (co == "FinnGen") gw5_fg_raw else gw5_mvp_raw
  gw_c <- check_pal(gwr, eq5, "CLPTM1L")$gw
  for (anc in list(c("rs401681"), c("rs2736098"), c("rs401681", "rs2736098"))) {
    r1 <- run_cond_set("CLPTM1L", "5p15.33", co, s5_snps, anc, eq5, gw_c, FALSE)
    if (!is.null(r1)) boot_results[[length(boot_results) + 1]] <- r1
    r2 <- run_cond_set("CLPTM1L", "5p15.33", co, s5_snps, anc, eq5, gw_c, TRUE, "rs13170453")
    if (!is.null(r2)) boot_results[[length(boot_results) + 1]] <- r2
  }
}

eq16_bcar1 <- get_eqtl_alt("BCAR1", s16_snps)
eq16_cfdp1 <- get_eqtl_alt("CFDP1", s16_snps)
gw16_fg_raw <- orient_gwas(fg16_sub, s16_snps, "fg")
gw16_mvp_raw <- orient_gwas(mvp16, s16_snps, "mvp")

for (gn in c("CFDP1", "BCAR1")) {
  eq16 <- if (gn == "BCAR1") eq16_bcar1 else eq16_cfdp1
  e_lead <- if (gn == "BCAR1") "rs28595463" else "rs7201989"
  for (co in c("FinnGen", "MVP")) {
    gwr <- if (co == "FinnGen") gw16_fg_raw else gw16_mvp_raw
    gw_c <- check_pal(gwr, eq16, gn)$gw
    r1 <- run_cond_set(gn, "16q23.1", co, s16_snps, c("rs72802365"), eq16, gw_c, FALSE)
    if (!is.null(r1)) boot_results[[length(boot_results) + 1]] <- r1
    r2 <- run_cond_set(gn, "16q23.1", co, s16_snps, c("rs72802365"), eq16, gw_c, TRUE, e_lead)
    if (!is.null(r2)) boot_results[[length(boot_results) + 1]] <- r2
    r3 <- run_cond_set(gn, "16q23.1", co, s16_snps, character(0), eq16, gw_c, TRUE, e_lead)
    if (!is.null(r3)) boot_results[[length(boot_results) + 1]] <- r3
  }
}

out <- rbindlist(boot_results, fill = TRUE)
fwrite(out, file.path(outdir, "revised_conditional_MR_bootstrap.tsv"), sep = "\t")
cat(sprintf("Saved %d rows of conditional bootstrap results.\n", nrow(out)))
cat("\n=== KEY LEAD COMPARISONS (first-order bootstrap SE vs old uncond SE) ===\n")
print(out[snp %in% c("rs13170453", "rs28595463", "rs7201989"),
          .(gene, cohort, conditioning, snp, beta_gwas_uncond, beta_gwas_cond = round(beta_gwas_cond,4),
            se_infl = round(se_inflation_ratio,3), beta_MR = round(beta_MR,3),
            se_old = round(se_MR_uncond_first,3), se_boot = round(se_MR_cond_boot_first,3),
            p_new_boot = signif(p_MR_cond_boot_first,3), p_new_delta = signif(p_MR_cond_delta,3),
            p_emp2 = signif(p_MR_boot_empirical_2sample,3))], row.names = FALSE)
cat(sprintf("DONE in %.2f min\n", (proc.time()[3] - t0) / 60))
