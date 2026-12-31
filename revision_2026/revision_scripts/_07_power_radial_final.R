suppressPackageStartupMessages({library(data.table)})
root <- Sys.getenv("PDAC_MR_ROOT", unset = ".")
outdir <- file.path(root, "rev1_revise")
dir.create(outdir, showWarnings = FALSE, recursive = TRUE)
set.seed(20261231)

mr_dt <- fread(file.path(outdir, "revised_multiIV_MR_results.tsv"))
harm_dt <- fread(file.path(outdir, "revised_harmonised_instruments_all.tsv"))

# Clean Radial IVW (Bowden et al. 2018 algorithm as implemented in RadialMR weights=1,
# avoiding degenerate-interval optimize() crash when residual variance == 0)
# Uses RadialMR first-order IVW weights W = bx^2/se_out^2, Qj outliers at Qj chi-square P < alpha,
# random-effects inflation phi = max(1, sigma^2) with t(df=k-1) reference, and clean IVW after outlier removal.
radial_clean_impl <- function(bx, se_bx, by, se_out, snp, alpha = 0.05) {
  rat <- by / bx
  W <- bx^2 / se_out^2
  sqrtW <- sqrt(W)
  fit <- lm(rat * sqrtW ~ -1 + sqrtW)
  b <- coef(summary(fit))[1, 1]
  se_res <- coef(summary(fit))[1, 2] # RadialMR summary.lm scaled SE
  phi <- max(1, summary(fit)$sigma^2)
  df <- length(bx) - 1
  se_fe <- sqrt(1 / sum(W))
  Qj <- W * (rat - b)^2
  Qj_p <- pchisq(Qj, df = 1, lower.tail = FALSE)
  out_flag <- Qj_p < alpha
  n_out <- sum(out_flag)
  snp_out <- snp[out_flag]
  # unadjusted clean IVW (DL RE) on remaining SNPs
  keep <- !out_flag
  clean <- function(bx, by, se_out) {
    kk <- length(bx)
    if (kk == 0) return(c(NA_real_, NA_real_, NA_real_))
    w <- bx^2 / se_out^2
    r <- by / bx
    bf <- sum(w * r) / sum(w)
    sef <- sqrt(1 / sum(w))
    if (kk >= 3) {
      Q <- sum(w * (r - bf)^2)
      tau2 <- max(0, (Q - (kk - 1)) / (sum(w) - sum(w^2) / sum(w)))
      wr <- 1 / (1 / w + tau2)
      br <- sum(wr * r) / sum(wr)
      sr <- sqrt(1 / sum(wr))
      if (tau2 > 0) return(c(br, sr, 2 * pnorm(-abs(br / sr))))
    }
    c(bf, sef, 2 * pnorm(-abs(bf / sef)))
  }
  cl <- if (sum(keep) >= 2) clean(bx[keep], by[keep], se_out[keep]) else c(NA_real_, NA_real_, NA_real_)
  Qtot <- sum(Qj)
  Qtot_p <- pchisq(Qtot, df = max(df, 1), lower.tail = FALSE)
  return(list(n_out = as.integer(n_out), snps = paste(snp_out, collapse = ";"),
              q_p = Qtot_p, b = b, se = se_res, p = 2 * pt(-abs(b / se_res), df = df),
              cb = cl[1], cse = cl[2], cp = cl[3]))
}

# Recompute MR-PRESSO outlier-corrected clean value when no outliers (equals raw estimate)
old_rcols <- grep("^radial_", names(mr_dt), value = TRUE)
if (length(old_rcols) > 0) mr_dt[, (old_rcols) := NULL]
mr_dt[, mrpresso_outlier_n_clean := ifelse(k >= 4 & !is.na(mrpresso_global_p) & is.na(mrpresso_outlier_n), 0L, mrpresso_outlier_n)]
mr_dt[is.na(mrpresso_outcorr_b) & k >= 4 & (mrpresso_outlier_n_clean %in% 0), `:=`(mrpresso_outcorr_b = ivw_re_b, mrpresso_outcorr_se = ivw_re_se, mrpresso_outcorr_p = ivw_re_p)]
fwrite(mr_dt, file.path(outdir, "revised_multiIV_MR_results.tsv"), sep = "\t")

combos <- unique(harm_dt[, .(gene, clumping)])
combos <- combos[, .(clumping = rep(clumping, each = 2), cohort = rep(c("FinnGen", "MVP"), times = .N)), by = gene]
rad_list <- list()
for (ii in seq_len(nrow(combos))) {
  gn <- combos$gene[ii]; cl <- combos$clumping[ii]; co <- combos$cohort[ii]
  m <- harm_dt[harm_dt$gene == gn & harm_dt$clumping == cl & harm_dt$cohort == co]
  m <- m[order(pval)]
  if (nrow(m) < 3) next
  rc <- radial_clean_impl(m$beta_exp, m$se_exp, m$out_beta_aligned, m$out_se, m$snp, alpha = 0.05)
  rad_list[[length(rad_list) + 1]] <- data.table(
    gene = gn, clumping = cl, cohort = co,
    radial_outliers_n = rc$n_out, radial_outlier_snps = rc$snps, radial_q_p = rc$q_p,
    radial_ivw_b = rc$b, radial_ivw_se = rc$se, radial_ivw_p = rc$p,
    radial_clean_ivw_b = rc$cb, radial_clean_ivw_se = rc$cse, radial_clean_ivw_p = rc$cp
  )
}
rad_dt <- rbindlist(rad_list, fill = TRUE)
mr_dt <- merge(mr_dt, rad_dt, by = c("gene", "clumping", "cohort"), all.x = TRUE, sort = FALSE)
setorder(mr_dt, gene, clumping, cohort)
fwrite(mr_dt, file.path(outdir, "revised_multiIV_MR_results.tsv"), sep = "\t")

cat("=== CLEAN RADIAL SUMMARY ===\n")
print(rad_dt[, .(gene, clumping, cohort, n_out = radial_outliers_n, q_p = signif(radial_q_p, 3), ivw_p = signif(radial_ivw_p, 3), clean_b = round(radial_clean_ivw_b, 3), clean_p = signif(radial_clean_ivw_p, 3))], row.names = FALSE)

# Power: exact per-allele outcome SE from m07 Wald SE * abs(exp_beta), verified against harm_dt
power_from_ncp <- function(ncp, alpha) pchisq(qchisq(1 - alpha, df = 1), df = 1, ncp = pmax(ncp, 0), lower.tail = FALSE)
N_ALPHA <- c(nominal = 0.05, bonferroni_m14714 = 0.05 / 14714)
or_grid <- c(1.1, 1.2, 1.5, 2.0, 3.0)

compute_power_entry <- function(b_exp, se_exp, se_out, alpha, method) {
  w <- b_exp^2 / se_out^2
  sum_w <- sum(w)
  A_var <- sum(w^2 * (se_out^2 / b_exp^2)) / sum_w^2 # = 1/sum_w
  B_var <- if (method == "delta") sum(w^2 * (se_exp^2 / b_exp^2)) / sum_w^2 else 0
  pfun <- function(orv) { by <- log(orv); power_from_ncp(by^2 / (A_var + by^2 * B_var), alpha) }
  grid <- exp(seq(log(1.0001), log(1000), length.out = 8000))
  pv <- sapply(grid, pfun)
  idx80 <- which(pv >= 0.80)
  md_or <- if (length(idx80) == 0) Inf else {
    i1 <- min(idx80)
    if (i1 == 1) grid[1] else {
      rt <- uniroot(function(lb) { by <- lb; power_from_ncp(by^2 / (A_var + by^2 * B_var), alpha) - 0.80 }, interval = c(log(grid[i1 - 1]), log(grid[i1])))$root
      exp(rt)
    }
  }
  list(md_or = md_or, powers = sapply(or_grid, pfun))
}

m07 <- fread(file.path(root, "results/tables/07_eqtl_meta.tsv"))
lead_snps <- data.table(gene = c("CLPTM1L", "BCAR1", "CFDP1", "FAM120A"), snp = c("rs13170453", "rs28595463", "rs7201989", "rs564"))
power_rows <- list()
add_pw_row <- function(context, gene, cohort, n_inst, sum_w, r2_sum, al_lab, al, meth, pw, phi = NA_real_, note = "") {
  data.table(context = context, gene = gene, cohort = cohort, method_se = meth, alpha_label = al_lab, alpha = al,
             n_instruments = n_inst, sum_w = sum_w, R2_exp_approx = r2_sum, min_detectable_OR_80pct = pw$md_or,
             min_detectable_OR_80pct_display = ifelse(is.infinite(pw$md_or), ">1000", sprintf("%.3f", pw$md_or)),
             power_OR_1.1 = pw$powers[1], power_OR_1.2 = pw$powers[2], power_OR_1.5 = pw$powers[3], power_OR_2.0 = pw$powers[4], power_OR_3.0 = pw$powers[5],
             heterogeneity_phi_IVW = phi, note = note)
}

for (gi in seq_len(nrow(lead_snps))) {
  gn <- lead_snps$gene[gi]; rs <- lead_snps$snp[gi]
  row7 <- m07[m07$gene == gn & m07$snp == rs][1]
  for (co in c("FinnGen", "MVP")) {
    se_out <- if (co == "FinnGen") row7$se_fg else row7$se_MVP
    se_out_per_allele <- se_out * abs(row7$exp_beta)
    for (meth in c("first_order", "delta")) for (an in names(N_ALPHA)) {
      al <- N_ALPHA[an]
      pw <- compute_power_entry(row7$exp_beta, row7$exp_se, se_out_per_allele, al, meth)
      power_rows[[length(power_rows) + 1]] <- add_pw_row("lead_single_Wald", gn, co, 1L, row7$exp_beta^2 / se_out_per_allele^2, (row7$exp_beta/row7$exp_se)^2/31684, an, al, meth, pw)
    }
  }
  # Meta Wald SE directly (se_meta is SE of meta-analysed MR ratio)
  for (an in names(N_ALPHA)) {
    al <- N_ALPHA[an]
    # approximate meta SE in ratio space: se_meta, and effective se_out = se_meta * |exp_beta|
    pw <- compute_power_entry(row7$exp_beta, row7$exp_se, row7$se_meta * abs(row7$exp_beta), al, "first_order")
    power_rows[[length(power_rows) + 1]] <- add_pw_row("lead_single_Wald_meta", gn, "Meta_FinnGen_MVP", 1L, 1/row7$se_meta^2, (row7$exp_beta/row7$exp_se)^2/31684, an, al, "first_order", pw)
  }
}

# Strict IVW sets from harm_dt (actual per-allele out_se and beta_exp)
for (gn in c("CLPTM1L", "BCAR1", "CFDP1", "FAM120A")) {
  hf <- harm_dt[harm_dt$gene == gn & harm_dt$clumping == "strict_gwas" & harm_dt$cohort == "FinnGen"]
  hm <- harm_dt[harm_dt$gene == gn & harm_dt$clumping == "strict_gwas" & harm_dt$cohort == "MVP"]
  for (co in c("FinnGen", "MVP")) {
    m <- if (co == "FinnGen") hf else hm
    if (nrow(m) < 1) next
    r_m <- mr_dt[mr_dt$gene == gn & mr_dt$clumping == "strict_gwas" & mr_dt$cohort == co][1]
    phi <- ifelse(is.null(r_m$phi_mult) || is.na(r_m$phi_mult), 1, max(1, as.numeric(r_m$phi_mult)))
    for (meth in c("first_order", "delta")) for (an in names(N_ALPHA)) {
      al <- N_ALPHA[an]
      pw <- compute_power_entry(m$beta_exp, m$se_exp, m$out_se, al, meth)
      power_rows[[length(power_rows) + 1]] <- add_pw_row("strict_IVW", gn, co, nrow(m), sum(m$beta_exp^2/m$out_se^2), sum((m$beta_exp/m$se_exp)^2/31684), an, al, meth, pw, phi)
      if (phi > 1) {
        pw_inf <- compute_power_entry(m$beta_exp, m$se_exp, m$out_se * sqrt(phi), al, meth)
        power_rows[[length(power_rows) + 1]] <- add_pw_row("strict_IVW_phi_inflated", gn, co, nrow(m), sum(m$beta_exp^2/(m$out_se*sqrt(phi))^2), NA_real_, an, al, meth, pw_inf, phi, "se_out scaled by sqrt(max(1,IVW phi))")
      }
    }
  }
  b_all <- c(hf$beta_exp, hm$beta_exp); seb_all <- c(hf$se_exp, hm$se_exp); so_all <- c(hf$out_se, hm$out_se)
  if (length(b_all) >= 1) {
    for (meth in c("first_order", "delta")) for (an in names(N_ALPHA)) {
      al <- N_ALPHA[an]
      pw <- compute_power_entry(b_all, seb_all, so_all, al, meth)
      power_rows[[length(power_rows) + 1]] <- add_pw_row("strict_IVW_pooled_indep_cohorts", gn, "Pooled_FinnGen_MVP", length(b_all), sum(b_all^2/so_all^2), NA_real_, an, al, meth, pw, NA_real_)
    }
  }
}
power_dt <- rbindlist(power_rows, fill = TRUE)
fwrite(power_dt, file.path(outdir, "power_calculations.tsv"), sep = "\t")
cat("\n=== POWER TABLE (first_order, nominal alpha) ===\n")
print(power_dt[method_se == "first_order" & alpha_label == "nominal" & context %in% c("lead_single_Wald", "lead_single_Wald_meta", "strict_IVW"),
               .(context, gene, cohort, n_instruments, MD_OR80 = min_detectable_OR_80pct_display, p12 = round(power_OR_1.2,3), p15 = round(power_OR_1.5,3), p20 = round(power_OR_2.0,3), phi = round(heterogeneity_phi_IVW,2))], row.names = FALSE)
cat("DONE\n")
