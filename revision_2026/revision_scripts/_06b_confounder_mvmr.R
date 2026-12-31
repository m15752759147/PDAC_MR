suppressPackageStartupMessages({
  library(data.table)
  library(MendelianRandomization)
})
root <- Sys.getenv("PDAC_MR_ROOT", unset = ".")
outdir <- file.path(root, "rev1_revise")
dir.create(outdir, showWarnings = FALSE, recursive = TRUE)
wdir <- file.path(outdir, "confounder_windows")
set.seed(20261231)
t0 <- proc.time()[3]

ld <- readRDS(file.path(outdir, "eur_ld_matrix_store.rds"))
gcenter <- ld$mat
gmeta <- ld$meta
gmaf <- ld$maf
ld_keys <- rownames(gcenter)
gmeta$ld_key <- ld_keys

wins <- readRDS(file.path(wdir, "cis_windows_meta.rds"))
offsets <- c(`5` = -115L, `16` = -33898L, `9` = -2762282L)
GENES <- c("CLPTM1L", "BCAR1", "CFDP1", "FAM120A")
er <- fread(file.path(root, "data/processed/eqtlgen_candidate_regions.tsv"))
er <- er[gene %in% GENES]
er[, af_c := pmin(pmax(af, 0.001), 0.999)]
er[, se_exp := 1 / sqrt(2 * af_c * (1 - af_c) * nr_samples)]
er[, beta_exp := zscore * se_exp]
er[, ld_key := paste0(chr, ":", pos)]
er[, pos38 := as.numeric(pos) + offsets[as.character(chr)]]
er[, maf_eqtl := pmin(af, 1 - af)]

inst_clumped <- fread(file.path(outdir, "fullcis_LDclumped_exposure.tsv"))

# Load FinnGen confounder slices by chromosome
ph_main <- c("CURRENT_SMOKER", "EVER_SMOKER", "BMI_IRN", "F5_ALCOHOL_DEPENDENCE", "T2D", "K11_CHRONPANC")
ph_all <- c(ph_main, "ALCOHOLACUTE10", "K11_ACUTPANC")

cols13 <- c("chr", "pos", "ref", "alt", "rsids", "nearest_genes", "pval", "mlogp", "beta", "sebeta", "af_alt", "af_alt_cases", "af_alt_controls")
# Repair 11-column quantitative FinnGen slices (e.g. BMI_IRN) cached without column names
for (ph_fix in ph_all) {
  for (ch_fix in c(5L, 9L, 16L)) {
    fp <- file.path(wdir, sprintf("%s_chr%d.rds", ph_fix, ch_fix))
    if (file.exists(fp)) {
      dtmp <- readRDS(fp)
      if (ncol(dtmp) == 11 && !("beta" %in% names(dtmp))) {
        setnames(dtmp, cols13[seq_len(11)])
        saveRDS(dtmp, fp)
      }
    }
  }
}

load_conf <- function(ph, chr_num) {
  f <- file.path(wdir, sprintf("%s_chr%d.rds", ph, chr_num))
  if (!file.exists(f)) return(NULL)
  dt <- readRDS(f)
  if (ncol(dt) == 11 && !("beta" %in% names(dt))) setnames(dt, cols13[seq_len(11)])
  if (nrow(dt) == 0 || !("beta" %in% names(dt))) return(NULL)
  dt[, pos := as.numeric(pos)]
  dt <- dt[!is.na(beta) & !is.na(sebeta) & sebeta > 0]
  # map to 1000G ALT orientation via position and ref/alt alleles (GRCh38 pos)
  m <- match(paste0(chr_num, ":", dt$pos - offsets[[as.character(chr_num)]]), ld_keys)
  dt[, ld_key := ifelse(is.na(m), NA_character_, ld_keys[m])]
  idx <- match(dt$ld_key, gmeta$ld_key)
  dt[, vcf_alt := gmeta$alt[idx]]
  dt[, vcf_ref := gmeta$ref[idx]]
  # FinnGen beta is on alt column; if alt==vcf_alt and ref==vcf_ref keep; if swapped flip
  same <- !is.na(dt$alt) & dt$alt == dt$vcf_alt & dt$ref == dt$vcf_ref
  flip <- !is.na(dt$alt) & dt$alt == dt$vcf_ref & dt$ref == dt$vcf_alt
  keep <- which((same | flip) & !is.na(dt$ld_key))
  if (length(keep) == 0) return(NULL)
  dt <- dt[keep]
  sgn <- ifelse(dt$alt[1] == "", 1, 1) # placeholder replaced below properly
  # recompute sgn aligned to filtered rows
  sgn <- ifelse(dt$alt == dt$vcf_alt, 1, -1)
  dt[, `:=`(b_alt = beta * sgn, eaf_alt = ifelse(sgn == 1, af_alt, 1 - af_alt))]
  # deduplicate by ld_key keeping min pval
  dt <- dt[order(pval)]
  unique(dt, by = "ld_key")
}

# Preload confounder tables per gene and ph (filtered to exact cis window from wins)
conf_cache <- new.env(parent = emptyenv())
get_conf_win <- function(gn, ph) {
  k <- paste(gn, ph, sep = "__")
  if (exists(k, envir = conf_cache, inherits = FALSE)) return(get(k, envir = conf_cache, inherits = FALSE))
  w <- wins[[gn]]
  dt <- load_conf(ph, w$chr)
  if (is.null(dt)) return(NULL)
  dt <- dt[pos >= w$start38 & pos <= w$end38]
  assign(k, dt, envir = conf_cache)
  dt
}

# FinnGen PDAC cis windows via remote tabix (cache; avoids loading 21M-row RDS)
suppressPackageStartupMessages({library(Rsamtools); library(GenomicRanges); library(IRanges)})
fg_pdac_file <- file.path(wdir, "fg_pdac_all_cis_windows.rds")
if (!file.exists(fg_pdac_file)) {
  cols13 <- c("chr", "pos", "ref", "alt", "rsids", "nearest_genes", "pval", "mlogp", "beta", "sebeta", "af_alt", "af_alt_cases", "af_alt_controls")
  pdac_url <- "https://storage.googleapis.com/finngen-public-data-r12/summary_stats/release/finngen_R12_C3_PANCREAS_ADENO_DUCTAL_EXALLC.gz"
  all_fg <- list()
  for (ch_s in unique(c("5", "16", "9"))) {
    chrs <- as.integer(ch_s)
    gs <- GENES[sapply(GENES, function(g) wins[[g]]$chr == chrs)]
    s38 <- min(sapply(gs, function(g) wins[[g]]$start38))
    e38 <- max(sapply(gs, function(g) wins[[g]]$end38))
    tf <- TabixFile(pdac_url); open(tf)
    lns <- unlist(scanTabix(tf, param = GRanges(as.character(chrs), IRanges(s38, e38))), use.names = FALSE)
    close(tf)
    dt <- fread(text = paste(lns, collapse = "\n"), sep = "\t", header = FALSE)
    if (ncol(dt) == 13) setnames(dt, cols13)
    dt[, chr := as.integer(chr)][, pos := as.numeric(pos)]
    all_fg[[ch_s]] <- dt[, .(chr, pos, ref, alt, rsids, pval, beta, sebeta, af_alt)]
    cat("tabix PDAC chr", chrs, "rows", nrow(dt), "\n")
  }
  fg_d <- rbindlist(all_fg)
  fg_d <- fg_d[!is.na(beta) & !is.na(sebeta) & sebeta > 0]
  saveRDS(fg_d, fg_pdac_file)
} else {
  fg_d <- readRDS(fg_pdac_file)
}
mvp_all <- readRDS(file.path(wdir, "mvp_all_cis_windows.rds"))

# Align a generic FinnGen table (b_alt on alt) to VCF ALT within window (same logic as load_conf but for PDAC)
fg_pdac_by_chr <- lapply(GENES, function(gn) {
  w <- wins[[gn]]
  sub <- fg_d[chr == w$chr & pos >= w$start38 & pos <= w$end38]
  m <- match(paste0(w$chr, ":", sub$pos - offsets[[as.character(w$chr)]]), ld_keys)
  sub <- sub[!is.na(m)]
  sub[, ld_key := ld_keys[m[!is.na(m)]]]
  idx <- match(sub$ld_key, gmeta$ld_key)
  sub[, vcf_alt := gmeta$alt[idx]][, vcf_ref := gmeta$ref[idx]]
  sub <- sub[(alt == vcf_alt & ref == vcf_ref) | (alt == vcf_ref & ref == vcf_alt)]
  sub[, sgn := ifelse(alt == vcf_alt, 1, -1)]
  sub[, `:=`(b_alt = beta * sgn, se_b = sebeta, eaf_alt = ifelse(sgn == 1, af_alt, 1 - af_alt), p_out = pval)]
  unique(sub[order(pval)], by = "ld_key")
})
names(fg_pdac_by_chr) <- GENES

mvp_by_chr <- lapply(GENES, function(gn) {
  w <- wins[[gn]]
  sub <- mvp_all[chr == w$chr & pos38 >= w$start38 & pos38 <= w$end38]
  sub[, ld_key := ld_keys[match(paste0(w$chr, ":", sub$pos38 - offsets[[as.character(w$chr)]]), ld_keys)]]
  sub <- sub[!is.na(ld_key) & !is.na(se) & se > 0 & is.finite(beta)]
  idx <- match(sub$ld_key, gmeta$ld_key)
  sub[, vcf_alt := gmeta$alt[idx]][, vcf_ref := gmeta$ref[idx]]
  sub[, ea_u := toupper(effect_allele)][, nea_u := toupper(other_allele)]
  sub <- sub[(ea_u == vcf_alt & nea_u == vcf_ref) | (ea_u == vcf_ref & nea_u == vcf_alt)]
  sub[, sgn := ifelse(ea_u == vcf_alt, 1, -1)]
  sub[, `:=`(b_alt = beta * sgn, se_b = se, eaf_alt = ifelse(sgn == 1, effect_allele_frequency, 1 - effect_allele_frequency), p_out = p_value)]
  unique(sub[order(p_value)], by = "ld_key")
})
names(mvp_by_chr) <- GENES

# Helper: build per-gene cis table on VCF ALT scale for eQTL
eqtl_alt_by_gene <- lapply(GENES, function(gn) {
  eg <- er[gene == gn & !is.na(beta_exp) & se_exp > 0]
  eg <- eg[ld_key %in% ld_keys]
  idx <- match(eg$ld_key, gmeta$ld_key)
  vcf_alt <- gmeta$alt[idx]; vcf_ref <- gmeta$ref[idx]
  ok <- (eg$ea == vcf_alt & eg$nea == vcf_ref) | (eg$ea == vcf_ref & eg$nea == vcf_alt)
  eg <- eg[ok]; vcf_alt <- vcf_alt[ok]; vcf_ref <- vcf_ref[ok]
  sgn <- ifelse(eg$ea == vcf_alt, 1, -1)
  eg[, `:=`(b_exp_alt = beta_exp * sgn, eaf_exp_alt = ifelse(sgn == 1, af, 1 - af), vcf_alt = vcf_alt, vcf_ref = vcf_ref, is_pal = (vcf_alt %in% c("A","T") & vcf_ref %in% c("A","T")) | (vcf_alt %in% c("C","G") & vcf_ref %in% c("C","G")))]
  unique(eg[order(pval)], by = "ld_key")
})
names(eqtl_alt_by_gene) <- GENES

# Function to LD-clump generic set on ALT scale with exact R from gcenter
ld_clump_alt <- function(dt_sub, p_col = "pval", r2_cut = 0.01, max_n = 500L) {
  if (nrow(dt_sub) == 0) return(dt_sub)
  dt_sub <- dt_sub[maf_eqtl >= 0.01 & !is.na(ld_key)]
  dt_sub <- dt_sub[order(dt_sub[[p_col]])]
  if (nrow(dt_sub) > max_n) dt_sub <- dt_sub[seq_len(max_n)] # cap computation on most significant
  idx <- match(dt_sub$ld_key, ld_keys)
  R <- cor(t(gcenter[idx, , drop = FALSE]))
  R[is.na(R)] <- 0
  R2 <- R^2
  keep <- integer(0)
  for (i in seq_len(nrow(dt_sub))) {
    if (length(keep) == 0 || max(R2[i, keep]) < r2_cut) keep <- c(keep, i)
  }
  dt_sub[keep]
}

# A. Instrument-level confounder association
conf_rows <- list()
lead_map <- c(CLPTM1L = "rs13170453", BCAR1 = "rs28595463", CFDP1 = "rs7201989", FAM120A = "rs564")
for (gn in GENES) {
  eg <- eqtl_alt_by_gene[[gn]]
  # selected sets
  sets <- list(
    lead_only = eg[snp == lead_map[gn]],
    strict_gwas = eg[ld_key %in% inst_clumped[gene == gn & clumping == "strict_gwas"]$ld_key],
    exploratory_relaxed = eg[ld_key %in% inst_clumped[gene == gn & clumping == "exploratory_relaxed"]$ld_key]
  )
  for (sn_name in names(sets)) {
    sub_eq <- sets[[sn_name]]
    if (nrow(sub_eq) == 0) next
    for (ph in ph_all) {
      cdt <- get_conf_win(gn, ph)
      if (is.null(cdt) || nrow(cdt) == 0) next
      m <- merge(sub_eq, cdt[, .(ld_key, b_c = b_alt, se_c = sebeta, p_c = pval, eaf_c = eaf_alt)], by = "ld_key")
      if (nrow(m) == 0) next
      m[, drop_pal := is_pal & ((eaf_c >= 0.4 & eaf_c <= 0.6) | abs(eaf_exp_alt - eaf_c) > 0.2)]
      m[, drop_pal := ifelse(is.na(drop_pal), FALSE, drop_pal)]
      m <- m[m$drop_pal == FALSE]
      for (i in seq_len(nrow(m))) {
        conf_rows[[length(conf_rows) + 1]] <- data.table(
          gene = gn, instrument_set = sn_name, snp = m$snp[i], ld_key = m$ld_key[i],
          confounder = ph, n_instruments_matched = nrow(m),
          eaf_exp_alt = round(m$eaf_exp_alt[i], 4), eaf_conf_alt = round(m$eaf_c[i], 4),
          beta_exp_alt = m$b_exp_alt[i], p_exp = m$pval[i],
          beta_conf_alt = m$b_c[i], se_conf = m$se_c[i], p_conf = m$p_c[i],
          p_bonf_8conf = min(1, m$p_c[i] * 8),
          z_equiv_direction_note = "beta_conf_alt and beta_exp_alt both aligned to 1000G VCF ALT allele"
        )
      }
    }
  }
}
conf_inst_dt <- rbindlist(conf_rows, fill = TRUE)
fwrite(conf_inst_dt, file.path(outdir, "instrument_confounder_associations.tsv"), sep = "\t")

cat("=== LEAD SNP CONFOUNDER ASSOCIATIONS (FinnGen, aligned to VCF ALT) ===\n")
print(conf_inst_dt[instrument_set == "lead_only", .(gene, confounder, beta_exp_alt = round(beta_exp_alt,4), beta_conf_alt = round(beta_conf_alt,4), se_conf = round(se_conf,5), p_conf = signif(p_conf,3), p_bonf_8conf = signif(p_bonf_8conf,3))], row.names = FALSE)

# B. Gene expression -> confounder (path a of two-step mediation / vertical pleiotropy check)
path_a_rows <- list()
ivw_simple <- function(bx, bxse, by, byse) {
  k <- length(bx)
  bw <- by / bx
  w <- bx^2 / byse^2
  bfe <- sum(w * bw) / sum(w)
  sefe <- sqrt(1 / sum(w))
  if (k >= 2) {
    Q <- sum(w * (bw - bfe)^2)
    tau2 <- max(0, (Q - (k - 1)) / (sum(w) - sum(w^2) / sum(w)))
    wr <- 1 / (1 / w + tau2)
    bre <- sum(wr * bw) / sum(wr)
    sere <- sqrt(1 / sum(wr))
    return(list(b = bre, se = sere, p = 2 * pnorm(-abs(bre / sere)), b_fe = bfe, p_fe = 2 * pnorm(-abs(bfe / sefe)), Q_p = pchisq(Q, k - 1, lower.tail = FALSE)))
  } else {
    return(list(b = bw[1], se = byse[1] / abs(bx[1]), p = 2 * pnorm(-abs(bw[1] / (byse[1] / abs(bx[1])))), b_fe = bw[1], p_fe = NA, Q_p = NA))
  }
}
for (gn in GENES) {
  for (eq_set in c("strict_gwas", "exploratory_relaxed")) {
    ig <- inst_clumped[gene == gn & clumping == eq_set]
    eg <- eqtl_alt_by_gene[[gn]]
    sub_eq <- eg[ld_key %in% ig$ld_key]
    for (ph in ph_main) {
      cdt <- get_conf_win(gn, ph)
      if (is.null(cdt)) next
      m <- merge(sub_eq, cdt[, .(ld_key, b_c = b_alt, se_c = sebeta, eaf_c = eaf_alt)], by = "ld_key")
      m[, drop_pal := is_pal & ((eaf_c >= 0.4 & eaf_c <= 0.6) | abs(eaf_exp_alt - eaf_c) > 0.2)]
      m[, drop_pal := ifelse(is.na(drop_pal), FALSE, drop_pal)]
      m <- m[m$drop_pal == FALSE]
      if (nrow(m) == 0) next
      iv <- ivw_simple(m$b_exp_alt, m$se_exp, m$b_c, m$se_c)
      path_a_rows[[length(path_a_rows) + 1]] <- data.table(
        gene = gn, eQTL_set = eq_set, confounder = ph, k = nrow(m),
        beta_a_per_unit_exp = iv$b, se_a = iv$se, p_a = iv$p, p_a_fe = iv$p_fe, Q_p = iv$Q_p,
        note = "outcome = confounder (FinnGen), exposure = gene expression (eQTLGen), aligned to 1000G VCF ALT (ratio orientation-invariant)"
      )
    }
  }
}
path_a_dt <- rbindlist(path_a_rows, fill = TRUE)
path_a_dt[, q_a_bh := p.adjust(p_a, method = "BH")]
fwrite(path_a_dt, file.path(outdir, "two_step_path_gene_to_confounder.tsv"), sep = "\t")
cat("\n=== PATH A: GENE EXPRESSION -> CONFOUNDER (BH across", nrow(path_a_dt), "tests) ===\n")
print(path_a_dt[, .(gene, eQTL_set, confounder, k, beta_a = round(beta_a_per_unit_exp, 4), se_a = round(se_a, 4), p_a = signif(p_a, 3), q_a_bh = signif(q_a_bh, 3))], row.names = FALSE)

# Sanderson, Spiller & Bowden (2021, Stat Med, doi:10.1002/sim.9133) Eq.7 conditional F, gencov = 0 (non-overlapping exposure cohorts)
cond_f_sanderson <- function(bx_mat, bxse_mat) {
  L <- ncol(bx_mat)
  n <- nrow(bx_mat)
  out <- numeric(L)
  for (i in seq_len(L)) {
    others <- setdiff(seq_len(L), i)
    Xo <- bx_mat[, others, drop = FALSE]
    # OLS without intercept (official MVMR::strength_mvmr default when gencov=0)
    fit <- lm.fit(x = Xo, y = bx_mat[, i])
    delta <- fit$coefficients
    delta[is.na(delta)] <- 0
    # exact: sum_j se_j^2 * delta_j^2
    s2 <- bxse_mat[, i]^2 + as.numeric((bxse_mat[, others, drop = FALSE]^2) %*% (delta^2))
    pred <- as.numeric(Xo %*% delta)
    out[i] <- sum((1 / s2) * (bx_mat[, i] - pred)^2) / (n - L + 1)
  }
  out
}

# C. Cis-MVMR (gene expression + confounder on PDAC)
mvmr_rows <- list()
for (gn in GENES) {
  eg <- eqtl_alt_by_gene[[gn]]
  for (ph in ph_main) {
    cdt <- get_conf_win(gn, ph)
    if (is.null(cdt) || nrow(cdt) == 0) next
    m0 <- merge(eg, cdt[, .(ld_key, b_conf_alt = b_alt, se_conf = sebeta, p_conf = pval, eaf_conf_alt = eaf_alt)], by = "ld_key")
    m0[, drop_pal := is_pal & ((eaf_conf_alt >= 0.4 & eaf_conf_alt <= 0.6) | abs(eaf_exp_alt - eaf_conf_alt) > 0.2)]
    m0[, drop_pal := ifelse(is.na(drop_pal), FALSE, drop_pal)]
    m0 <- m0[m0$drop_pal == FALSE]
    conf_cand <- m0[p_conf < 5e-8]
    conf_clumped <- ld_clump_alt(conf_cand, p_col = "p_conf", r2_cut = 0.01, max_n = 400L)

    for (eq_set in c("strict_gwas", "exploratory_relaxed")) {
      eq_keys <- inst_clumped[gene == gn & clumping == eq_set]$ld_key
      base_sub <- m0[ld_key %in% eq_keys]
      add_sub <- conf_clumped[!(ld_key %in% base_sub$ld_key)]
      if (nrow(add_sub) > 0 && nrow(base_sub) > 0) {
        idx_b <- match(base_sub$ld_key, ld_keys)
        idx_a <- match(add_sub$ld_key, ld_keys)
        R_ba <- cor(t(gcenter[idx_b, , drop = FALSE]), t(gcenter[idx_a, , drop = FALSE]))
        R_ba[is.na(R_ba)] <- 0
        ok_add <- apply(R_ba^2, 2, function(v) max(v) < 0.01)
        add_sub <- add_sub[ok_add]
      }
      union_dt <- unique(rbind(base_sub, add_sub, fill = TRUE), by = "ld_key")

      bases <- list()
      if (nrow(base_sub) >= 3) bases[[paste0(eq_set, "_only")]] <- base_sub
      if (nrow(union_dt) >= 3) bases[[paste0(eq_set, "_plus_cis_confounder")]] <- union_dt

      for (basis in names(bases)) {
        u <- bases[[basis]]
        for (co in c("MVP", "FinnGen")) {
          od <- if (co == "MVP") mvp_by_chr[[gn]] else fg_pdac_by_chr[[gn]]
          mm <- merge(u, od[, .(ld_key, b_out_alt = b_alt, se_out = se_b, p_out = p_out, eaf_out_alt = eaf_alt)], by = "ld_key")
          mm[, drop_pal_out := is_pal & ((eaf_out_alt >= 0.4 & eaf_out_alt <= 0.6) | (!is.na(eaf_out_alt) & abs(eaf_exp_alt - eaf_out_alt) > 0.2))]
          mm[, drop_pal_out := ifelse(is.na(drop_pal_out), FALSE, drop_pal_out)]
          mm <- mm[mm$drop_pal_out == FALSE]
          if (nrow(mm) < 3) next
          bx <- cbind(as.numeric(mm$b_exp_alt), as.numeric(mm$b_conf_alt))
          bxse <- cbind(as.numeric(mm$se_exp), as.numeric(mm$se_conf))
          by <- as.numeric(mm$b_out_alt)
          byse <- as.numeric(mm$se_out)
          inp <- tryCatch(mr_mvinput(bx = bx, bxse = bxse, by = by, byse = byse), error = function(e) NULL)
          if (is.null(inp)) next
          mv <- tryCatch(suppressWarnings(mr_mvivw(inp, model = "random", correl = FALSE)), error = function(e) NULL)
          mv_fe <- tryCatch(suppressWarnings(mr_mvivw(inp, model = "fixed", correl = FALSE)), error = function(e) NULL)
          uiv <- ivw_simple(bx[, 1], bxse[, 1], by, byse)
          cfv <- cond_f_sanderson(bx, bxse)
          cf_gene <- cfv[1]; cf_conf <- cfv[2]
          cf <- paste(signif(cfv, 4), collapse = ";")
          eg_b <- eg_se <- eg_p <- eg_int <- eg_int_p <- NA_real_
          if (nrow(mm) >= 4) {
            me <- tryCatch(suppressWarnings(mr_mvegger(inp, orientate = 1)), error = function(e) NULL)
            if (!is.null(me)) {
              eg_b <- as.numeric(me@Estimate)[1]; eg_se <- as.numeric(me@StdError.Est)[1]; eg_p <- as.numeric(me@Pvalue.Est)[1]
              eg_int <- as.numeric(me@Intercept)[1]; eg_int_p <- as.numeric(me@Pvalue.Int)[1]
            }
          }
          meanF_gene <- mean((bx[,1]/bxse[,1])^2)
          meanF_conf <- mean((bx[,2]/bxse[,2])^2)
          idx_u <- match(mm$ld_key, ld_keys)
          Ru <- cor(t(gcenter[idx_u, , drop = FALSE]))
          maxr2 <- if (nrow(mm) > 1) max(Ru[upper.tri(Ru)]^2) else 0
          b_g <- if (!is.null(mv)) as.numeric(mv@Estimate)[1] else NA_real_
          # MVMR residual heterogeneity Q on random-effects estimate
          if (!is.null(mv)) {
            res_m <- by - as.numeric(bx %*% as.numeric(mv@Estimate))
            Q_m <- sum(res_m^2 / byse^2)
            p_Qm <- pchisq(Q_m, df = nrow(mm) - 2, lower.tail = FALSE)
          } else { Q_m <- NA_real_; p_Qm <- NA_real_ }

          mvmr_rows[[length(mvmr_rows) + 1]] <- data.table(
            gene = gn, eQTL_set = eq_set, confounder = ph, outcome_cohort = co, instrument_basis = basis,
            k_instruments = nrow(mm), n_gene_strict_in_union = sum(mm$ld_key %in% inst_clumped[gene == gn & clumping == "strict_gwas"]$ld_key),
            n_confounder_added = sum(!(mm$ld_key %in% inst_clumped[gene == gn & clumping == eq_set]$ld_key)),
            max_pairwise_r2 = maxr2, mean_F_gene = meanF_gene, mean_F_conf = meanF_conf,
            cond_F_gene = cf_gene, cond_F_conf = cf_conf, cond_F_all = cf,
            univar_gene_b = uiv$b, univar_gene_se = uiv$se, univar_gene_p = uiv$p,
            mvmr_re_gene_b = b_g,
            mvmr_re_gene_se = if (!is.null(mv)) as.numeric(mv@StdError)[1] else NA_real_,
            mvmr_re_gene_p = if (!is.null(mv)) as.numeric(mv@Pvalue)[1] else NA_real_,
            mvmr_re_conf_b = if (!is.null(mv)) as.numeric(mv@Estimate)[2] else NA_real_,
            mvmr_re_conf_p = if (!is.null(mv)) as.numeric(mv@Pvalue)[2] else NA_real_,
            mvmr_fe_gene_b = if (!is.null(mv_fe)) as.numeric(mv_fe@Estimate)[1] else NA_real_,
            mvmr_fe_gene_p = if (!is.null(mv_fe)) as.numeric(mv_fe@Pvalue)[1] else NA_real_,
            mv_egger_gene_b = eg_b, mv_egger_gene_p = eg_p, mv_egger_int = eg_int, mv_egger_int_p = eg_int_p,
            mvmr_Q = Q_m, mvmr_heter_p = p_Qm,
            attenuation_gene_pct = if (is.finite(uiv$b) && uiv$b != 0 && is.finite(b_g)) (uiv$b - b_g) / uiv$b * 100 else NA_real_
          )
        }
      }
    }
  }
}
mvmr_dt <- rbindlist(mvmr_rows, fill = TRUE)
mvmr_dt[, mvmr_gene_q_bh := p.adjust(mvmr_re_gene_p, method = "BH")]
fwrite(mvmr_dt, file.path(outdir, "cis_mvmr_results.tsv"), sep = "\t")
cat("\n=== MVMR SUMMARY (MVP non-overlapping primary, random effects) ===\n")
print(mvmr_dt[outcome_cohort == "MVP",
              .(gene, eQTL_set, confounder, basis = instrument_basis, k = k_instruments, nadd = n_confounder_added,
                cF_g = round(cond_F_gene,1), cF_c = round(cond_F_conf,1),
                univar_p = signif(univar_gene_p,3), mvmr_b = round(mvmr_re_gene_b,3), mvmr_se = round(mvmr_re_gene_se,3), mvmr_p = signif(mvmr_re_gene_p,3), q_bh = signif(mvmr_gene_q_bh,3),
                egger_p = signif(mv_egger_gene_p,3), int_p = signif(mv_egger_int_p,3))], row.names = FALSE)
cat(sprintf("\nMVMR SCRIPT DONE in %.2f min\n", (proc.time()[3] - t0) / 60))
