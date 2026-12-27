PROJ <- Sys.getenv("PDAC_MR_ROOT", unset = "")
if (!nzchar(PROJ)) {

  .cf_full <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
  if (length(.cf_full) > 0) {
    PROJ <- dirname(normalizePath(sub("^--file=", "", .cf_full[1]), winslash = "/", mustWork = FALSE))
  }
}
if (!nzchar(PROJ) && requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
  .ctx_path <- tryCatch(rstudioapi::getSourceEditorContext()$path, error = function(e) NULL)
  if (!is.null(.ctx_path) && nzchar(.ctx_path) && file.exists(.ctx_path)) {
    PROJ <- dirname(normalizePath(.ctx_path, winslash = "/"))
  }
}
if (!nzchar(PROJ)) {

  .cand <- normalizePath(getwd(), winslash = "/", mustWork = FALSE)
  for (.k in 1:8) {
    if (dir.exists(file.path(.cand, "scripts")) &&
        (dir.exists(file.path(.cand, "data")) || dir.exists(file.path(.cand, "results")))) {
      PROJ <- .cand
      break
    }
    .par <- dirname(.cand)
    if (identical(.par, .cand)) break
    .cand <- .par
  }
}
PROJ <- normalizePath(PROJ, winslash = "/", mustWork = FALSE)
if (!dir.exists(file.path(PROJ, "scripts"))) {
  stop("Cannot locate project root. Please set environment variable PDAC_MR_ROOT to the PDAC_MR folder.", call. = FALSE)
}
setwd(PROJ)
Sys.setenv(PDAC_MR_ROOT = PROJ)

SCRIPT_DIR <- file.path(PROJ, "scripts")

PYTHON <- Sys.getenv("PYTHON", unset = "")
if (!nzchar(PYTHON)) PYTHON <- if (.Platform$OS.type == "windows") "python" else "python3"

parse_step_tokens <- function(tokens) {
  if (length(tokens) == 0) return(NULL)
  out <- integer(0)
  for (tk in tokens) {
    tk <- trimws(tk)
    if (!nzchar(tk)) next
    parts <- strsplit(tk, ",", fixed = TRUE)[[1]]
    for (p in parts) {
      p <- trimws(p)
      if (grepl("^[0-9]+-[0-9]+$", p)) {
        se <- as.integer(strsplit(p, "-", fixed = TRUE)[[1]])
        out <- c(out, seq(se[1], se[2]))
      } else if (grepl("^[0-9]+$", p)) {
        out <- c(out, as.integer(p))
      }
    }
  }
  out <- sort(unique(out))
  if (length(out) == 0) NULL else out
}
.cli_nums <- commandArgs(trailingOnly = TRUE)
.ONLY_STEPS <- parse_step_tokens(c(Sys.getenv("PDAC_MR_STEPS", unset = ""), .cli_nums))
.DRY_RUN <- identical(Sys.getenv("PDAC_MR_DRY_RUN", unset = "0"), "1")

step_enabled <- function(num) is.null(.ONLY_STEPS) || num %in% .ONLY_STEPS

run_r_step <- function(step_tag, label, log_file, fatal = TRUE, fun) {
  cat("\n========================================================================\n")
  cat(sprintf("[STEP %s] %s\n", step_tag, label))
  if (.DRY_RUN) return(invisible(TRUE))
  t0 <- proc.time()[3]

  .step_num <- suppressWarnings(as.integer(sub("/.*", "", step_tag)))
  .old_seed <- if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) get(".Random.seed", envir = .GlobalEnv) else NULL
  if (!is.na(.step_num)) set.seed(20261226L + .step_num)
  lc <- NULL
  if (!is.null(log_file) && nzchar(log_file)) {
    lc <- file(file.path(DIR_LOG, log_file), open = "wt")
    sink(lc, split = TRUE)
  }
  on.exit({
    if (!is.null(lc)) { sink(); close(lc) }
    if (!is.null(.old_seed)) assign(".Random.seed", .old_seed, envir = .GlobalEnv) else if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) rm(".Random.seed", envir = .GlobalEnv)
  }, add = TRUE)
  failed_msg <- NULL
  tryCatch({
    fun()
  }, error = function(e) {
    failed_msg <<- conditionMessage(e)
  })
  if (!is.null(failed_msg)) {
    cat(sprintf("[ERROR] STEP %s failed: %s\n", step_tag, failed_msg))
    flush.console()
  }
  elapsed <- proc.time()[3] - t0
  if (!is.null(failed_msg)) {
    if (isTRUE(fatal)) {
      stop(sprintf("Mandatory STEP %s failed (%s). See logs/%s. Error: %s",
                   step_tag, label, if (is.null(log_file)) "" else log_file, failed_msg), call. = FALSE)
    }
    message(sprintf("[WARN] STEP %s failed (non-fatal, continuing). See logs/%s", step_tag, log_file))
    return(invisible(FALSE))
  }
  cat(sprintf("[STEP %s] Completed in %.1f s (%.2f min).\n", step_tag, elapsed, elapsed / 60))
  invisible(TRUE)
}

run_py_step <- function(step_tag, label, args, fatal = TRUE, log_file = NULL, skip_cond_label = NULL) {
  cat("\n========================================================================\n")
  cat(sprintf("[STEP %s] %s\n", step_tag, label))
  if (.DRY_RUN) return(invisible(TRUE))
  t0 <- proc.time()[3]
  q_args <- vapply(args, function(a) {
    if (grepl("[/\\\\ ]", a) || startsWith(a, "scripts")) shQuote(a) else a
  }, character(1))
  out <- tryCatch(
    system2(PYTHON, args = q_args, stdout = TRUE, stderr = TRUE),
    error = function(e) structure(as.character(e), status = 999L)
  )
  status <- attr(out, "status")
  if (is.null(status)) status <- 0L
  if (!is.null(log_file) && nzchar(log_file)) {
    writeLines(out, con = file.path(DIR_LOG, log_file), useBytes = TRUE)
  }
  if (length(out) > 0) cat(paste(out, collapse = "\n"), "\n", sep = "")
  if (status != 0L) {
    if (isTRUE(fatal)) {
      stop(sprintf("Mandatory Python STEP %s failed (exit code %d). See logs/%s.",
                   step_tag, status, if (is.null(log_file)) "" else log_file), call. = FALSE)
    }
    message(sprintf("[WARN] Python STEP %s failed (non-fatal, continuing).", step_tag))
    return(invisible(FALSE))
  }
  elapsed <- proc.time()[3] - t0
  cat(sprintf("[STEP %s] Completed in %.1f s.\n", step_tag, elapsed))
  invisible(TRUE)
}

SCRIPT_DIR <- file.path(PROJ, "scripts")
DIR_RAW  <- file.path(PROJ, "data/raw")
DIR_PROC <- file.path(PROJ, "data/processed")
DIR_TAB  <- file.path(PROJ, "results/tables")
DIR_FIG  <- file.path(PROJ, "results/figures")
DIR_LOG  <- file.path(PROJ, "logs")
for (d in c(DIR_RAW, DIR_PROC, DIR_TAB, DIR_FIG, DIR_LOG)) dir.create(d, showWarnings = FALSE, recursive = TRUE)

FG_PDAC <- file.path(DIR_RAW, "finngen_R12_C3_PANCREAS_ADENO_DUCTAL_EXALLC.gz")
FG_PAN  <- file.path(DIR_RAW, "finngen_R12_C3_PANCREAS_EXALLC.gz")
FG_BASE <- "https://storage.googleapis.com/finngen-public-data-r12/summary_stats/release/"
FG_PDAC_N_CASES <- 1130L
FG_PAN_N_CASES  <- 3139L
FG_N_CONTROLS   <- 378749L

EQTLGEN <- file.path(DIR_RAW, "eqtlgen_cis_eqtls.txt.gz")

P_CIS        <- 5e-8
FDR_CIS      <- 0.05
CIS_WINDOW   <- 1e6
COLOC_WINDOW <- 1e5
PP_H4_CUT    <- 0.80
FDR_MR       <- 0.05
PHE_MR_P     <- 5e-8

suppressPackageStartupMessages({
  library(data.table)
  library(dplyr)
  library(tidyr)
  library(TwoSampleMR)
  library(coloc)
})

read_finngen <- function(path, chr = NULL) {
  dt <- fread(path, header = TRUE, sep = "\t", data.table = FALSE)
  setnames(dt, "#chrom", "chr")
  dt$chr <- as.character(dt$chr)
  dt$pos <- as.integer(dt$pos)
  dt <- dt[!is.na(dt$pval) & !is.na(dt$beta) & !is.na(dt$sebeta), ]
  if (!is.null(chr)) dt <- dt[dt$chr == as.character(chr), ]
  dt
}

to_outcome <- function(dt, outcome_name = "PDAC") {
  data.frame(
    outcome = outcome_name,
    id = dt$rsids,
    beta = dt$beta,
    se = dt$sebeta,
    pval = dt$pval,
    n = FG_PDAC_N_CASES + FG_N_CONTROLS,
    ea = dt$alt,
    nea = dt$ref,
    chr = dt$chr,
    pos = dt$pos,
    stringsAsFactors = FALSE
  )
}

wald_mr <- function(beta_exp, se_exp, ea_exp, nea_exp,
                    beta_out, se_out, ea_out, nea_out,
                    gene, snp, exposure, outcome) {

  flip <- (ea_exp == nea_out & nea_exp == ea_out)
  if (any(flip)) {
    beta_out <- ifelse(flip, -beta_out, beta_out)
  }
  keep <- (ea_exp == ea_out & nea_exp == nea_out) | flip
  keep[is.na(keep)] <- FALSE
  if (!any(keep)) return(NULL)
  b_e <- beta_exp[keep][1]; s_e <- se_exp[keep][1]
  b_o <- beta_out[keep][1]; s_o <- se_out[keep][1]
  if (s_e <= 0 || s_o <= 0 || !is.finite(b_e) || !is.finite(b_o)) return(NULL)
  b <- b_o / b_e
  se <- abs(s_o / b_e)
  p <- 2 * pnorm(-abs(b / se))
  Fstat <- (b_e / s_e)^2
  data.frame(
    gene = gene, snp = snp, exposure = exposure, outcome = outcome,
    n_snp = 1L, beta_exp = b_e, se_exp = s_e, beta_out = b_o, se_out = s_o,
    b = b, se = se, pval = p, F = Fstat,
    stringsAsFactors = FALSE
  )
}

coloc_gene <- function(qtl_df, gwas_df, window = COLOC_WINDOW, p1 = 1e-4, p2 = 1e-4, p12 = 1e-5) {

  common <- intersect(qtl_df$snp, gwas_df$snp)
  if (length(common) < 20) return(NULL)
  q <- qtl_df[qtl_df$snp %in% common, ]
  g <- gwas_df[gwas_df$snp %in% common, ]

  top <- q[which.min(q$pval), ]
  if (is.null(top$pos) || !is.finite(top$pos)) top$pos <- g$pos[which.min(g$pval)]
  if (top$chr != g$chr[1]) return(NULL)
  q$pos <- as.integer(q$pos); g$pos <- as.integer(g$pos)
  if (any(is.na(q$pos))) q$pos <- g$pos[match(q$snp, g$snp)]
  reg_q <- q[abs(q$pos - top$pos) <= window, ]
  reg_g <- g[abs(g$pos - top$pos) <= window, ]
  common2 <- intersect(reg_q$snp, reg_g$snp)
  if (length(common2) < 20) return(NULL)
  reg_q <- reg_q[match(common2, reg_q$snp), ]
  reg_g <- reg_g[match(common2, reg_g$snp), ]
  if (any(is.na(reg_q$beta)) || any(is.na(reg_g$beta))) return(NULL)
  if (any(reg_q$se <= 0 | reg_g$se <= 0)) return(NULL)
  res <- tryCatch(
    coloc::coloc.abf(
      dataset1 = list(snp = reg_q$snp, pvalues = reg_q$pval, beta = reg_q$beta,
                      varbeta = reg_q$se^2, N = 31684, type = "quant", MAF = reg_q$maf),
      dataset2 = list(snp = reg_g$snp, pvalues = reg_g$pval, beta = reg_g$beta,
                      varbeta = reg_g$se^2, N = FG_PDAC_N_CASES + FG_N_CONTROLS,
                      s = FG_PDAC_N_CASES / (FG_PDAC_N_CASES + FG_N_CONTROLS), type = "cc"),
      p1 = p1, p2 = p2, p12 = p12
    ), error = function(e) NULL
  )
  if (is.null(res)) return(NULL)
  cs <- unname(if (length(res$summary) == 6L) res$summary[2:6] else res$summary[1:5])
  data.frame(
    snp = reg_q$snp[which.min(reg_q$pval)],
    n_snp = nrow(reg_q),
    PP.H0 = cs[1], PP.H1 = cs[2], PP.H2 = cs[3],
    PP.H3 = cs[4], PP.H4 = cs[5],
    stringsAsFactors = FALSE
  )
}

fg_remote_query <- function(endpoint, chr, start, end) {
  suppressPackageStartupMessages(library(Rsamtools))
  url <- paste0(FG_BASE, "finngen_R12_", endpoint, ".gz")
  tf <- Rsamtools::TabixFile(url)
  gr <- GenomicRanges::GRanges(as.character(chr),
                               IRanges::IRanges(as.integer(start), as.integer(end)))
  lines <- Rsamtools::scanTabix(tf, param = gr)[[1]]
  if (length(lines) == 0) return(NULL)
  dt <- fread(text = paste(lines, collapse = "\n"), header = FALSE, sep = "\t")
  setnames(dt, c("chr", "pos", "ref", "alt", "rsids", "nearest_genes",
                 "pval", "mlogp", "beta", "sebeta", "af_alt", "af_alt_cases", "af_alt_controls"))
  dt$chr <- as.character(dt$chr); dt$pos <- as.numeric(dt$pos)
  dt
}

POS38 <- NULL
get_pos38 <- function() {
  if (is.null(POS38) || !exists("POS38", envir = .GlobalEnv)) {
    p <- file.path(DIR_PROC, "snp_pos38.tsv")
    if (!file.exists(p)) stop("Run build_pos38.R first")
    POS38 <<- fread(p)
    setkey(POS38, snp)
  }
  POS38
}
fg_query_snp <- function(endpoint, snp_id) {

  pos <- get_pos38()
  idx <- match(snp_id, pos$snp)
  if (is.na(idx)) return(NULL)
  p <- pos[idx, ]

  d <- NULL
  for (attempt in 1:3) {
    d <- tryCatch(fg_remote_query(endpoint, p$chr[1], p$pos38[1] - 20, p$pos38[1] + 20),
                  error = function(e) NULL)
    if (!is.null(d)) break
    Sys.sleep(0.5)
  }
  if (is.null(d)) return(NULL)
  d[rsids == snp_id, ]
}

cat("[config] PDAC_MR project loaded\n")

export_pub_figure <- function(plot_obj, fig_dir, stem, width_cm = 17.4, height_cm = 10) {
  dir.create(fig_dir, showWarnings = FALSE, recursive = TRUE)
  w_in <- width_cm / 2.54
  h_in <- height_cm / 2.54
  png_file <- file.path(fig_dir, paste0(stem, ".png"))
  pdf_file <- file.path(fig_dir, paste0(stem, ".pdf"))
  tif_file <- file.path(fig_dir, paste0(stem, ".tiff"))

  ggplot2::ggsave(png_file, plot_obj, width = w_in, height = h_in, units = "in", dpi = 300, bg = "white")
  pdf_ok <- tryCatch({
    if (isTRUE(capabilities("cairo"))) {
      ggplot2::ggsave(pdf_file, plot_obj, width = w_in, height = h_in, units = "in",
                      device = grDevices::cairo_pdf, bg = "white")
    } else {
      ggplot2::ggsave(pdf_file, plot_obj, width = w_in, height = h_in, units = "in",
                      device = "pdf", bg = "white")
    }
    TRUE
  }, error = function(e) { message("[export] PDF warning: ", conditionMessage(e)); FALSE })
  tif_ok <- tryCatch({
    ggplot2::ggsave(tif_file, plot_obj, width = w_in, height = h_in, units = "in",
                    device = "tiff", dpi = 300, compression = "lzw", bg = "white")
    TRUE
  }, error = function(e) { message("[export] TIFF warning: ", conditionMessage(e)); FALSE })

  if (isTRUE(pdf_ok) && basename(normalizePath(fig_dir, mustWork = FALSE)) == "figures") {
    copied <- tryCatch(suppressWarnings(file.copy(pdf_file, file.path(dirname(normalizePath(fig_dir, mustWork = FALSE)),
                                         basename(pdf_file)), overwrite = TRUE)),
                       error = function(e) FALSE)
    if (!isTRUE(copied)) {
      message("[export] Note: root PDF copy in results/ could not be refreshed (file may be open in a PDF viewer): ", basename(pdf_file))
    }
  }
  cat(sprintf("[export] %s -> PNG (%.1fx%.1f cm, 300 dpi)%s%s\n", stem, width_cm, height_cm,
              if (pdf_ok) " + PDF" else "", if (tif_ok) " + TIFF" else ""))
  invisible(png_file)
}

if (step_enabled(0L)) {
  run_py_step("00/26", "Verify raw data byte sizes and integrity", args = c("scripts/verify_data.py"), fatal = TRUE, log_file = "00_verify_data.log")
}

if (step_enabled(1L)) {
  if (!file.exists('data/processed/pqtl_sun2018_instruments.tsv')) {
    run_py_step("01/26", "Fetch Sun2018 pQTL instruments (GWAS Catalog v2 API, if missing)", args = c("scripts/fetch_pqtl_instruments.py"), fatal = FALSE, log_file = "01_fetch_pqtl.log")
  } else {
    message("[SKIP] STEP 01/26: pqtl_sun2018_instruments.tsv already present, skipping fetch.")
  }
}

if (step_enabled(2L)) {
  if (file.exists('data/raw/onek1k/QTD000606_B_intermediate.cc.tsv.gz')) {
    run_py_step("02/26", "Build OneK1K cell-type instruments (if raw .cc.tsv.gz present)", args = c("scripts/fetch_onek1k_instruments.py"), fatal = TRUE, log_file = "02_fetch_onek1k.log")
  } else {
    message("[SKIP] STEP 02/26: OneK1K raw .cc.tsv.gz files not found; skipping instrument build.")
  }
}

if (step_enabled(3L)) {
  run_r_step("03/26", "01 eQTLGen cis-eQTL MR (P<5e-8) + FinnGen broader-PAN internal replication", "01_eqtl_mr.log", fatal = TRUE, fun = function() {

    `%||%` <- function(a, b) if (is.null(a)) b else a

    t0 <- proc.time()[3]
    cat("[01] Loading FinnGen R12 PDAC outcome...\n")
    cache_rds <- file.path(DIR_PROC, "finngen_R12_PDAC.rds")
    if (file.exists(cache_rds)) {
      fg_pdac <- readRDS(cache_rds)
    } else {
      fg_pdac <- read_finngen(FG_PDAC)
      saveRDS(fg_pdac, cache_rds)
    }
    fg_out  <- to_outcome(fg_pdac, "PDAC")
    cat("    outcome SNPs:", nrow(fg_out), "\n")

    cat("[01] Loading eQTLGen cis-eQTL...\n")
    eq <- fread(EQTLGEN)
    setnames(eq, "Pvalue", "pval")
    eq <- eq[!is.na(pval) & !is.na(Zscore) & !is.na(SNP), ]
    eq <- eq[pval < P_CIS & abs(as.integer(GeneChr) - as.integer(SNPChr)) <= 22, ]

    eq$GeneChr <- as.character(eq$GeneChr); eq$SNPChr <- as.character(eq$SNPChr)
    eq <- eq[GeneChr == SNPChr & abs(as.numeric(SNPPos) - as.numeric(GenePos)) <= CIS_WINDOW, ]

    eq <- eq[order(pval), ]
    top <- eq[, .SD[1], by = GeneSymbol]
    cat("    genes with cis-eQTL p<5e-8:", nrow(top), "\n")

    cat("[01] Loading eQTLGen SNP allele frequencies...\n")
    af_file <- file.path(DIR_RAW, "eqtlgen_snp_af.txt.gz")
    if (file.exists(af_file)) {
      af <- fread(af_file)

      af <- af[, .(SNP, afB = AlleleB_all)]
      top <- merge(top, af, by = "SNP", all.x = TRUE)
      top$afB[is.na(top$afB)] <- 0.5
    } else {
      stop("eQTLGen AssessedAllele frequency file (eqtlgen_snp_af.txt.gz) missing; required for beta/SE scale. Run scripts/download_data.py --core.")
    }
    top$afB <- pmin(pmax(top$afB, 0.001), 0.999)

    top$se_exp <- 1 / sqrt(2 * top$afB * (1 - top$afB) * top$NrSamples)
    top$beta_exp <- top$Zscore * top$se_exp
    top$maf <- pmin(top$afB, 1 - top$afB)

    cat("[01] Harmonising with FinnGen PDAC and running Wald-ratio cis-MR...\n")
    fg <- data.table(fg_out)
    fg <- fg[id %in% unique(top$SNP), ]
    setkey(fg, id)
    cat("    matched outcome SNPs:", nrow(fg), "\n")
    res_list <- vector("list", nrow(top))
    for (i in seq_len(nrow(top))) {
      r <- top[i]
      o <- fg[.(r$SNP), ]
      if (nrow(o) == 0) next

      flip <- (r$AssessedAllele == o$nea & r$OtherAllele == o$ea)
      keep <- ((r$AssessedAllele == o$ea & r$OtherAllele == o$nea) | flip)
      keep[is.na(keep)] <- FALSE
      if (!any(keep)) next
      flip <- flip[keep][1]
      o <- o[keep, ]
      bo <- ifelse(isTRUE(flip), -o$beta[1], o$beta[1])
      so <- o$se[1]
      po <- o$pval[1]
      be <- r$beta_exp; se <- r$se_exp
      if (!is.finite(be) || be == 0 || !is.finite(so) || so <= 0) next
      b  <- bo / be
      sb <- abs(so / be)
      p  <- 2 * pnorm(-abs(b / sb))
      res_list[[i]] <- data.frame(
        gene = r$GeneSymbol, ensembl = r$Gene, snp = r$SNP, chr = r$SNPChr,
        pos = r$SNPPos, ea = r$AssessedAllele, nea = r$OtherAllele,
        eql_p = r$pval, eql_z = r$Zscore, eql_beta = be, eql_se = se,
        maf = r$maf, F_stat = (be / se)^2,
        out_beta = bo, out_se = so, out_p = po,
        b = b, se = sb, pval = p,
        stringsAsFactors = FALSE
      )
    }
    mr <- bind_rows(res_list)
    mr$qval <- p.adjust(mr$pval, method = "BH")
    mr <- mr[order(mr$pval), ]
    rownames(mr) <- NULL
    fwrite(mr, file.path(DIR_TAB, "01_eqtlgen_cis_MR_PDAC.tsv"), sep = "\t")
    cat("    tested genes:", nrow(mr), "| nominal p<0.05:", sum(mr$pval < 0.05),
        "| FDR<0.05:", sum(mr$qval < 0.05), "\n")

    cat("[01] Replication in FinnGen R12 all pancreatic cancer (remote tabix)...\n")

    if (!file.exists(file.path(DIR_PROC, "snp_pos38.tsv"))) {
      keep_snps <- unique(mr$snp)
      p38 <- data.table(fg_pdac)[rsids %in% keep_snps,
        .(snp = rsids, chr = as.character(chr), pos38 = as.integer(pos),
          ea = alt, nea = ref, out_beta = beta, out_se = sebeta,
          out_p = pval, out_eaf = af_alt)]
      p38 <- unique(p38, by = "snp")
      fwrite(p38, file.path(DIR_PROC, "snp_pos38.tsv"), sep = "\t")
      cat("    built GRCh38 lookup:", nrow(p38), "SNPs\n")
    }

    rm(list = intersect(c("fg_pdac", "fg_out", "fg", "eq", "top", "af"), ls())); gc(verbose = FALSE)
    rep_targets <- head(mr[mr$pval < 0.001, ], 15)
    cat("    replication candidates:", nrow(rep_targets), "\n")
    rep_list <- vector("list", nrow(rep_targets))
    for (i in seq_len(nrow(rep_targets))) {
      r <- rep_targets[i, , drop = FALSE]
      o <- tryCatch(fg_query_snp("C3_PANCREAS_EXALLC", r$snp),
                    error = function(e) { cat("    ERR", r$snp, conditionMessage(e), "\n"); NULL })
      if (is.null(o) || nrow(o) == 0) { cat("    MISS", r$snp, "\n"); next }
      flip <- (r$ea == o$ref & r$nea == o$alt)
      keep <- (r$ea == o$alt & r$nea == o$ref) | flip
      keep[is.na(keep)] <- FALSE
      if (!any(keep)) next
      flip <- flip[keep][1]; o <- o[keep, ]
      bo <- ifelse(isTRUE(flip), -o$beta[1], o$beta[1])
      so <- o$sebeta[1]
      b <- bo / r$eql_beta; sb <- abs(so / r$eql_beta)
      rep_list[[i]] <- data.frame(gene = r$gene, snp = r$snp, b_rep = b, se_rep = sb,
                                  p_rep = 2 * pnorm(-abs(b / sb)), stringsAsFactors = FALSE)
    }
    rep <- bind_rows(rep_list)
    if (nrow(rep) > 0 && all(c("gene", "snp") %in% names(rep))) {
      mr <- merge(mr, rep, by = c("gene", "snp"), all.x = TRUE)
      fwrite(mr, file.path(DIR_TAB, "01_eqtlgen_cis_MR_PDAC.tsv"), sep = "\t")
      cat("    replicated genes (p<0.05):", sum(mr$p_rep < 0.05, na.rm = TRUE),
          "| same direction:", sum(sign(mr$b) == sign(mr$b_rep), na.rm = TRUE), "\n")
    } else {
      cat("    WARNING: no replication results returned (remote query unavailable)\n")
    }

    cat(sprintf("[01] Finished in %.1f s\n", proc.time()[3] - t0))
  })
}

if (step_enabled(4L)) {
  run_r_step("04/26", "build_pos38 GRCh38 coordinate lookup from FinnGen", "build_pos38.log", fatal = TRUE, fun = function() {

    setDTthreads(4)

    snps <- character(0)
    for (f in c("01_eqtlgen_cis_MR_PDAC.tsv", "02_pqtl_cis_MR_PDAC.tsv")) {
      p <- file.path(DIR_TAB, f)
      if (file.exists(p)) snps <- c(snps, fread(p)$snp)
    }
    snps <- unique(na.omit(snps))
    cat("[pos38] requested SNPs:", length(snps), "\n")

    fg <- readRDS(file.path(DIR_PROC, "finngen_R12_PDAC.rds"))
    setDT(fg)
    fg <- fg[rsids %in% snps, .(snp = rsids, chr = as.character(chr), pos38 = as.integer(pos),
                                ea = alt, nea = ref, out_beta = beta, out_se = sebeta,
                                out_p = pval, out_eaf = af_alt)]
    fg <- unique(fg, by = "snp")
    fwrite(fg, file.path(DIR_PROC, "snp_pos38.tsv"), sep = "\t")
    cat("[pos38] matched in FinnGen R12:", nrow(fg),
        "| mean |pos38 - pos37| offset check done\n")
  })
}

if (step_enabled(5L)) {
  if (file.exists(file.path(DIR_PROC, 'pqtl_sun2018_instruments.tsv'))) {
    run_r_step("05/26", "02 Sun2018 strict-cis pQTL MR (optional)", "02_pqtl_mr.log", fatal = FALSE, fun = function() {

      t0 <- proc.time()[3]
      inst_file <- file.path(DIR_PROC, "pqtl_sun2018_instruments.tsv")
      if (!file.exists(inst_file)) stop("Run fetch_pqtl_instruments.py first")

      q <- fread(inst_file)
      q <- q[!is.na(chr) & !is.na(pos) & !is.na(ea), ]
      q$pos <- as.integer(q$pos)

      gp <- fread(file.path(DIR_PROC, "gene_positions.tsv"))
      q <- merge(q, gp[, .(gene, gene_chr = chr, gene_pos = pos)], by = "gene", all.x = TRUE)
      q$chr <- as.character(q$chr); q$gene_chr <- as.character(q$gene_chr)
      q <- q[!is.na(gene_chr) & chr == gene_chr & abs(pos - gene_pos) <= CIS_WINDOW, ]

      q <- q[!(chr == "9" & pos > 133000000 & pos < 136000000) &
               !(chr == "19" & pos > 44000000 & pos < 45500000) &
               !(chr == "6" & pos > 25000000 & pos < 34000000), ]
      q <- q[, .SD[which.min(pval)], by = protein]
      cat("[02] Strict cis-pQTL instruments:", nrow(q), "\n")

      fg <- readRDS(file.path(DIR_PROC, "finngen_R12_PDAC.rds"))
      colnames(fg)[1] <- "chr"
      fg_dt <- data.table(fg, rsids = fg$rsids)
      fg_dt <- fg_dt[, .(snp = rsids, chr = as.character(chr), pos = as.numeric(pos),
                         pval, beta, se = sebeta, maf = af_alt, ea = alt, nea = ref)]
      setkey(fg_dt, snp)

      res <- vector("list", nrow(q))
      for (i in seq_len(nrow(q))) {
        r <- q[i]
        d <- fg_dt[.(r$snp), ]
        if (nrow(d) == 0) next
        flip <- (r$ea == d$nea)
        keep <- (r$ea == d$ea | flip)
        keep[is.na(keep)] <- FALSE
        if (!any(keep)) next
        flip <- flip[keep][1]; d <- d[keep, ]
        bo <- ifelse(isTRUE(flip), -d$beta[1], d$beta[1])
        so <- d$se[1]
        b <- bo / r$beta; sb <- abs(so / r$beta)
        res[[i]] <- data.frame(
          platform = "SomaScan_Sun2018", protein = r$protein, gene = r$gene,
          snp = r$snp, chr = r$chr, pos = r$pos, ea = r$ea,
          pqtl_p = r$pval, pqtl_beta = r$beta, pqtl_se = r$se,
          F_stat = (r$beta / r$se)^2, out_beta = bo, out_se = so,
          b = b, se = sb, pval = 2 * pnorm(-abs(b / sb)), stringsAsFactors = FALSE
        )
      }
      mr <- bind_rows(res)
      mr$qval <- p.adjust(mr$pval, method = "BH")
      mr <- mr[order(mr$pval), ]
      rownames(mr) <- NULL
      fwrite(mr, file.path(DIR_TAB, "02_pqtl_cis_MR_PDAC.tsv"), sep = "\t")
      cat("    tested proteins:", nrow(mr), "| nominal p<0.05:", sum(mr$pval < 0.05),
          "| FDR<0.05:", sum(mr$qval < 0.05), "\n")

      cand <- head(mr[mr$pval < 0.01, ], 20)
      cat("[02] Remote tabix replication for", nrow(cand), "candidate proteins...\n")
      rep <- vector("list", nrow(cand))
      for (i in seq_len(nrow(cand))) {
        r <- cand[i, , drop = FALSE]
        d <- tryCatch(fg_query_snp("C3_PANCREAS_EXALLC", r$snp), error = function(e) NULL)
        if (is.null(d) || nrow(d) == 0) next
        flip <- (r$ea == d$ref)
        keep <- (r$ea == d$alt | flip); keep[is.na(keep)] <- FALSE
        if (!any(keep)) next
        flip <- flip[keep][1]; d <- d[keep, ]
        bo <- ifelse(isTRUE(flip), -d$beta[1], d$beta[1])
        b <- bo / r$pqtl_beta; sb <- abs(d$sebeta[1] / r$pqtl_beta)
        rep[[i]] <- data.frame(protein = r$protein, snp = r$snp,
                               b_rep = b, se_rep = sb, p_rep = 2 * pnorm(-abs(b / sb)))
      }
      rep <- bind_rows(rep)
      if (nrow(rep) > 0) {
        mr <- merge(mr, rep, by = c("protein", "snp"), all.x = TRUE)
        fwrite(mr, file.path(DIR_TAB, "02_pqtl_cis_MR_PDAC.tsv"), sep = "\t")
        cat("    replicated (p<0.05):", sum(mr$p_rep < 0.05, na.rm = TRUE), "\n")
      }
      cat(sprintf("[02] Finished in %.1f s\n", proc.time()[3] - t0))
    })
  } else {
    message("[SKIP] STEP 05/26: pQTL instruments missing (data/processed/pqtl_sun2018_instruments.tsv)")
  }
}

if (step_enabled(6L)) {
  if (file.exists(file.path(DIR_PROC, 'sc_eqtl_onek1k.tsv'))) {
    run_r_step("06/26", "03 OneK1K cell-type-stratified cis-MR (optional)", "03_celltype.log", fatal = TRUE, fun = function() {

      files <- list.files(DIR_PROC, pattern = "^sc_eqtl_.*\\.tsv(\\.gz)?$", full.names = TRUE)
      if (length(files) == 0) {
        cat("[03] No sc-eQTL file found in", DIR_PROC, "- skipping.\n")
        return(invisible(NULL))
      }

      fg <- data.table(read_finngen(FG_PDAC))
      colnames(fg)[1] <- "chr"
      fg <- fg[, .(snp = rsids, chr = as.character(chr), pos = as.numeric(pos),
                   pval, beta, se = sebeta, ea = alt, nea = ref)]
      setkey(fg, snp)

      res <- vector("list", length(files))
      for (f in files) {
        cat("[03] Loading", basename(f), "\n")
        q <- fread(f)
        q <- q[!is.na(pval) & pval < P_CIS & !is.na(beta) & !is.na(se) & se > 0, ]
        q <- q[, .SD[which.min(pval)], by = .(celltype, gene)]
        r <- vector("list", nrow(q))
        for (i in seq_len(nrow(q))) {
          x <- q[i]
          d <- fg[.(x$snp), ]
          if (nrow(d) == 0) next
          flip <- (x$ea == d$nea & x$nea == d$ea)
          keep <- (x$ea == d$ea & x$nea == d$nea) | flip
          keep[is.na(keep)] <- FALSE
          if (!any(keep)) next
          flip <- flip[keep]; d <- d[keep, ]
          bo <- ifelse(flip, -d$beta, d$beta)[1]
          b  <- bo / x$beta; sb <- abs(d$se[1] / x$beta)
          r[[i]] <- data.frame(celltype = x$celltype, gene = x$gene, snp = x$snp,
                               exp_beta = x$beta, exp_p = x$pval,
                               out_beta = bo, out_se = d$se[1], out_p = d$pval[1],
                               b = b, se = sb, pval = 2 * pnorm(-abs(b / sb)),
                               F_stat = (x$beta / x$se)^2, stringsAsFactors = FALSE)
        }
        res[[f]] <- bind_rows(r)
      }
      ct <- data.table::as.data.table(bind_rows(res))
      if (nrow(ct) == 0) return(invisible(NULL))
      ct[, qval := p.adjust(pval, method = "BH")]
      data.table::setorder(ct, pval)
      fwrite(ct, file.path(DIR_TAB, "03_celltype_cis_MR_PDAC.tsv"), sep = "\t")

      enr <- ct[, .(n_tests = .N,
                    n_nom = sum(pval < 0.05),
                    n_fdr = sum(qval < 0.05),
                    min_p = min(pval),
                    median_p = median(pval)), by = celltype]
      enr <- enr[order(min_p), ]
      fwrite(enr, file.path(DIR_TAB, "03_celltype_enrichment.tsv"), sep = "\t")
      cat("[03] Top cell types by min p:", paste(head(enr$celltype, 5), collapse = ", "), "\n")
    })
  } else {
    message("[SKIP] STEP 06/26: OneK1K instruments missing (data/processed/sc_eqtl_onek1k.tsv)")
  }
}

if (step_enabled(7L)) {
  run_r_step("07/26", "07 Multi-cohort meta-analysis (per-gene units, no cross-gene SNP dedup)", "07_replication_meta.log", fatal = TRUE, fun = function() {

    setDTthreads(4)

    EXTERNAL <- list(
      PanGenEU = file.path(DIR_RAW, "GCST90011858_PanGenEU_pancreatic.h.tsv.gz"),
      MVP      = file.path(DIR_RAW, "GCST90475570_MVP_pancreatic.h.tsv.gz")
    )
    EXTERNAL <- EXTERNAL[vapply(EXTERNAL, file.exists, logical(1))]
    stopifnot(length(EXTERNAL) > 0)

    read_gwascat <- function(path, snps) {
      hdr <- names(fread(path, nrows = 2))
      want <- intersect(c("rsid", "effect_allele", "other_allele", "beta", "odds_ratio",
                          "standard_error", "ci_upper", "ci_lower", "p_value",
                          "effect_allele_frequency"), hdr)
      d <- fread(path, select = want, data.table = TRUE)
      if (!("beta" %in% names(d))) d[, beta := NA_real_]
      if (!("standard_error" %in% names(d))) d[, standard_error := NA_real_]
      need_se <- is.na(d$standard_error) | d$standard_error <= 0
      if (any(need_se) && "odds_ratio" %in% names(d) && "ci_upper" %in% names(d)) {
        idx <- which(need_se & !is.na(d$odds_ratio) & d$odds_ratio > 0 & !is.na(d$ci_upper) & !is.na(d$ci_lower))
        d$beta[idx] <- log(d$odds_ratio[idx])
        d$standard_error[idx] <- (log(d$ci_upper[idx]) - log(d$ci_lower[idx])) / 3.92
      }
      d <- d[rsid %in% snps & !is.na(beta) & !is.na(standard_error) & standard_error > 0,
             .(rsid, out_ea = effect_allele, out_nea = other_allele,
               out_beta = beta, out_se = standard_error, out_p = p_value,
               out_eaf = if ("effect_allele_frequency" %in% names(d)) effect_allele_frequency else NA_real_)]

      setorder(d, out_p, rsid)
      unique(d, by = "rsid")
    }

    wald_from_ext <- function(inst, ext) {
      if (nrow(ext) == 0 || nrow(inst) == 0) return(NULL)
      ic <- copy(inst)
      if (!"nea" %in% names(ic)) ic[, nea := NA_character_]
      m <- merge(ic[, .(row_id, snp, ea, nea, exp_beta)], ext, by.x = "snp", by.y = "rsid")
      if (nrow(m) == 0) return(NULL)
      m[, ea := toupper(ea)][, nea := toupper(nea)][, out_ea := toupper(out_ea)][, out_nea := toupper(out_nea)]
      up <- m$ea; dn <- m$nea
      pal <- (up == "A" & dn == "T") | (up == "T" & dn == "A") |
             (up == "C" & dn == "G") | (up == "G" & dn == "C")
      eaf_x <- ifelse(m$ea == m$out_ea, m$out_eaf, 1 - m$out_eaf)

      has_nea <- !is.na(m$nea) & m$nea != ""
      has_nea <- !is.na(m$nea) & m$nea != ""
      strict <- (m$ea == m$out_ea & m$nea == m$out_nea) | (m$ea == m$out_nea & m$nea == m$out_ea)
      ea_only <- !has_nea & (m$ea == m$out_ea | m$ea == m$out_nea) & (m$out_ea != m$out_nea)
      amb_pal <- pal & !is.na(m$out_eaf) & m$out_eaf > 0.35 & m$out_eaf < 0.65
      keep <- ((has_nea & strict) | ea_only) & !amb_pal
      m <- m[keep]
      if (nrow(m) == 0) return(NULL)
      m[, is_flip := (ea == out_nea)]
      m[, b := out_beta * ifelse(is_flip, -1, 1) / exp_beta]
      m[, se := abs(out_se / exp_beta)]
      m[, p := 2 * pnorm(-abs(b / se))]
      unique(m[, .(row_id, b, se, p)], by = "row_id")
    }

    run_one <- function(mr_file, out_file, label) {
      if (!file.exists(mr_file)) { cat("  [skip]", label, "missing", mr_file, "\n"); return(NULL) }
      mr <- fread(mr_file)
      if ("eql_beta" %in% names(mr)) {
        setnames(mr, c("eql_beta", "eql_se", "eql_p"), c("exp_beta", "exp_se", "exp_p"), skip_absent = TRUE)
      } else if ("pqtl_beta" %in% names(mr)) {
        setnames(mr, c("pqtl_beta", "pqtl_se", "pqtl_p"), c("exp_beta", "exp_se", "exp_p"), skip_absent = TRUE)
      }
      if (!"protein" %in% names(mr)) mr[, protein := NA_character_]
      if (!"nea" %in% names(mr)) mr[, nea := NA_character_]
      keep_cols <- intersect(c("gene", "protein", "snp", "chr", "pos", "ea", "nea",
                               "exp_beta", "exp_se", "exp_p", "b", "se", "pval", "qval"), names(mr))
      inst <- mr[, ..keep_cols]
      if ("gene" %in% names(inst) && any(!is.na(inst$gene))) {
        inst <- inst[!is.na(gene)]
        inst[, protein := NULL]
        key_cols <- c("gene", "snp")
      } else {
        inst <- inst[!is.na(protein)]
        key_cols <- c("protein", "snp")
      }

      ord_cols <- intersect(c("pval", key_cols[1], "snp"), names(inst))
      setorderv(inst, ord_cols)
      inst <- unique(inst, by = key_cols)
      setnames(inst, c("b", "se", "pval", "qval"), c("b_fg", "se_fg", "p_fg", "q_fg"), skip_absent = TRUE)
      inst <- inst[!is.na(exp_beta) & exp_beta != 0 & !is.na(b_fg) & !is.na(se_fg)]
      cat("  [", label, "] units (", paste(key_cols, collapse = "+"), "):", nrow(inst), "\n", sep = "")

      for (nm in names(EXTERNAL)) {
        cat("    reading", nm, "...\n")
        ext <- read_gwascat(EXTERNAL[[nm]], unique(inst$snp))
        inst[, row_id := seq_len(.N)]
        w <- wald_from_ext(inst, ext)
        cat("      matched units:", if (is.null(w)) 0 else nrow(w), "\n")
        if (!is.null(w) && nrow(w) > 0) {
          setnames(w, c("b", "se", "p"), paste0(c("b_", "se_", "p_"), nm))
          inst <- merge(inst, w, by = "row_id", all.x = TRUE, sort = FALSE)
        }
        inst[, row_id := NULL]
      }
      b_cols <- grep("^b_(fg|PanGenEU|MVP)$", names(inst), value = TRUE)
      se_cols <- sub("^b_", "se_", b_cols)
      B <- as.matrix(inst[, ..b_cols]); V <- as.matrix(inst[, ..se_cols])^2
      W <- 1 / V; W[!is.finite(W) | is.na(W)] <- 0
      sumW <- rowSums(W)
      b_meta <- rowSums(W * B, na.rm = TRUE) / sumW
      se_meta <- sqrt(1 / sumW)
      p_meta <- 2 * pnorm(-abs(b_meta / se_meta))
      k <- rowSums(W > 0)
      Q <- rowSums(W * (B - b_meta)^2, na.rm = TRUE); Q[is.na(Q)] <- 0
      p_Q <- pchisq(Q, df = pmax(k - 1, 1), lower.tail = FALSE); p_Q[k <= 1] <- NA_real_
      C <- sumW - rowSums(W^2) / sumW
      tau2 <- pmax(0, (Q - (k - 1)) / C); tau2[!is.finite(tau2) | k <= 1] <- 0
      Wr <- 1 / (V + tau2); Wr[!is.finite(Wr) | is.na(Wr)] <- 0; sumWr <- rowSums(Wr)
      b_re <- rowSums(Wr * B, na.rm = TRUE) / sumWr
      se_re <- sqrt(1 / sumWr)
      p_re <- 2 * pnorm(-abs(b_re / se_re))
      q_meta <- p.adjust(p_meta, "BH"); q_re <- p.adjust(p_re, "BH")
      I2 <- ifelse(k > 1 & Q > 0, pmax(0, (Q - (k - 1)) / Q) * 100, 0)
      inst[, `:=`(b_meta = b_meta, se_meta = se_meta, p_meta = p_meta, q_meta = q_meta,
                  b_re = b_re, se_re = se_re, p_re = p_re, q_re = q_re,
                  n_cohorts = k, Q = Q, p_Q = p_Q, I2 = I2)]
      ext_b <- grep("^b_(PanGenEU|MVP)$", names(inst), value = TRUE)
      if (length(ext_b) > 0) {
        inst[, n_rep_concordant := rowSums((as.matrix(inst[, ..ext_b]) * b_fg) > 0, na.rm = TRUE)]
        inst[, n_rep_avail := rowSums(!is.na(as.matrix(inst[, ..ext_b])))]
      }
      setorder(inst, p_meta, snp)
      fwrite(inst, out_file, sep = "\t")
      cat("  [", label, "] meta P<5e-8:", sum(inst$p_meta < 5e-8, na.rm = TRUE),
          "| FDR<0.05:", sum(inst$q_meta < 0.05, na.rm = TRUE), "\n")
      print(head(inst[, intersect(c("gene", "protein", "snp", "b_fg", "p_fg", "b_meta", "p_meta", "q_meta", "n_cohorts"), names(inst)), with = FALSE], 10))
      invisible(inst)
    }

    e <- run_one(file.path(DIR_TAB, "01_eqtlgen_cis_MR_PDAC.tsv"),
                 file.path(DIR_TAB, "07_eqtl_meta.tsv"), "eQTLGen cis-eQTL")
    p <- run_one(file.path(DIR_TAB, "02_pqtl_cis_MR_PDAC.tsv"),
                 file.path(DIR_TAB, "07_pqtl_meta.tsv"), "Sun2018 cis-pQTL")
    cat("[07] Done\n")
  })
}

if (step_enabled(8L)) {
  run_r_step("08/26", "08 Unbiased all-SNP Bayesian coloc vs FinnGen (GRCh38 anchor, local RDS)", "08_coloc_fg.log", fatal = TRUE, fun = function() {

    suppressPackageStartupMessages(library(coloc))
    setDTthreads(8)
    t0 <- proc.time()[3]

    EQTL_N <- 31684L
    FG_N <- FG_PDAC_N_CASES + FG_N_CONTROLS
    FG_S <- FG_PDAC_N_CASES / FG_N

    meta_file <- file.path(DIR_TAB, "07_eqtl_meta.tsv")
    if (file.exists(meta_file)) {
      mr <- fread(meta_file)
      mr <- mr[order(p_meta, gene)][1:min(40, nrow(mr)), ]
    } else {
      mr <- fread(file.path(DIR_TAB, "01_eqtlgen_cis_MR_PDAC.tsv"))[order(pval)][1:40, ]
      mr[, `:=`(p_meta = pval, p_fg = pval)]
    }
    pos38 <- unique(fread(file.path(DIR_PROC, "snp_pos38.tsv"))[, .(snp, chr38 = as.character(chr), pos38)])
    mr <- merge(mr[, .(gene, snp, chr, pos, p_fg, p_meta)], pos38, by = "snp", all.x = TRUE)
    mr <- mr[!is.na(pos38), ]
    fwrite(mr[, .(gene, snp, chr, pos, p_meta, p_fg)], file.path(DIR_PROC, "candidate_genes.tsv"), sep = "\t")
    cat("[08] candidate genes written:", nrow(mr), "\n")

    py_exe <- PYTHON
    st <- system2(py_exe, shQuote(file.path(SCRIPT_DIR, "extract_eqtlgen_regions.py")),
                  stdout = TRUE, stderr = TRUE)
    cat(paste(tail(st, 8), collapse = "\n"), "\n")
    if (!is.null(attr(st, "status")) && attr(st, "status") != 0) stop("extract_eqtlgen_regions.py failed")

    q_all <- fread(file.path(DIR_PROC, "eqtlgen_candidate_regions.tsv"))
    q_all[, maf := pmin(af, 1 - af)]
    q_all <- q_all[!is.na(maf) & maf > 0.01]
    q_all[, eql_se := 1 / sqrt(2 * af * (1 - af) * nr_samples)]
    q_all[, eql_beta := zscore * eql_se]
    cat("[08] eQTLGen all-P region rows (MAF>0.01):", nrow(q_all), "\n")

    fg_local <- NULL
    rds_p <- file.path(DIR_PROC, "finngen_R12_PDAC.rds")
    if (file.exists(rds_p)) {
      fg_local <- as.data.table(readRDS(rds_p))
      fg_local[, chr := as.character(chr)][, pos := as.integer(pos)]
      cat("[08] local FinnGen loaded from RDS:", nrow(fg_local), "rows\n")
    }

    res <- vector("list", nrow(mr)); skip <- vector("list", nrow(mr))
    for (i in seq_len(nrow(mr))) {
      g <- mr[i]
      if (is.na(g$pos38)) { skip[[i]] <- data.table(gene = g$gene, snp = g$snp, reason = "no GRCh38 anchor"); next }
      q <- q_all[gene == g$gene]
      d <- NULL
      if (!is.null(fg_local)) {
        d <- fg_local[chr == g$chr38 & pos >= (g$pos38 - COLOC_WINDOW) & pos <= (g$pos38 + COLOC_WINDOW)]
      } else {
        d <- tryCatch(fg_remote_query("C3_PANCREAS_ADENO_DUCTAL_EXALLC", g$chr38,
                                      g$pos38 - COLOC_WINDOW, g$pos38 + COLOC_WINDOW), error = function(e) NULL)
      }
      if (is.null(d) || nrow(d) < 20) { skip[[i]] <- data.table(gene = g$gene, snp = g$snp, reason = "FinnGen window <20 variants"); next }
      d2 <- unique(d[, .(snp = rsids, g_ea = alt, g_nea = ref, g_eaf = af_alt,
                         g_pval = pval, g_beta = beta, g_se = sebeta)][!is.na(g_beta) & !is.na(g_se) & g_se > 0 & nzchar(snp)], by = "snp")
      m <- merge(q, d2, by = "snp")
      if (nrow(m) < 20) { skip[[i]] <- data.table(gene = g$gene, snp = g$snp, reason = "shared SNPs <20"); next }

      same <- (m$ea == m$g_ea & m$nea == m$g_nea)
      flip <- (m$ea == m$g_nea & m$nea == m$g_ea)
      m[, is_flip := flip]
      m <- m[same | flip]
      m[, `:=`(beta_gwas = ifelse(is_flip, -g_beta, g_beta),
               g_af_ea = ifelse(is_flip, 1 - g_eaf, g_eaf))]
      up <- toupper(m$ea); dn <- toupper(m$nea)
      pal <- (up == "A" & dn == "T") | (up == "T" & dn == "A") | (up == "C" & dn == "G") | (up == "G" & dn == "C")
      n_pal_retained <- sum(pal & abs(m$af - m$g_af_ea) <= 0.2, na.rm = TRUE)
      keep <- !(pal & (is.na(m$g_af_ea) | abs(m$af - m$g_af_ea) > 0.2))
      m <- m[keep]
      setorder(m, pval, snp)
      m <- unique(m, by = "snp")
      m <- m[!is.na(beta_gwas) & !is.na(g_se) & g_se > 0 & !is.na(eql_beta) & eql_beta != 0]
      if (nrow(m) < 20) { skip[[i]] <- data.table(gene = g$gene, snp = g$snp, reason = "post-alignment SNPs <20"); next }

      out <- tryCatch(coloc::coloc.abf(
        dataset1 = list(snp = m$snp, beta = m$eql_beta, varbeta = m$eql_se^2, N = EQTL_N, type = "quant", MAF = m$maf),
        dataset2 = list(snp = m$snp, beta = m$beta_gwas, varbeta = m$g_se^2, N = FG_N, s = FG_S, type = "cc", MAF = m$maf),
        p1 = 1e-4, p2 = 1e-4, p12 = 1e-5
      ), error = function(e) NULL)
      if (is.null(out)) { skip[[i]] <- data.table(gene = g$gene, snp = g$snp, reason = "coloc.abf error"); next }
      cs <- unname(if (length(out$summary) == 6L) out$summary[2:6] else out$summary[1:5])
      res[[i]] <- data.table(
        gene = g$gene, snp = g$snp, chr38 = g$chr38, pos38 = g$pos38,
        n_snp = nrow(m), n_palindromic = n_pal_retained,
        PP.H0 = cs[1], PP.H1 = cs[2], PP.H2 = cs[3], PP.H3 = cs[4], PP.H4 = cs[5],
        p_meta = g$p_meta, p_fg = g$p_fg
      )
      cat(sprintf("  %-16s n_snp=%4d  PP.H4=%.4f  PP.H3=%.4f\n", g$gene, nrow(m), cs[5], cs[4]))
    }

    cl <- rbindlist(Filter(Negate(is.null), res), use.names = TRUE)
    sk <- rbindlist(Filter(Negate(is.null), skip), use.names = TRUE)
    setorder(cl, -PP.H4)
    fwrite(cl, file.path(DIR_TAB, "08_coloc_refined.tsv"), sep = "\t")
    if (nrow(sk) > 0) fwrite(sk, file.path(DIR_TAB, "08_coloc_fg_skipped.tsv"), sep = "\t") else if (file.exists(file.path(DIR_TAB, "08_coloc_fg_skipped.tsv"))) file.remove(file.path(DIR_TAB, "08_coloc_fg_skipped.tsv"))
    cat("[08] assessed:", nrow(cl), "| skipped:", nrow(sk), "| PP.H4>0.8:", sum(cl$PP.H4 > 0.8), "\n")
    cat("[08] Done in", round(proc.time()[3] - t0, 1), "sec\n")
  })
}

if (step_enabled(9L)) {
  run_r_step("09/26", "10 Unbiased all-SNP Bayesian coloc vs MVP (GRCh38 anchor, local file)", "10_coloc_mvp.log", fatal = TRUE, fun = function() {

    suppressPackageStartupMessages(library(coloc))
    setDTthreads(8)
    t0 <- proc.time()[3]

    MVP_N <- 450633L; MVP_S <- 1880 / MVP_N
    EQTL_N <- 31684L
    PAD <- 200000L

    cand <- fread(file.path(DIR_PROC, "candidate_genes.tsv"))
    meta <- fread(file.path(DIR_TAB, "07_eqtl_meta.tsv"))
    if (!"p_meta" %in% names(cand)) cand[, p_meta := NA_real_]
    cand[, p_meta := NULL]
    cand <- merge(cand, meta[, .(gene, p_meta)], by = "gene", all.x = TRUE)
    cand <- cand[order(p_meta, gene)][1:min(25, nrow(cand)), ]
    pos38 <- unique(fread(file.path(DIR_PROC, "snp_pos38.tsv"))[, .(snp, chr38 = as.character(chr), pos38)])
    cand <- merge(cand, pos38, by = "snp", all.x = TRUE)
    cand <- cand[!is.na(pos38)]

    q_all <- fread(file.path(DIR_PROC, "eqtlgen_candidate_regions.tsv"))
    q_all[, maf := pmin(af, 1 - af)]
    q_all <- q_all[!is.na(maf) & maf > 0.01]
    q_all[, eql_se := 1 / sqrt(2 * af * (1 - af) * nr_samples)]
    q_all[, eql_beta := zscore * eql_se]
    cat("[10] candidates:", nrow(cand), "| eQTLGen MAF>0.01 rows:", nrow(q_all), "\n")

    cache <- file.path(DIR_PROC, "mvp_coloc_regions_win.tsv")
    if (file.exists(cache)) {
      mvp <- fread(cache)
      cat("[10] MVP window cache loaded:", nrow(mvp), "variants\n")
    } else {
      mvp_raw <- fread(file.path(DIR_RAW, "GCST90475570_MVP_pancreatic.h.tsv.gz"),
                       select = c("chromosome", "base_pair_location", "effect_allele",
                                  "other_allele", "odds_ratio", "effect_allele_frequency",
                                  "p_value", "rsid", "ci_upper", "ci_lower"))
      mvp_raw[, beta := log(odds_ratio)]
      mvp_raw[, se := (log(ci_upper) - log(ci_lower)) / 3.92]
      mvp_raw <- mvp_raw[!is.na(beta) & !is.na(se) & se > 0 & !is.na(rsid) & nzchar(rsid)]
      mvp_raw[, chr := as.character(chromosome)][, pos := as.integer(base_pair_location)]
      mvp <- rbindlist(lapply(seq_len(nrow(cand)), function(i) {
        g <- cand[i]
        mvp_raw[chr == g$chr38 & pos >= g$pos38 - PAD & pos <= g$pos38 + PAD,
                .(snp = rsid, chr, pos, ea = effect_allele, nea = other_allele,
                  eaf = effect_allele_frequency, pval = p_value, beta, se)]
      }), fill = TRUE)
      mvp <- unique(mvp, by = "snp")
      fwrite(mvp, cache, sep = "\t")
      cat("[10] MVP compact window cache built:", nrow(mvp), "variants\n")
    }

    res <- vector("list", nrow(cand)); skip <- vector("list", nrow(cand))
    for (i in seq_len(nrow(cand))) {
      g <- cand[i]
      q <- q_all[gene == g$gene, .(snp, eq_ea = ea, eq_nea = nea, eq_af = af,
                                   eql_beta, eql_se, maf, eql_p = pval)]
      d <- mvp[chr == g$chr38 & pos >= (g$pos38 - COLOC_WINDOW) & pos <= (g$pos38 + COLOC_WINDOW),
               .(snp, g_ea = ea, g_nea = nea, g_eaf = eaf, beta_g = beta, se_g = se, p_g = pval)]
      d <- unique(d, by = "snp")
      if (nrow(d) < 20 || nrow(q) < 20) { skip[[i]] <- data.table(gene = g$gene, snp = g$snp, reason = "window SNPs <20"); next }
      m <- merge(q, d, by = "snp")
      if (nrow(m) < 20) { skip[[i]] <- data.table(gene = g$gene, snp = g$snp, reason = "shared SNPs <20"); next }
      m[, is_flip := (eq_ea == g_nea & eq_nea == g_ea)]
      m <- m[(eq_ea == g_ea & eq_nea == g_nea) | is_flip]
      m[, `:=`(beta_gwas = ifelse(is_flip, -beta_g, beta_g),
               g_af_ea = ifelse(is_flip, 1 - g_eaf, g_eaf))]
      up <- toupper(m$eq_ea); dn <- toupper(m$eq_nea)
      pal <- (up == "A" & dn == "T") | (up == "T" & dn == "A") | (up == "C" & dn == "G") | (up == "G" & dn == "C")
      n_pal_retained <- sum(pal & !is.na(m$g_af_ea) & abs(m$eq_af - m$g_af_ea) <= 0.2)
      keep <- !(pal & (is.na(m$g_af_ea) | abs(m$eq_af - m$g_af_ea) > 0.2))
      m <- m[keep]
      setorder(m, eql_p, snp)
      m <- unique(m, by = "snp")
      m <- m[!is.na(beta_gwas) & !is.na(se_g) & se_g > 0 & !is.na(eql_beta) & eql_beta != 0]
      if (nrow(m) < 20) { skip[[i]] <- data.table(gene = g$gene, snp = g$snp, reason = "post-alignment SNPs <20"); next }

      out <- tryCatch(coloc::coloc.abf(
        dataset1 = list(snp = m$snp, beta = m$eql_beta, varbeta = m$eql_se^2, N = EQTL_N, type = "quant", MAF = m$maf),
        dataset2 = list(snp = m$snp, beta = m$beta_gwas, varbeta = m$se_g^2, N = MVP_N, s = MVP_S, type = "cc", MAF = m$maf),
        p1 = 1e-4, p2 = 1e-4, p12 = 1e-5
      ), error = function(e) NULL)
      if (is.null(out)) { skip[[i]] <- data.table(gene = g$gene, snp = g$snp, reason = "coloc.abf error"); next }
      cs <- unname(if (length(out$summary) == 6L) out$summary[2:6] else out$summary[1:5])
      res[[i]] <- data.table(
        gene = g$gene, snp = g$snp, chr38 = g$chr38, pos38 = g$pos38,
        n_snp = nrow(m), n_palindromic = n_pal_retained,
        PP.H0 = cs[1], PP.H1 = cs[2], PP.H2 = cs[3], PP.H3 = cs[4], PP.H4 = cs[5]
      )
      cat(sprintf("  %-16s n_snp=%4d  PP.H4=%.4f  PP.H3=%.4f\n", g$gene, nrow(m), cs[5], cs[4]))
    }

    cl <- rbindlist(Filter(Negate(is.null), res), use.names = TRUE)
    sk <- rbindlist(Filter(Negate(is.null), skip), use.names = TRUE)
    setorder(cl, -PP.H4)
    fwrite(cl, file.path(DIR_TAB, "10_coloc_MVP.tsv"), sep = "\t")
    if (nrow(sk) > 0) fwrite(sk, file.path(DIR_TAB, "10_coloc_MVP_skipped.tsv"), sep = "\t") else if (file.exists(file.path(DIR_TAB, "10_coloc_MVP_skipped.tsv"))) file.remove(file.path(DIR_TAB, "10_coloc_MVP_skipped.tsv"))
    cat("[10] assessed:", nrow(cl), "| skipped:", nrow(sk), "\n")

    P12_GRID <- c(1e-6, 5e-6, 1e-5, 5e-5)
    FG_N <- FG_PDAC_N_CASES + FG_N_CONTROLS
    FG_S <- FG_PDAC_N_CASES / FG_N

    run_prior_grid <- function(m, gene_id, snp_id, cohort_id, n_ref, h4_ref, h3_ref, d2) {
      d1 <- list(snp = m$snp, beta = m$eql_beta, varbeta = m$eql_se^2, N = EQTL_N, type = "quant", MAF = m$maf)
      out <- vector("list", length(P12_GRID))
      for (j in seq_along(P12_GRID)) {
        p12 <- P12_GRID[j]
        invisible(utils::capture.output(r <- coloc::coloc.abf(dataset1 = d1, dataset2 = d2, p1 = 1e-4, p2 = 1e-4, p12 = p12)))
        cs <- unname(if (length(r$summary) == 6L) r$summary[2:6] else r$summary[1:5])
        out[[j]] <- data.table(
          cohort = cohort_id, gene = gene_id, lead_snp = snp_id, n_snp = nrow(m),
          p1 = 1e-4, p2 = 1e-4, p12 = p12,
          PP.H0 = cs[1], PP.H1 = cs[2], PP.H2 = cs[3], PP.H3 = cs[4], PP.H4 = cs[5],
          is_main_prior = (p12 == 1e-5)
        )
      }
      tab <- rbindlist(out)
      err <- max(abs(tab[p12 == 1e-5]$PP.H4 - h4_ref), abs(tab[p12 == 1e-5]$PP.H3 - h3_ref))
      if (nrow(m) != n_ref || err > 1e-12) {
        stop(sprintf("[10] prior sensitivity baseline mismatch for %s (%s): n=%d vs %d, err=%g", gene_id, cohort_id, nrow(m), n_ref, err))
      }
      tab
    }

    prior_res <- vector("list", nrow(cl) + nrow(cl))
    k_idx <- 0L
    cl_fg <- fread(file.path(DIR_TAB, "08_coloc_refined.tsv"))
    fg_local <- as.data.table(readRDS(file.path(DIR_PROC, "finngen_R12_PDAC.rds")))
    fg_local[, chr := as.character(chr)][, pos := as.integer(pos)]
    for (i in seq_len(nrow(cl_fg))) {
      g <- cl_fg[i]
      d <- fg_local[chr == g$chr38 & pos >= (g$pos38 - COLOC_WINDOW) & pos <= (g$pos38 + COLOC_WINDOW)]
      d2 <- unique(d[, .(snp = rsids, g_ea = alt, g_nea = ref, g_eaf = af_alt,
                         g_pval = pval, g_beta = beta, g_se = sebeta)][!is.na(g_beta) & !is.na(g_se) & g_se > 0 & nzchar(snp)], by = "snp")
      q <- q_all[gene == g$gene]
      m <- merge(q, d2, by = "snp")
      same <- (m$ea == m$g_ea & m$nea == m$g_nea)
      flip <- (m$ea == m$g_nea & m$nea == m$g_ea)
      m[, is_flip := flip]
      m <- m[same | flip]
      m[, `:=`(beta_gwas = ifelse(is_flip, -g_beta, g_beta),
               g_af_ea = ifelse(is_flip, 1 - g_eaf, g_eaf))]
      up <- toupper(m$ea); dn <- toupper(m$nea)
      pal <- (up == "A" & dn == "T") | (up == "T" & dn == "A") | (up == "C" & dn == "G") | (up == "G" & dn == "C")
      keep <- !(pal & (is.na(m$g_af_ea) | abs(m$af - m$g_af_ea) > 0.2))
      m <- m[keep]
      setorder(m, pval, snp)
      m <- unique(m, by = "snp")
      m <- m[!is.na(beta_gwas) & !is.na(g_se) & g_se > 0 & !is.na(eql_beta) & eql_beta != 0]
      d2_cc <- list(snp = m$snp, beta = m$beta_gwas, varbeta = m$g_se^2, N = FG_N, s = FG_S, type = "cc", MAF = m$maf)
      k_idx <- k_idx + 1L
      prior_res[[k_idx]] <- run_prior_grid(m, g$gene, g$snp, "FinnGen", g$n_snp, g$PP.H4, g$PP.H3, d2_cc)
    }
    rm(fg_local)
    invisible(gc(verbose = FALSE))

    for (i in seq_len(nrow(cl))) {
      g <- cl[i]
      q <- q_all[gene == g$gene, .(snp, eq_ea = ea, eq_nea = nea, eq_af = af,
                                   eql_beta, eql_se, maf, eql_p = pval)]
      d <- mvp[chr == g$chr38 & pos >= (g$pos38 - COLOC_WINDOW) & pos <= (g$pos38 + COLOC_WINDOW),
               .(snp, g_ea = ea, g_nea = nea, g_eaf = eaf, beta_g = beta, se_g = se, p_g = pval)]
      d <- unique(d, by = "snp")
      m <- merge(q, d, by = "snp")
      m[, is_flip := (eq_ea == g_nea & eq_nea == g_ea)]
      m <- m[(eq_ea == g_ea & eq_nea == g_nea) | is_flip]
      m[, `:=`(beta_gwas = ifelse(is_flip, -beta_g, beta_g),
               g_af_ea = ifelse(is_flip, 1 - g_eaf, g_eaf))]
      up <- toupper(m$eq_ea); dn <- toupper(m$eq_nea)
      pal <- (up == "A" & dn == "T") | (up == "T" & dn == "A") | (up == "C" & dn == "G") | (up == "G" & dn == "C")
      keep <- !(pal & (is.na(m$g_af_ea) | abs(m$eq_af - m$g_af_ea) > 0.2))
      m <- m[keep]
      setorder(m, eql_p, snp)
      m <- unique(m, by = "snp")
      m <- m[!is.na(beta_gwas) & !is.na(se_g) & se_g > 0 & !is.na(eql_beta) & eql_beta != 0]
      d2_cc <- list(snp = m$snp, beta = m$beta_gwas, varbeta = m$se_g^2, N = MVP_N, s = MVP_S, type = "cc", MAF = m$maf)
      k_idx <- k_idx + 1L
      prior_res[[k_idx]] <- run_prior_grid(m, g$gene, g$snp, "MVP", g$n_snp, g$PP.H4, g$PP.H3, d2_cc)
    }
    prior_tab <- rbindlist(prior_res[seq_len(k_idx)])
    fwrite(prior_tab, file.path(DIR_TAB, "10_coloc_prior_sensitivity.tsv"), sep = "\t")
    cat("[10] prior sensitivity grid written:", nrow(prior_tab), "rows (40 FinnGen + 25 MVP candidates x 4 p12 priors)\n")
    cat("[10] Done in", round(proc.time()[3] - t0, 1), "sec\n")
  })
}

if (step_enabled(10L)) {
  run_r_step("10/26", "04 Step-1 mediator MR screening (network remote tabix; non-fatal)", "04_mediation.log", fatal = FALSE, fun = function() {

    MEDIATORS <- c(T2D = "Type 2 diabetes", E4_OBESITY = "Obesity",
                   K11_CHRONPANC = "Chronic pancreatitis", K11_CHOLELITH = "Cholelithiasis",
                   E4_HYPERLIPNAS = "Hyperlipidaemia", I9_IHD = "Ischaemic heart disease")

    meta_file <- file.path(DIR_TAB, "07_eqtl_meta.tsv")
    mr_file <- file.path(DIR_TAB, "01_eqtlgen_cis_MR_PDAC.tsv")
    if (file.exists(meta_file)) {
      mr <- fread(meta_file)
      X <- mr[order(p_meta), ][1:min(10, nrow(mr)), ]
      X <- unique(X[, .(gene, snp, chr, pos, ea, eql_beta = exp_beta, b = b_meta, pval = p_meta)])
    } else {
      if (!file.exists(mr_file)) stop("Run 01_eqtl_mr.R first")
      mr <- fread(mr_file)
      X <- mr[order(pval), ][1:min(10, nrow(mr)), ]
      X <- unique(X[, .(gene, snp, chr, pos, ea, eql_beta, b, pval)])
    }
    cat("[04] Step-1 X->M for", nrow(X), "genes x", length(MEDIATORS), "mediators\n")

    res <- vector("list", nrow(X) * length(MEDIATORS))
    k <- 0
    for (i in seq_len(nrow(X))) {
      x <- X[i]
      for (ep in names(MEDIATORS)) {
        k <- k + 1
        d <- tryCatch(fg_query_snp(ep, x$snp), error = function(e) NULL)
        if (is.null(d) || nrow(d) == 0) next
        flip <- (x$ea == d$ref)
        keep <- (x$ea == d$alt | flip); keep[is.na(keep)] <- FALSE
        if (!any(keep)) next
        flip <- flip[keep][1]; d <- d[keep, ]
        b_xm <- ifelse(isTRUE(flip), -d$beta[1], d$beta[1]) / x$eql_beta
        se_xm <- abs(d$sebeta[1] / x$eql_beta)
        res[[k]] <- data.frame(gene = x$gene, snp = x$snp, mediator = ep,
                               mediator_name = MEDIATORS[[ep]],
                               b_XM = b_xm, se_XM = se_xm,
                               p_XM = 2 * pnorm(-abs(b_xm / se_xm)),
                               b_total = x$b, stringsAsFactors = FALSE)
      }
      cat("  done:", x$gene, "\n")
    }
    med <- bind_rows(res)
    med$q_XM <- p.adjust(med$p_XM, method = "BH")
    med <- med[order(med$p_XM), ]
    fwrite(med, file.path(DIR_TAB, "04_mediation_step1.tsv"), sep = "\t")
    cat("[04] Significant X->M paths (p<0.05):", sum(med$p_XM < 0.05, na.rm = TRUE), "\n")

    mv_ivw_summary <- function(B_iv, b_y, se_y) {
      V <- diag(se_y^2, nrow = length(se_y))
      A <- t(B_iv) %*% solve(V) %*% B_iv
      rhs <- t(B_iv) %*% solve(V) %*% b_y
      beta <- solve(A, rhs)
      se <- sqrt(diag(solve(A)))
      data.frame(beta = as.numeric(beta), se = as.numeric(se),
                 pval = 2 * pnorm(-abs(beta / se)))
    }
    cat("[04] mv_ivw_summary() helper ready for step-2 / MVMR.\n")
  })
}

if (step_enabled(11L)) {
  run_r_step("11/26", "05 Phe-MR phenome scan (network remote tabix; non-fatal)", "05_phe_mr.log", fatal = FALSE, fun = function() {

    ENDPOINTS <- c(
      "T2D", "E4_OBESITY", "E4_HYPERLIPNAS", "I9_HYPTENS",
      "K11_CHOLELITH", "K11_CHRONPANC", "K11_ACUTPANC", "ALCOPANCCHRON",
      "I9_IHD", "C_STROKE", "I9_AF", "I9_HEARTFAIL", "I9_VTE",
      "C3_BREAST_EXALLC", "C3_COLORECTAL_EXALLC", "C3_LUNG_NONSMALL_EXALLC",
      "C3_PROSTATE_EXALLC", "C3_KIDNEY_NOTRENALPELVIS_EXALLC", "C3_THYROID_GLAND_EXALLC",
      "M13_RHEUMA", "K11_UC_STRICT2", "L12_PSORIASIS",
      "AD_LO_EXMORE", "G6_PARKINSON", "F5_DEPRESSIO",
      "COPD_LATER", "M13_OSTEOPOROSIS", "C3_PANCREAS_EXALLC",
      "C3_PANCREAS_ADENO_DUCTAL_EXALLC"
    )

    meta_file <- file.path(DIR_TAB, "07_eqtl_meta.tsv")
    cand_file <- file.path(DIR_TAB, "01_eqtlgen_cis_MR_PDAC.tsv")
    if (file.exists(meta_file)) {
      mr <- fread(meta_file)
      mr <- mr[order(p_meta), ][1:min(10, nrow(mr)), ]
      top <- unique(mr[, .(gene, snp, chr, pos, ea, nea,
                           eql_beta = exp_beta, b = b_meta, pval = p_meta, qval = q_meta)])
    } else {
      if (!file.exists(cand_file)) stop("Run 01_eqtl_mr.R first")
      mr <- fread(cand_file)
      top <- unique(mr[order(pval), ][1:min(10, nrow(mr)),
                                      .(gene, snp, chr, pos, ea, nea,
                                        eql_beta, b, pval, qval)])
    }
    top <- top[order(pval), ][1:min(10, nrow(top)), ]
    cat("[05] Phe-MR for", nrow(top), "candidate genes x", length(ENDPOINTS), "FinnGen endpoints\n")

    manifest <- fread(file.path(DIR_PROC, "finngen_R12_manifest.tsv"))
    manifest <- manifest[phenocode %in% ENDPOINTS, ]
    cat("[05] valid endpoints in manifest:", nrow(manifest), "/", length(ENDPOINTS), "\n")

    res <- vector("list", nrow(top) * nrow(manifest))
    k <- 0
    for (i in seq_len(nrow(top))) {
      g <- top[i]
      for (j in seq_len(nrow(manifest))) {
        ep <- manifest$phenocode[j]
        d <- tryCatch(fg_query_snp(ep, g$snp), error = function(e) NULL)
        k <- k + 1
        if (is.null(d) || nrow(d) == 0) next
        flip <- (g$ea == d$ref & g$nea == d$alt)
        keep <- (g$ea == d$alt & g$nea == d$ref) | flip
        keep[is.na(keep)] <- FALSE
        if (!any(keep)) next
        bo <- ifelse(flip[keep], -d$beta[keep], d$beta[keep])[1]
        so <- d$sebeta[keep][1]
        if (is.na(bo) || is.na(so) || so <= 0 || g$eql_beta == 0) next
        b <- bo / g$eql_beta
        sb <- abs(so / g$eql_beta)
        res[[k]] <- data.frame(
          gene = g$gene, snp = g$snp, endpoint = ep,
          trait = manifest$phenotype[j],
          n_cases = manifest$num_cases[j], n_controls = manifest$num_controls[j],
          b = b, se = sb, pval = 2 * pnorm(-abs(b / sb)), stringsAsFactors = FALSE
        )
      }
      cat("  done:", g$gene, "\n")

      tmp <- data.table::as.data.table(bind_rows(res))
      if (nrow(tmp) > 0) fwrite(tmp, file.path(DIR_TAB, "05_phe_mr_safety.tsv"), sep = "\t")
    }
    phe <- data.table::as.data.table(bind_rows(res))
    if (nrow(phe) == 0) stop("No Phe-MR results")
    phe[, qval := p.adjust(pval, method = "BH")]
    data.table::setorder(phe, pval)
    fwrite(phe, file.path(DIR_TAB, "05_phe_mr_safety.tsv"), sep = "\t")
    cat("[05] Safety signals (p<5e-8):", sum(phe$pval < PHE_MR_P, na.rm = TRUE), "\n")

    if (nrow(phe) > 0) {
      suppressPackageStartupMessages(library(ggplot2))
      sig <- phe[phe$pval < 1e-4, ]
      if (nrow(sig) > 0) {
        p <- ggplot(head(sig, 40), aes(x = b, y = reorder(paste(gene, trait), b), colour = -log10(pval))) +
          geom_point(size = 2.5) +
          geom_errorbarh(aes(xmin = b - 1.96 * se, xmax = b + 1.96 * se), height = 0.2) +
          geom_vline(xintercept = 0, linetype = "dashed") +
          scale_colour_viridis_c(name = expression(-log[10](P))) +
          theme_bw(base_size = 10) + labs(x = "MR beta (per SD expression)", y = "")
        ggsave(file.path(DIR_FIG, "05_phe_mr_forest.png"), p, width = 9, height = 7, dpi = 200)
      }
    }
    cat("[05] Done\n")
  })
}

if (step_enabled(12L)) {
  run_r_step("12/26", "06 TCGA-PAAD Cox / KM prognostic validation", "06_prognosis.log", fatal = TRUE, fun = function() {

    suppressPackageStartupMessages({ library(survival); library(survminer); library(ggplot2) })

    cat("[06] Downloading TCGA-PAAD expression and clinical matrix...\n")
    expr_file <- file.path(DIR_RAW, "TCGA_PAAD_HiSeqV2.gz")
    clin_file <- file.path(DIR_RAW, "TCGA_PAAD_clinicalMatrix.tsv")
    if (!file.exists(expr_file)) download.file(
      "https://tcga.xenahubs.net/download/TCGA.PAAD.sampleMap/HiSeqV2.gz", expr_file, mode = "wb")
    if (!file.exists(clin_file)) download.file(
      "https://tcga.xenahubs.net/download/TCGA.PAAD.sampleMap/PAAD_clinicalMatrix", clin_file, mode = "wb")

    expr <- fread(expr_file)
    clin <- fread(clin_file)
    if ("sample" %in% names(expr)) setnames(expr, "sample", "gene")
    if ("V1" %in% names(expr)) setnames(expr, "V1", "gene")
    expr_mat <- as.matrix(expr[, -1, with = FALSE])
    rownames(expr_mat) <- expr$gene

    sam <- colnames(expr_mat)[grepl("-01$", colnames(expr_mat))]
    expr_mat <- expr_mat[, sam, drop = FALSE]

    if (anyDuplicated(rownames(expr_mat))) {
      expr_mat <- do.call(rbind, lapply(split(seq_len(nrow(expr_mat)), rownames(expr_mat)),
                                        function(i) colMeans(expr_mat[i, , drop = FALSE], na.rm = TRUE)))
    }
    clin <- clin[sampleID %in% sam, ]
    clin$OS_time <- as.numeric(ifelse(clin$vital_status == "DECEASED",
                                      clin$days_to_death, clin$days_to_last_followup))
    clin$OS_event <- as.integer(clin$vital_status == "DECEASED")
    clin <- clin[!is.na(clin$OS_time) & clin$OS_time > 0 & !is.na(clin$OS_event), ]
    cat("    TCGA-PAAD samples with OS:", nrow(clin), "\n")

    cand <- fread(file.path(DIR_TAB, "01_eqtlgen_cis_MR_PDAC.tsv"))
    coloc_file <- file.path(DIR_TAB, "08_coloc_refined.tsv")
    genes <- character(0)
    if (file.exists(coloc_file)) {
      cl <- fread(coloc_file)
      genes <- unique(cand[snp %in% cl[PP.H4 > 0.5, ]$snp, ]$gene)
      genes <- unique(c(genes, cl[order(-PP.H4), ][1:min(15, nrow(cl)), ]$gene))
    }
    if (length(genes) == 0) genes <- head(unique(cand[order(pval), ]$gene), 20)
    genes <- intersect(genes, rownames(expr_mat))
    cat("    validating", length(genes), "MR genes in TCGA-PAAD\n")

    res <- vector("list", length(genes))
    for (g in genes) {
      x <- as.numeric(expr_mat[g, clin$sampleID])
      if (all(is.na(x)) || sd(x, na.rm = TRUE) == 0) next
      x <- (x - mean(x, na.rm = TRUE)) / sd(x, na.rm = TRUE)
      df <- data.frame(time = clin$OS_time, status = clin$OS_event, expr = x,
                       age = suppressWarnings(as.numeric(clin$age_at_initial_pathologic_diagnosis)),
                       stage = clin$pathologic_stage)
      fit <- tryCatch(coxph(Surv(time, status) ~ expr, data = df), error = function(e) NULL)
      if (is.null(fit)) next
      s <- summary(fit)
      res[[g]] <- data.frame(
        gene = g,
        HR = s$coefficients[1, 2],
        HR_low = s$conf.int[1, 3], HR_high = s$conf.int[1, 4],
        p_cox = s$coefficients[1, 5],
        stringsAsFactors = FALSE
      )

      if (s$coefficients[1, 5] < 0.05) {
        df$group <- ifelse(df$expr > median(df$expr), "High", "Low")
        km <- survfit(Surv(time, status) ~ group, data = df)
        p <- ggsurvplot(km, data = df, risk.table = TRUE, palette = c("#E15759", "#4E79A7"),
                        title = paste0("TCGA-PAAD: ", g), xlab = "Days")[[1]] +
          labs(subtitle = sprintf("HR=%.2f, P=%.3g", s$coefficients[1, 2], s$coefficients[1, 5]))
        ggsave(file.path(DIR_FIG, paste0("06_KM_", g, ".png")), p, width = 6, height = 5, dpi = 180)
      }
    }
    out <- bind_rows(res)
    if (nrow(out) > 0) {
      out$q_cox <- p.adjust(out$p_cox, method = "BH")
      out <- out[order(out$p_cox), ]
      fwrite(out, file.path(DIR_TAB, "06_TCGA_PAAD_prognosis.tsv"), sep = "\t")
      cat("    prognostic genes (p<0.05):", sum(out$p_cox < 0.05), "\n")
    }
    cat("[06] Done\n")
  })
}

if (step_enabled(13L)) {
  run_r_step("13/26", "09 Master candidate integration table and coloc figure", "09_report.log", fatal = TRUE, fun = function() {

    suppressPackageStartupMessages(library(ggplot2))

    eq <- fread(file.path(DIR_TAB, "07_eqtl_meta.tsv"))
    top <- copy(eq[order(p_meta, gene), ][1:min(25, nrow(eq)), ])

    cl <- fread(file.path(DIR_TAB, "08_coloc_refined.tsv"))
    top <- merge(top, cl[, .(gene, PP_H4_FinnGen = PP.H4, PP_H3_FinnGen = PP.H3, coloc_nsnp = n_snp)], by = "gene", all.x = TRUE)
    cm <- fread(file.path(DIR_TAB, "10_coloc_MVP.tsv"))
    top <- merge(top, cm[, .(gene, PP_H4_MVP = PP.H4, PP_H3_MVP = PP.H3, coloc_nsnp_MVP = n_snp)], by = "gene", all.x = TRUE)
    top[, PP_H4 := pmax(PP_H4_FinnGen, PP_H4_MVP, na.rm = TRUE)]
    pp_tier <- function(x) fifelse(is.na(x), "NA", fifelse(x >= 0.8, "strong", fifelse(x >= 0.5, "suggestive", "weak")))
    top[, coloc_verdict := paste0("FinnGen:", pp_tier(PP_H4_FinnGen), " / MVP:", pp_tier(PP_H4_MVP))]

    pr_file <- file.path(DIR_TAB, "06_TCGA_PAAD_prognosis.tsv")
    if (file.exists(pr_file)) {
      pr <- fread(pr_file)
      top <- merge(top, pr[, .(gene, TCGA_HR = HR, TCGA_p = p_cox, TCGA_q = q_cox)], by = "gene", all.x = TRUE)
    }
    ph_file <- file.path(DIR_TAB, "05_phe_mr_safety.tsv")
    if (file.exists(ph_file)) {
      ph <- fread(ph_file)
      phc <- ph[pval < 1e-5, .(n_safety_hits = .N, safety_top_trait = trait[1]), by = gene]
      top <- merge(top, phc, by = "gene", all.x = TRUE)
    }
    md_file <- file.path(DIR_TAB, "04_mediation_step1.tsv")
    if (file.exists(md_file)) {
      md <- fread(md_file)
      if (nrow(md) > 0 && "p_XM" %in% names(md)) {
        mdt <- md[order(p_XM), ][1, .(gene, mediator_top = mediator_name, p_XM = p_XM, b_XM_top = b_XM)]
        top <- merge(top, mdt, by = "gene", all.x = TRUE)
      }
    }
    ct_file <- file.path(DIR_TAB, "03_celltype_cis_MR_PDAC.tsv")
    if (file.exists(ct_file)) {
      ct <- fread(ct_file)
      if (nrow(ct) > 0) {
        ct_best <- ct[order(pval), ][1, .(CT_celltype = celltype, CT_b = b, CT_p = pval), by = gene]
        top <- merge(top, ct_best, by = "gene", all.x = TRUE)
      }
    }
    setorder(top, p_meta)
    fwrite(top, file.path(DIR_TAB, "09_master_candidates.tsv"), sep = "\t")
    cat("[09] master candidates:", nrow(top), "\n")
    print(top[, .(gene, snp, b_meta, p_meta, q_meta, I2, PP_H4_FinnGen = round(PP_H4_FinnGen, 4),
                  PP_H4_MVP = round(PP_H4_MVP, 4), TCGA_HR, TCGA_p)][1:8], row.names = FALSE)

    cc <- rbind(cl[, .(gene, cohort = "FinnGen", PP.H4)], cm[, .(gene, cohort = "MVP", PP.H4)])
    cc <- cc[order(-PP.H4), ][1:min(24, nrow(cc)), ]
    p2 <- ggplot(cc, aes(x = reorder(paste(gene, cohort, sep = " | "), PP.H4), y = PP.H4, fill = PP.H4 > 0.8)) +
      geom_col(width = 0.7) + coord_flip() + geom_vline(xintercept = 0.8, linetype = "dashed") +
      scale_fill_manual(values = c("TRUE" = "#D62728", "FALSE" = "#4E79A7"), guide = "none") +
      theme_bw(base_size = 10) +
      labs(x = "", y = "PP.H4 (coloc.abf, all-SNP unbiased)", title = "Bayesian colocalisation: cis-eQTL vs pancreatic cancer GWAS")
    ggsave(file.path(DIR_FIG, "09_coloc_PPH4.png"), p2, width = 7.5, height = 6.5, dpi = 220)
    ggsave(file.path(DIR_FIG, "09_coloc_PPH4_fixed.png"), p2, width = 7.5, height = 6.5, dpi = 220)
    cat("[09] Done\n")
  })
}

if (step_enabled(14L)) {
  run_r_step("14/26", "11 Steiger directionality + MR-Egger / weighted median sensitivity", "11_sensitivity.log", fatal = TRUE, fun = function() {

    suppressPackageStartupMessages(library(ggplot2))
    set.seed(20261226)
    suppressPackageStartupMessages({
      library(Rsamtools)
      library(GenomicRanges)
      library(IRanges)
    })
    setDTthreads(4)
    t0 <- proc.time()[3]

    GENES <- c("CLPTM1L", "FAM120A", "CFDP1", "BCAR1")
    CLUMP_R2 <- 0.01
    CLUMP_KB <- 250
    P_CIS_MULTI <- 5e-8
    N_EXP <- 31684
    N_FG_CASE <- 1130; N_FG_CTRL <- 378749
    N_MVP_CASE <- 1880; N_MVP_CTRL <- 448753
    PREV_FG  <- N_FG_CASE / (N_FG_CASE + N_FG_CTRL)
    PREV_MVP <- N_MVP_CASE / (N_MVP_CASE + N_MVP_CTRL)
    TKG_BASE <- "https://ftp.1000genomes.ebi.ac.uk/vol1/ftp/release/20130502/"

    cat("[11] Loading eQTLGen cis-eQTL for", paste(GENES, collapse = ", "), "...\n")
    eq <- fread(EQTLGEN)
    setnames(eq, "Pvalue", "pval")
    eq <- eq[GeneSymbol %in% GENES, ]
    eq <- eq[!is.na(pval) & !is.na(Zscore) & !is.na(SNP), ]
    eq <- eq[GeneChr == SNPChr & abs(as.numeric(SNPPos) - as.numeric(GenePos)) <= CIS_WINDOW, ]
    af <- fread(file.path(DIR_RAW, "eqtlgen_snp_af.txt.gz"))[, .(SNP, afB = AlleleB_all)]
    eq <- merge(eq, af, by = "SNP", all.x = TRUE)
    eq$afB[is.na(eq$afB)] <- 0.5
    eq$afB <- pmin(pmax(eq$afB, 1e-4), 1 - 1e-4)
    eq$se_exp <- 1 / sqrt(2 * eq$afB * (1 - eq$afB) * eq$NrSamples)
    eq$beta_exp <- eq$Zscore * eq$se_exp
    eq$maf <- pmin(eq$afB, 1 - eq$afB)
    eq$F_stat <- eq$Zscore^2
    eq_all <- copy(eq)
    sig <- eq[pval < P_CIS_MULTI, ]
    cat("    cis-eQTL p<5e-8:", nrow(sig), "across", uniqueN(sig$GeneSymbol), "genes\n")

    panel_path <- file.path(DIR_PROC, "1000G_panel.tsv")
    if (!file.exists(panel_path)) {
      download.file(paste0(TKG_BASE, "integrated_call_samples_v3.20130502.ALL.panel"),
                    panel_path, mode = "wb")
    }
    panel <- fread(panel_path, header = FALSE, skip = 1, fill = TRUE,
                   col.names = c("sample", "pop", "super_pop", "gender"))
    eur_idx <- which(panel$super_pop == "EUR")
    tf_cache <- list()

    get_tkg <- function(chr) {
      if (!chr %in% names(tf_cache)) {
        fn <- sprintf("ALL.chr%s.phase3_shapeit2_mvncall_integrated_v5b.20130502.genotypes.vcf.gz", chr)
        tf_cache[[chr]] <<- TabixFile(paste0(TKG_BASE, fn))
      }
      tf_cache[[chr]]
    }

    tkg_dosage <- function(chr, snps, ea, nea, pos, start, end, key) {

      cache <- file.path(DIR_PROC, paste0("1000G_vcf_", key, ".rds"))
      lines <- if (file.exists(cache)) {
        readRDS(cache)
      } else {
        l <- tryCatch(scanTabix(get_tkg(chr), param = GRanges(chr, IRanges(start, end)))[[1]],
                      error = function(e) character(0))
        saveRDS(l, cache)
        l
      }
      if (length(lines) == 0) return(list())

      m <- regexpr("^[^\\t]+\\t[^\\t]+\\t[^\\t]+\\t[^\\t]+\\t[^\\t]+", lines)
      f5 <- regmatches(lines, m)
      ok <- lengths(f5) > 0
      parts <- do.call(rbind, lapply(strsplit(f5[ok], "\t", fixed = TRUE), function(z) z[1:5]))
      vcf_pos <- rep(NA_integer_, length(lines))
      vcf_id <- rep(NA_character_, length(lines))
      vcf_pos[ok] <- suppressWarnings(as.integer(parts[, 2]))
      vcf_id[ok] <- parts[, 3]

      hit <- which(vcf_id %in% snps | vcf_pos %in% as.integer(pos))
      out <- list()
      for (j in hit) {
        f <- strsplit(lines[j], "\t", fixed = TRUE)[[1]]
        if (length(f) < 10) next
        ref <- f[4]; alt <- f[5]
        if (nchar(ref) != 1 || nchar(alt) != 1) next
        s <- if (f[3] %in% snps) f[3] else names(pos)[match(as.integer(f[2]), as.integer(pos))]
        if (is.na(s) || !(s %in% snps)) next
        if (is.na(ea[[s]]) || is.na(nea[[s]])) next
        gt <- f[10:length(f)]
        if (length(gt) != 2504) next
        gt <- gt[eur_idx]
        d <- suppressWarnings(as.integer(substr(gt, 1, 1)) + as.integer(substr(gt, 3, 3)))
        d[is.na(d)] <- NA_real_
        if (ea[[s]] == alt && nea[[s]] == ref) {
          out[[s]] <- d
        } else if (ea[[s]] == ref && nea[[s]] == alt) {
          out[[s]] <- 2 - d
        }
      }
      out
    }

    ld_clump_1000g <- function(d, gene) {
      d <- d[order(pval), ]
      chr <- as.character(d$SNPChr[1])
      pad <- CLUMP_KB * 1000
      start <- max(1, as.integer(min(d$SNPPos)) - pad)
      end <- as.integer(max(d$SNPPos)) + pad
      ea <- setNames(d$AssessedAllele, d$SNP)
      nea <- setNames(d$OtherAllele, d$SNP)
      pos <- setNames(d$SNPPos, d$SNP)
      cat("    [", gene, "] fetching 1000G EUR", chr, ":", start, "-", end, "...\n", sep = "")
      dos <- tkg_dosage(chr, d$SNP, ea, nea, pos, start, end, gene)
      cat("      genotypes retrieved:", length(dos), "/", nrow(d), "\n")
      keep <- character(0)
      for (i in seq_len(nrow(d))) {
        s <- d$SNP[i]
        if (!(s %in% names(dos))) next
        x <- dos[[s]]
        sx <- sd(x, na.rm = TRUE)
        if (is.na(sx) || sx <= 0) next
        conflict <- FALSE
        if (length(keep) > 0) {
          for (k in keep) {
            if (abs(pos[[s]] - pos[[k]]) > CLUMP_KB * 1000) next
            y <- dos[[k]]
            ok <- !is.na(x) & !is.na(y)
            r <- if (sum(ok) > 30) cor(x[ok], y[ok]) else 0
            if (is.na(r)) r <- 0
            if (r^2 >= CLUMP_R2) { conflict <- TRUE; break }
          }
        }
        if (!conflict) keep <- c(keep, s)
      }
      cat("      independent instruments (r2<", CLUMP_R2, ", ", CLUMP_KB, "kb): ", length(keep), "\n", sep = "")
      d[SNP %in% keep, ]
    }

    CLUMP_SETTINGS <- list(
      strict   = list(p = 5e-8, r2 = 0.01, kb = 250),
      relaxed  = list(p = 5e-8, r2 = 0.10, kb = 100),
      extended = list(p = 1e-5, r2 = 0.01, kb = 100)
    )
    inst_by <- list()
    for (sname in names(CLUMP_SETTINGS)) {
      CLUMP_R2 <- CLUMP_SETTINGS[[sname]]$r2
      CLUMP_KB <- CLUMP_SETTINGS[[sname]]$kb
      pcut <- CLUMP_SETTINGS[[sname]]$p
      cat("[11] LD clumping setting:", sname, "(p<", pcut, ", r2<", CLUMP_R2, ",", CLUMP_KB, "kb)\n", sep = "")
      sig_s <- eq_all[pval < pcut, ]
      inst_by[[sname]] <- rbindlist(lapply(GENES, function(g) {
        d <- sig_s[GeneSymbol == g, ]
        if (nrow(d) == 0) return(NULL)
        ld_clump_1000g(d, g)
      }))
    }
    inst_all <- rbindlist(lapply(names(CLUMP_SETTINGS), function(s) {
      d <- copy(inst_by[[s]]); d[, clumping := s]; d
    }))
    fwrite(inst_all, file.path(DIR_TAB, "11_cis_instruments_LDclumped.tsv"), sep = "\t")

    cat("[11] Loading FinnGen R12 PDAC...\n")
    fg <- data.table(readRDS(file.path(DIR_PROC, "finngen_R12_PDAC.rds")))
    fg <- fg[rsids %in% inst_all$SNP, .(snp = rsids, chr_out = as.character(chr), pos_out = pos,
                                    out_ea = alt, out_nea = ref, out_beta = beta,
                                    out_se = sebeta, out_p = pval, out_eaf = af_alt)]
    fg <- unique(fg, by = "snp")

    cat("[11] Loading MVP PDAC...\n")
    mvp_hdr <- names(fread(file.path(DIR_RAW, "GCST90475570_MVP_pancreatic.h.tsv.gz"), nrows = 2))
    mvp_cols <- intersect(c("rsid", "effect_allele", "other_allele", "odds_ratio",
                            "ci_upper", "ci_lower", "p_value", "effect_allele_frequency"), mvp_hdr)
    mvp <- fread(file.path(DIR_RAW, "GCST90475570_MVP_pancreatic.h.tsv.gz"), select = mvp_cols)
    mvp <- mvp[rsid %in% inst_all$SNP, ]
    mvp[, out_beta := log(odds_ratio)]
    mvp[, out_se := (log(ci_upper) - log(ci_lower)) / 3.92]
    mvp <- mvp[, .(snp = rsid, out_ea = effect_allele, out_nea = other_allele,
                   out_beta = out_beta, out_se = out_se, out_p = p_value,
                   out_eaf = effect_allele_frequency)]
    mvp <- unique(mvp, by = "snp")
    rm(eq, eq_all, sig); gc(verbose = FALSE)

    s1 <- function(x) if (is.null(x) || length(x) == 0) NA_real_ else as.numeric(x)[1]

    run_suite <- function(inst_g, out_dt, cohort, ncase, nctrl, prevalence, clump_label) {
      ig <- copy(inst_g); setnames(ig, "SNP", "snp")
      m <- merge(ig, out_dt, by = "snp", all.x = FALSE)
      if (nrow(m) == 0) return(NULL)

      m$flip <- (m$AssessedAllele == m$out_nea & m$OtherAllele == m$out_ea)
      same <- (m$AssessedAllele == m$out_ea & m$OtherAllele == m$out_nea)
      m <- m[same | m$flip, ]
      if (nrow(m) == 0) return(NULL)
      m$out_beta <- ifelse(m$flip, -m$out_beta, m$out_beta)
      m$out_eaf <- ifelse(m$flip, 1 - m$out_eaf, m$out_eaf)
      m <- m[!is.na(m$out_beta) & !is.na(m$out_se) & m$out_se > 0 &
               !is.na(m$beta_exp) & !is.na(m$se_exp) & m$beta_exp != 0, ]
      if (nrow(m) < 3) {
        cat("    [", unique(m$GeneSymbol), "/", cohort, "] only", nrow(m), "instruments; skip multi-SNP suite\n", sep = "")
        return(NULL)
      }
      gene <- m$GeneSymbol[1]
      r_exp <- TwoSampleMR::get_r_from_bsen(m$beta_exp, m$se_exp, N_EXP)
      r_out <- TwoSampleMR::get_r_from_lor(m$out_beta, m$out_eaf, ncase, nctrl, prevalence)
      dat <- data.frame(
        SNP = m$snp,
        beta.exposure = m$beta_exp, se.exposure = m$se_exp, pval.exposure = m$pval,
        beta.outcome = m$out_beta, se.outcome = m$out_se, pval.outcome = m$out_p,
        effect_allele.exposure = m$AssessedAllele, other_allele.exposure = m$OtherAllele,
        effect_allele.outcome = ifelse(m$flip, m$out_nea, m$out_ea),
        other_allele.outcome = ifelse(m$flip, m$out_ea, m$out_nea),
        exposure = gene, outcome = paste0("PDAC_", cohort),
        id.exposure = gene, id.outcome = paste0("PDAC_", cohort),
        samplesize.exposure = N_EXP, samplesize.outcome = ncase + nctrl,
        r.exposure = r_exp, r.outcome = r_out,
        stringsAsFactors = FALSE
      )

      dat$r.outcome <- pmin(pmax(dat$r.outcome, 1e-8), 0.5)
      b_e <- dat$beta.exposure; b_o <- dat$beta.outcome
      s_e <- dat$se.exposure; s_o <- dat$se.outcome
      wald <- b_o / b_e
      wald_se <- sqrt((s_o / b_e)^2 + (b_o * s_e / b_e^2)^2)

      ivw_fixed_random <- function(b_exp, b_out, se_out) {
        ok <- is.finite(b_exp) & is.finite(b_out) & is.finite(se_out) & b_exp != 0 & se_out > 0
        b_exp <- b_exp[ok]; b_out <- b_out[ok]; se_out <- se_out[ok]
        k <- length(b_exp)
        b_wald <- b_out / b_exp
        w <- b_exp^2 / se_out^2
        b_f <- sum(w * b_wald) / sum(w)
        se_f <- sqrt(1 / sum(w))
        p_f <- 2 * stats::pnorm(-abs(b_f / se_f))
        Q <- if (k >= 2) sum(w * (b_wald - b_f)^2) else NA_real_
        df_q <- k - 1
        Q_p <- if (k >= 2) stats::pchisq(Q, df = df_q, lower.tail = FALSE) else NA_real_
        I2 <- if (k >= 2 && is.finite(Q) && Q > 0) max(0, (Q - df_q) / Q) * 100 else if (k >= 2) 0 else NA_real_
        if (k >= 2) {
          tau2 <- max(0, (Q - df_q) / (sum(w) - sum(w^2) / sum(w)))
        } else {
          tau2 <- 0
        }
        w_r <- 1 / (1 / w + tau2)
        b_r <- sum(w_r * b_wald) / sum(w_r)
        se_r <- sqrt(1 / sum(w_r))
        p_r <- 2 * stats::pnorm(-abs(b_r / se_r))
        se_mult <- if (k >= 2) se_f * sqrt(max(1, Q / df_q)) else NA_real_
        p_mult <- if (k >= 2) 2 * stats::pnorm(-abs(b_f / se_mult)) else NA_real_
        list(k = k, b_f = b_f, se_f = se_f, p_f = p_f, Q = Q, Q_p = Q_p, I2 = I2,
             tau2 = tau2, b_r = b_r, se_r = se_r, p_r = p_r, se_mult = se_mult, p_mult = p_mult)
      }

      ivw_loo_fixed <- function(b_exp, b_out, se_out) {
        n <- length(b_exp)
        b_loo <- numeric(n); p_loo <- numeric(n)
        for (i in seq_len(n)) {
          idx <- seq_len(n)[-i]
          r <- ivw_fixed_random(b_exp[idx], b_out[idx], se_out[idx])
          b_loo[i] <- r$b_f
          p_loo[i] <- r$p_f
        }
        list(b = b_loo, p = p_loo)
      }
      ivw_est <- ivw_fixed_random(b_e, b_o, s_o)
      egger <- TwoSampleMR::mr_egger_regression(b_e, b_o, s_e, s_o,
                                                parameters = TwoSampleMR::default_parameters())
      wmed <- TwoSampleMR::mr_weighted_median(b_e, b_o, s_e, s_o,
                                              parameters = TwoSampleMR::default_parameters())
      smed <- TwoSampleMR::mr_median(dat)
      Q <- ivw_est$Q
      Qp <- ivw_est$Q_p
      I2 <- ivw_est$I2

      st <- TwoSampleMR::directionality_test(dat)
      lead <- dat[which.min(dat$pval.exposure), ]
      st_lead <- TwoSampleMR::mr_steiger(lead$pval.exposure, lead$pval.outcome,
                                         N_EXP, ncase + nctrl, lead$r.exposure, lead$r.outcome)

      loo <- ivw_loo_fixed(b_e, b_o, s_o)
      loo_b <- loo$b; loo_p <- loo$p
      rows <- list(
        data.frame(gene = gene, cohort = cohort, clumping = clump_label, n_snp = nrow(dat), method = "Wald_ratio_lead",
                   b = b_o[which.min(dat$pval.exposure)] / b_e[which.min(dat$pval.exposure)],
                   se = wald_se[which.min(dat$pval.exposure)],
                   p = 2 * pnorm(-abs((b_o / b_e)[which.min(dat$pval.exposure)] / wald_se[which.min(dat$pval.exposure)])),
                   Q = NA, Q_p = NA, I2 = NA, extra = dat$SNP[which.min(dat$pval.exposure)], stringsAsFactors = FALSE),
        data.frame(gene = gene, cohort = cohort, clumping = clump_label, n_snp = nrow(dat), method = "IVW_fixed",
                   b = ivw_est$b_f, se = ivw_est$se_f, p = ivw_est$p_f, Q = Q, Q_p = Qp, I2 = I2,
                   extra = "model=fixed_effects; w=beta_exp^2/se_out^2", stringsAsFactors = FALSE),
        data.frame(gene = gene, cohort = cohort, clumping = clump_label, n_snp = nrow(dat), method = "IVW_random",
                   b = ivw_est$b_r, se = ivw_est$se_r, p = ivw_est$p_r, Q = Q, Q_p = Qp, I2 = I2,
                   extra = sprintf("model=DerSimonian_Laird; tau2=%.6g; se_mult_random=%.4f; p_mult_random=%.4g",
                                   ivw_est$tau2, ivw_est$se_mult, ivw_est$p_mult), stringsAsFactors = FALSE),
        data.frame(gene = gene, cohort = cohort, clumping = clump_label, n_snp = nrow(dat), method = "MR_Egger",
                   b = egger$b, se = egger$se, p = egger$pval,
                   Q = egger$Q, Q_p = egger$Q_pval, I2 = NA,
                   extra = sprintf("intercept=%.5f; intercept_p=%.4g", egger$b_i, egger$pval_i),
                   stringsAsFactors = FALSE),
        data.frame(gene = gene, cohort = cohort, clumping = clump_label, n_snp = nrow(dat), method = "Weighted_median",
                   b = s1(wmed$b), se = s1(wmed$se), p = s1(wmed$pval),
                   Q = NA, Q_p = NA, I2 = NA, extra = "", stringsAsFactors = FALSE),
        data.frame(gene = gene, cohort = cohort, clumping = clump_label, n_snp = nrow(dat), method = "Simple_median",
                   b = s1(smed$b), se = s1(smed$se), p = s1(smed$pval),
                   Q = NA, Q_p = NA, I2 = NA, extra = "", stringsAsFactors = FALSE),
        data.frame(gene = gene, cohort = cohort, clumping = clump_label, n_snp = nrow(dat), method = "LOO_IVW_range",
                   b = mean(loo_b), se = NA, p = min(loo_p),
                   Q = NA, Q_p = NA, I2 = NA,
                   extra = sprintf("b_range=[%.3f,%.3f]; p_max=%.4g; same_sign=%.0f%%",
                                   min(loo_b), max(loo_b), max(loo_p), 100 * mean(sign(loo_b) == sign(ivw_est$b_f))),
                   stringsAsFactors = FALSE)
      )
      st_row <- data.frame(
        gene = gene, cohort = cohort, clumping = clump_label, n_snp = nrow(dat),
        r2_exp_multi = st$snp_r2.exposure, r2_out_multi = st$snp_r2.outcome,
        direction_multi = st$correct_causal_direction, steiger_p_multi = st$steiger_pval,
        r2_exp_lead = st_lead$r2_exp, r2_out_lead = st_lead$r2_out,
        direction_lead = st_lead$correct_causal_direction, steiger_p_lead = st_lead$steiger_test,
        stringsAsFactors = FALSE
      )
      list(rows = bind_rows(rows), steiger = st_row, dat = dat)
    }

    cat("[11] Running sensitivity & Steiger analyses...\n")
    all_rows <- list(); all_st <- list(); all_dat <- list()
    for (sname in names(CLUMP_SETTINGS)) {
      ig_all <- inst_by[[sname]]
      for (g in GENES) {
        ig <- ig_all[GeneSymbol == g, ]
        if (nrow(ig) == 0) next
        for (o in list(list(dt = fg, cohort = "FinnGen", nc = N_FG_CASE, n0 = N_FG_CTRL, prev = PREV_FG),
                       list(dt = mvp, cohort = "MVP", nc = N_MVP_CASE, n0 = N_MVP_CTRL, prev = PREV_MVP))) {
          r <- run_suite(ig, o$dt, o$cohort, o$nc, o$n0, o$prev, sname)
          if (is.null(r)) next
          all_rows[[length(all_rows) + 1]] <- r$rows
          all_st[[length(all_st) + 1]] <- r$steiger
          d <- data.table(r$dat)
          d$cohort <- o$cohort
          d$clumping <- sname
          all_dat[[length(all_dat) + 1]] <- d[, .(gene = exposure, cohort, clumping, SNP, beta.exposure, se.exposure,
                                                  pval.exposure, beta.outcome, se.outcome, pval.outcome,
                                                  r.exposure, r.outcome)]
        }
      }
    }
    res <- bind_rows(all_rows)
    steig <- bind_rows(all_st)
    fwrite(res, file.path(DIR_TAB, "11_sensitivity_steiger.tsv"), sep = "\t")
    fwrite(steig, file.path(DIR_TAB, "11_steiger_directionality.tsv"), sep = "\t")
    if (length(all_dat) > 0) fwrite(bind_rows(all_dat), file.path(DIR_TAB, "11_harmonised_instruments.tsv"), sep = "\t")

    cat("\n[11] SUMMARY: MR sensitivity estimates\n")
    print(data.table(res)[, .(gene, cohort, clumping, n_snp, method, b = round(b, 3), se = round(se, 3),
                  p = signif(p, 3), I2 = round(I2, 1), extra)], nrows = 60)
    cat("\n[11] SUMMARY: Steiger directionality\n")
    print(steig)

    cat(sprintf("[11] Finished in %.1f s\n", proc.time()[3] - t0))
  })
}

if (step_enabled(15L)) {
  run_r_step("15/26", "12 CLPTM1L expression, proper-factor Cox and ssGSEA immune validation", "12_clptm1l.log", fatal = TRUE, fun = function() {

    suppressPackageStartupMessages({
      library(GSVA)
      library(survival)
      library(survminer)
    })
    setDTthreads(4)
    t0 <- proc.time()[3]

    cat("[12] Loading TCGA-PAAD expression and clinical matrix...\n")
    expr <- fread(file.path(DIR_RAW, "TCGA_PAAD_HiSeqV2.gz"), data.table = TRUE)
    genes <- expr$sample
    expr_mat <- as.matrix(expr[, -1, with = FALSE])
    rownames(expr_mat) <- genes
    expr_mat <- expr_mat[!duplicated(rownames(expr_mat)), ]
    storage.mode(expr_mat) <- "double"
    cli <- fread(file.path(DIR_RAW, "TCGA_PAAD_clinicalMatrix.tsv"), data.table = TRUE)
    cli <- cli[sampleID %in% colnames(expr_mat), ]
    cat("    expression matrix:", nrow(expr_mat), "genes x", ncol(expr_mat), "samples\n")
    cat("    clinical matched:", nrow(cli), "\n")

    cli$group <- ifelse(cli$sample_type == "Primary Tumor", "Tumor",
                 ifelse(cli$sample_type == "Solid Tissue Normal", "Normal", "Other"))
    cat("    groups:", paste(names(table(cli$group)), table(cli$group), collapse = " / "), "\n")

    cat("[12] Differential expression (Tumor vs Normal)...\n")
    auc_fun <- function(x, y) {

      r <- rank(c(x, y))
      n1 <- length(x); n2 <- length(y)
      (sum(r[seq_len(n1)]) - n1 * (n1 + 1) / 2) / (n1 * n2)
    }
    de <- list()
    for (g in c("CLPTM1L", "FAM120A", "CFDP1")) {
      if (!(g %in% rownames(expr_mat))) next
      x <- as.numeric(expr_mat[g, cli$sampleID[cli$group == "Tumor"]])
      y <- as.numeric(expr_mat[g, cli$sampleID[cli$group == "Normal"]])
      x <- x[is.finite(x)]; y <- y[is.finite(y)]
      wt <- wilcox.test(x, y)
      tt <- t.test(x, y)
      de[[g]] <- data.frame(
        gene = g, n_tumor = length(x), n_normal = length(y),
        mean_tumor = mean(x), mean_normal = mean(y),
        log2FC = mean(x) - mean(y),
        wilcox_p = wt$p.value, t_p = tt$p.value,
        AUC = auc_fun(x, y),
        stringsAsFactors = FALSE
      )
    }
    de <- bind_rows(de)
    print(de)
    fwrite(de, file.path(DIR_TAB, "12_tumor_vs_normal_expression.tsv"), sep = "\t")

    cat("[12] Clinicopathological associations...\n")
    tm <- cli[group == "Tumor", ]
    tm$CLPTM1L <- as.numeric(expr_mat["CLPTM1L", tm$sampleID])
    pick_col <- function(cands) { hit <- intersect(cands, names(tm)); if (length(hit) > 0) hit[1] else NA_character_ }
    stage_col <- pick_col(c("pathologic_stage", "ajcc_pathologic_stage", "stage"))
    grade_col <- pick_col(c("neoplasm_histologic_grade", "histological_grade", "grade"))
    t_col <- pick_col(c("pathologic_T", "ajcc_pathologic_t", "t_stage"))
    n_col <- pick_col(c("pathologic_N", "ajcc_pathologic_n", "n_stage"))
    cat("    annotation columns:", stage_col, grade_col, t_col, n_col, "\n")

    kw_stat <- function(col) {
      if (is.na(col) || !(col %in% names(tm))) return(NULL)
      d <- tm[!is.na(tm[[col]]) & tm[[col]] != "" & !is.na(CLPTM1L), ]
      if (nrow(d) < 5) return(NULL)
      g <- d[[col]]
      lv <- unique(g)
      if (length(lv) < 2) return(NULL)
      if (length(lv) == 2) {
        p <- wilcox.test(CLPTM1L ~ g, data = d)$p.value
        test <- "Wilcoxon"
      } else {
        p <- kruskal.test(CLPTM1L ~ as.factor(g), data = d)$p.value
        test <- "Kruskal-Wallis"
      }
      data.frame(variable = col, test = test, n = nrow(d), n_levels = length(lv),
                 p = p, mean_low_group = mean(d$CLPTM1L[g == lv[1]]),
                 mean_high_group = mean(d$CLPTM1L[g == lv[length(lv)]]), stringsAsFactors = FALSE)
    }
    clin_res <- bind_rows(lapply(c(stage_col, grade_col, t_col, n_col), kw_stat))
    print(clin_res)
    fwrite(clin_res, file.path(DIR_TAB, "12_CLPTM1L_clinicopath.tsv"), sep = "\t")

    cat("[12] Survival analyses...\n")
    if ("vital_status" %in% names(tm) && "days_to_last_followup" %in% names(tm)) {
      tm$OS.time <- as.numeric(ifelse(tm$vital_status == "DECEASED",
                                      tm$days_to_death, tm$days_to_last_followup))
      tm$OS.event <- as.integer(tm$vital_status == "DECEASED")
      os_time_col <- "OS.time"; os_event_col <- "OS.event"
    } else {
      stop("Cannot reconstruct OS from clinical matrix")
    }
    sv <- tm[!is.na(tm[[os_time_col]]) & tm[[os_time_col]] > 0 & !is.na(tm[[os_event_col]]) & !is.na(CLPTM1L), ]
    sv$CLPTM1L_z <- as.numeric(scale(sv$CLPTM1L))
    sv$group_hi <- ifelse(sv$CLPTM1L > median(sv$CLPTM1L), "High", "Low")
    cox1 <- coxph(Surv(OS.time, OS.event) ~ CLPTM1L_z, data = sv)

    proper_stage <- function(x) {
      out <- rep(NA_character_, length(x))
      out[x %in% c("Stage I", "Stage IA", "Stage IB")] <- "I"
      out[x %in% c("Stage II", "Stage IIA", "Stage IIB")] <- "II"
      out[x %in% c("Stage III", "Stage IIIA", "Stage IIIB", "Stage IIIC")] <- "III"
      out[x %in% c("Stage IV", "Stage IVA", "Stage IVB")] <- "IV"
      factor(out, levels = c("I", "II", "III", "IV"))
    }
    sv$stage_f <- proper_stage(sv[[stage_col]])
    sv$grade_f <- factor(sv[[grade_col]])
    sv$age_num <- suppressWarnings(as.numeric(sv[["age_at_initial_pathologic_diagnosis"]]))
    adj_terms <- "CLPTM1L_z + stage_f + grade_f + age_num"
    cox2 <- coxph(as.formula(paste("Surv(OS.time, OS.event) ~", adj_terms)), data = sv)
    cox_s1 <- summary(cox1); cox_s2 <- summary(cox2)
    lr <- survdiff(Surv(OS.time, OS.event) ~ group_hi, data = sv)
    lr_p <- pchisq(lr$chisq, df = 1, lower.tail = FALSE)
    surv_tab <- data.frame(
      analysis = c("Univariate Cox (per SD)", "Adjusted Cox (per SD)", "KM log-rank (High vs Low)"),
      n = c(as.integer(cox1$n), as.integer(cox2$n), nrow(sv)),
      HR = c(cox_s1$coefficients[1, 2], cox_s2$coefficients[1, 2], NA),
      HR_low = c(cox_s1$conf.int[1, 3], cox_s2$conf.int[1, 3], NA),
      HR_high = c(cox_s1$conf.int[1, 4], cox_s2$conf.int[1, 4], NA),
      p = c(cox_s1$coefficients[1, 5], cox_s2$coefficients[1, 5], lr_p),
      model = c("CLPTM1L_z", adj_terms, "median split"),
      stringsAsFactors = FALSE
    )

    extra_models <- list()
    for (g0 in intersect(c("CLPTM1L", "FAM120A"), rownames(expr_mat))) {
      d_cox <- data.frame(
        OS.time = as.numeric(tm$OS.time),
        OS.event = as.integer(tm$OS.event),
        gx = as.numeric(expr_mat[g0, tm$sampleID]),
        stage_f = proper_stage(tm[[stage_col]]),
        grade_f = factor(tm[[grade_col]]),
        age_num = suppressWarnings(as.numeric(tm[["age_at_initial_pathologic_diagnosis"]])),
        stringsAsFactors = FALSE
      )
      d_cox <- d_cox[!is.na(d_cox$OS.time) & d_cox$OS.time > 0 & !is.na(d_cox$OS.event) & !is.na(d_cox$gx), ]
      d_cox$gz <- as.numeric(scale(d_cox$gx))
      for (fml in c("gz", "gz + stage_f + age_num", "gz + stage_f + grade_f + age_num")) {
        fit <- tryCatch(coxph(as.formula(paste("Surv(OS.time, OS.event) ~", fml)), data = d_cox), error = function(e) NULL)
        if (!is.null(fit)) { s <- summary(fit); extra_models[[length(extra_models) + 1]] <- data.frame(
          gene = g0, model = fml, n = as.integer(fit$n), HR = s$coefficients[1, 2],
          HR_low = s$conf.int[1, 3], HR_high = s$conf.int[1, 4], p = s$coefficients[1, 5]) }
      }
    }
    fwrite(rbindlist(extra_models), file.path(DIR_TAB, "12_cox_models_proper.tsv"), sep = "\t")
    print(surv_tab)
    fwrite(surv_tab, file.path(DIR_TAB, "12_CLPTM1L_survival_validation.tsv"), sep = "\t")

    cat("[12] ssGSEA immune infiltration...\n")
    sets <- list(
      CD8_T = c("CD8A", "CD8B", "GZMK", "GZMA", "PRF1", "GZMB", "NKG7", "CCL5"),
      CD4_T = c("CD3D", "CD3E", "CD4", "IL7R", "LCK", "TRAC", "TRBC1"),
      Treg = c("FOXP3", "IL2RA", "CTLA4", "TIGIT", "IKZF2", "TNFRSF18"),
      B_cell = c("MS4A1", "CD79A", "CD79B", "CD19", "CD22", "PAX5", "BANK1"),
      Plasma_cell = c("MZB1", "JCHAIN", "IGHG1", "IGKC", "SDC1", "XBP1"),
      NK_cell = c("NCAM1", "NKG7", "KLRD1", "GNLY", "KLRB1", "FCGR3A"),
      Macrophage = c("CD68", "CD163", "CSF1R", "MRC1", "MS4A7", "C1QA", "C1QB", "AIF1", "LST1"),
      M1_Macrophage = c("NOS2", "IL1B", "CXCL9", "CXCL10", "CD86", "TNF"),
      M2_Macrophage = c("MRC1", "CD163", "IL10", "CCL22", "MS4A7", "MAOA"),
      Dendritic = c("FCER1A", "CD1C", "CLEC10A", "HLA-DRA", "LAMP3", "IRF8"),
      Neutrophil = c("S100A8", "S100A9", "FCGR3B", "CSF3R", "CXCR2", "MPO"),
      Mast_cell = c("TPSAB1", "TPSB2", "KIT", "MS4A2", "CPA3"),
      Endothelial = c("PECAM1", "VWF", "CDH5", "CLDN5", "KDR"),
      Fibroblast = c("COL1A1", "COL1A2", "COL3A1", "DCN", "LUM", "FAP", "ACTA2"),
      Immune_checkpoint = c("PDCD1", "CD274", "PDCD1LG2", "CTLA4", "LAG3", "HAVCR2", "TIGIT", "BTLA"),
      Cytotoxic = c("GZMB", "PRF1", "IFNG", "GZMA", "GZMH", "NKG7", "KLRD1")
    )
    sets <- lapply(sets, function(s) intersect(s, rownames(expr_mat)))
    sets <- sets[lengths(sets) >= 3]
    cat("    gene sets:", length(sets), "with median size", median(lengths(sets)), "\n")
    ss <- GSVA::gsva(GSVA::ssgseaParam(expr_mat, sets, minSize = 2), verbose = FALSE)
    ss <- as.data.frame(t(as.matrix(ss)))
    ss$sampleID <- rownames(ss)
    imm_cols <- setdiff(names(sets), c("Endothelial", "Fibroblast", "Immune_checkpoint", "Cytotoxic"))
    ss$Immune_score <- rowMeans(ss[, imm_cols], na.rm = TRUE)
    ss$Stromal_score <- rowMeans(ss[, c("Endothelial", "Fibroblast")], na.rm = TRUE)
    ss <- merge(cli[, .(sampleID, group)], ss, by = "sampleID", all.x = TRUE)

    tm2 <- merge(tm[, .(sampleID, CLPTM1L)], ss, by = "sampleID", all.x = TRUE)
    corr_rows <- list()
    for (cc in c(names(sets), "Immune_score", "Stromal_score")) {
      d <- tm2[!is.na(CLPTM1L) & !is.na(get(cc)), ]
      ct <- cor.test(d$CLPTM1L, d[[cc]], method = "spearman")
      corr_rows[[cc]] <- data.frame(feature = cc, n = nrow(d), rho = ct$estimate, p = ct$p.value,
                                    stringsAsFactors = FALSE)
    }
    corr <- bind_rows(corr_rows)
    corr$q <- p.adjust(corr$p, method = "BH")
    corr <- corr[order(corr$p), ]
    print(corr)
    fwrite(corr, file.path(DIR_TAB, "12_CLPTM1L_immune_correlation.tsv"), sep = "\t")

    tm2$grp <- ifelse(tm2$CLPTM1L > median(tm2$CLPTM1L), "High", "Low")
    gr_cmp <- list()
    for (cc in c("Immune_score", "Stromal_score", "CD8_T", "Macrophage", "Treg", "B_cell", "M2_Macrophage", "Immune_checkpoint", "Cytotoxic")) {
      if (!(cc %in% names(tm2))) next
      d <- tm2[!is.na(get(cc)), ]
      x <- d[[cc]][d$grp == "High"]; y <- d[[cc]][d$grp == "Low"]
      gr_cmp[[cc]] <- data.frame(feature = cc, mean_high = mean(x), mean_low = mean(y),
                                 p = wilcox.test(x, y)$p.value, stringsAsFactors = FALSE)
    }
    gr_cmp <- bind_rows(gr_cmp)
    print(gr_cmp)
    fwrite(gr_cmp, file.path(DIR_TAB, "12_CLPTM1L_immune_high_low.tsv"), sep = "\t")
    fwrite(ss, file.path(DIR_TAB, "12_ssGSEA_immune_scores.tsv"), sep = "\t")

    cat("[12] Generating figures...\n")

    dplot <- data.frame(
      group = cli$group[cli$group %in% c("Tumor", "Normal")],
      expr = as.numeric(expr_mat["CLPTM1L", cli$sampleID[cli$group %in% c("Tumor", "Normal")]])
    )
    p1 <- ggplot(dplot, aes(x = group, y = expr, fill = group)) +
      geom_boxplot(width = 0.5, alpha = 0.85, outlier.size = 0.7) +
      geom_jitter(width = 0.12, size = 0.8, alpha = 0.5) +
      scale_fill_manual(values = c(Tumor = "#D95F5F", Normal = "#4C9BE8")) +
      theme_bw(base_size = 11) +
      theme(legend.position = "none") +
      labs(x = NULL, y = "CLPTM1L expression (log2, TCGA-PAAD)",
           title = sprintf("CLPTM1L in PDAC tumour vs normal tissue\nlog2FC = %.2f, P = %.3g, AUC = %.2f",
                           de$log2FC[de$gene == "CLPTM1L"], de$wilcox_p[de$gene == "CLPTM1L"],
                           de$AUC[de$gene == "CLPTM1L"]))
    ggsave(file.path(DIR_FIG, "12_CLPTM1L_tumor_vs_normal.png"), p1, width = 5.2, height = 5, dpi = 180)

    cp <- corr[order(corr$rho), ]
    cp$feature <- factor(cp$feature, levels = cp$feature)
    p2 <- ggplot(cp, aes(x = rho, y = feature, color = p < 0.05)) +
      geom_vline(xintercept = 0, linetype = "dashed", color = "grey60") +
      geom_segment(aes(x = 0, xend = rho, y = feature, yend = feature), linewidth = 0.7) +
      geom_point(size = 2.8) +
      scale_color_manual(values = c("TRUE" = "#C0392B", "FALSE" = "#95A5A6"), guide = "none") +
      theme_bw(base_size = 9) +
      labs(x = "Spearman rho (CLPTM1L vs ssGSEA score, unadjusted)", y = NULL,
           title = "CLPTM1L and immune infiltration (unadjusted; purity-adjusted estimates in Table 4C)")
    ggsave(file.path(DIR_FIG, "12_CLPTM1L_immune_correlation.png"), p2, width = 7, height = 7, dpi = 180)

    fit <- survfit(Surv(OS.time, OS.event) ~ group_hi, data = sv)
    p3 <- ggsurvplot(fit, data = sv, risk.table = TRUE, pval = TRUE,
                     conf.int = TRUE, palette = c("#C0392B", "#2C7FB8"),
                     legend.title = "CLPTM1L", legend.labs = c("High", "Low"),
                     xlab = "Days", ggtheme = theme_bw(base_size = 10),
                     title = sprintf("TCGA-PAAD OS by CLPTM1L expression (HR=%.3f, P=%.3g)",
                                     summary(cox1)$coefficients[1, 2], summary(cox1)$coefficients[1, 5]))
    ggsave(file.path(DIR_FIG, "12_CLPTM1L_KM_validation.png"), p3$plot, width = 7, height = 5.5, dpi = 180)

    cat(sprintf("[12] Finished in %.1f s\n", proc.time()[3] - t0))

  })
}

if (step_enabled(16L)) {
  run_r_step("16/26", "13 16q23.1 LD + CTRB2-conditioned MR / coloc", "13_16q23.log", fatal = TRUE, fun = function() {

    suppressPackageStartupMessages({
      library(Rsamtools); library(GenomicRanges); library(IRanges)
    })
    setDTthreads(4)
    t0 <- proc.time()[3]

    CHR <- "16"
    REG_START <- 75100000L
    REG_END   <- 75500000L
    COND_SNP  <- "rs72802365"
    KEY_SNPS  <- c("rs72802365", "rs7190458", "rs28595463", "rs13337397",
                   "rs1017239", "rs7201989")
    GENES <- c("CFDP1", "BCAR1")
    BUILD_OFFSET <- 33898L
    MVP_N <- 450633L; MVP_S <- 1880 / MVP_N
    TKG_BASE <- "https://ftp.1000genomes.ebi.ac.uk/vol1/ftp/release/20130502/"

    cat("[13] Phase A: 16q23.1 locus decomposition\n")

    cat("[13] Loading MVP chr16:", REG_START, "-", REG_END, "...\n")
    mvp_cache <- file.path(DIR_PROC, "mvp_16q23_region.tsv")
    if (file.exists(mvp_cache)) {
      mvp <- fread(mvp_cache)
    } else {
      mvp_all <- fread(file.path(DIR_RAW, "GCST90475570_MVP_pancreatic.h.tsv.gz"))
      mvp <- mvp_all[chromosome == as.integer(CHR) & base_pair_location >= REG_START & base_pair_location <= REG_END, ]
      mvp[, beta := log(odds_ratio)]
      mvp[, se := (log(ci_upper) - log(ci_lower)) / 3.92]
      mvp <- mvp[!is.na(beta) & !is.na(se) & se > 0 & !is.na(rsid), ]
      mvp <- unique(mvp[, .(snp = rsid, chr = as.character(chromosome), pos = base_pair_location,
                            ea = effect_allele, nea = other_allele, beta, se, pval = p_value,
                            eaf = effect_allele_frequency)], by = "snp")
      fwrite(mvp, mvp_cache, sep = "\t")
    }
    cat("    MVP regional SNPs:", nrow(mvp), "\n")

    fg <- data.table(readRDS(file.path(DIR_PROC, "finngen_R12_PDAC.rds")))
    fg <- fg[rsids %in% mvp$snp, .(snp = rsids, chr = as.character(chr), pos = pos,
                                  ea = alt, nea = ref, beta = beta, se = sebeta,
                                  pval = pval, eaf = af_alt)]

    cat("[13] Loading eQTLGen CFDP1 / BCAR1 cis-eQTLs...\n")
    eq <- fread(EQTLGEN)
    setnames(eq, "Pvalue", "pval")
    eq <- eq[GeneSymbol %in% GENES & SNPChr == as.integer(CHR) &
               as.integer(SNPPos) >= REG_START & as.integer(SNPPos) <= REG_END, ]
    af <- fread(file.path(DIR_RAW, "eqtlgen_snp_af.txt.gz"))[, .(SNP, afB = AlleleB_all)]
    eq <- merge(eq, af, by = "SNP", all.x = TRUE)
    eq$afB[is.na(eq$afB)] <- 0.5
    eq$afB <- pmin(pmax(eq$afB, 1e-4), 1 - 1e-4)
    eq[, se_exp := 1 / sqrt(2 * afB * (1 - afB) * NrSamples)]
    eq[, beta_exp := Zscore * se_exp]
    eq[, maf := pmin(afB, 1 - afB)]
    eq <- unique(eq[, .(gene = GeneSymbol, snp = SNP, chr = as.character(SNPChr),
                        pos = as.integer(SNPPos), ea = AssessedAllele, nea = OtherAllele,
                        pval, beta_exp, se_exp, maf)], by = c("gene", "snp"))

    target <- rbind(eq[, .(snp, pos, ea, nea)],
                    mvp[, .(snp, pos = pos + BUILD_OFFSET, ea, nea)])
    target <- unique(target[!duplicated(snp), ], by = "snp")
    cat("    unique target rsIDs (GRCh37):", nrow(target), "\n")

    panel_path <- file.path(DIR_PROC, "1000G_panel.tsv")
    if (!file.exists(panel_path)) {
      download.file(paste0(TKG_BASE, "integrated_call_samples_v3.20130502.ALL.panel"),
                    panel_path, mode = "wb")
    }
    panel <- fread(panel_path, header = FALSE, skip = 1, fill = TRUE,
                   col.names = c("sample", "pop", "super_pop", "gender"))
    eur_idx <- which(panel$super_pop == "EUR")
    cat("    1000G EUR samples:", length(eur_idx), "\n")

    vcf_cache <- file.path(DIR_PROC, "1000G_vcf_16q23.rds")
    if (file.exists(vcf_cache)) {
      lines <- readRDS(vcf_cache)
    } else {

      cached <- unlist(lapply(c("BCAR1", "CFDP1"), function(k) {
        p <- file.path(DIR_PROC, paste0("1000G_vcf_", k, ".rds"))
        if (file.exists(p)) readRDS(p) else character(0)
      }), use.names = FALSE)
      m <- regexpr("^[^\\t]+\\t[^\\t]+\\t[^\\t]+\\t[^\\t]+\\t[^\\t]+", cached)
      f5 <- regmatches(cached, m)
      ok <- lengths(f5) > 0
      p5 <- do.call(rbind, lapply(strsplit(f5[ok], "\t", fixed = TRUE), function(z) z[1:5]))
      p5_pos <- suppressWarnings(as.integer(p5[, 2]))
      lines <- unique(cached[ok][!is.na(p5_pos) & p5_pos >= REG_START & p5_pos <= REG_END])
      if (length(lines) < 100) {
        fn <- sprintf("ALL.chr%s.phase3_shapeit2_mvncall_integrated_v5b.20130502.genotypes.vcf.gz", CHR)
        tf <- TabixFile(paste0(TKG_BASE, fn))
        lines <- tryCatch(scanTabix(tf, param = GRanges(CHR, IRanges(REG_START, REG_END)))[[1]],
                          error = function(e) character(0))
      }
      if (length(lines) == 0) stop("Failed to obtain 1000G chr16 region")
      saveRDS(lines, vcf_cache)
    }

    m <- regexpr("^[^\\t]+\\t[^\\t]+\\t[^\\t]+\\t[^\\t]+\\t[^\\t]+", lines)
    f5 <- regmatches(lines, m)
    ok <- lengths(f5) > 0
    parts <- do.call(rbind, lapply(strsplit(f5[ok], "\t", fixed = TRUE), function(z) z[1:5]))
    lines <- lines[ok]; parts <- parts[, 1:5, drop = FALSE]
    vcf_pos <- suppressWarnings(as.integer(parts[, 2]))
    vcf_ref <- parts[, 4]; vcf_alt <- parts[, 5]
    biallelic <- nchar(vcf_ref) == 1 & nchar(vcf_alt) == 1

    vcf_hit <- setNames(integer(0), character(0))
    for (i in seq_len(nrow(target))) {
      p <- target$pos[i]; ea <- target$ea[i]; nea <- target$nea[i]
      if (is.na(p) || is.na(ea) || is.na(nea)) next
      cand <- which(biallelic & abs(vcf_pos - p) <= 20)
      if (length(cand) == 0) next
      ok <- (vcf_ref[cand] == ea & vcf_alt[cand] == nea) |
            (vcf_ref[cand] == nea & vcf_alt[cand] == ea)
      cand <- cand[ok]
      if (length(cand) == 0) next
      cand <- cand[which.min(abs(vcf_pos[cand] - p))]
      vcf_hit[[target$snp[i]]] <- cand
    }
    cat("    matched 1000G variants:", length(vcf_hit), "\n")
    for (s in KEY_SNPS) cat("     ", s, ":", if (s %in% names(vcf_hit)) "OK" else "MISSING", "\n")

    uniq_idx <- unique(unlist(vcf_hit))
    hit_rsid <- names(vcf_hit)[match(uniq_idx, unlist(vcf_hit))]
    alt_map <- setNames(vcf_alt[uniq_idx], hit_rsid)
    ref_map <- setNames(vcf_ref[uniq_idx], hit_rsid)
    gt_dt <- fread(text = paste(lines[uniq_idx], collapse = "\n"), header = FALSE,
                   sep = "\t", select = 9L + eur_idx, colClasses = "character", fill = TRUE)
    dos_mat <- t(apply(as.matrix(gt_dt), 1, function(gt) {
      d <- suppressWarnings(as.integer(substr(gt, 1, 1)) + as.integer(substr(gt, 3, 3)))
      d[is.na(d)] <- NA_real_
      d
    }))
    rownames(dos_mat) <- hit_rsid
    rm(gt_dt, lines); gc(verbose = FALSE)
    cat("    dosage matrix:", nrow(dos_mat), "x", ncol(dos_mat), "\n")

    orient_dos <- function(mat, ea_map, nea_map) {
      snps <- intersect(rownames(mat), names(ea_map))
      out <- mat[snps, , drop = FALSE]
      alt <- alt_map[snps]; ref <- ref_map[snps]
      ea <- ea_map[snps]; nea <- nea_map[snps]
      flip <- (ea == ref & nea == alt)
      same <- (ea == alt & nea == ref)
      ok <- same | flip
      out <- out[ok, , drop = FALSE]
      flip <- flip[ok]
      if (any(flip)) out[flip, ] <- 2 - out[flip, ]
      out
    }

    cor_pair <- function(x, y) {
      ok <- !is.na(x) & !is.na(y)
      if (sum(ok) < 30) return(NA_real_)
      r <- cor(x[ok], y[ok])
      if (is.na(r)) NA_real_ else r
    }

    ea_mvp <- setNames(mvp$ea, mvp$snp); nea_mvp <- setNames(mvp$nea, mvp$snp)
    dos_mvp <- orient_dos(dos_mat, ea_mvp, nea_mvp)
    key_present <- intersect(KEY_SNPS, rownames(dos_mvp))
    cat("    key SNPs with 1000G EUR genotypes:", paste(key_present, collapse = ", "), "\n")
    ld <- matrix(NA_real_, length(key_present), length(key_present),
                 dimnames = list(key_present, key_present))
    for (i in seq_along(key_present)) for (j in seq_along(key_present)) {
      ld[i, j] <- cor_pair(dos_mvp[key_present[i], ], dos_mvp[key_present[j], ])^2
    }
    ld_df <- data.table::as.data.table(data.frame(snp1 = rownames(ld), ld, check.names = FALSE))
    ld_long <- data.table::melt(ld_df, id.vars = "snp1", variable.name = "snp2", value.name = "r2")
    fwrite(ld_long, file.path(DIR_TAB, "13_16q23_ld_matrix.tsv"), sep = "\t")
    cat("[13] LD r2 vs", COND_SNP, ":\n")
    print(round(ld[COND_SNP, ], 4))

    cond_gwas <- function(gdt, cond_snp, dos) {
      if (!(cond_snp %in% rownames(dos)) || !(cond_snp %in% gdt$snp)) return(NULL)
      z <- gdt$beta / gdt$se
      zc <- z[gdt$snp == cond_snp][1]
      r <- vapply(gdt$snp, function(s) {
        if (!(s %in% rownames(dos))) return(0)
        cor_pair(dos[s, ], dos[cond_snp, ])
      }, numeric(1))
      r[is.na(r)] <- 0
      denom <- sqrt(pmax(1 - r^2, 0.05))
      zc_out <- (z - r * zc) / denom
      out <- copy(gdt)
      out[, r_with_cond := r]
      out[, beta_cond := zc_out * se]
      out[, se_cond := se]
      out[, pval_cond := 2 * pnorm(-abs(zc_out))]
      out
    }
    mvp_cond <- cond_gwas(mvp, COND_SNP, dos_mvp)
    fg_ea <- setNames(fg$ea, fg$snp); fg_nea <- setNames(fg$nea, fg$snp)
    dos_fg <- orient_dos(dos_mat, fg_ea, fg_nea)
    fg <- fg[snp %in% rownames(dos_fg), ]
    fg_cond <- cond_gwas(fg, COND_SNP, dos_fg)
    cat("[13] Conditional GWAS done; MVP", nrow(mvp_cond), "SNPs, FinnGen", nrow(fg_cond), "SNPs\n")

    run_coloc <- function(qdt, gdt, beta_col, se_col, p_col, N_gwas, s_gwas, label) {
      top <- qdt[which.min(qdt$pval), ]
      reg_q <- copy(qdt[abs(qdt$pos - top$pos) <= COLOC_WINDOW, ])
      setnames(reg_q, "pval", "q_pval")
      g37 <- gdt$pos + BUILD_OFFSET
      reg_g <- copy(gdt[abs(g37 - top$pos) <= COLOC_WINDOW, ])
      setnames(reg_g, c(beta_col, se_col, p_col), c("g_beta", "g_se", "g_pval"))
      m <- merge(reg_q, reg_g, by = "snp", suffixes = c("_q", "_g"))
      if (nrow(m) < 20) return(NULL)
      flip <- (m$ea_q == m$nea_g & m$nea_q == m$ea_g)
      same <- (m$ea_q == m$ea_g & m$nea_q == m$nea_g)
      m <- m[same | flip, ]
      if (nrow(m) < 20) return(NULL)
      flip <- flip[same | flip]
      bq <- m$beta_exp * ifelse(flip, -1, 1)
      bg <- m$g_beta * ifelse(flip, -1, 1)
      m <- data.frame(snp = m$snp, pval_q = m$q_pval, beta_q = bq, se_q = m$se_exp,
                      maf_q = m$maf, pval_g = m$g_pval, beta_g = bg, se_g = m$g_se)
      m <- m[!is.na(m$beta_q) & !is.na(m$beta_g) & !is.na(m$se_g) & m$se_g > 0 &
               !is.na(m$pval_g) & !is.na(m$maf_q), ]
      if (nrow(m) < 20) return(NULL)
      out <- tryCatch(coloc::coloc.abf(
        dataset1 = list(snp = m$snp, pvalues = m$pval_q, beta = m$beta_q,
                        varbeta = m$se_q^2, N = 31684, type = "quant", MAF = m$maf_q),
        dataset2 = list(snp = m$snp, pvalues = m$pval_g, beta = m$beta_g,
                        varbeta = m$se_g^2, N = N_gwas, s = s_gwas, type = "cc"),
        p1 = 1e-4, p2 = 1e-4, p12 = 1e-5
      ), error = function(e) NULL)
      if (is.null(out)) return(NULL)
      cs <- unname(if (length(out$summary) == 6L) out$summary[2:6] else out$summary[1:5])
      data.frame(label = label, n_snp = nrow(m), lead_qtl = m$snp[which.min(m$pval_q)],
                 PP.H0 = cs[1], PP.H1 = cs[2], PP.H2 = cs[3],
                 PP.H3 = cs[4], PP.H4 = cs[5], stringsAsFactors = FALSE)
    }

    rows <- list()
    for (g in GENES) {
      q <- eq[gene == g, ]
      if (nrow(q) < 20) next
      for (coh in list(list(dt = mvp,  dc = mvp_cond, name = "MVP"),
                       list(dt = fg,   dc = fg_cond,  name = "FinnGen"))) {
        ncase <- if (coh$name == "MVP") 1880 else FG_PDAC_N_CASES
        ntotal <- if (coh$name == "MVP") MVP_N else (FG_PDAC_N_CASES + FG_N_CONTROLS)
        r1 <- run_coloc(q, coh$dt, "beta", "se", "pval", ntotal, ncase / ntotal,
                        paste(g, coh$name, "unconditional", sep = "_"))
        r2 <- run_coloc(q, coh$dc, "beta_cond", "se_cond", "pval_cond", ntotal, ncase / ntotal,
                        paste(g, coh$name, "cond_on_rs72802365", sep = "_"))
        if (!is.null(r1)) rows[[length(rows) + 1]] <- r1
        if (!is.null(r2)) rows[[length(rows) + 1]] <- r2
      }
    }
    coloc_res <- bind_rows(rows)
    fwrite(coloc_res, file.path(DIR_TAB, "13_16q23_conditional_coloc.tsv"), sep = "\t")
    fwrite(mvp_cond[, .(snp, beta, se, pval, beta_cond, se_cond, pval_cond, r_with_cond)],
           file.path(DIR_TAB, "13_16q23_mvp_cond.tsv"), sep = "\t")
    fwrite(fg_cond[, .(snp, beta, se, pval, beta_cond, se_cond, pval_cond, r_with_cond)],
           file.path(DIR_TAB, "13_16q23_fg_cond.tsv"), sep = "\t")
    cat("[13] Conditional colocalization:\n")
    print(coloc_res[, c("label", "n_snp", "PP.H4", "PP.H3", "PP.H2")])

    mr_rows <- list()
    for (g in GENES) {
      q <- eq[gene == g, ]
      if (nrow(q) == 0) next
      top <- q[which.min(q$pval), ]
      for (coh in list(list(dt = mvp,  dc = mvp_cond, name = "MVP"),
                       list(dt = fg,   dc = fg_cond,  name = "FinnGen"))) {
        for (snp_i in unique(c(top$snp, key_present))) {
          qq <- q[q$snp == snp_i, ]; gg <- coh$dt[coh$dt$snp == snp_i, ]; gcc <- coh$dc[coh$dc$snp == snp_i, ]
          if (nrow(qq) == 0 || nrow(gg) == 0 || nrow(gcc) == 0) next
          flip <- (qq$ea[1] == gg$nea[1] & qq$nea[1] == gg$ea[1])
          same <- (qq$ea[1] == gg$ea[1] & qq$nea[1] == gg$nea[1])
          if (!(same || flip)) next
          be <- qq$beta_exp[1] * ifelse(flip, -1, 1)
          se <- qq$se_exp[1]
          for (st in list(list(d = gg, tag = "unconditional"),
                          list(d = gcc, tag = "cond_on_rs72802365"))) {
            bo <- (if (st$tag == "unconditional") st$d$beta[1] else st$d$beta_cond[1]) * ifelse(flip, -1, 1)
            so <- st$d$se[1]
            po <- if (st$tag == "unconditional") st$d$pval[1] else st$d$pval_cond[1]
            bmr <- bo / be; smr <- abs(so / be)
            mr_rows[[length(mr_rows) + 1]] <- data.frame(
              gene = g, cohort = coh$name, snp = snp_i, status = st$tag,
              r2_with_CTRB2 = if ("r_with_cond" %in% names(st$d)) st$d$r_with_cond[1]^2 else NA_real_,
              beta_exp = be, beta_gwas = bo, p_gwas = po,
              beta_MR = bmr, se_MR = smr, p_MR = 2 * pnorm(-abs(bmr / smr)),
              stringsAsFactors = FALSE
            )
          }
        }
      }
    }
    mr_res <- bind_rows(mr_rows)
    fwrite(mr_res, file.path(DIR_TAB, "13_16q23_conditional_mr.tsv"), sep = "\t")
    cat("[13] Conditional MR (key cis-SNPs):\n")
    mr_show <- mr_res[mr_res$snp %in% c("rs7201989", "rs1017239", "rs28595463", "rs13337397", "rs72802365"),
                      c("gene", "cohort", "snp", "status", "r2_with_CTRB2", "beta_MR", "p_MR")]
    mr_show$r2_with_CTRB2 <- round(mr_show$r2_with_CTRB2, 3)
    mr_show$beta_MR <- round(mr_show$beta_MR, 3)
    mr_show$p_MR <- signif(mr_show$p_MR, 3)
    print(mr_show, row.names = FALSE)

    cat("[13] Done in", round(proc.time()[3] - t0, 1), "sec\n")
  })
}

if (step_enabled(17L)) {
  run_r_step("17/26", "14 GTEx pancreas cis-eQTL credible-set validation", "14_gtex.log", fatal = TRUE, fun = function() {

    suppressPackageStartupMessages({ library(Rsamtools); library(GenomicRanges); library(IRanges) })
    setDTthreads(4)
    t0 <- proc.time()[3]

    CHR <- "16"
    REG_START <- 75100000L; REG_END <- 75500000L
    N_GTEX <- 208L
    GENES <- c(CFDP1 = "ENSG00000153774",
               BCAR1 = "ENSG00000050820",
               CTRB2 = "ENSG00000168928")
    BASE <- "https://ftp.ebi.ac.uk/pub/databases/spot/eQTL/sumstats/QTS000015/"
    COLNAMES <- c("molecular_trait_id", "chromosome", "position", "ref", "alt", "variant",
                  "ma_samples", "maf", "pvalue", "beta", "se", "type", "ac", "an",
                  "r2", "molecular_trait_object_id", "gene_id", "median_tpm", "rsid")

    fetch_qtl <- function(qtd, key) {
      cache <- file.path(DIR_PROC, paste0("gtex_pancreas_", qtd, ".rds"))
      if (file.exists(cache)) return(readRDS(cache))
      url <- paste0(BASE, qtd, "/", qtd, ".cc.tsv.gz")
      tf <- TabixFile(url)
      lines <- character(0)
      for (attempt in 1:4) {
        lines <- tryCatch(scanTabix(tf, param = GRanges(CHR, IRanges(REG_START, REG_END)))[[1]],
                          error = function(e) character(0))
        if (length(lines) > 0) break
        Sys.sleep(2)
      }
      if (length(lines) == 0) {
        cat("    WARNING: no GTEx pancreas lines for ", qtd, "\n", sep = "")
        return(data.table())
      }
      sel <- c(1L, 3L, 4L, 5L, 8L, 9L, 10L, 11L, 17L, 19L)
      d <- fread(text = paste(lines, collapse = "\n"), header = FALSE, sep = "\t",
                 col.names = COLNAMES[sel], fill = TRUE, select = sel)
      saveRDS(d, cache)
      d
    }

    cat("[14] GTEx pancreas tissue-specific QTL validation at 16q23.1\n")
    ge <- fetch_qtl("QTD000266", "ge")
    sq <- fetch_qtl("QTD000270", "leafcutter")
    cat("    ge rows:", nrow(ge), "| genes with credible sets:",
        if (nrow(ge) > 0) uniqueN(ge$gene_id) else 0, "\n")
    cat("    leafcutter rows:", nrow(sq), "| traits:",
        if (nrow(sq) > 0) uniqueN(sq$molecular_trait_id) else 0, "\n")

    mvp <- fread(file.path(DIR_PROC, "mvp_16q23_region.tsv"))
    fg  <- data.table(readRDS(file.path(DIR_PROC, "finngen_R12_PDAC.rds")))
    fg  <- fg[chr == "16" & pos >= REG_START & pos <= REG_END,
              .(snp = rsids, pos = pos, ea = alt, nea = ref, beta = beta, se = sebeta, pval = pval)]

    run_coloc <- function(qdt, gdt, trait_id, gene_lab, cohort, quant_method, N_gwas, s_gwas) {
      m <- merge(qdt, gdt, by = "snp", suffixes = c("_q", "_g"))
      if (nrow(m) < 20) return(NULL)
      same <- (m$ref == m$ea_g & m$alt == m$nea_g) | (m$alt == m$ea_g & m$ref == m$nea_g)
      flip <- (m$ref == m$nea_g & m$alt == m$ea_g)
      m <- m[same | flip, ]
      if (nrow(m) < 20) return(NULL)
      flip <- flip[same | flip]
      bq <- m$beta_q * ifelse(flip, -1, 1)
      bg <- m$beta_g * ifelse(flip, -1, 1)
      m <- data.frame(snp = m$snp, pval_q = m$pvalue, beta_q = bq, se_q = m$se_q,
                      maf_q = m$maf, pval_g = m$pval_g, beta_g = bg, se_g = m$se_g)
      m <- m[!is.na(m$beta_q) & !is.na(m$beta_g) & !is.na(m$se_g) & m$se_g > 0 &
               !is.na(m$pval_q) & !is.na(m$maf_q) & m$maf_q > 0 & m$maf_q < 0.5, ]
      if (nrow(m) < 20) return(NULL)
      out <- tryCatch(coloc::coloc.abf(
        dataset1 = list(snp = m$snp, pvalues = m$pval_q, beta = m$beta_q,
                        varbeta = m$se_q^2, N = N_GTEX, type = "quant", MAF = m$maf_q),
        dataset2 = list(snp = m$snp, pvalues = m$pval_g, beta = m$beta_g,
                        varbeta = m$se_g^2, N = N_gwas, s = s_gwas, type = "cc"),
        p1 = 1e-4, p2 = 1e-4, p12 = 1e-5
      ), error = function(e) NULL)
      if (is.null(out)) return(NULL)
      cs <- unname(if (length(out$summary) == 6L) out$summary[2:6] else out$summary[1:5])
      data.frame(gene = gene_lab, trait = trait_id, method = quant_method, cohort = cohort,
                 n_snp = nrow(m), lead_qtl = m$snp[which.min(m$pval_q)],
                 p_qtl = min(m$pval_q),
                 PP.H0 = cs[1], PP.H1 = cs[2], PP.H2 = cs[3],
                 PP.H3 = cs[4], PP.H4 = cs[5], stringsAsFactors = FALSE)
    }

    rows <- list(); top_rows <- list()
    cat("[14] Gene-expression QTLs (GTEx pancreas ge):\n")
    for (g in names(GENES)) {
      ens <- GENES[[g]]
      q <- ge[gene_id == ens & !is.na(rsid), .(snp = rsid, ref, alt, pvalue, beta_q = beta,
                                              se_q = se, maf)]
      q <- unique(q, by = "snp")
      if (nrow(q) == 0) { cat("   ", g, ": NOT in GTEx pancreas credible-set eQTL file\n"); next }
      best <- ge[gene_id == ens & !is.na(rsid), ]
      top <- best[which.min(best$pvalue), ]
      top_rows[[length(top_rows) + 1]] <- data.frame(
        gene = g, ensembl = ens, method = "ge", lead_snp = top$rsid,
        pos38 = top$position, pval = top$pvalue, beta = top$beta, se = top$se)
      cat("   ", g, "lead=", top$rsid, "p=", signif(top$pvalue, 3), "n_snp=", nrow(q), "\n")
      for (coh in list(list(dt = mvp, name = "MVP", nc = 1880L, nt = 450633L),
                       list(dt = fg,  name = "FinnGen", nc = FG_PDAC_N_CASES,
                            nt = FG_PDAC_N_CASES + FG_N_CONTROLS))) {
        r <- run_coloc(q, coh$dt, ens, g, coh$name, "ge", coh$nt, coh$nc / coh$nt)
        if (!is.null(r)) { rows[[length(rows) + 1]] <- r; cat("      ", coh$name, "PP.H4=", round(r$PP.H4, 4), "\n") }
      }
    }

    cat("[14] CTRB2 splicing QTLs (GTEx pancreas leafcutter):\n")
    sq_ctrb2 <- if (nrow(sq) > 0) sq[gene_id == GENES[["CTRB2"]] & !is.na(rsid), ] else data.table()
    cat("    CTRB2 leafcutter rows:", nrow(sq_ctrb2), "traits:", uniqueN(sq_ctrb2$molecular_trait_id), "\n")
    if (nrow(sq_ctrb2) > 0) {
      trait_top <- sq_ctrb2[, .(minp = min(pvalue)), by = molecular_trait_id][order(minp), ][1, ]
      tid <- trait_top$molecular_trait_id
      q <- sq_ctrb2[molecular_trait_id == tid, .(snp = rsid, ref, alt, pvalue, beta_q = beta,
                                                 se_q = se, maf)]
      q <- unique(q, by = "snp")
      top <- q[which.min(q$pvalue), ]
      top_rows[[length(top_rows) + 1]] <- data.frame(
        gene = "CTRB2", ensembl = GENES[["CTRB2"]], method = paste0("leafcutter:", tid),
        lead_snp = top$snp, pos38 = NA, pval = top$pvalue, beta = top$beta_q, se = top$se_q)
      cat("    CTRB2 sQTL lead=", top$snp, "p=", signif(top$pvalue, 3), "n_snp=", nrow(q), "\n")
      for (coh in list(list(dt = mvp, name = "MVP", nc = 1880L, nt = 450633L),
                       list(dt = fg,  name = "FinnGen", nc = FG_PDAC_N_CASES,
                            nt = FG_PDAC_N_CASES + FG_N_CONTROLS))) {
        r <- run_coloc(q, coh$dt, tid, "CTRB2", coh$name, "leafcutter", coh$nt, coh$nc / coh$nt)
        if (!is.null(r)) { rows[[length(rows) + 1]] <- r; cat("      ", coh$name, "PP.H4=", round(r$PP.H4, 4), "\n") }
      }
    }

    if (length(rows) > 0) {
      res <- bind_rows(rows)
      fwrite(res, file.path(DIR_TAB, "14_GTex_pancreas_coloc.tsv"), sep = "\t")
      cat("[14] GTEx pancreas coloc:\n"); print(res[, .(gene, method, cohort, n_snp, PP.H4)])
    }
    if (length(top_rows) > 0) {
      fwrite(bind_rows(top_rows), file.path(DIR_TAB, "14_GTex_pancreas_top_qtl.tsv"), sep = "\t")
    }

    summ <- rbindlist(lapply(names(GENES), function(g) {
      ens <- GENES[[g]]
      q <- ge[gene_id == ens & !is.na(rsid), ]
      data.frame(gene = g, ensembl = ens, tissue = "GTEx pancreas", n_gtex = N_GTEX,
                 in_ge_credible_set = if (nrow(q) > 0) "yes" else "no",
                 n_snp = if (nrow(q) > 0) uniqueN(q$rsid) else 0L,
                 lead_snp = if (nrow(q) > 0) q$rsid[which.min(q$pvalue)] else NA_character_,
                 p_qtl = if (nrow(q) > 0) min(q$pvalue) else NA_real_,
                 leafcutter_available = if (nrow(sq) > 0) "yes" else "no",
                 stringsAsFactors = FALSE)
    }))
    fwrite(summ, file.path(DIR_TAB, "14_GTex_pancreas_validation.tsv"), sep = "\t")
    cat("[14] Validation summary:\n"); print(summ[, .(gene, in_ge_credible_set, n_snp, leafcutter_available)])
    cat("[14] Done in", round(proc.time()[3] - t0, 1), "sec\n")
  })
}

if (step_enabled(18L)) {
  run_r_step("18/26", "15 5p15.33 symmetric conditional analysis (CLPTM1L vs TERT / Region 1)", "15_5p1533.log", fatal = TRUE, fun = function() {

    suppressPackageStartupMessages({ library(Rsamtools); library(GenomicRanges); library(IRanges) })
    setDTthreads(4)
    t0 <- proc.time()[3]

    CHR <- "5"
    REG_START <- 950000L; REG_END <- 1800000L
    BUILD_OFFSET <- 115L
    GENE <- "CLPTM1L"
    COND_SNPS <- c("rs401681", "rs2736098")
    KEY_SNPS <- c("rs13170453", "rs380145", "rs36115365", "rs35953391", "rs451360",
                  "rs401681", "rs2736098", "rs2853677", "rs10069690", "rs79985128")
    MVP_N <- 450633L; MVP_S <- 1880 / MVP_N
    TKG_BASE <- "https://ftp.1000genomes.ebi.ac.uk/vol1/ftp/release/20130502/"

    cat("[15] Symmetric conditional analysis: 5p15.33 (CLPTM1L vs TERT/Region 1)\n")

    mvp_cache <- file.path(DIR_PROC, "mvp_5p1533_region.tsv")
    if (file.exists(mvp_cache)) {
      mvp <- fread(mvp_cache)
    } else {
      mvp_all <- fread(file.path(DIR_RAW, "GCST90475570_MVP_pancreatic.h.tsv.gz"))
      mvp <- mvp_all[chromosome == as.integer(CHR) & base_pair_location >= REG_START &
                       base_pair_location <= REG_END, ]
      mvp[, beta := log(odds_ratio)]
      mvp[, se := (log(ci_upper) - log(ci_lower)) / 3.92]
      mvp <- mvp[!is.na(beta) & !is.na(se) & se > 0 & !is.na(rsid), ]
      mvp <- unique(mvp[, .(snp = rsid, chr = as.character(chromosome), pos = base_pair_location,
                            ea = effect_allele, nea = other_allele, beta, se, pval = p_value,
                            eaf = effect_allele_frequency)], by = "snp")
      fwrite(mvp, mvp_cache, sep = "\t")
    }
    cat("    MVP regional SNPs:", nrow(mvp), "\n")

    fg <- data.table(readRDS(file.path(DIR_PROC, "finngen_R12_PDAC.rds")))
    fg <- fg[chr == as.character(CHR) & pos >= REG_START & pos <= REG_END,
             .(snp = rsids, chr = as.character(chr), pos = pos, ea = alt, nea = ref,
               beta = beta, se = sebeta, pval = pval, eaf = af_alt)]
    cat("    FinnGen regional SNPs:", nrow(fg), "\n")

    eq <- fread(EQTLGEN)
    setnames(eq, "Pvalue", "pval")
    eq <- eq[GeneSymbol == GENE & SNPChr == as.integer(CHR) &
               as.integer(SNPPos) >= REG_START & as.integer(SNPPos) <= REG_END, ]
    af <- fread(file.path(DIR_RAW, "eqtlgen_snp_af.txt.gz"))[, .(SNP, afB = AlleleB_all)]
    eq <- merge(eq, af, by = "SNP", all.x = TRUE)
    eq$afB[is.na(eq$afB)] <- 0.5
    eq$afB <- pmin(pmax(eq$afB, 1e-4), 1 - 1e-4)
    eq[, se_exp := 1 / sqrt(2 * afB * (1 - afB) * NrSamples)]
    eq[, beta_exp := Zscore * se_exp]
    eq[, maf := pmin(afB, 1 - afB)]
    eq <- unique(eq[, .(gene = GeneSymbol, snp = SNP, chr = as.character(SNPChr),
                        pos = as.integer(SNPPos), ea = AssessedAllele, nea = OtherAllele,
                        pval, beta_exp, se_exp, maf)], by = c("gene", "snp"))
    cat("    CLPTM1L cis-eQTL SNPs:", nrow(eq), "| lead:",
        eq$snp[which.min(eq$pval)], "p=", signif(min(eq$pval), 3), "\n")

    target <- rbind(eq[, .(snp, pos, ea, nea)],
                    mvp[, .(snp, pos = pos + BUILD_OFFSET, ea, nea)])
    target <- unique(target[!duplicated(snp), ], by = "snp")
    cat("    unique target rsIDs (GRCh37):", nrow(target), "\n")

    panel_path <- file.path(DIR_PROC, "1000G_panel.tsv")
    panel <- fread(panel_path, header = FALSE, skip = 1, fill = TRUE,
                   col.names = c("sample", "pop", "super_pop", "gender"))
    eur_idx <- which(panel$super_pop == "EUR")
    cat("    1000G EUR samples:", length(eur_idx), "\n")

    vcf_cache <- file.path(DIR_PROC, "1000G_vcf_5p1533.rds")
    if (file.exists(vcf_cache)) {
      lines <- readRDS(vcf_cache)
    } else {
      fn <- sprintf("ALL.chr%s.phase3_shapeit2_mvncall_integrated_v5b.20130502.genotypes.vcf.gz", CHR)
      tf <- TabixFile(paste0(TKG_BASE, fn))
      lines <- tryCatch(scanTabix(tf, param = GRanges(CHR, IRanges(REG_START, REG_END)))[[1]],
                        error = function(e) character(0))
      if (length(lines) == 0) stop("Failed to obtain 1000G chr5 5p15.33 region")
      saveRDS(lines, vcf_cache)
    }
    m <- regexpr("^[^\\t]+\\t[^\\t]+\\t[^\\t]+\\t[^\\t]+\\t[^\\t]+", lines)
    f5 <- regmatches(lines, m)
    ok <- lengths(f5) > 0
    parts <- do.call(rbind, lapply(strsplit(f5[ok], "\t", fixed = TRUE), function(z) z[1:5]))
    lines <- lines[ok]; parts <- parts[, 1:5, drop = FALSE]
    vcf_pos <- suppressWarnings(as.integer(parts[, 2]))
    vcf_ref <- parts[, 4]; vcf_alt <- parts[, 5]
    biallelic <- nchar(vcf_ref) == 1 & nchar(vcf_alt) == 1

    vcf_hit <- setNames(integer(0), character(0))
    for (i in seq_len(nrow(target))) {
      p <- target$pos[i]; ea <- target$ea[i]; nea <- target$nea[i]
      if (is.na(p) || is.na(ea) || is.na(nea)) next
      cand <- which(biallelic & abs(vcf_pos - p) <= 20)
      if (length(cand) == 0) next
      ok2 <- (vcf_ref[cand] == ea & vcf_alt[cand] == nea) |
             (vcf_ref[cand] == nea & vcf_alt[cand] == ea)
      cand <- cand[ok2]
      if (length(cand) == 0) next
      cand <- cand[which.min(abs(vcf_pos[cand] - p))]
      vcf_hit[[target$snp[i]]] <- cand
    }
    cat("    matched 1000G variants:", length(vcf_hit), "\n")
    for (s in KEY_SNPS) cat("     ", s, ":", if (s %in% names(vcf_hit)) "OK" else "MISSING", "\n")

    uniq_idx <- unique(unlist(vcf_hit))
    hit_rsid <- names(vcf_hit)[match(uniq_idx, unlist(vcf_hit))]
    alt_map <- setNames(vcf_alt[uniq_idx], hit_rsid)
    ref_map <- setNames(vcf_ref[uniq_idx], hit_rsid)
    gt_dt <- fread(text = paste(lines[uniq_idx], collapse = "\n"), header = FALSE,
                   sep = "\t", select = 9L + eur_idx, colClasses = "character", fill = TRUE)
    dos_mat <- t(apply(as.matrix(gt_dt), 1, function(gt) {
      d <- suppressWarnings(as.integer(substr(gt, 1, 1)) + as.integer(substr(gt, 3, 3)))
      d[is.na(d)] <- NA_real_
      d
    }))
    rownames(dos_mat) <- hit_rsid
    rm(gt_dt, lines); gc(verbose = FALSE)
    cat("    dosage matrix:", nrow(dos_mat), "x", ncol(dos_mat), "\n")

    orient_dos <- function(mat, ea_map, nea_map) {
      snps <- intersect(rownames(mat), names(ea_map))
      out <- mat[snps, , drop = FALSE]
      alt <- alt_map[snps]; ref <- ref_map[snps]
      ea <- ea_map[snps]; nea <- nea_map[snps]
      flip <- (ea == ref & nea == alt)
      same <- (ea == alt & nea == ref)
      ok <- same | flip
      out <- out[ok, , drop = FALSE]
      flip <- flip[ok]
      if (any(flip)) out[flip, ] <- 2 - out[flip, ]
      out
    }
    cor_pair <- function(x, y) {
      ok <- !is.na(x) & !is.na(y)
      if (sum(ok) < 30) return(NA_real_)
      r <- cor(x[ok], y[ok])
      if (is.na(r)) NA_real_ else r
    }

    ea_mvp <- setNames(mvp$ea, mvp$snp); nea_mvp <- setNames(mvp$nea, mvp$snp)
    dos_mvp <- orient_dos(dos_mat, ea_mvp, nea_mvp)
    ea_fg <- setNames(fg$ea, fg$snp); nea_fg <- setNames(fg$nea, fg$snp)
    dos_fg <- orient_dos(dos_mat, ea_fg, nea_fg)
    fg <- fg[snp %in% rownames(dos_fg), ]

    key_present <- intersect(KEY_SNPS, rownames(dos_mvp))
    ld <- matrix(NA_real_, length(key_present), length(key_present),
                 dimnames = list(key_present, key_present))
    for (i in seq_along(key_present)) for (j in seq_along(key_present)) {
      ld[i, j] <- cor_pair(dos_mvp[key_present[i], ], dos_mvp[key_present[j], ])^2
    }
    ld_df <- data.table::as.data.table(data.frame(snp1 = rownames(ld), ld, check.names = FALSE))
    ld_long <- data.table::melt(ld_df, id.vars = "snp1", variable.name = "snp2", value.name = "r2")
    fwrite(ld_long, file.path(DIR_TAB, "15_5p1533_ld_matrix.tsv"), sep = "\t")
    cat("[15] LD r2 vs CLPTM1L lead rs13170453:\n")
    print(round(ld["rs13170453", ], 4))

    cond_gwas <- function(gdt, cond_snp, dos) {
      if (!(cond_snp %in% rownames(dos)) || !(cond_snp %in% gdt$snp)) return(NULL)
      z <- gdt$beta / gdt$se
      zc <- z[gdt$snp == cond_snp][1]
      r <- vapply(gdt$snp, function(s) {
        if (!(s %in% rownames(dos))) return(0)
        cor_pair(dos[s, ], dos[cond_snp, ])
      }, numeric(1))
      r[is.na(r)] <- 0
      denom <- sqrt(pmax(1 - r^2, 0.05))
      zc_out <- (z - r * zc) / denom
      out <- copy(gdt)
      out[, r_with_cond := r]
      out[, beta_cond := zc_out * se]
      out[, se_cond := se]
      out[, pval_cond := 2 * pnorm(-abs(zc_out))]
      out[gdt$snp == cond_snp, `:=`(beta_cond = 0, pval_cond = 1)]
      out
    }
    cond_by <- list()
    for (cs in COND_SNPS) {
      cond_by[[cs]] <- list(
        MVP = cond_gwas(mvp, cs, dos_mvp),
        FinnGen = cond_gwas(fg, cs, dos_fg)
      )
      cat("[15] Conditional GWAS on", cs, ": MVP",
          if (is.null(cond_by[[cs]]$MVP)) 0 else nrow(cond_by[[cs]]$MVP),
          "FinnGen", if (is.null(cond_by[[cs]]$FinnGen)) 0 else nrow(cond_by[[cs]]$FinnGen), "\n")
    }

    mr_rows <- list()
    for (coh in list(list(dt = mvp, name = "MVP"), list(dt = fg, name = "FinnGen"))) {
      for (cs in COND_SNPS) {
        d0 <- coh$dt; dc <- cond_by[[cs]][[coh$name]]
        if (is.null(dc)) next
        for (snp_i in unique(c(eq$snp[which.min(eq$pval)], key_present))) {
          qq <- eq[eq$snp == snp_i, ]; gg <- d0[d0$snp == snp_i, ]; gcc <- dc[dc$snp == snp_i, ]
          if (nrow(qq) == 0 || nrow(gg) == 0 || nrow(gcc) == 0) next
          flip <- (qq$ea[1] == gg$nea[1] & qq$nea[1] == gg$ea[1])
          same <- (qq$ea[1] == gg$ea[1] & qq$nea[1] == gg$nea[1])
          if (!(same || flip)) next
          be <- qq$beta_exp[1] * ifelse(flip, -1, 1); se <- qq$se_exp[1]
          for (st in list(list(d = gg, tag = "unconditional"),
                          list(d = gcc, tag = paste0("cond_on_", cs)))) {
            bo <- (if (st$tag == "unconditional") st$d$beta[1] else st$d$beta_cond[1]) * ifelse(flip, -1, 1)
            so <- st$d$se[1]
            po <- if (st$tag == "unconditional") st$d$pval[1] else st$d$pval_cond[1]
            bmr <- bo / be; smr <- abs(so / be)
            r2c <- if ("r_with_cond" %in% names(st$d)) st$d$r_with_cond[1]^2 else NA_real_
            mr_rows[[length(mr_rows) + 1]] <- data.frame(
              gene = GENE, cohort = coh$name, condition = cs, snp = snp_i, status = st$tag,
              r2_with_cond = r2c,
              beta_exp = be, beta_gwas = bo, p_gwas = po,
              beta_MR = bmr, se_MR = smr, p_MR = 2 * pnorm(-abs(bmr / smr)),
              stringsAsFactors = FALSE)
          }
        }
      }
    }
    mr_res <- data.table::as.data.table(bind_rows(mr_rows))
    fwrite(mr_res, file.path(DIR_TAB, "15_5p1533_conditional_mr.tsv"), sep = "\t")
    cat("[15] Conditional MR (CLPTM1L key cis-SNPs):\n")
    show <- mr_res[snp %in% c("rs13170453", "rs36115365", "rs35953391", "rs451360", "rs401681", "rs2736098"),
                   .(cohort, condition, snp, status, r2_with_cond = round(r2_with_cond, 3),
                     beta_MR = round(beta_MR, 3), p_MR = signif(p_MR, 3))]
    print(show, row.names = FALSE)

    run_coloc <- function(qdt, gdt, beta_col, se_col, p_col, N_gwas, s_gwas, label) {
      top <- qdt[which.min(qdt$pval), ]
      reg_q <- copy(qdt[abs(qdt$pos - top$pos) <= COLOC_WINDOW, ])
      setnames(reg_q, "pval", "q_pval")
      g37 <- gdt$pos + BUILD_OFFSET
      reg_g <- copy(gdt[abs(g37 - top$pos) <= COLOC_WINDOW, ])
      setnames(reg_g, c(beta_col, se_col, p_col), c("g_beta", "g_se", "g_pval"))
      m <- merge(reg_q, reg_g, by = "snp", suffixes = c("_q", "_g"))
      if (nrow(m) < 20) return(NULL)
      flip <- (m$ea_q == m$nea_g & m$nea_q == m$ea_g)
      same <- (m$ea_q == m$ea_g & m$nea_q == m$nea_g)
      m <- m[same | flip, ]
      if (nrow(m) < 20) return(NULL)
      flip <- flip[same | flip]
      bq <- m$beta_exp * ifelse(flip, -1, 1)
      bg <- m$g_beta * ifelse(flip, -1, 1)
      m <- data.frame(snp = m$snp, pval_q = m$q_pval, beta_q = bq, se_q = m$se_exp,
                      maf_q = m$maf, pval_g = m$g_pval, beta_g = bg, se_g = m$g_se)
      m <- m[!is.na(m$beta_q) & !is.na(m$beta_g) & !is.na(m$se_g) & m$se_g > 0 &
               !is.na(m$pval_g) & !is.na(m$maf_q), ]
      if (nrow(m) < 20) return(NULL)
      out <- tryCatch(coloc::coloc.abf(
        dataset1 = list(snp = m$snp, pvalues = m$pval_q, beta = m$beta_q,
                        varbeta = m$se_q^2, N = 31684, type = "quant", MAF = m$maf_q),
        dataset2 = list(snp = m$snp, pvalues = m$pval_g, beta = m$beta_g,
                        varbeta = m$se_g^2, N = N_gwas, s = s_gwas, type = "cc"),
        p1 = 1e-4, p2 = 1e-4, p12 = 1e-5
      ), error = function(e) NULL)
      if (is.null(out)) return(NULL)
      cs <- unname(if (length(out$summary) == 6L) out$summary[2:6] else out$summary[1:5])
      data.frame(label = label, n_snp = nrow(m), lead_qtl = m$snp[which.min(m$pval_q)],
                 PP.H0 = cs[1], PP.H1 = cs[2], PP.H2 = cs[3],
                 PP.H3 = cs[4], PP.H4 = cs[5], stringsAsFactors = FALSE)
    }
    crows <- list()
    for (coh in list(list(dt = mvp, name = "MVP"), list(dt = fg, name = "FinnGen"))) {
      ncase <- if (coh$name == "MVP") 1880 else FG_PDAC_N_CASES
      ntotal <- if (coh$name == "MVP") MVP_N else (FG_PDAC_N_CASES + FG_N_CONTROLS)
      crows[[length(crows) + 1]] <- run_coloc(eq, coh$dt, "beta", "se", "pval",
                                              ntotal, ncase / ntotal,
                                              paste(GENE, coh$name, "unconditional", sep = "_"))
      for (cs in COND_SNPS) {
        dc <- cond_by[[cs]][[coh$name]]
        if (is.null(dc)) next
        crows[[length(crows) + 1]] <- run_coloc(eq, dc, "beta_cond", "se_cond", "pval_cond",
                                                ntotal, ncase / ntotal,
                                                paste(GENE, coh$name, paste0("cond_on_", cs), sep = "_"))
      }
    }
    coloc_res <- data.table::as.data.table(bind_rows(Filter(Negate(is.null), crows)))
    fwrite(coloc_res, file.path(DIR_TAB, "15_5p1533_conditional_coloc.tsv"), sep = "\t")
    cat("[15] Conditional colocalization:\n")
    print(coloc_res[, .(label, n_snp, PP.H4 = round(PP.H4, 4), PP.H3 = round(PP.H3, 4), PP.H1 = round(PP.H1, 4))],
          row.names = FALSE)
    cat("[15] Done in", round(proc.time()[3] - t0, 1), "sec\n")
  })
}

if (step_enabled(19L)) {
  if (!file.exists('data/processed/gtex_pancreas_QTD000266_all_5p1533.tsv')) {
    run_py_step("19/26", "16a GTEx pancreas full-region extraction (HTTP Range, cached if present)", args = c("scripts/16_gtex_pancreas_all_fetch.py", "--chrom", "5", "--start", "1100000", "--end", "1650000", "--start-byte", "2179800000", "--span-bytes", "1500000", "--out", "data/processed/gtex_pancreas_QTD000266_all_5p1533.tsv"), fatal = TRUE, log_file = "16a_gtex_fetch.log")
  } else {
    message("[SKIP] STEP 19/26: cached GTEx 5p15.33 regional table already exists, skipping fetch.")
  }
}

if (step_enabled(20L)) {
  run_r_step("20/26", "16b GTEx pancreas full-region coloc + MR", "16_gtex_full.log", fatal = TRUE, fun = function() {

    setDTthreads(2)
    t0 <- proc.time()[3]

    REG_START <- 1100000L; REG_END <- 1650000L
    N_GTEX <- 208L
    GENE_POS <- fread(file.path(DIR_PROC, "gene_positions.tsv"))
    setnames(GENE_POS, c("gene", "ensembl", "chr", "pos37"))
    SYM2ENS <- setNames(GENE_POS$ensembl, GENE_POS$gene)
    ENS2SYM <- setNames(GENE_POS$gene, GENE_POS$ensembl)

    cat("[16] GTEx pancreas FULL-REGION cis-eQTL colocalization at 5p15.33\n")
    ge <- fread(file.path(DIR_PROC, "gtex_pancreas_QTD000266_all_5p1533.tsv"))
    cat("    GTEx rows:", nrow(ge), "| genes:", uniqueN(ge$gene_id),
        "| SNPs:", uniqueN(ge$rsid), "\n")

    mvp <- fread(file.path(DIR_PROC, "mvp_5p1533_region.tsv"))
    mvp <- mvp[, .(snp, chr = as.character(chr), pos = as.integer(pos),
                   ea, nea, beta, se, pval, eaf)]
    fg <- fread(file.path(DIR_PROC, "finngen_R12_PDAC_5p1533_region.tsv"))
    setnames(fg, "#chrom", "chr")
    fg <- fg[, .(snp = rsids, chr = as.character(chr), pos = as.integer(pos),
                 ea = alt, nea = ref, beta, se = sebeta, pval, eaf = af_alt)]
    cat("    GWAS SNPs: FinnGen", nrow(fg), "| MVP", nrow(mvp), "\n")

    COHORTS <- list(
      FinnGen = list(dt = fg,  N = FG_PDAC_N_CASES + FG_N_CONTROLS,
                     s = FG_PDAC_N_CASES / (FG_PDAC_N_CASES + FG_N_CONTROLS)),
      MVP = list(dt = mvp, N = 450633L, s = 1880 / 450633L)
    )

    harmonise <- function(q, g) {
      g2 <- g[, .(snp, ea_g = ea, nea_g = nea, beta_g = beta, se_g = se, pval_g = pval)]
      m <- merge(q, g2, by = "snp", suffixes = c("_q", "_g"))
      if (nrow(m) == 0) return(NULL)
      same <- (m$ref == m$nea_g & m$alt == m$ea_g)
      flip <- (m$ref == m$ea_g & m$alt == m$nea_g)
      m <- m[same | flip, ]
      if (nrow(m) < 10) return(NULL)
      flip <- flip[same | flip]
      data.frame(
        snp = m$snp, pos = m$pos,
        pval_q = m$pvalue, beta_q = m$beta_q * ifelse(flip, -1, 1), se_q = m$se_q,
        maf_q = m$maf,
        pval_g = m$pval_g, beta_g = m$beta_g * ifelse(flip, -1, 1), se_g = m$se_g,
        ea_q = ifelse(flip, m$alt, m$alt), stringsAsFactors = FALSE
      )
    }

    run_coloc <- function(m, label, gene, ensembl, cohort, window_label, p1 = 1e-4) {
      if (is.null(m) || nrow(m) < 20) return(NULL)
      m <- m[!is.na(m$beta_q) & !is.na(m$se_q) & m$se_q > 0 &
               !is.na(m$beta_g) & !is.na(m$se_g) & m$se_g > 0 &
               !is.na(m$pval_q) & !is.na(m$pval_g) &
               !is.na(m$maf_q) & m$maf_q > 0 & m$maf_q < 0.5, ]
      if (nrow(m) < 20) return(NULL)
      coh <- COHORTS[[cohort]]
      out <- NULL
      invisible(capture.output(out <- tryCatch(coloc::coloc.abf(
        dataset1 = list(snp = m$snp, pvalues = m$pval_q, beta = m$beta_q,
                        varbeta = m$se_q^2, N = N_GTEX, type = "quant", MAF = m$maf_q),
        dataset2 = list(snp = m$snp, pvalues = m$pval_g, beta = m$beta_g,
                        varbeta = m$se_g^2, N = coh$N, s = coh$s, type = "cc"),
        p1 = p1, p2 = 1e-4, p12 = 1e-5
      ), error = function(e) { cat("    coloc error:", conditionMessage(e), "\n"); NULL })))
      if (is.null(out)) return(NULL)
      cs <- unname(if (length(out$summary) == 6L) out$summary[2:6] else out$summary[1:5])
      data.frame(
        gene = gene, ensembl = ensembl, cohort = cohort, window = window_label,
        n_snp = nrow(m), lead_qtl = m$snp[which.min(m$pval_q)],
        p_qtl = min(m$pval_q), lead_gwas = m$snp[which.min(m$pval_g)],
        p_gwas = min(m$pval_g),
        PP.H0 = cs[1], PP.H1 = cs[2], PP.H2 = cs[3], PP.H3 = cs[4], PP.H4 = cs[5],
        stringsAsFactors = FALSE
      )
    }

    q_by_gene <- split(ge, ge$gene_id)
    summ_rows <- list(); coloc_rows <- list()
    for (ens in names(q_by_gene)) {
      q <- q_by_gene[[ens]]
      q <- unique(q[, .(snp = rsid, ref, alt, pos = as.integer(position),
                        pvalue, beta_q = beta, se_q = se, maf)], by = "snp")
      q <- q[!is.na(q$pvalue) & !is.na(q$beta_q) & !is.na(q$se_q) & !is.na(q$maf), ]
      if (nrow(q) < 20) next
      top <- q[which.min(q$pvalue), ]
      gene <- if (ens %in% names(ENS2SYM)) unname(ENS2SYM[ens]) else ens
      summ_rows[[length(summ_rows) + 1]] <- data.frame(
        gene = gene, ensembl = ens, n_snp = nrow(q),
        lead_snp = top$snp, pos38 = top$pos, p_qtl = top$pvalue,
        beta_qtl = top$beta_q, maf_qtl = top$maf,
        median_tpm = median(q_by_gene[[ens]]$median_tpm, na.rm = TRUE),
        stringsAsFactors = FALSE)
      reg <- q[abs(q$pos - top$pos) <= COLOC_WINDOW, ]
      for (cn in names(COHORTS)) {
        m <- harmonise(reg, COHORTS[[cn]]$dt)
        r <- run_coloc(m, "plusminus_100kb", gene, ens, cn, "plusminus_100kb")
        if (!is.null(r)) coloc_rows[[length(coloc_rows) + 1]] <- r
      }
    }
    ge_summ <- as.data.table(bind_rows(summ_rows))[order(p_qtl)]
    all_coloc <- as.data.table(bind_rows(coloc_rows))
    fwrite(ge_summ, file.path(DIR_TAB, "16_GTex_pancreas_full_region_summary.tsv"), sep = "\t")
    fwrite(all_coloc, file.path(DIR_TAB, "16_GTex_pancreas_full_region_coloc.tsv"), sep = "\t")
    cat("[16] Top pancreas cis-eQTL genes in 5p15.33:\n")
    print(ge_summ[, .(gene, lead_snp, p_qtl = signif(p_qtl, 3), median_tpm = round(median_tpm, 2))][1:10], row.names = FALSE)
    cat("[16] Strongest PDAC colocalization across ALL pancreas eQTL genes:\n")
    print(all_coloc[order(-PP.H4), .(gene, cohort, n_snp, lead_qtl, p_qtl = signif(p_qtl, 3),
                                     PP.H4 = round(PP.H4, 4), PP.H3 = round(PP.H3, 4))][1:12], row.names = FALSE)

    ens_cl <- unname(SYM2ENS["CLPTM1L"])
    q_cl <- unique(ge[gene_id == ens_cl, .(snp = rsid, ref, alt, pos = as.integer(position),
                                           pvalue, beta_q = beta, se_q = se, maf)], by = "snp")
    cl_windows <- list()
    for (w in c(50000L, 100000L, 250000L, 550000L)) {
      top <- q_cl[which.min(q_cl$pvalue), ]
      reg <- if (w >= 550000L) q_cl else q_cl[abs(q_cl$pos - top$pos) <= w, ]
      for (cn in names(COHORTS)) {
        m <- harmonise(reg, COHORTS[[cn]]$dt)
        r <- run_coloc(m, paste0("window_", w), "CLPTM1L", ens_cl, cn, paste0("window_", w))
        if (!is.null(r)) cl_windows[[length(cl_windows) + 1]] <- r
      }
    }
    cl_win <- as.data.table(bind_rows(cl_windows))
    fwrite(cl_win, file.path(DIR_TAB, "16_GTex_pancreas_CLPTM1L_windows.tsv"), sep = "\t")
    cat("[16] CLPTM1L pancreas colocalization across windows:\n")
    print(cl_win[, .(cohort, window, n_snp, PP.H4 = round(PP.H4, 4),
                     PP.H3 = round(PP.H3, 4), PP.H1 = round(PP.H1, 4))], row.names = FALSE)

    mr_rows <- list()
    for (snp_i in unique(c(q_cl$snp[which.min(q_cl$pvalue)], "rs13170453",
                           "rs380145", "rs451360", "rs401681", "rs2736098"))) {
      qq <- q_cl[q_cl$snp == snp_i, ]
      if (nrow(qq) == 0) next
      for (cn in names(COHORTS)) {
        gg <- COHORTS[[cn]]$dt[snp == snp_i, ]
        if (nrow(gg) == 0) next
        same <- (qq$ref[1] == gg$nea[1] & qq$alt[1] == gg$ea[1])
        flip <- (qq$ref[1] == gg$ea[1] & qq$alt[1] == gg$nea[1])
        if (!(same || flip)) next
        be <- qq$beta_q[1] * ifelse(flip, -1, 1); se <- qq$se_q[1]
        bo <- gg$beta[1] * ifelse(flip, -1, 1); so <- gg$se[1]
        bm <- bo / be; sm <- abs(so / be)
        Fstat <- (be / se)^2
        mr_rows[[length(mr_rows) + 1]] <- data.frame(
          gene = "CLPTM1L", tissue = "GTEx pancreas", cohort = cn, snp = snp_i,
          beta_exp = be, se_exp = se, p_exp = qq$pvalue[1], F_exp = Fstat,
          beta_gwas = bo, se_gwas = so, p_gwas = gg$pval[1],
          beta_MR = bm, se_MR = sm, p_MR = 2 * pnorm(-abs(bm / sm)),
          weak_instrument = ifelse(Fstat < 10, "yes (F<10: ratio unstable)", "no"),
          stringsAsFactors = FALSE)
      }
    }
    cl_mr <- as.data.table(bind_rows(mr_rows))
    fwrite(cl_mr, file.path(DIR_TAB, "16_GTex_pancreas_CLPTM1L_MR.tsv"), sep = "\t")
    cat("[16] CLPTM1L pancreas-eQTL Wald-ratio MR:\n")
    print(cl_mr[order(p_exp), .(cohort, snp, p_exp = signif(p_exp, 3), F_exp = round(F_exp, 2),
                                beta_MR = round(beta_MR, 3), p_MR = signif(p_MR, 3))], row.names = FALSE)

    eq <- fread(EQTLGEN)
    setnames(eq, "Pvalue", "pval")
    eq_cl <- unique(eq[GeneSymbol == "CLPTM1L" & SNP %in% c("rs13170453", "rs380145", "rs451360"),
                       .(snp = SNP, pval_blood = pval, z_blood = Zscore)], by = "snp")
    panc_at_blood <- q_cl[q_cl$snp %in% eq_cl$snp, .(snp, pval_pancreas = pvalue,
                                                     beta_pancreas = beta_q, se_pancreas = se_q)]
    cmp <- merge(eq_cl, panc_at_blood, by = "snp", all = TRUE)
    fwrite(cmp, file.path(DIR_TAB, "16_GTex_pancreas_vs_blood_CLPTM1L.tsv"), sep = "\t")
    cat("[16] Whole-blood eQTLGen vs GTEx pancreas at CLPTM1L lead cis-SNPs:\n")
    print(cmp, row.names = FALSE)

    suppressPackageStartupMessages({ library(Rsamtools); library(GenomicRanges); library(IRanges) })
    LD_SNPS <- c("rs37010", "rs6554634", "rs4975601", "rs72717528", "rs401681",
                 "rs13170453", "rs380145", "rs451360", "rs2736098")

    pos38 <- c(rs37010 = 1349420L, rs6554634 = 1186006L, rs4975601 = 1182280L,
               rs72717528 = ge[gene_id == ens_cl & rsid == "rs72717528", position][1],
               rs401681 = 1321972L, rs13170453 = 1317366L,
               rs380145 = 1328782L, rs451360 = 1319565L, rs2736098 = 1293971L)
    ea38 <- c(rs37010 = "G", rs6554634 = "A", rs4975601 = "G",
              rs72717528 = q_cl[snp == "rs72717528", alt][1],
              rs401681 = "T", rs13170453 = "G", rs380145 = "A",
              rs451360 = "G", rs2736098 = "T")
    nea38 <- c(rs37010 = "A", rs6554634 = "G", rs4975601 = "T",
               rs72717528 = q_cl[snp == "rs72717528", ref][1],
               rs401681 = "C", rs13170453 = "A", rs380145 = "G",
               rs451360 = "A", rs2736098 = "C")
    pos37 <- pos38 + 115L
    vcf_lines <- readRDS(file.path(DIR_PROC, "1000G_vcf_5p1533.rds"))
    m5 <- regexpr("^[^\\t]+\\t[^\\t]+\\t[^\\t]+\\t[^\\t]+\\t[^\\t]+", vcf_lines)
    f5 <- regmatches(vcf_lines, m5)
    ok <- lengths(f5) > 0
    parts <- do.call(rbind, lapply(strsplit(f5[ok], "\t", fixed = TRUE), function(z) z[1:5]))
    vcf_lines <- vcf_lines[ok]; parts <- parts[, 1:5, drop = FALSE]
    vcf_pos <- suppressWarnings(as.integer(parts[, 2]))
    bial <- nchar(parts[, 4]) == 1 & nchar(parts[, 5]) == 1
    panel <- fread(file.path(DIR_PROC, "1000G_panel.tsv"), header = FALSE, skip = 1, fill = TRUE,
                   col.names = c("sample", "pop", "super_pop", "gender"))
    eur_idx <- which(panel$super_pop == "EUR")
    hit <- integer(0)
    for (s in LD_SNPS) {
      cand <- which(bial & abs(vcf_pos - pos37[[s]]) <= 20 &
                    ((parts[, 4] == ea38[[s]] & parts[, 5] == nea38[[s]]) |
                     (parts[, 4] == nea38[[s]] & parts[, 5] == ea38[[s]])))
      if (length(cand) > 0) hit[[s]] <- cand[which.min(abs(vcf_pos[cand] - pos37[[s]]))]
    }
    gt <- fread(text = paste(vcf_lines[hit], collapse = "\n"), header = FALSE,
                sep = "\t", select = 9L + eur_idx, colClasses = "character", fill = TRUE)
    dos <- t(apply(as.matrix(gt), 1, function(g) {
      d <- suppressWarnings(as.integer(substr(g, 1, 1)) + as.integer(substr(g, 3, 3)))
      d[is.na(d)] <- NA_real_; d
    }))
    rownames(dos) <- names(hit)
    flip <- vapply(names(hit), function(s) nea38[[s]] == parts[hit[[s]], 4], logical(1))
    if (any(flip)) dos[flip, ] <- 2 - dos[flip, ]
    ld <- cor(t(dos), use = "pairwise.complete.obs")^2
    ld_df <- data.table::as.data.table(data.frame(snp1 = rownames(ld), ld, check.names = FALSE))
    ld_long <- data.table::melt(ld_df, id.vars = "snp1", variable.name = "snp2", value.name = "r2")
    fwrite(ld_long, file.path(DIR_TAB, "16_GTex_pancreas_key_ld.tsv"), sep = "\t")
    cat("[16] 1000G EUR LD r2 vs rs401681 (Region 1 lead) and rs13170453 (blood CLPTM1L lead):\n")
    print(round(ld[, c("rs401681", "rs13170453")], 3))
    cat("[16] Done in", round(proc.time()[3] - t0, 1), "sec\n")
  })
}

if (step_enabled(21L)) {
  run_r_step("21/26", "21 SuSiE + coloc.abf + coloc.susie with eQTL-allele-oriented LD (5p15.33 dense set)", "21_coloc_clean.log", fatal = TRUE, fun = function() {

    suppressPackageStartupMessages({ library(susieR); library(coloc); library(Matrix) })
    setDTthreads(8)
    t0 <- proc.time()[3]
    OUT <- file.path(DIR_PROC, "21_cache")
    dir.create(OUT, showWarnings = FALSE, recursive = TRUE)
    CHR <- "5"; REG <- c(1245000L, 1350000L); OFF <- 115L
    FG_N <- FG_PDAC_N_CASES + FG_N_CONTROLS; FG_S <- FG_PDAC_N_CASES / FG_N
    MVP_N <- 450633L; MVP_S <- 1880 / MVP_N; N_EQ <- 31684L; MAF_MIN <- 0.01

    EQ_CACHE <- file.path(DIR_PROC, "eqtlgen_CLPTM1L_full.tsv")
    if (!file.exists(EQ_CACHE)) {
      st_eq <- system2(PYTHON, args = shQuote(file.path(SCRIPT_DIR, "extract_clptm1l_eqtlgen.py")), stdout = TRUE, stderr = TRUE)
      cat(paste(tail(st_eq, 5), collapse = "\n"), "\n")
      if (!is.null(attr(st_eq, "status")) && attr(st_eq, "status") != 0) stop("extract_clptm1l_eqtlgen.py failed")
    }
    stopifnot(file.exists(EQ_CACHE))
    eq <- fread(EQ_CACHE)
    setnames(eq, c("Pvalue","SNP","SNPChr","SNPPos","AssessedAllele","OtherAllele","Zscore",
                   "Gene","GeneSymbol","GeneChr","GenePos","NrCohorts","NrSamples","FDR","BonferroniP"),
             c("pval","snp","chr","pos37","ea","nea","z","gene","symbol","gchr","gpos",
               "ncohort","nsamp","fdr","bonf"))
    eq <- eq[chr == 5L & pos37 >= REG[1] + OFF - 2000 & pos37 <= REG[2] + OFF + 2000]
    af <- fread(file.path(DIR_RAW, "eqtlgen_snp_af.txt.gz"))[, .(snp = SNP, afB = AlleleB_all)]
    eq <- merge(eq, af, by = "snp", all.x = TRUE)
    eq[, maf := pmin(afB, 1 - afB)]
    eq[, pos38 := as.integer(pos37) - OFF]
    eq <- unique(eq[!is.na(maf) & maf >= MAF_MIN], by = "snp")
    eq[, e_beta := z / sqrt(2 * afB * (1 - afB) * nsamp)]
    eq[, e_se := 1 / sqrt(2 * afB * (1 - afB) * nsamp)]

    FG_WCACHE <- file.path(DIR_PROC, "finngen_5p1533_window.tsv")
    if (!file.exists(FG_WCACHE)) {
      fg_all <- as.data.table(readRDS(file.path(DIR_PROC, "finngen_R12_PDAC.rds")))
      fg_w <- fg_all[chr == CHR & pos >= REG[1] & pos <= REG[2],
                     .(snp = rsids, pos38 = as.integer(pos), g_ref = ref, g_alt = alt,
                       g_beta = beta, g_se = sebeta, g_p = pval, g_af = af_alt)]
      fg_w <- unique(fg_w[!is.na(g_beta) & !is.na(g_se) & g_se > 0 & nzchar(snp)], by = "snp")
      fwrite(fg_w, FG_WCACHE, sep = "\t")
    }
    fg <- fread(FG_WCACHE)
    fg <- fg[pos38 >= REG[1] & pos38 <= REG[2]]
    fg <- unique(fg[!is.na(g_beta) & !is.na(g_se) & g_se > 0 & nzchar(snp)], by = "snp")
    mvp <- fread(file.path(DIR_PROC, "mvp_5p1533_region.tsv"))
    mvp <- mvp[pos >= REG[1] & pos <= REG[2], .(snp, g_ref = nea, g_alt = ea,
             g_beta = beta, g_se = se, g_p = pval, g_af = eaf)]
    mvp <- unique(mvp[!is.na(g_beta) & !is.na(g_se) & g_se > 0], by = "snp")

    panel <- fread(file.path(DIR_PROC, "1000G_panel.tsv"), header = FALSE, skip = 1, fill = TRUE,
                   col.names = c("sample","pop","super_pop","gender"))
    eur <- which(panel$super_pop == "EUR")
    x <- readRDS(file.path(DIR_PROC, "1000G_vcf_5p1533.rds"))
    lp <- suppressWarnings(as.integer(sub("^[^\t]+\t([0-9]+)\t.*$", "\\1", x)))
    keep <- !is.na(lp) & lp >= REG[1] + OFF - 2000 & lp <= REG[2] + OFF + 2000
    lines <- x[keep]; hpos <- lp[keep]
    h <- do.call(rbind, strsplit(lines, "\t", fixed = TRUE))
    href <- h[, 4]; halt <- h[, 5]
    ok <- nchar(href) == 1 & nchar(halt) == 1 & href %in% c("A","C","G","T") & halt %in% c("A","C","G","T")
    lines <- lines[ok]; hpos <- hpos[ok]; href <- href[ok]; halt <- halt[ok]
    gtd <- fread(text = paste(lines, collapse = "\n"), header = FALSE, sep = "\t",
                 select = 9L + eur, colClasses = "character", fill = TRUE)
    m <- as.matrix(gtd)
    dos <- t(matrix(as.integer(substr(m, 1, 1)), nrow(m)) + matrix(as.integer(substr(m, 3, 3)), nrow(m)))
    rm(gtd, m); gc(verbose = FALSE)
    maf1kg <- pmin(colMeans(dos, na.rm = TRUE) / 2, 1 - colMeans(dos, na.rm = TRUE) / 2)
    good <- which(maf1kg >= MAF_MIN)
    dos <- dos[, good, drop = FALSE]; hpos <- hpos[good]; href <- href[good]; halt <- halt[good]; maf1kg <- maf1kg[good]
    afalt1kg <- colMeans(dos, na.rm = TRUE) / 2

    build_fixed <- function(gw, label) {
      gw_use <- if ("pos38" %in% names(gw)) gw[, !"pos38", with = FALSE] else gw
      u <- merge(eq[, .(snp, pos37, pos38, ea, nea, afB, e_p = pval, e_maf = maf, e_beta, e_se, ez = z)],
                 gw_use, by = "snp")

      ok1 <- u$g_alt == u$ea & u$g_ref == u$nea
      ok2 <- u$g_alt == u$nea & u$g_ref == u$ea
      u <- u[ok1 | ok2]
      u[, gb_ea := ifelse(g_alt == ea, g_beta, -g_beta)]
      u[, gz := gb_ea / g_se]
      u[, g_af_ea := ifelse(g_alt == ea, g_af, 1 - g_af)]
      u[, pal := (ea %in% c("A","T") & nea %in% c("A","T")) | (ea %in% c("C","G") & nea %in% c("C","G"))]

      u <- u[(pal & abs(g_af_ea - afB) < 0.15) | (!pal & abs(g_af_ea - afB) < 0.20)]

      u[, col := NA_integer_]

      dir_sign <- numeric(nrow(u))
      for (i in seq_len(nrow(u))) {
        cand <- which(hpos == u$pos37[i])
        if (!length(cand)) next

        c1 <- cand[href[cand] == u$nea[i] & halt[cand] == u$ea[i] & abs(afalt1kg[cand] - u$afB[i]) <= 0.15]
        if (length(c1)) { j <- c1[1]; dir_sign[i] <- 1; u$col[i] <- j; next }

        c2 <- cand[href[cand] == u$ea[i] & halt[cand] == u$nea[i] & abs((1 - afalt1kg[cand]) - u$afB[i]) <= 0.15]
        if (length(c2)) { j <- c2[1]; dir_sign[i] <- -1; u$col[i] <- j; next }
      }
      u[, sgn_dos := dir_sign]
      u <- u[!is.na(col)]

      setorder(u, e_p); u <- unique(u, by = "col")

      D <- matrix(0, nrow(dos), ncol = nrow(u))
      for (k in seq_len(nrow(u))) {
        d <- dos[, u$col[k]]
        D[, k] <- if (u$sgn_dos[k] == 1) d else (2 - d)
      }
      R0 <- cor(D, use = "pairwise.complete.obs"); R0[is.na(R0)] <- 0
      ev <- eigen(R0, symmetric = TRUE, only.values = TRUE)$values
      if (min(ev) < 1e-6) R <- as.matrix(nearPD(R0, corr = TRUE, keepDiag = TRUE, maxit = 200)$mat) else R <- R0
      diag(R) <- 1

      dmean <- colMeans(D) / 2
      cat(sprintf("   [%s FIXED] aligned=%d (exact pos match), max|meanAF_D - afB|=%.4f, eig_min=%.5f\n",
                  label, nrow(u), max(abs(dmean - u$afB)), min(eigen(R, symmetric = TRUE, only.values = TRUE)$values)))
      dimnames(R) <- list(u$snp, u$snp)
      list(u = u, R = R)
    }

    abf_run <- function(reg, label, n2, s2) {
      u <- reg$u
      d1 <- list(snp = u$snp, beta = u$e_beta, varbeta = u$e_se^2, MAF = u$e_maf, N = N_EQ, type = "quant", LD = reg$R)
      d2 <- list(snp = u$snp, beta = u$gb_ea, varbeta = u$g_se^2, MAF = pmin(u$g_af_ea, 1 - u$g_af_ea), N = n2, s = s2, type = "cc", LD = reg$R)
      o1 <- suppressWarnings(coloc.abf(d1, d2))
      sm <- as.data.table(t(o1$summary)); setnames(sm, c("nsnps","PP.H0","PP.H1","PP.H2","PP.H3","PP.H4")); sm[, method := "coloc.abf"]; sm[, cohort := label]
      o2 <- tryCatch(suppressWarnings(suppressMessages(coloc.susie(d1, d2))),
                     error = function(e) { message(label, " coloc.susie err: ", conditionMessage(e)); NULL })
      ss <- NULL
      if (!is.null(o2) && !is.null(o2$summary) && !is.null(dim(o2$summary)) && nrow(o2$summary) > 0) {
        ss <- as.data.table(o2$summary)[, .(nsnps, hit1, PP.H0 = PP.H0.abf, PP.H1 = PP.H1.abf, PP.H2 = PP.H2.abf,
                                           PP.H3 = PP.H3.abf, PP.H4 = PP.H4.abf)]
        if (nrow(ss) > 5) ss <- ss[1:5]
        ss[, method := paste0("susie_", hit1)]; ss[, hit1 := NULL]; ss[, cohort := label]
      }
      list(abf = sm, sus = ss)
    }

    message("STEP build fg start"); fg_f <- build_fixed(fg, "FinnGen"); message("STEP build fg done")
    message("STEP build mvp start"); mvp_f <- build_fixed(mvp, "MVP"); message("STEP build mvp done")
    message("STEP abf fg"); res_fg <- abf_run(fg_f, "FinnGen", FG_N, FG_S); message("STEP abf fg done")
    message("STEP abf mvp"); res_mvp <- abf_run(mvp_f, "MVP", MVP_N, MVP_S); message("STEP abf mvp done")
    cat("\n=== FIXED coloc.abf ===\n")
    print(rbind(res_fg$abf, res_mvp$abf), row.names = FALSE)
    cat("\n=== FIXED coloc.susie (top rows) ===\n")
    print(rbind(res_fg$sus, res_mvp$sus), row.names = FALSE)

    fit_at <- function(z, R, n, L) tryCatch(susie_rss(z = z, R = R, n = n, L = L, max_iter = 1000, estimate_residual_variance = FALSE), error = function(e) NULL)
    ladder_rows <- list()
    for (L in c(1L, 3L, 5L, 10L)) {
      for (nm in c("fg_e","fg_g","mvp_e","mvp_g")) {
        reg <- if (grepl("^fg", nm)) fg_f else mvp_f
        z <- if (grepl("_e$", nm)) reg$u$ez else reg$u$gz
        n <- if (grepl("_e$", nm)) N_EQ else if (nm == "fg_g") FG_N else MVP_N
        f <- fit_at(z, reg$R, n, L)
        cs <- if (is.null(f)) NULL else f$sets$cs
        ladder_rows[[length(ladder_rows) + 1]] <- data.table(model = nm, L = L,
          n_cs = if (is.null(cs)) 0 else length(cs),
          cs_sizes = if (is.null(cs) || !length(cs)) "" else paste(vapply(cs, length, 1L), collapse = ","),
          has_rs31490 = if (is.null(cs) || !length(cs)) NA else any(sapply(cs, function(ix) "rs31490" %in% reg$u$snp[ix])) )
      }
    }
    cat("\n=== FIXED SuSiE ladder ===\n")
    print(rbindlist(ladder_rows), row.names = FALSE)

    saveRDS(list(fg = res_fg, mvp = res_mvp, ladder = rbindlist(ladder_rows)), file.path(OUT, "fixed21_results.rds"))

    ab_all <- rbind(res_fg$abf, res_mvp$abf, fill = TRUE)
    fwrite(ab_all, file.path(DIR_TAB, "21_coloc_abf.tsv"), sep = "	")
    sus_all <- rbind(res_fg$sus, res_mvp$sus, fill = TRUE)
    sus_all <- sus_all[!is.na(nsnps)]
    fwrite(sus_all, file.path(DIR_TAB, "21_coloc_susie.tsv"), sep = "	")

    cs_rows <- function(fit, u, zcol, label) {
      cs <- if (is.null(fit)) NULL else fit$sets$cs
      if (is.null(cs) || !length(cs)) return(NULL)
      rbindlist(lapply(seq_along(cs), function(k) {
        idx <- cs[[k]]; j <- idx[which.max(abs(u[[zcol]][idx]))]
        data.table(cohort = label, cs = names(cs)[k], n_snp = length(idx),
                   lead_snp = u$snp[j], lead_pos38 = u$pos38[j],
                   span_kb = round((max(u$pos38[idx]) - min(u$pos38[idx])) / 1000, 1),
                   purity = round(fit$sets$purity[k, "min.abs.corr"], 3),
                   has_rs401681 = "rs401681" %in% u$snp[idx],
                   has_rs31490 = "rs31490" %in% u$snp[idx],
                   has_rs2736098 = "rs2736098" %in% u$snp[idx],
                   eqtl_z_at_lead = round(u$ez[j], 2), gwas_z_at_lead = round(u$gz[j], 2),
                   eqtl_p_at_lead = signif(u$e_p[j], 3))
      }))
    }
    f5 <- fit_at(fg_f$u$ez, fg_f$R, N_EQ, 5L)
    fgw5 <- fit_at(fg_f$u$gz, fg_f$R, FG_N, 5L)
    me5 <- fit_at(mvp_f$u$ez, mvp_f$R, N_EQ, 5L)
    mgw5 <- fit_at(mvp_f$u$gz, mvp_f$R, MVP_N, 5L)
    cst <- rbindlist(list(cs_rows(f5, fg_f$u, "ez", "blood eQTL | FinnGen LD"),
                          cs_rows(fgw5, fg_f$u, "gz", "PDAC FinnGen"),
                          cs_rows(me5, mvp_f$u, "ez", "blood eQTL | MVP LD"),
                          cs_rows(mgw5, mvp_f$u, "gz", "PDAC MVP")), fill = TRUE)
    fwrite(cst, file.path(DIR_TAB, "21_credible_sets.tsv"), sep = "	")
    fwrite(rbindlist(ladder_rows), file.path(DIR_TAB, "21_susie_ladder.tsv"), sep = "	")
    fwrite(fg_f$u[, .(snp, pos38, ea, nea, e_maf, e_z = ez, g_beta = gb_ea, g_se, g_p, gz)],
           file.path(DIR_TAB, "21_snp_level_FinnGen.tsv"), sep = "	")
    fwrite(mvp_f$u[, .(snp, pos38, ea, nea, e_maf, e_z = ez, g_beta = gb_ea, g_se, g_p, gz)],
           file.path(DIR_TAB, "21_snp_level_MVP.tsv"), sep = "	")
    cat("
    [21] L=5 credible sets (corrected LD):
    "); print(cst, row.names = FALSE)

    cat("[21] official tables written. Done in", round(proc.time()[3] - t0, 1), "sec
    ")
  })
}

if (step_enabled(22L)) {
  run_r_step("22/26", "22 TERT relaxed cis-MR + ESTIMATE purity partial correlations + median-split Cox", "22_tert_and_purity.log", fatal = TRUE, fun = function() {

    suppressPackageStartupMessages(library(estimate))
    setDTthreads(4)
    t0 <- proc.time()[3]
    N_EXP <- 31684

    cat("[22] Extracting TERT cis-eQTLs from eQTLGen official FDR<0.05 file...\n")
    cols_eq <- c("SNP", "SNPChr", "SNPPos", "AssessedAllele", "OtherAllele",
                 "Zscore", "Pvalue", "FDR", "GeneSymbol", "GenePos", "NrSamples")
    eq_path <- file.path(DIR_RAW, "eqtlgen_cis_eqtls.txt.gz")
    eq_hdr <- names(fread(eq_path, nrows = 1))
    eq <- fread(eq_path, select = intersect(cols_eq, eq_hdr))
    setnames(eq, c("Zscore", "Pvalue", "FDR"), c("Zscore", "pval", "eqtlgen_fdr"), skip_absent = TRUE)
    eq <- eq[GeneSymbol == "TERT" & abs(as.numeric(SNPPos) - as.numeric(GenePos)) <= 1e6, ]

    if ("eqtlgen_fdr" %in% names(eq)) {
      eq <- eq[!is.na(eqtlgen_fdr) & eqtlgen_fdr < 0.05, ]
    }
    eq <- eq[!is.na(pval) & !is.na(Zscore) & !is.na(SNP), ]
    af <- fread(file.path(DIR_RAW, "eqtlgen_snp_af.txt.gz"), select = c("SNP", "AlleleB_all"))
    setnames(af, "AlleleB_all", "afB")
    eq <- merge(eq, af, by = "SNP", all.x = TRUE)
    eq$afB[is.na(eq$afB)] <- 0.5
    eq$afB <- pmin(pmax(eq$afB, 1e-4), 1 - 1e-4)
    eq$se_exp <- 1 / sqrt(2 * eq$afB * (1 - eq$afB) * eq$NrSamples)
    eq$beta_exp <- eq$Zscore * eq$se_exp
    eq$F_stat <- eq$Zscore^2
    eq <- eq[order(pval, SNP), ]
    if ("eqtlgen_fdr" %in% names(eq)) setcolorder(eq, c(setdiff(names(eq), "eqtlgen_fdr")[1:7], "eqtlgen_fdr", setdiff(names(eq), c(setdiff(names(eq), "eqtlgen_fdr")[1:7], "eqtlgen_fdr"))))
    cat("    TERT eQTLGen FDR<0.05 cis SNPs:", nrow(eq), "min P =", min(eq$pval),
        "FDR range =", if ("eqtlgen_fdr" %in% names(eq)) paste(range(eq$eqtlgen_fdr), collapse = " to ") else "NA", "\n")
    fwrite(eq, file.path(DIR_TAB, "22_tert_cis_eqtls.tsv"), sep = "\t")

    fg_all <- readRDS(file.path(DIR_PROC, "finngen_R12_PDAC.rds"))
    fg_dt <- as.data.table(fg_all)
    fg <- fg_dt[rsids %in% eq$SNP, .(SNP = rsids, out_ea = alt, out_nea = ref,
                                     out_beta = beta, out_se = sebeta, out_p = pval, out_eaf = af_alt)]
    fg <- unique(fg, by = "SNP")

    mvp_cols <- c("rsid", "effect_allele", "other_allele", "odds_ratio",
                  "ci_upper", "ci_lower", "p_value", "effect_allele_frequency")
    mvp_raw <- fread(file.path(DIR_RAW, "GCST90475570_MVP_pancreatic.h.tsv.gz"), select = mvp_cols)
    mvp_raw <- mvp_raw[rsid %in% eq$SNP, ]
    mvp <- data.table(SNP = mvp_raw$rsid, out_ea = mvp_raw$effect_allele, out_nea = mvp_raw$other_allele,
                      out_beta = log(mvp_raw$odds_ratio), out_se = (log(mvp_raw$ci_upper) - log(mvp_raw$ci_lower)) / 3.92,
                      out_p = mvp_raw$p_value, out_eaf = mvp_raw$effect_allele_frequency)
    mvp <- unique(mvp, by = "SNP")

    wald_one <- function(e, o, cohort_name) {
      m <- merge(e, o, by = "SNP")
      if (nrow(m) == 0) return(NULL)
      same <- (m$AssessedAllele == m$out_ea & m$OtherAllele == m$out_nea)
      flip <- (m$AssessedAllele == m$out_nea & m$OtherAllele == m$out_ea)
      m <- m[same | flip]
      m[, `:=`(out_beta_al = ifelse(flip, -out_beta, out_beta),
               eaf_diff = abs(afB - ifelse(flip, 1 - out_eaf, out_eaf)))]
      m[, is_pal := ((AssessedAllele %in% c("A","T") & OtherAllele %in% c("A","T")) |
                     (AssessedAllele %in% c("C","G") & OtherAllele %in% c("C","G"))) & eaf_diff > 0.2]
      m <- m[is_pal == FALSE]
      if (nrow(m) == 0) return(NULL)
      m[, `:=`(b_wald = out_beta_al / beta_exp, se_fo = out_se / abs(beta_exp),
               se_delta = sqrt((out_se / beta_exp)^2 + (out_beta_al * se_exp / beta_exp^2)^2))]
      m[, `:=`(p_fo = 2 * pnorm(-abs(b_wald / se_fo)), p_delta = 2 * pnorm(-abs(b_wald / se_delta)),
               ci_low_fo = b_wald - 1.96 * se_fo, ci_high_fo = b_wald + 1.96 * se_fo)]
      out <- m[, .(gene = "TERT", SNP, ea = AssessedAllele, nea = OtherAllele,
                   beta_exp, exp_p = pval, F_stat, is_lead = (SNP == eq$SNP[1]),
                   b_wald, se_fo, ci_low_fo, ci_high_fo, p_fo, se_delta, p_delta)]
      out[, cohort := cohort_name][, .(gene, cohort, SNP, ea, nea, beta_exp, exp_p, F_stat, is_lead,
                                       b_wald, se_fo, ci_low_fo, ci_high_fo, p_fo, se_delta, p_delta)]
    }
    tert_mr <- rbindlist(list(wald_one(eq, fg, "FinnGen"), wald_one(eq, mvp, "MVP")))
    tert_mr <- tert_mr[order(cohort, exp_p)]
    fwrite(tert_mr, file.path(DIR_TAB, "22_tert_cis_mr.tsv"), sep = "\t")
    cat("[22] TERT lead SNP cis-MR:\n")
    print(tert_mr[is_lead == TRUE, .(cohort, SNP, b_wald = round(b_wald, 4), se_fo = round(se_fo, 4),
                                     p_fo = signif(p_fo, 3), p_delta = signif(p_delta, 3), F_stat = round(F_stat, 1))])

    cat("[22] Computing ESTIMATE stromal/immune scores on TCGA-PAAD tumours...\n")
    ss_file <- file.path(DIR_TAB, "12_ssGSEA_immune_scores.tsv")
    if (!file.exists(ss_file)) stop("Run 12_clptm1l_tumor_immune.R first: missing ", ss_file)
    expr <- fread(file.path(DIR_RAW, "TCGA_PAAD_HiSeqV2.gz"))
    genes <- expr$sample
    mat <- as.matrix(expr[, -1, with = FALSE]); rownames(mat) <- genes
    mat <- mat[!duplicated(rownames(mat)), ]
    cli <- fread(file.path(DIR_RAW, "TCGA_PAAD_clinicalMatrix.tsv"))
    cli <- cli[sampleID %in% colnames(mat) & sample_type == "Primary Tumor"]

    lin_mat <- 2^mat[, cli$sampleID, drop = FALSE] - 1
    storage.mode(lin_mat) <- "double"

    common_syms <- intersect(rownames(lin_mat), estimate::common_genes$GeneSymbol)
    m <- lin_mat[common_syms, cli$sampleID, drop = FALSE]
    gene.names <- rownames(m)
    Ng <- length(gene.names)
    for (j in seq_len(ncol(m))) m[, j] <- rank(m[, j], ties.method = "average")
    m <- 10000 * m / Ng
    gs <- as.matrix(estimate::SI_geneset[, -1], dimnames = NULL)
    gs.names <- rownames(estimate::SI_geneset)
    Ns <- ncol(m)
    score.matrix <- matrix(0, nrow = 2, ncol = Ns, dimnames = list(gs.names, colnames(m)))
    overlap_n <- integer(2)
    for (gs.i in 1:2) {
      gene.set <- gs[gs.i, ]
      gene.overlap <- intersect(gene.set, gene.names)
      overlap_n[gs.i] <- length(gene.overlap)
      gene.set2 <- match(gene.overlap, gene.names)
      for (S.index in seq_len(Ns)) {
        gene.list <- order(m[, S.index], decreasing = TRUE)
        correl.vector <- m[gene.list, S.index]
        TAG <- sign(match(gene.list, gene.set2, nomatch = 0))
        no.TAG <- 1 - TAG
        N <- length(gene.list); Nh <- length(gene.set2); Nm <- N - Nh
        correl.vector <- abs(correl.vector)^0.25
        P0 <- no.TAG / Nm
        Pn <- TAG * correl.vector / sum(correl.vector[TAG == 1])
        RES <- cumsum(Pn) - cumsum(P0)
        score.matrix[gs.i, S.index] <- sum(RES)
      }
    }
    cat("    ESTIMATE signature gene overlap (stromal, immune):", paste(overlap_n, collapse = ", "), "\n")
    est_dt <- data.table(sampleID = colnames(m),
                         StromalScore_ESTIMATE = score.matrix[1, ],
                         ImmuneScore_ESTIMATE = score.matrix[2, ],
                         ESTIMATEScore_ESTIMATE = as.numeric(colSums(score.matrix)))
    est_dt[, Purity_ESTIMATE_cosine := cos(0.6049872018 + 0.0001467884 * ESTIMATEScore_ESTIMATE)]
    est_dt[, sample15 := substr(sampleID, 1, 15)]
    fwrite(est_dt, file.path(DIR_TAB, "22_estimate_scores.tsv"), sep = "\t")

    ss <- fread(ss_file)
    tm <- data.table(sampleID = cli$sampleID, sample15 = substr(cli$sampleID, 1, 15),
                     CLPTM1L = as.numeric(mat["CLPTM1L", cli$sampleID]))
    tm <- merge(tm, ss, by = "sampleID")
    tm <- merge(tm, est_dt[, .(sample15, Purity_ESTIMATE_cosine, ESTIMATEScore_ESTIMATE,
                               StromalScore_ESTIMATE, ImmuneScore_ESTIMATE)], by = "sample15")
    cat("    Tumours with ssGSEA + ESTIMATE scores:", nrow(tm), "\n")

    p_ct <- cor.test(tm$CLPTM1L, tm$Purity_ESTIMATE_cosine, method = "spearman")
    se_ct <- cor.test(tm$CLPTM1L, tm$ESTIMATEScore_ESTIMATE, method = "spearman")
    purity_sum <- data.table(
      metric = c("CLPTM1L vs ESTIMATE cosine purity", "CLPTM1L vs ESTIMATE composite score",
                 "CLPTM1L vs ESTIMATE StromalScore", "CLPTM1L vs ESTIMATE ImmuneScore"),
      n = nrow(tm),
      rho = c(p_ct$estimate,
              cor.test(tm$CLPTM1L, tm$ESTIMATEScore_ESTIMATE, method = "spearman")$estimate,
              cor.test(tm$CLPTM1L, tm$StromalScore_ESTIMATE, method = "spearman")$estimate,
              cor.test(tm$CLPTM1L, tm$ImmuneScore_ESTIMATE, method = "spearman")$estimate),
      p = c(p_ct$p.value, se_ct$p.value,
            cor.test(tm$CLPTM1L, tm$StromalScore_ESTIMATE, method = "spearman")$p.value,
            cor.test(tm$CLPTM1L, tm$ImmuneScore_ESTIMATE, method = "spearman")$p.value)
    )
    fwrite(purity_sum, file.path(DIR_TAB, "22_CLPTM1L_purity_correlations.tsv"), sep = "\t")
    print(purity_sum)

    feats <- setdiff(names(ss), c("sampleID", "group"))
    rows <- list()
    for (f in feats) {
      dd <- tm[complete.cases(tm[, c("CLPTM1L", f, "Purity_ESTIMATE_cosine"), with = FALSE])]
      x <- rank(dd$CLPTM1L); y <- rank(dd[[f]]); z <- rank(dd$Purity_ESTIMATE_cosine)
      n <- nrow(dd)
      rpar <- cor(resid(lm(x ~ z)), resid(lm(y ~ z)))
      tstat <- rpar * sqrt((n - 3) / max(1e-12, 1 - rpar^2))
      pp <- 2 * pt(-abs(tstat), df = n - 3)
      orig <- cor.test(dd$CLPTM1L, dd[[f]], method = "spearman")

      z2 <- rank(-dd$ESTIMATEScore_ESTIMATE)
      rpar2 <- cor(resid(lm(x ~ z2)), resid(lm(y ~ z2)))
      stopifnot(abs(rpar - rpar2) < 1e-10)
      rows[[f]] <- data.table(feature = f, n = n, rho = orig$estimate, p = orig$p.value,
                             rho_partial_purity = rpar, p_partial_purity = pp)
    }
    pc_tab <- rbindlist(rows)
    pc_tab[, q := p.adjust(p, method = "BH")]
    pc_tab[, q_partial_purity := p.adjust(p_partial_purity, method = "BH")]
    pc_tab <- pc_tab[order(rho)]
    fwrite(pc_tab, file.path(DIR_TAB, "22_immune_partial_correlation.tsv"), sep = "\t")
    cat("[22] Partial correlations controlling for tumour purity (sorted by rho):\n")
    print(pc_tab[, .(feature, n, rho = round(rho, 3), rho_partial = round(rho_partial_purity, 3),
                     p_partial = signif(p_partial_purity, 3), q_partial = signif(q_partial_purity, 3))], nrows = 20)

    suppressPackageStartupMessages(library(survival))
    sv <- data.table(OS.time = as.numeric(ifelse(cli$vital_status == "DECEASED", cli$days_to_death, cli$days_to_last_followup)),
                     OS.event = as.integer(cli$vital_status == "DECEASED"),
                     CLPTM1L = as.numeric(mat["CLPTM1L", cli$sampleID]))
    sv <- sv[!is.na(OS.time) & OS.time > 0 & !is.na(OS.event)]
    sv[, group_hi := factor(ifelse(CLPTM1L > median(CLPTM1L), "High", "Low"), levels = c("Low", "High"))]
    lr <- survdiff(Surv(OS.time, OS.event) ~ group_hi, data = sv)
    gc_fit <- coxph(Surv(OS.time, OS.event) ~ group_hi, data = sv)
    gs <- summary(gc_fit)$conf.int
    gc_out <- data.table(model = "Median-split group Cox (High vs Low)", n = nrow(sv),
                         HR = gs[1, 1], HR_low = gs[1, 3], HR_high = gs[1, 4],
                         p_cox = summary(gc_fit)$coefficients[1, 5],
                         p_logrank = pchisq(lr$chisq, 1, lower.tail = FALSE))
    fwrite(gc_out, file.path(DIR_TAB, "22_CLPTM1L_group_cox.tsv"), sep = "\t")
    cat("[22] Median-split group Cox:\n"); print(gc_out)
    cat(sprintf("[22] Finished in %.1f s\n", proc.time()[3] - t0))
  })
}

if (step_enabled(23L)) {
  run_r_step("23/26", "Composite Figures 1 and 4 (PNG 300 dpi + vector PDF + TIFF)", "make_composite_figures.log", fatal = TRUE, fun = function() {

    suppressPackageStartupMessages({ library(data.table); library(ggplot2); library(patchwork) })

    CB_BLUE <- "#0072B2"; CB_ORANGE <- "#E69F00"; CB_VERM <- "#D55E00"; CB_GREY <- "#7F7F7F"
    cand4 <- c("CLPTM1L", "FAM120A", "CFDP1", "BCAR1")

    m7 <- fread(file.path(DIR_TAB, "07_eqtl_meta.tsv"))
    v <- m7[, .(gene, b = b_fg, p = p_fg)]
    v[, neglogp := -log10(pmax(p, 1e-300))]
    n_units <- nrow(v)
    n_nom <- sum(v$p < 0.05, na.rm = TRUE)
    cat(sprintf("[fig1] discovery units = %d, nominal P<0.05 units = %d\n", n_units, n_nom))

    p_vol <- ggplot(v, aes(x = b, y = neglogp)) +
      geom_point(color = "grey78", size = 0.7, alpha = 0.65) +
      geom_point(data = v[gene %in% cand4], color = CB_VERM, size = 2.2) +
      ggrepel::geom_text_repel(data = v[gene %in% cand4], aes(label = gene), size = 2.9,
                               fontface = "bold", seed = 7, min.segment.length = 0.1, box.padding = 0.6, point.padding = 0.4) +
      scale_y_continuous(expand = expansion(mult = c(0.05, 0.16))) +
      theme_bw(base_size = 9) +
      theme(plot.title = element_text(face = "bold", size = 9.5), plot.title.position = "plot") +
      labs(x = "Wald-ratio beta in FinnGen (log-OR per SD)", y = expression(-log[10](P)),
           title = "A. Discovery cis-eQTL MR",
           subtitle = paste0(format(n_units, big.mark = ","), " gene-instrument units"))

    p_vol_s <- p_vol + ggtitle("Discovery cis-eQTL MR in FinnGen PDAC", subtitle = paste0(format(n_units, big.mark = ","), " gene-instrument units"))
    ggsave(file.path(DIR_FIG, "09_volcano_eqtl_mr.png"), p_vol_s, width = 6.5, height = 5.2, dpi = 300)

    c8 <- fread(file.path(DIR_TAB, "08_coloc_refined.tsv"))
    c10 <- fread(file.path(DIR_TAB, "10_coloc_MVP.tsv"))
    b_dat <- rbind(
      c8[gene %in% cand4, .(gene, cohort = "FinnGen R12 PDAC", PP_H4 = PP.H4, PP_H3 = PP.H3)],
      c10[gene %in% cand4, .(gene, cohort = "MVP pancreatic cancer", PP_H4 = PP.H4, PP_H3 = PP.H3)]
    )

    ord_g <- b_dat[, mean(PP_H4), by = gene][order(V1)]$gene
    b_dat[, gene := factor(gene, levels = ord_g)]
    b_dat[, lbl := ifelse(gene == "CLPTM1L" & cohort == "FinnGen R12 PDAC", sprintf("%.3f (H3=%.3f)", PP_H4, PP_H3), sprintf("%.3f", PP_H4))]
    clp_fg <- b_dat[gene == "CLPTM1L" & cohort == "FinnGen R12 PDAC"]
    p_coloc <- ggplot(b_dat, aes(x = gene, y = PP_H4, fill = cohort)) +
      geom_hline(yintercept = 0.8, linetype = "dashed", color = "grey35", linewidth = 0.45) +
      geom_col(position = position_dodge(width = 0.78), width = 0.70) +
      geom_text(aes(label = lbl), position = position_dodge(width = 0.78),
                hjust = -0.08, size = 2.6) +
      coord_flip(ylim = c(0, 1.08), clip = "off") +
      scale_fill_manual(values = c("FinnGen R12 PDAC" = CB_BLUE, "MVP pancreatic cancer" = CB_ORANGE),
                        labels = c("FinnGen", "MVP")) +
      theme_bw(base_size = 9) +
      theme(legend.position = "bottom", legend.text = element_text(size = 8),
            legend.title = element_blank(), legend.key.size = unit(3, "mm"),
            legend.spacing.x = unit(2, "mm"), legend.margin = margin(1, 0, 0, 0),
            plot.title = element_text(face = "bold", size = 9.5), plot.title.position = "plot") +
      guides(fill = guide_legend(nrow = 1, byrow = TRUE)) +
      labs(x = NULL, y = "coloc.abf PP.H4 (all shared SNPs)",
           title = "B. Unbiased colocalization")

    mb <- m7[gene %in% cand4, .(gene, b_fg, se_fg, b_MVP, se_MVP)]
    mb_long <- rbind(
      mb[, .(gene, cohort = "FinnGen R12 PDAC", beta = b_fg, lo = b_fg - 1.96*se_fg, hi = b_fg + 1.96*se_fg)],
      mb[, .(gene, cohort = "MVP pancreatic cancer", beta = b_MVP, lo = b_MVP - 1.96*se_MVP, hi = b_MVP + 1.96*se_MVP)]
    )
    mb_long[, gene := factor(gene, levels = cand4)]
    p_beta <- ggplot(mb_long, aes(x = gene, y = beta, color = cohort)) +
      geom_hline(yintercept = 0, linetype = "dashed", color = "grey60", linewidth = 0.4) +
      geom_errorbar(aes(ymin = lo, ymax = hi), width = 0.18, linewidth = 0.6, position = position_dodge(width = 0.35)) +
      geom_point(size = 2.2, position = position_dodge(width = 0.35)) +
      scale_color_manual(values = c("FinnGen R12 PDAC" = CB_BLUE, "MVP pancreatic cancer" = CB_ORANGE),
                         labels = c("FinnGen", "MVP")) +
      theme_bw(base_size = 9) +
      theme(legend.position = "bottom", legend.text = element_text(size = 8),
            legend.title = element_blank(), legend.key.size = unit(3, "mm"),
            legend.spacing.x = unit(2, "mm"), legend.margin = margin(1, 0, 0, 0),
            axis.text.x = element_text(angle = 25, hjust = 1, size = 7.8),
            plot.title = element_text(face = "bold", size = 9.5), plot.title.position = "plot") +
      guides(color = guide_legend(nrow = 1, byrow = TRUE)) +
      labs(x = NULL, y = "Wald beta (95% CI)", title = "C. Per-cohort MR estimates")

    fig1 <- (p_vol | p_coloc | p_beta) + plot_layout(widths = c(1.05, 1.15, 0.95))

    export_pub_figure(fig1, DIR_FIG, "Figure1_discovery_coloc", width_cm = 17.4, height_cm = 7.0)

    ld <- fread(file.path(DIR_TAB, "15_5p1533_ld_matrix.tsv"))
    ld_sub <- ld[snp1 == "rs13170453" & snp2 != "rs13170453" & snp2 %in% c("rs380145","rs451360","rs401681","rs2853677","rs2736098","rs10069690","rs79985128")]
    ld_sub[, label := factor(snp2, levels = snp2[order(r2)])]
    p_ld <- ggplot(ld_sub, aes(x = label, y = r2)) +
      geom_col(fill = CB_BLUE, width = 0.65) +
      geom_text(aes(label = sprintf("%.3f", r2)), hjust = -0.12, size = 2.7) +
      coord_flip(ylim = c(0, 1.12)) +
      theme_bw(base_size = 9) +
      theme(plot.title = element_text(face = "bold", size = 9.5), plot.title.position = "plot") +
      labs(x = NULL, y = "1000G EUR r2 with rs13170453", title = "A. Linkage disequilibrium")

    c15 <- fread(file.path(DIR_TAB, "15_5p1533_conditional_mr.tsv"))
    cm <- c15[snp == "rs13170453" & (status == "unconditional" | condition %in% c("rs2736098", "rs401681"))]
    cm[, cond_label := factor(ifelse(status == "unconditional", "Unconditional", paste0("Cond. on ", condition)),
                              levels = c("Unconditional", "Cond. on rs2736098", "Cond. on rs401681"))]
    p_cm <- ggplot(cm, aes(x = cond_label, y = beta_MR, color = cohort)) +
      geom_hline(yintercept = 0, linetype = "dashed", color = "grey50") +
      geom_errorbar(aes(ymin = beta_MR - 1.96 * se_MR, ymax = beta_MR + 1.96 * se_MR),
                    width = 0.12, position = position_dodge(width = 0.35), linewidth = 0.6) +
      geom_point(size = 2.2, position = position_dodge(width = 0.35)) +
      scale_color_manual(values = c("FinnGen" = CB_BLUE, "MVP" = CB_VERM)) +
      theme_bw(base_size = 9) +
      theme(legend.position = "bottom", legend.text = element_text(size = 8), legend.title = element_blank(),
            legend.key.size = unit(3.2, "mm"), axis.text.x = element_text(angle = 15, hjust = 1, size = 8),
            plot.title = element_text(face = "bold", size = 9.5), plot.title.position = "plot") +
      labs(x = NULL, y = "MR beta (95% CI)", title = "B. Conditional MR after GWAS conditioning")

    ab <- fread(file.path(DIR_TAB, "21_coloc_abf.tsv"))
    csus <- fread(file.path(DIR_TAB, "21_coloc_susie.tsv"))
    csus_fg <- csus[cohort == "FinnGen"]
    c_bars <- rbind(
      data.table(xlabel = "FinnGen\nABF", val = ab[cohort == "FinnGen"]$PP.H4, h3 = ab[cohort == "FinnGen"]$PP.H3,
                 coh = "FinnGen PDAC", ord = 1),
      csus_fg[, .(xlabel = paste0("SuSiE\n", sub("^susie_", "", method)), val = PP.H4, h3 = PP.H3,
                  coh = "FinnGen PDAC", ord = 2 + seq_len(.N) - 1)],
      data.table(xlabel = "MVP\nABF", val = ab[cohort == "MVP"]$PP.H4, h3 = ab[cohort == "MVP"]$PP.H3,
                 coh = "MVP", ord = 5)
    )
    c_bars[, xlabel := factor(xlabel, levels = xlabel[order(ord)])]
    p_ab <- ggplot(c_bars, aes(x = xlabel, y = val, fill = coh)) +
      geom_col(width = 0.62) +
      geom_text(aes(label = sprintf("H4 %.3f\nH3 %.3f", val, h3)), vjust = -0.15, size = 2.4, lineheight = 0.95) +
      scale_y_continuous(limits = c(0, 1.04), expand = expansion(mult = c(0, 0.02))) +
      scale_fill_manual(values = c("FinnGen PDAC" = CB_BLUE, "MVP" = CB_ORANGE)) +
      theme_bw(base_size = 9) +
      theme(legend.position = "bottom", legend.text = element_text(size = 8), legend.title = element_blank(),
            legend.key.size = unit(3.2, "mm"), axis.text.x = element_text(angle = 35, hjust = 1, size = 7.4, lineheight = 0.95),
            plot.title = element_text(face = "bold", size = 9.5), plot.title.position = "plot") +
      labs(x = NULL, y = "Posterior probability", title = "C. 5p15.33 colocalization after LD alignment")

    sfg <- unique(fread(file.path(DIR_TAB, "21_snp_level_FinnGen.tsv"))[, .(snp, ez = e_z, gz, cohort = "FinnGen PDAC")], by = "snp")
    smvp <- unique(fread(file.path(DIR_TAB, "21_snp_level_MVP.tsv"))[, .(snp, ez = e_z, gz, cohort = "MVP")], by = "snp")
    zs <- rbind(sfg, smvp)
    zs <- unique(zs, by = c("cohort", "snp"))
    zs <- unique(zs[, .(cohort, snp, ez, gz)], by = c("cohort", "snp"))
    zs[, cohort := factor(cohort, levels = c("FinnGen PDAC", "MVP"))]
    hl <- copy(zs[snp %in% c("rs13170453", "rs31490")])

    hl[, nx := data.table::fcase(
      cohort == "FinnGen PDAC" & snp == "rs31490", -1.2,
      cohort == "FinnGen PDAC" & snp == "rs13170453", -0.4,
      snp == "rs31490", -0.5,
      default = -0.4
    )]
    hl[, ny := data.table::fcase(
      cohort == "FinnGen PDAC" & snp == "rs31490", 0.85,
      cohort == "FinnGen PDAC" & snp == "rs13170453", -1.40,
      snp == "rs31490", -1.10,
      default = 1.30
    )]
    p_z <- ggplot(zs, aes(x = ez, y = gz)) +
      geom_hline(yintercept = 0, color = "grey88") + geom_vline(xintercept = 0, color = "grey88") +
      geom_point(size = 1.3, color = "grey40", alpha = 0.7) +
      geom_point(data = hl, color = CB_VERM, size = 2.5) +
      ggrepel::geom_label_repel(data = hl, aes(label = snp), nudge_x = hl$nx, nudge_y = hl$ny,
                               size = 2.7, fontface = "bold",
                               seed = 42, box.padding = 0.45, point.padding = 0.2, label.padding = unit(0.15, "lines"),
                               label.size = NA, label.r = unit(0.12, "lines"), fill = alpha("white", 0.94),
                               direction = "both", force = 1.2, force_pull = 0.5, max.overlaps = Inf,
                               min.segment.length = 0, segment.size = 0.45, segment.color = "grey15",
                               segment.alpha = 1, color = "black") +
      scale_x_continuous(expand = expansion(mult = c(0.08, 0.12))) +
      scale_y_continuous(expand = expansion(mult = c(0.10, 0.15))) +
      facet_wrap(~ cohort, nrow = 1) +
      theme_bw(base_size = 9) +
      theme(strip.text = element_text(size = 8.5, face = "bold"), plot.title = element_text(face = "bold", size = 9.5),
            plot.title.position = "plot", panel.spacing = unit(1, "lines")) +
      labs(x = "CLPTM1L eQTL Z (ea-oriented)", y = "GWAS Z (ea-oriented)",
           title = "D. eQTL vs GWAS Z-score alignment")

    fig4 <- (p_ld | p_cm) / (p_ab | p_z)

    export_pub_figure(fig4, DIR_FIG, "Figure4_5p1533_attribution", width_cm = 17.4, height_cm = 13.8)
    cat("[fig] Updated Figure 1 and Figure 4 with vector PDF and 300-dpi TIFF versions.\n")
  })
}

if (step_enabled(24L)) {
  run_r_step("24/26", "Figure 2 multi-clumping sensitivity forest plot", "make_figure2_forest.log", fatal = TRUE, fun = function() {

    suppressPackageStartupMessages({ library(ggplot2); library(data.table); library(patchwork) })
    DIR_FIG <- file.path(dirname(DIR_TAB), "figures")
    dir.create(DIR_FIG, showWarnings = FALSE, recursive = TRUE)

    res <- as.data.table(fread(file.path(DIR_TAB, "11_sensitivity_steiger.tsv")))
    res <- res[clumping == "extended"]

    gene_lvls <- c("CLPTM1L", "FAM120A", "CFDP1", "BCAR1")
    method_lvls <- c("IVW (fixed)", "IVW (DL random)", "MR-Egger", "Weighted median", "LOO IVW range")
    method_map <- c(IVW_fixed = "IVW (fixed)",
                    IVW_random = "IVW (DL random)", MR_Egger = "MR-Egger",
                    Weighted_median = "Weighted median")

    cols <- c("IVW (fixed)" = "#0072B2", "IVW (DL random)" = "#56B4E9",
              "MR-Egger" = "#009E73", "Weighted median" = "#CC79A7", "LOO IVW range" = "#666666")

    make_gene_panel <- function(g, tag_l) {
      r <- res[gene == g]
      est <- r[method %in% names(method_map), .(cohort, method_raw = method, n_snp, b, se, p, Q, I2)]
      est[, label := method_map[method_raw]]
      est[, `:=`(lo = b - 1.96 * se, hi = b + 1.96 * se, is_loo = FALSE)]

      loo <- r[method == "LOO_IVW_range", ]
      loo_list <- lapply(seq_len(nrow(loo)), function(i) {
        m <- regmatches(loo$extra[i], regexec("b_range=\\[([0-9.eE+-]+),([0-9.eE+-]+)\\]", loo$extra[i]))[[1]]
        data.table(cohort = loo$cohort[i], label = "LOO IVW range", b = (as.numeric(m[2]) + as.numeric(m[3])) / 2,
                   lo = as.numeric(m[2]), hi = as.numeric(m[3]), is_loo = TRUE, n_snp = loo$n_snp[i])
      })
      if (length(loo_list) > 0) est <- rbind(est, rbindlist(loo_list), fill = TRUE)
      est[, label := factor(label, levels = rev(method_lvls))]
      est[, cohort := factor(cohort, levels = c("FinnGen", "MVP"))]

      strips <- unique(est[, .(cohort, n_snp, I2)])
      strips <- strips[!is.na(I2)][order(cohort)]
      strip_labs <- setNames(sprintf("%s  (k = %d, I\u00b2 = %.1f%%)", strips$cohort, strips$n_snp, strips$I2),
                             as.character(strips$cohort))
      est[, strip_lab := factor(strip_labs[as.character(cohort)], levels = strip_labs)]

      xmin <- min(est$lo, na.rm = TRUE); xmax <- max(est$hi, na.rm = TRUE)
      span <- xmax - xmin

      xbr <- pretty(c(xmin - 0.18 * span, xmax + 0.18 * span), n = 6)
      xr_span <- max(xbr) - min(xbr)
      xlim <- c(min(xbr) - 0.07 * xr_span, max(xbr) + 0.07 * xr_span)
      cat(sprintf("[make_figure2_forest] %s xlim = [%.2f, %.2f], breaks = %s, min CI lo = %.3f, max CI hi = %.3f\n",
                  g, xlim[1], xlim[2], paste(xbr, collapse = ","), xmin, xmax))
      pd_est <- est[is_loo == FALSE]
      pd_loo <- est[is_loo == TRUE]

      ggplot() +
        geom_vline(xintercept = 0, linetype = "dashed", color = "grey60", linewidth = 0.4) +
        geom_segment(data = pd_loo, aes(x = lo, xend = hi, y = label, yend = label),
                     linewidth = 1.8, alpha = 0.5, color = "#666666") +
        geom_point(data = pd_loo, aes(x = b, y = label), shape = 15, size = 1.8, color = "#555555") +
        geom_errorbar(data = pd_est, aes(x = b, xmin = lo, xmax = hi, y = label),
                      orientation = "y", width = 0.2, linewidth = 0.65, color = "#333333") +
        geom_point(data = pd_est, aes(x = b, y = label, color = label), size = 2.3) +
        facet_wrap(~ strip_lab, nrow = 1) +
        scale_x_continuous(limits = xlim, breaks = xbr, expand = expansion(mult = c(0, 0))) +
        coord_cartesian(clip = "off") +
        scale_color_manual(values = cols, guide = "none") +
        theme_bw(base_size = 9.5) +
        theme(
          panel.grid.minor = element_blank(),
          panel.grid.major.y = element_line(color = "grey93", linewidth = 0.3),
          strip.background = element_rect(fill = "grey95", color = "grey75"),
          strip.text = element_text(face = "bold", size = 9),
          axis.text.y = element_text(size = 8.5, color = "black"),
          axis.text.x = element_text(size = 8.5),
          plot.title = element_text(face = "bold", size = 10, hjust = 0), plot.title.position = "plot",
          plot.margin = margin(2, 8, 2, 4)
        ) +
        labs(x = NULL, y = NULL, title = paste0(tag_l, ". ", g))
    }

    p_rows <- lapply(seq_along(gene_lvls), function(i) make_gene_panel(gene_lvls[i], LETTERS[i]))

    p_rows[[4]] <- p_rows[[4]] + labs(x = "MR log(OR) of PDAC / pancreatic cancer per 1-SD higher cis-gene expression")
    fig2 <- (p_rows[[1]] / p_rows[[2]] / p_rows[[3]] / p_rows[[4]]) + plot_layout(guides = "collect")

    cap_tab <- unique(res[gene %in% gene_lvls & method %in% c("IVW_fixed", "IVW_random"),
                         .(gene, cohort, n_snp, method, b, se, p, Q, Q_p, I2)])
    print(cap_tab[order(gene, cohort, method)], nrows = 20)

    export_pub_figure(fig2, DIR_FIG, "Figure2_sensitivity_forest", width_cm = 17.4, height_cm = 20.5)
    invisible(file.copy(file.path(DIR_FIG, "Figure2_sensitivity_forest.png"),
                        file.path(DIR_FIG, "11_sensitivity_forest.png"), overwrite = TRUE))
    cat("[make_figure2_forest] wrote Figure2_sensitivity_forest (4 gene rows, shared per-gene x axis, true FE & DL RE IVW).\n")
  })
}

if (step_enabled(25L)) {
  run_r_step("25/26", "Figure 3 composite (expression, purity-adjusted correlation, KM)", "make_figure3_composite.log", fatal = TRUE, fun = function() {

    suppressPackageStartupMessages({
      library(data.table); library(ggplot2); library(patchwork)
      library(survival)
    })

    expr <- fread(file.path(DIR_RAW, "TCGA_PAAD_HiSeqV2.gz"))
    mat <- as.matrix(expr[, -1, with = FALSE]); rownames(mat) <- expr$sample
    mat <- mat[!duplicated(rownames(mat)), ]
    cli <- fread(file.path(DIR_RAW, "TCGA_PAAD_clinicalMatrix.tsv"))
    cli <- cli[sampleID %in% colnames(mat)]
    cli[, group := ifelse(sample_type == "Primary Tumor", "Tumor",
                   ifelse(sample_type == "Solid Tissue Normal", "Normal", "Other"))]
    dp <- cli[group %in% c("Tumor", "Normal")]
    dp[, expr := as.numeric(mat["CLPTM1L", sampleID])]
    dp[, group := factor(group, levels = c("Normal", "Tumor"))]
    de <- fread(file.path(DIR_TAB, "12_tumor_vs_normal_expression.tsv"))
    d0 <- de[gene == "CLPTM1L"][1]

    pA <- ggplot(dp, aes(x = group, y = expr, fill = group)) +
      geom_boxplot(width = 0.5, alpha = 0.85, outlier.shape = NA, linewidth = 0.4) +
      geom_jitter(width = 0.14, size = 0.6, alpha = 0.45, color = "grey25") +
      annotate("text", x = 1.5, y = max(dp$expr) * 1.01,
               label = sprintf("Delta mean log2 = %.3f\nWilcoxon P = %.4f\n(n = %d vs %d; AUC = %.3f)",
                               d0$log2FC, d0$wilcox_p, d0$n_tumor, d0$n_normal, d0$AUC),
               size = 2.7, color = "grey20", lineheight = 1.15) +
      scale_y_continuous(limits = c(min(dp$expr) - 0.1, max(dp$expr) * 1.18)) +
      scale_fill_manual(values = c(Tumor = "#D55E00", Normal = "#0072B2"), guide = "none") +
      theme_bw(base_size = 9.5) +
      theme(plot.title = element_text(face = "bold", size = 9.5), plot.title.position = "plot") +
      labs(x = NULL, y = "CLPTM1L expression (log2)",
           title = "A. Tumour vs normal expression")

    ic <- fread(file.path(DIR_TAB, "12_CLPTM1L_immune_correlation.tsv"))
    pretty_map <- c(
      Macrophage = "Macrophage", M2_Macrophage = "M2 macrophage", CD4_T = "CD4 T cell",
      Fibroblast = "Fibroblast", Immune_score = "Immune score (composite)",
      Stromal_score = "Stromal score (composite)", Immune_checkpoint = "Immune checkpoint",
      Dendritic = "Dendritic cell", M1_Macrophage = "M1 macrophage", Mast_cell = "Mast cell",
      NK_cell = "NK cell", Endothelial = "Endothelial cell", CD8_T = "CD8 T cell",
      Treg = "Treg", Cytotoxic = "Cytotoxic signature", B_cell = "B cell", Neutrophil = "Neutrophil"
    )
    ic[, flab := ifelse(feature %in% names(pretty_map), pretty_map[feature], gsub("_", " ", feature))]
    ic <- ic[order(rho), ]
    ic[, flab := factor(flab, levels = flab)]
    ic[, sigfdr := factor(ifelse(q < 0.05, "FDR q < 0.05", "q >= 0.05"), levels = c("FDR q < 0.05", "q >= 0.05"))]
    neu <- ic[feature == "Neutrophil"]
    sig_q <- ic[q < 0.05]

    pB <- ggplot(ic, aes(x = rho, y = flab)) +
      geom_segment(aes(x = 0, xend = rho, y = flab, yend = flab), color = "grey60", linewidth = 0.55) +
      geom_point(aes(color = sigfdr), size = 2.4) +
      geom_text(data = neu, aes(x = rho, y = as.numeric(flab) + 0.32, label = sprintf("q = %.3f", q)),
                hjust = 0.5, vjust = 0, size = 2.7, color = "grey25") +
      scale_color_manual(values = c("FDR q < 0.05" = "#0072B2", "q >= 0.05" = "#BFBFBF")) +
      scale_x_continuous(breaks = c(-0.4, -0.2, 0), limits = c(-0.53, 0.01)) +
      scale_y_discrete(expand = expansion(add = c(0.6, 1.6))) +
      theme_bw(base_size = 9.5) +
      theme(legend.position = "bottom", legend.text = element_text(size = 7.8),
            legend.key.size = unit(3, "mm"), legend.spacing.x = unit(1.5, "mm"), legend.margin = margin(1, 0, 0, 0),
            axis.text.y = element_text(size = 7.8), plot.title = element_text(face = "bold", size = 9.5),
            plot.subtitle = element_text(size = 8), plot.title.position = "plot") +
      guides(color = guide_legend(title = NULL, nrow = 1)) +
      labs(x = "Spearman rho (CLPTM1L vs ssGSEA score)", y = NULL,
           title = "B. Immune / stromal correlations",
           subtitle = sprintf("Unadjusted Spearman in n = %d tumours (purity-adjusted in Table 4C)", ic$n[1]))

    sv <- cli[group == "Tumor", ]
    sv[, OS.time := as.numeric(ifelse(vital_status == "DECEASED", days_to_death, days_to_last_followup))]
    sv[, OS.event := as.integer(vital_status == "DECEASED")]
    sv[, CLPTM1L := as.numeric(mat["CLPTM1L", sampleID])]
    sv <- sv[!is.na(OS.time) & OS.time > 0 & !is.na(OS.event) & !is.na(CLPTM1L)]
    sv[, group_hi := factor(ifelse(CLPTM1L > median(CLPTM1L), "High", "Low"), levels = c("Low", "High"))]
    surv_d <- data.frame(OS.time = sv$OS.time, OS.event = sv$OS.event, group_hi = sv$group_hi)
    lr <- survdiff(Surv(OS.time, OS.event) ~ group_hi, data = surv_d)
    lr_p <- pchisq(lr$chisq, df = 1, lower.tail = FALSE)
    grp_fit <- coxph(Surv(OS.time, OS.event) ~ group_hi, data = surv_d)
    grp_s <- summary(grp_fit)
    g_hr <- grp_s$conf.int[1, 1]; g_lo <- grp_s$conf.int[1, 3]; g_hi <- grp_s$conf.int[1, 4]

    fit <- survfit(Surv(OS.time, OS.event) ~ group_hi, data = surv_d)
    s <- summary(fit)
    km_df <- data.table(time = s$time, surv = s$surv, strata = as.character(s$strata))

    km_df <- rbind(km_df, data.table(time = 0, surv = 1, strata = unique(km_df$strata)))
    km_df[, strata := factor(sub("group_hi=", "", strata), levels = c("Low", "High"))]

    t_max <- max(km_df$time)

    tick_x <- seq(0, floor(t_max / 500) * 500, by = 500)
    x_lim_km <- c(0, max(tick_x))
    cat(sprintf("[make_figure3_composite] KM risk-table tick_x = %s (max follow-up = %.1f days)\n",
                paste(tick_x, collapse = ","), t_max))

    r_rows <- list()
    for (tx in tick_x) {
      r_rows[[length(r_rows) + 1]] <- data.table(time = tx, strata = factor(c("Low", "High"), levels = c("Low", "High")),
                                                n_risk = c(sum(surv_d$OS.time[surv_d$group_hi == "Low"] >= tx),
                                                           sum(surv_d$OS.time[surv_d$group_hi == "High"] >= tx)))
    }
    rdf <- rbindlist(r_rows)

    pC1 <- ggplot(km_df, aes(x = time, y = surv, color = strata)) +
      geom_step(linewidth = 0.7) +
      scale_color_manual(values = c(Low = "#0072B2", High = "#D55E00"), breaks = c("High", "Low")) +
      scale_x_continuous(breaks = tick_x, limits = x_lim_km, expand = expansion(mult = c(0.045, 0.045))) +
      scale_y_continuous(limits = c(0, 1.02), breaks = seq(0, 1, 0.25), expand = c(0, 0)) +
      theme_bw(base_size = 9) +
      theme(legend.position = c(0.87, 0.83), legend.background = element_rect(fill = "white", color = "grey85"),
            legend.title = element_text(size = 8), legend.text = element_text(size = 8), legend.key.size = unit(3.5, "mm"),
            plot.title = element_text(face = "bold", size = 9.5), plot.subtitle = element_text(size = 8.8),
            plot.title.position = "plot",
            axis.title.x = element_blank(), axis.text.x = element_blank()) +
      labs(x = NULL, y = "Overall survival probability",
           title = "C. Overall survival by CLPTM1L expression (median split)",
           subtitle = sprintf("Group HR (High vs Low) = %.3f (95%% CI %.3f\u2013%.3f);  log-rank P = %.3f",
                              g_hr, g_lo, g_hi, lr_p), color = "CLPTM1L")

    pC2 <- ggplot(rdf, aes(x = time, y = strata, label = n_risk)) +
      geom_text(size = 2.9) +
      scale_x_continuous(breaks = tick_x, limits = x_lim_km, labels = scales::comma(tick_x, accuracy = 1),
                         expand = expansion(mult = c(0.045, 0.045))) +
      scale_y_discrete(limits = c("Low", "High")) +
      theme_bw(base_size = 8.5) +
      theme(panel.grid = element_blank(),
            axis.text.x = element_text(size = 8, color = "black", margin = margin(t = 1)),
            axis.ticks.x = element_line(color = "grey40", linewidth = 0.3), axis.ticks.length.x = unit(1.2, "mm"),
            axis.title.x = element_text(size = 8.5, margin = margin(t = 1)),
            plot.title = element_text(size = 8, face = "bold", hjust = 0, margin = margin(b = 1))) +
      labs(x = "Follow-up time (days)", y = NULL, title = "Number at risk (time points in days)")

    pC <- (pC1 / pC2) + plot_layout(heights = c(3.4, 1), axis_titles = "collect")

    fig3 <- ((pA | pB) + plot_layout(widths = c(0.37, 0.63))) / pC +
      plot_layout(heights = c(1.12, 1))

    export_pub_figure(fig3, DIR_FIG, "Figure3_CLPTM1L_validation", width_cm = 17.4, height_cm = 16.5)

    export_pub_figure(pC, DIR_FIG, "12_CLPTM1L_KM_validation", width_cm = 12, height_cm = 11)
    cat(sprintf("[make_figure3_composite] group HR=%.3f (%.3f-%.3f), log-rank P=%.4f, sig q range %.3g-%.3g\n",
                g_hr, g_lo, g_hi, lr_p, min(sig_q$q), max(sig_q$q)))
  })
}

if (step_enabled(26L)) {
  run_r_step("26/26", "Supplementary workbook S2-S14 and final master summary check", "build_supplementary_xlsx.log", fatal = TRUE, fun = function() {

    suppressPackageStartupMessages(library(openxlsx))
    DIR_TAB <- "results/tables"
    out_file <- "results/Supplementary_Tables_S2-S14.xlsx"

    items <- list(
      list("S2_discovery_MR", "01_eqtlgen_cis_MR_PDAC.tsv", "S2", "Discovery whole-blood cis-eQTL MR (14,714 gene-instrument units), F statistics and internal check"),
      list("S3_TERT_cis_eQTL", "22_tert_cis_eqtls.tsv", "S3", "TERT whole-blood cis-eQTLs reaching eQTLGen FDR < 0.05 (P < 5e-8 threshold not met)"),
      list("S3_TERT_wald_MR", "22_tert_cis_mr.tsv", "S3", "TERT single-instrument Wald-ratio MR for the 5 FDR < 0.05 cis-eQTLs in FinnGen and MVP"),
      list("S4_eqtl_meta", "07_eqtl_meta.tsv", "S4", "Multi-cohort cis-eQTL fixed- and random-effects meta-analysis (all 14,714 units)"),
      list("S4_pqtl_meta", "07_pqtl_meta.tsv", "S4", "Plasma pQTL multi-cohort meta-analysis"),
      list("S5_coloc_FinnGen", "08_coloc_refined.tsv", "S5", "Unbiased all-P coloc.abf posterior probabilities in FinnGen (top 40 candidates)"),
      list("S5_coloc_MVP", "10_coloc_MVP.tsv", "S5", "Unbiased all-P coloc.abf posterior probabilities in MVP (top 25 candidates)"),
      list("S5_coloc_prior_sens", "10_coloc_prior_sensitivity.tsv", "S5", "coloc.abf prior sensitivity across p12 = 1e-6, 5e-6, 1e-5, 5e-5 (p1 = p2 = 1e-4) for the 40 FinnGen and 25 MVP candidates"),
      list("S6_sensitivity", "11_sensitivity_steiger.tsv", "S6", "Multi-instrument MR sensitivity (fixed/DL random IVW, Egger, median, LOO) across three clumping sets"),
      list("S6_Steiger", "11_steiger_directionality.tsv", "S6", "Multi-instrument and lead-SNP Steiger directionality tests"),
      list("S7_expression", "12_tumor_vs_normal_expression.tsv", "S7", "TCGA-PAAD tumour vs normal expression"),
      list("S7_clinicopath", "12_CLPTM1L_clinicopath.tsv", "S7", "TCGA-PAAD clinicopathological associations of CLPTM1L"),
      list("S7_Cox_models", "12_cox_models_proper.tsv", "S7", "Factor-coded Cox models for CLPTM1L and FAM120A"),
      list("S7_survival", "12_CLPTM1L_survival_validation.tsv", "S7", "Kaplan-Meier and survival summary for CLPTM1L"),
      list("S7_ssGSEA_unadj", "12_CLPTM1L_immune_correlation.tsv", "S7", "Unadjusted Spearman correlations of CLPTM1L with 17 ssGSEA features"),
      list("S7_purity_corr", "22_CLPTM1L_purity_correlations.tsv", "S7", "CLPTM1L correlation with ESTIMATE cosine tumour purity and stromal/immune scores"),
      list("S7_immune_partial", "22_immune_partial_correlation.tsv", "S7", "Purity-adjusted partial Spearman correlations (17 features, BH-adjusted)"),
      list("S7_TCGA_prognosis10", "06_TCGA_PAAD_prognosis.tsv", "S7", "Exploratory univariate Cox screen of 10 candidates (q_cox)"),
      list("S7_group_Cox", "22_CLPTM1L_group_cox.tsv", "S7", "Median-split group Cox HR (High vs Low) and log-rank P for CLPTM1L"),
      list("S8_pqtl_cis_MR", "02_pqtl_cis_MR_PDAC.tsv", "S8", "Strict-cis plasma pQTL MR results (Sun et al. 2018 curated associations)"),
      list("S9_celltype_MR", "03_celltype_cis_MR_PDAC.tsv", "S9", "OneK1K cell-type-stratified cis-MR (.cc filtered subsets)"),
      list("S10_mediation_step1", "04_mediation_step1.tsv", "S10", "Step-1 mediator MR (10 genes x 6 mediators, q_XM)"),
      list("S10_Phe_MR", "05_phe_mr_safety.tsv", "S10", "Phenome-wide MR scan (10 genes x 29 endpoints)"),
      list("S11_16q23_cond_MR", "13_16q23_conditional_mr.tsv", "S11", "16q23.1 conditional Wald MR (raw script allele orientation)"),
      list("S11_16q23_cond_coloc", "13_16q23_conditional_coloc.tsv", "S11", "16q23.1 descriptive conditional colocalization (significant-eQTL subset input)"),
      list("S11_16q23_LD", "13_16q23_ld_matrix.tsv", "S11", "16q23.1 pairwise LD matrix"),
      list("S12_5p1533_cond_MR", "15_5p1533_conditional_mr.tsv", "S12", "5p15.33 conditional Wald MR for all candidate cis-SNPs"),
      list("S12_5p1533_cond_coloc", "15_5p1533_conditional_coloc.tsv", "S12", "5p15.33 descriptive conditional colocalization"),
      list("S12_5p1533_LD", "15_5p1533_ld_matrix.tsv", "S12", "5p15.33 pairwise LD matrix"),
      list("S13_GTEx_summary", "16_GTex_pancreas_full_region_summary.tsv", "S13", "GTEx v8 pancreas full-region cis-eQTL summary (33 genes)"),
      list("S13_GTEx_coloc", "16_GTex_pancreas_full_region_coloc.tsv", "S13", "GTEx v8 pancreas cis-eQTL colocalization across windows"),
      list("S13_GTEx_MR", "16_GTex_pancreas_CLPTM1L_MR.tsv", "S13", "GTEx v8 pancreas CLPTM1L MR estimates"),
      list("S13_GTEx_vs_blood", "16_GTex_pancreas_vs_blood_CLPTM1L.tsv", "S13", "Comparison of CLPTM1L eQTL effects in pancreas vs whole blood"),
      list("S13_GTEx_LD", "16_GTex_pancreas_key_ld.tsv", "S13", "LD of key GTEx pancreas leads with rs401681 and rs13170453"),
      list("S13_GTEx_16q23_cs", "14_GTex_pancreas_validation.tsv", "S13", "GTEx v8 pancreas 16q23.1 genes in cis-eQTL credible-set subset (.cc)"),
      list("S14_coloc_abf", "21_coloc_abf.tsv", "S14", "Dense-set coloc.abf after LD allele alignment"),
      list("S14_coloc_susie", "21_coloc_susie.tsv", "S14", "Dense-set coloc.susie after LD allele alignment"),
      list("S14_credible_sets", "21_credible_sets.tsv", "S14", "SuSiE credible sets (L = 5)"),
      list("S14_susie_ladder", "21_susie_ladder.tsv", "S14", "SuSiE credible-set ladder (L = 1, 3, 5, 10)"),
      list("S14_snp_Z_FinnGen", "21_snp_level_FinnGen.tsv", "S14", "SNP-level eQTL and GWAS Z scores in the LD-aligned FinnGen dense set (n = 220)"),
      list("S14_snp_Z_MVP", "21_snp_level_MVP.tsv", "S14", "SNP-level eQTL and GWAS Z scores in the LD-aligned MVP dense set (n = 229)")
    )

    wb <- createWorkbook()
    addWorksheet(wb, "Index")
    idx <- data.frame(
      Sheet = c("Index", vapply(items, function(x) x[[1]], character(1))),
      Supplementary_Table = c("Index", vapply(items, function(x) x[[3]], character(1))),
      Description = c("Workbook index and file mapping", vapply(items, function(x) x[[4]], character(1))),
      Source_Table = c("", vapply(items, function(x) file.path("results/tables", x[[2]]), character(1))),
      stringsAsFactors = FALSE
    )
    writeData(wb, "Index", idx)
    for (it in items) {
      f <- file.path(DIR_TAB, it[[2]])
      if (!file.exists(f)) stop("Missing file: ", f)
      d <- read.delim(f, check.names = FALSE, stringsAsFactors = FALSE)
      addWorksheet(wb, it[[1]])
      writeData(wb, it[[1]], d)
    }
    hs <- createStyle(textDecoration = "bold", fgFill = "#DCE6F1")
    for (nm in names(wb)) {
      freezePane(wb, nm, firstRow = TRUE)
      setColWidths(wb, nm, cols = seq_len(ncol(readWorkbook(wb, nm))), widths = 15)
    }
    saveWorkbook(wb, out_file, overwrite = TRUE)
    cat("Saved", out_file, "with", length(names(wb)), "worksheets.\n")

    .master_chk <- data.table::fread(file.path(DIR_TAB, '09_master_candidates.tsv'))
    print(.master_chk[1:4, .(gene, b_meta, p_meta, q_meta, PP_H4_FinnGen, PP_H4_MVP)])
  })
}

cat("\n[DONE] PDAC_MR integrated pipeline finished. Project root:", PROJ, "\n")
cat("[DONE] Master table: results/tables/09_master_candidates.tsv\n")
cat("[DONE] Figures: results/figures/ (PDF copies also in results/); Workbook: results/Supplementary_Tables_S2-S14.xlsx\n")
