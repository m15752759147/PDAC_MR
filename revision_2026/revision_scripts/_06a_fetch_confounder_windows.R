suppressPackageStartupMessages({library(data.table); library(Rsamtools); library(GenomicRanges); library(IRanges)})
root <- Sys.getenv("PDAC_MR_ROOT", unset = ".")
outdir <- file.path(root, "rev1_revise")
dir.create(outdir, showWarnings = FALSE, recursive = TRUE)
wdir <- file.path(outdir, "confounder_windows")
dir.create(wdir, showWarnings = FALSE, recursive = TRUE)
options(timeout = 600)
t0 <- proc.time()[3]

er <- fread(file.path(root, "data/processed/eqtlgen_candidate_regions.tsv"))
GENES <- c("CLPTM1L", "BCAR1", "CFDP1", "FAM120A")
er <- er[gene %in% GENES]
offsets <- c(`5` = -115L, `16` = -33898L, `9` = -2762282L)

# cis windows per gene (GRCh37 from eQTL table -> GRCh38)
wins <- list()
for (gn in GENES) {
  eg <- er[gene == gn]
  chr <- as.integer(eg$chr[1])
  pmin37 <- min(eg$pos) - 200000L
  pmax37 <- max(eg$pos) + 200000L
  # convert boundaries using chromosome offset at center (approx offset constant across local region)
  off <- offsets[[as.character(chr)]]
  wins[[gn]] <- list(chr = chr, start37 = pmin37, end37 = pmax37, start38 = pmin37 + off, end38 = pmax37 + off)
  cat(sprintf("%s cis window chr%d GRCh37 %d-%d -> GRCh38 %d-%d\n", gn, chr, pmin37, pmax37, pmin37 + off, pmax37 + off))
}
saveRDS(wins, file.path(wdir, "cis_windows_meta.rds"))

phenos <- c("CURRENT_SMOKER", "EVER_SMOKER", "BMI_IRN", "F5_ALCOHOL_DEPENDENCE", "ALCOHOLACUTE10", "T2D", "K11_CHRONPANC", "K11_ACUTPANC")
cols13 <- c("chr", "pos", "ref", "alt", "rsids", "nearest_genes", "pval", "mlogp", "beta", "sebeta", "af_alt", "af_alt_cases", "af_alt_controls")

# Fetch each phenotype per gene cis window (or fetch chr5 once covering all chr5 windows, etc.)
# Group windows by chromosome to minimize tabix remote opens
chr_groups <- split(GENES, sapply(GENES, function(g) wins[[g]]$chr))
for (ph in phenos) {
  for (chr_s in names(chr_groups)) {
    chrs <- as.integer(chr_s)
    gs <- chr_groups[[chr_s]]
    s38 <- min(sapply(gs, function(g) wins[[g]]$start38))
    e38 <- max(sapply(gs, function(g) wins[[g]]$end38))
    f_out <- file.path(wdir, sprintf("%s_chr%d.rds", ph, chrs))
    if (file.exists(f_out)) { cat("cached:", f_out, "\n"); next }
    url <- sprintf("https://storage.googleapis.com/finngen-public-data-r12/summary_stats/release/finngen_R12_%s.gz", ph)
    ok <- FALSE
    for (attempt in 1:3) {
      res <- tryCatch({
        tf <- TabixFile(url)
        open(tf)
        lines <- unlist(scanTabix(tf, param = GRanges(as.character(chrs), IRanges(s38, e38))), use.names = FALSE)
        close(tf)
        if (is.null(lines) || length(lines) == 0) {
          data.table()
        } else {
          dt <- fread(text = paste(lines, collapse = "\n"), sep = "\t", header = FALSE)
          if (ncol(dt) == 13) setnames(dt, cols13) else {
            setnames(dt, paste0("V", seq_len(ncol(dt))))
          }
          dt
        }
      }, error = function(e) { cat("tabix err", ph, chr_s, conditionMessage(e), "\n"); NULL })
      if (!is.null(res)) { ok <- TRUE; break }
      Sys.sleep(2)
    }
    if (ok) {
      if (nrow(res) > 0 && "V1" %in% names(res) && ncol(res) == 13) setnames(res, cols13)
      saveRDS(res, f_out)
      cat(sprintf("Fetched %s chr%d: %d rows (%.1f min)\n", ph, chrs, nrow(res), (proc.time()[3]-t0)/60))
    } else {
      cat("FAILED fetch:", ph, chrs, "\n")
    }
  }
}

# MVP cis-window variants from local harmonised gz (GRCh38 positions)
mvp_path <- file.path(root, "data/raw/GCST90475570_MVP_pancreatic.h.tsv.gz")
mvp_out <- file.path(wdir, "mvp_all_cis_windows.rds")
if (!file.exists(mvp_out)) {
  # read positions & chromosomes only first via select to filter quickly
  mvp_hdr <- names(fread(mvp_path, nrows = 2))
  use_cols <- intersect(c("chromosome", "base_pair_location", "effect_allele", "other_allele", "odds_ratio", "standard_error", "ci_upper", "ci_lower", "p_value", "effect_allele_frequency", "rsid"), mvp_hdr)
  mv <- fread(mvp_path, select = use_cols)
  setnames(mv, c("chromosome", "base_pair_location"), c("chr", "pos38"))
  keep <- rep(FALSE, nrow(mv))
  for (gn in GENES) {
    w <- wins[[gn]]
    keep <- keep | (mv$chr == w$chr & mv$pos38 >= w$start38 & mv$pos38 <= w$end38)
  }
  mvk <- mv[keep]
  mvk[, beta := log(odds_ratio)]
  mvk[, se := ifelse(!is.na(standard_error) & standard_error > 0, standard_error, (log(ci_upper) - log(ci_lower)) / 3.92)]
  saveRDS(mvk, mvp_out)
  cat("Saved MVP cis-window variants:", nrow(mvk), "\n")
}
cat(sprintf("FETCH ALL DONE in %.2f min\n", (proc.time()[3] - t0) / 60))
