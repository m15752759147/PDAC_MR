suppressPackageStartupMessages({library(data.table)})
root <- Sys.getenv("PDAC_MR_ROOT", unset = ".")
outdir <- file.path(root, "rev1_revise")
dir.create(outdir, showWarnings = FALSE, recursive = TRUE)

panel <- fread(file.path(root, "data/processed/1000G_panel.tsv"), header = FALSE, skip = 1,
               select = 1:4, col.names = c("sample", "pop", "super_pop", "gender"))
eur_idx <- which(panel$super_pop == "EUR")
stopifnot(length(eur_idx) == 503L)
cat("EUR samples:", length(eur_idx), "\n")

cache_files <- c("1000G_vcf_CLPTM1L.rds", "1000G_vcf_5p1533.rds", "1000G_vcf_BCAR1.rds",
                 "1000G_vcf_CFDP1.rds", "1000G_vcf_16q23.rds", "1000G_vcf_FAM120A.rds")
all_lines <- unique(unlist(lapply(cache_files, function(cf) readRDS(file.path(root, "data/processed", cf))), use.names = FALSE))
bimask <- grepl("^[^\t]+\t[^\t]+\t[^\t]+\t[A-Za-z]\t[A-Za-z]\t", all_lines)
bi_lines <- all_lines[bimask]
rm(all_lines)
# deduplicate by chr:pos using first two fields
pos_key <- sub("^([^\t]+\t[^\t]+)\t.*$", "\\1", bi_lines)
keep <- !duplicated(pos_key)
bi_lines <- bi_lines[keep]
rm(pos_key, keep)
tmp_vcf <- file.path(outdir, "tmp_eur_biallelic.tsv")
writeLines(bi_lines, tmp_vcf)
rm(bi_lines); gc(verbose = FALSE)

sel_cols <- c(1L, 2L, 4L, 5L, 9L + eur_idx)
Gdt <- fread(tmp_vcf, sep = "\t", header = FALSE, select = sel_cols,
             col.names = c("chr", "pos37", "ref", "alt", paste0("s", eur_idx)))
unlink(tmp_vcf)
# verify chr values
cat("Gdt dim:", nrow(Gdt), ncol(Gdt), "chr values:", paste(unique(Gdt$chr), collapse = ","), "\n")
M_str <- as.matrix(Gdt[, -(1:4), with = FALSE])
v1 <- as.integer(substr(M_str, 1, 1))
v2 <- as.integer(substr(M_str, 3, 3))
gmat <- matrix(v1 + v2, nrow = nrow(M_str), ncol = ncol(M_str))
stopifnot((gmat[1, 1] == (as.integer(substr(M_str[1, 1], 1, 1)) + as.integer(substr(M_str[1, 1], 3, 3)))))
ld_key <- paste0(Gdt$chr, ":", Gdt$pos37)
stopifnot(!anyNA(gmat), !anyDuplicated(ld_key))
# center columns by row (each SNP centered across 503 individuals)
rc_mean <- rowMeans(gmat)
gcenter <- gmat - rc_mean
rm(gmat)
af <- rc_mean / 2
maf <- pmin(af, 1 - af)
rownames(gcenter) <- ld_key
cat("genotype matrix:", nrow(gcenter), "x", ncol(gcenter), "min/max MAF:", range(maf), "\n")
saveRDS(list(mat = gcenter, meta = Gdt[, .(chr, pos37, ref, alt)], maf = maf), file.path(outdir, "eur_ld_matrix_store.rds"))

# Precompute LD for fast query: cor(x, all rows on same chr)
get_ld_with <- function(idx, chrom) {
  rows <- which(meta_chr == chrom)
  x <- gcenter[idx, ]
  R <- cor(t(gcenter[rows, , drop = FALSE]), x)  # matrix rows x 1
  as.numeric(R[, 1])
}
meta_chr <- Gdt$chr
rownames(gcenter) <- ld_key

meta <- fread(file.path(root, "results/tables/07_eqtl_meta.tsv"), select = c("gene", "snp", "chr", "pos", "ea", "nea"))
meta <- unique(meta, by = "snp")
targets <- data.table(
  label = c("CLPTM1L_lead", "BCAR1_lead", "CFDP1_lead", "FAM120A_lead", "anchor_5p1533_rs401681", "anchor_5p1533_rs2736098", "anchor_16q23_CTRB2"),
  rsid = c("rs13170453", "rs28595463", "rs7201989", "rs564", "rs401681", "rs2736098", "rs72802365")
)
targets <- merge(targets, meta[, .(snp, chr, pos37 = pos, ea, nea)], by.x = "rsid", by.y = "snp", all.x = TRUE)

lead_info <- list(); proxy_rows <- list()
for (i in seq_len(nrow(targets))) {
  rs <- targets$rsid[i]
  ldkey <- paste0(targets$chr[i], ":", targets$pos37[i])
  idx <- match(ldkey, ld_key)
  if (is.na(idx)) { cat("Missing key:", ldkey, "\n"); next }
  r_vec <- get_ld_with(idx, targets$chr[i])
  sub_meta <- Gdt[meta_chr == targets$chr[i], .(chr, pos37, ref, alt)]
  sub_maf <- maf[meta_chr == targets$chr[i]]
  maf_i <- maf[idx]
  cat(sprintf("%s %s: %s ref=%s alt=%s eQTL_ea=%s MAF_EUR=%.4f\n", targets$label[i], rs, ldkey, Gdt$ref[idx], Gdt$alt[idx], targets$ea[i], maf_i))
  lead_info[[length(lead_info) + 1]] <- data.table(label = targets$label[i], rsid = rs, ld_key = ldkey, chr = targets$chr[i], pos37 = targets$pos37[i], ref = Gdt$ref[idx], alt = Gdt$alt[idx], ea_eqtl = targets$ea[i], maf_eur = maf_i)
  sel <- which(r_vec^2 > 0.8 & sub_maf >= 0.01)
  for (j in sel) {
    subrow <- sub_meta[j]
    pkey <- paste0(subrow$chr, ":", subrow$pos37)
    proxy_rows[[length(proxy_rows) + 1]] <- data.table(
      target_label = targets$label[i], target_rs = rs, target_ld_key = ldkey,
      proxy_ld_key = pkey, proxy_chr = subrow$chr, proxy_pos37 = subrow$pos37,
      proxy_ref = subrow$ref, proxy_alt = subrow$alt,
      proxy_maf_eur = sub_maf[j], signed_r = r_vec[j], r2_with_lead = r_vec[j]^2,
      is_self = (j == idx)
    )
  }
}
lead_dt <- rbindlist(lead_info)
prox_dt <- rbindlist(proxy_rows)
# Map rsIDs to proxy positions using snp_pos38/eqtlgen 11_cis or eQTLGen region files if possible (only for extra info)
fwrite(lead_dt, file.path(outdir, "lead_snp_ld_info.tsv"), sep = "\t")
fwrite(prox_dt, file.path(outdir, "lead_r2_0.8_proxies.tsv"), sep = "\t")
cat("\nProxy summary (r2 > 0.8, MAF>=0.01):\n")
print(prox_dt[, .(n_prox_total = .N, span_bp = max(proxy_pos37) - min(proxy_pos37)), by = .(target_label, target_rs)], row.names = FALSE)
cat("Unique proxy positions across 4 lead SNPs (r2>0.8):", uniqueN(prox_dt$proxy_ld_key), "\n")

# Strict instrument counts from previous step 11
hi <- fread(file.path(root, "results/tables/11_harmonised_instruments.tsv"))
cat("\nExisting harmonised instrument counts by clumping, gene, cohort:\n")
print(hi[, .N, by = .(clumping, gene, cohort)][order(clumping, gene, cohort)], row.names = FALSE)

meta14714 <- fread(file.path(root, "results/tables/07_eqtl_meta.tsv"),
                   select = c("gene", "snp", "chr", "pos", "ea", "nea", "exp_beta", "exp_se", "exp_p", "b_fg", "se_fg", "p_fg", "b_MVP", "se_MVP", "p_MVP", "b_meta", "se_meta", "p_meta", "q_meta", "b_re", "se_re", "p_re", "q_re", "I2"))
meta14714[, p_meta_calc := 2 * pnorm(-abs(b_meta / se_meta))]
meta14714[, p_re_calc := 2 * pnorm(-abs(b_re / se_re))]
snp_counts <- meta14714[, .(n_genes = uniqueN(gene), genes = paste(sort(unique(gene)), collapse = ";")), by = snp]
cat("\n07_eqtl_meta total rows:", nrow(meta14714), "distinct genes:", uniqueN(meta14714$gene), "distinct SNPs:", uniqueN(meta14714$snp), "\n")
cat("SNPs appearing for >1 gene:", sum(snp_counts$n_genes > 1), "max genes per SNP:", max(snp_counts$n_genes), "\n")
top4_snps <- meta14714[q_meta < 0.05, snp]
cat("Top FDR SNPs sharing across gene units:\n")
print(snp_counts[snp %in% top4_snps], row.names = FALSE)

snp_level <- meta14714[order(p_meta)][!duplicated(snp)]
snp_level[, q_meta_snp_bh := p.adjust(p_meta, method = "BH")]
snp_level[, q_re_snp_bh := p.adjust(p_re, method = "BH")]
gene_level <- meta14714[order(p_meta)][!duplicated(gene)]
gene_level[, q_meta_gene_bh := p.adjust(p_meta, method = "BH")]
gene_level[, q_re_gene_bh := p.adjust(p_re, method = "BH")]
cat("\nUnit counts: gene-SNP =", nrow(meta14714), "unique SNP =", nrow(snp_level), "unique gene =", nrow(gene_level), "\n")
cat("Unique-SNP BH FDR<0.05: FE", sum(snp_level$q_meta_snp_bh < 0.05), "RE", sum(snp_level$q_re_snp_bh < 0.05), "\n")
cat("Unique-gene BH FDR<0.05: FE", sum(gene_level$q_meta_gene_bh < 0.05), "RE", sum(gene_level$q_re_gene_bh < 0.05), "\n")
print(snp_level[order(p_meta)][1:10, .(gene, snp, b_meta, se_meta, p_meta, q_meta_snp_bh, q_re_snp_bh)], row.names = FALSE)
fwrite(meta14714, file.path(outdir, "meta_with_snp_bh.tsv"), sep = "\t")
fwrite(snp_level, file.path(outdir, "meta_snp_level_dedup.tsv"), sep = "\t")
