suppressPackageStartupMessages({
  library(data.table); library(ggplot2); library(patchwork); library(survival)
})
root <- Sys.getenv("PDAC_MR_ROOT", unset = ".")
DIR_RAW <- file.path(root, "data/raw")
DIR_TAB <- file.path(root, "results/tables")
rev <- file.path(root, "rev1_revise")
dir.create(rev, showWarnings = FALSE, recursive = TRUE)
outsub <- file.path(root, "rev1_revise", "figures")
dir.create(outsub, showWarnings = FALSE, recursive = TRUE)

save_fig <- function(plot, name, w_cm, h_cm) {
  tif_path <- file.path(outsub, paste0(name, ".tif"))
  pdf_path <- file.path(outsub, paste0(name, ".pdf"))
  tiff(tif_path, width = w_cm, height = h_cm, units = "cm", res = 300, compression = "lzw", type = "cairo")
  print(plot)
  dev.off()
  ggsave(pdf_path, plot, width = w_cm, height = h_cm, units = "cm", device = grDevices::cairo_pdf)
  ggsave(file.path(rev, paste0("_preview_", name, ".png")), plot, width = w_cm, height = h_cm, units = "cm", dpi = 150)
}

# Figure 1 is produced by the baseline pipeline (see figures/Figure1_discovery_coloc.pdf in the repository).

# Figure 2: corrected full-cis LD clumping multi-IV MR
mr <- fread(file.path(rev, "revised_multiIV_MR_results.tsv"))
harm <- fread(file.path(rev, "revised_harmonised_instruments_all.tsv"))
subm <- copy(mr[cohort %in% c("FinnGen", "MVP")])
for (i in which(subm$k == 1)) {
  gn <- subm$gene[i]; cl <- subm$clumping[i]; co <- subm$cohort[i]
  h <- harm[gene == gn & clumping == cl & cohort == co][1]
  b <- h$out_beta_aligned / h$beta_exp
  se <- h$out_se / abs(h$beta_exp)
  subm$ivw_fe_b[i] <- b; subm$ivw_fe_se[i] <- se; subm$ivw_fe_p[i] <- 2 * pnorm(-abs(b / se))
  subm$ivw_re_b[i] <- b; subm$ivw_re_se[i] <- se; subm$ivw_re_p[i] <- 2 * pnorm(-abs(b / se))
}
long_list <- list()
for (i in seq_len(nrow(subm))) {
  r <- subm[i]
  add <- function(meth, b, se, p) {
    if (!is.null(b) && !is.na(b) && !is.na(se) && se > 0) {
      data.table(gene = r$gene, cohort = r$cohort, clumping = r$clumping, method = meth,
                 est = b, lo = b - 1.96 * se, hi = b + 1.96 * se, k = r$k, I2 = r$I2, p = p)
    } else NULL
  }
  long_list[[length(long_list) + 1]] <- rbind(
    add("IVW (fixed)", r$ivw_fe_b, r$ivw_fe_se, r$ivw_fe_p),
    add("IVW (DL random)", r$ivw_re_b, r$ivw_re_se, r$ivw_re_p),
    add("MR-Egger", r$egger_b, r$egger_se, r$egger_p),
    add("Weighted median", r$wmed_b, r$wmed_se, r$wmed_p),
    fill = TRUE
  )
}
ld <- rbindlist(long_list)
lv_panels <- c("CLPTM1L\nFinnGen", "CLPTM1L\nMVP", "BCAR1\nFinnGen", "BCAR1\nMVP",
               "CFDP1\nFinnGen", "CFDP1\nMVP", "FAM120A\nFinnGen", "FAM120A\nMVP")
ld[, panel := factor(paste0(gene, "\n", cohort), levels = lv_panels)]
ld[, method := factor(method, levels = c("Weighted median", "MR-Egger", "IVW (DL random)", "IVW (fixed)"))]
ld[, clumping := factor(clumping, levels = c("strict_gwas", "exploratory_relaxed"), labels = c("Strict (P < 5e-8)", "Exploratory (P < 1e-5)"))]

p2 <- ggplot(ld, aes(x = est, y = method, color = clumping, shape = clumping)) +
  geom_vline(xintercept = 0, linetype = 2, color = "grey45", linewidth = 0.45) +
  geom_errorbar(aes(xmin = lo, xmax = hi), orientation = "y", width = 0.16, linewidth = 0.55, position = position_dodge(width = 0.55)) +
  geom_point(size = 2.0, position = position_dodge(width = 0.55)) +
  scale_color_manual(values = c("Strict (P < 5e-8)" = "#0072B2", "Exploratory (P < 1e-5)" = "#D55E00")) +
  scale_shape_manual(values = c("Strict (P < 5e-8)" = 16, "Exploratory (P < 1e-5)" = 17)) +
  facet_wrap(~ panel, ncol = 2, scales = "free_x") +
  theme_bw(base_size = 10) +
  theme(legend.position = "bottom", legend.title = element_blank(), legend.text = element_text(size = 9),
        strip.text = element_text(face = "bold", size = 9.5), axis.text.y = element_text(size = 8.5),
        panel.grid.minor = element_blank(), plot.title = element_text(face = "bold", size = 11)) +
  labs(x = "MR log-OR per SD expression (95% CI)", y = NULL,
       title = "Multi-instrument cis-eQTL MR under strict and exploratory full-cis LD clumping")
save_fig(p2, "Fig2", 17.5, 16.5)

# Figure 3: TCGA CLPTM1L (updated supplement cross-reference)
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
  labs(x = NULL, y = "CLPTM1L expression (log2)", title = "A. Tumour vs normal expression")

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
        plot.subtitle = element_text(size = 7.6), plot.title.position = "plot") +
  guides(color = guide_legend(title = NULL, nrow = 1)) +
  labs(x = "Spearman rho (CLPTM1L vs ssGSEA score)", y = NULL,
       title = "B. Immune / stromal correlations",
       subtitle = sprintf("Unadjusted Spearman (n = %d; purity-adjusted in Suppl. Table S7)", ic$n[1]))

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
        plot.title.position = "plot", axis.title.x = element_blank(), axis.text.x = element_blank()) +
  labs(x = NULL, y = "Overall survival probability",
       title = "C. Overall survival by CLPTM1L expression (median split)",
       subtitle = sprintf("Group HR (High vs Low) = %.3f (95%% CI %.3f-%.3f); log-rank P = %.3f", g_hr, g_lo, g_hi, lr_p), color = "CLPTM1L")
pC2 <- ggplot(rdf, aes(x = time, y = strata, label = n_risk)) +
  geom_text(size = 2.9) +
  scale_x_continuous(breaks = tick_x, limits = x_lim_km, labels = scales::comma(tick_x, accuracy = 1), expand = expansion(mult = c(0.045, 0.045))) +
  scale_y_discrete(limits = c("Low", "High")) +
  theme_bw(base_size = 8.5) +
  theme(panel.grid = element_blank(), axis.text.x = element_text(size = 8, color = "black", margin = margin(t = 1)),
        axis.ticks.x = element_line(color = "grey40", linewidth = 0.3), axis.ticks.length.x = unit(1.2, "mm"),
        axis.title.x = element_text(size = 8.5, margin = margin(t = 1)),
        plot.title = element_text(size = 8, face = "bold", hjust = 0, margin = margin(b = 1))) +
  labs(x = "Follow-up time (days)", y = NULL, title = "Number at risk (time points in days)")
pC <- (pC1 / pC2) + plot_layout(heights = c(3.4, 1), axis_titles = "collect")
fig3 <- ((pA | pB) + plot_layout(widths = c(0.37, 0.63))) / pC + plot_layout(heights = c(1.12, 1))
save_fig(fig3, "Fig3", 17.4, 16.5)

# Figure 4: Symmetric locus attribution with bootstrap CIs
cb <- fread(file.path(rev, "revised_conditional_MR_bootstrap.tsv"))
get_cond_rows <- function(gene_name, snp_id, co, cond_map) {
  rows_l <- list()
  for (k in seq_along(cond_map)) {
    label <- names(cond_map)[k]
    code <- cond_map[[k]]
    sub <- cb[gene == gene_name & snp == snp_id & cohort == co]
    if (code == "UNCOND") {
      sub <- sub[1]
      be <- sub$beta_exp_used
      b <- sub$beta_gwas_uncond / be
      se <- sub$se_gwas_uncond / abs(be)
      pv <- 2 * pnorm(-abs(b / se))
      rows_l[[k]] <- data.table(label = label, est = b, lo = b - 1.96 * se, hi = b + 1.96 * se, se = se, p = pv, cohort = co)
    } else {
      sub <- sub[conditioning == code][1]
      b <- sub$beta_MR; se <- sub$se_MR_cond_boot_first
      pv <- sub$p_MR_cond_boot_first
      rows_l[[k]] <- data.table(label = label, est = b, lo = b - 1.96 * se, hi = b + 1.96 * se, se = se, p = pv, cohort = co)
    }
  }
  rbindlist(rows_l)
}

map5 <- c(
  "Unconditional" = "UNCOND",
  "On rs2736098 (r2 = 0.053)" = "GWAS_on_rs2736098",
  "On rs401681 (r2 = 0.279)" = "GWAS_on_rs401681",
  "On rs401681 + rs2736098" = "GWAS_on_rs401681+rs2736098"
)
d5 <- rbind(get_cond_rows("CLPTM1L", "rs13170453", "FinnGen", map5),
            get_cond_rows("CLPTM1L", "rs13170453", "MVP", map5))
d5[, label := factor(label, levels = rev(names(map5)))]

p4A <- ggplot(d5, aes(x = est, y = label, color = cohort, shape = cohort)) +
  geom_vline(xintercept = 0, linetype = 2, color = "grey45") +
  geom_errorbar(aes(xmin = lo, xmax = hi), orientation = "y", width = 0.15, linewidth = 0.65, position = position_dodge(width = 0.42)) +
  geom_point(size = 2.4, position = position_dodge(width = 0.42)) +
  scale_color_manual(values = c(FinnGen = "#0072B2", MVP = "#D55E00")) +
  theme_bw(base_size = 9.5) +
  theme(legend.position = "top", legend.title = element_blank(), legend.margin = margin(0, 0, 0, 0),
        plot.title = element_text(face = "bold", size = 9.6), plot.subtitle = element_text(size = 8),
        axis.text.y = element_text(size = 8.2), axis.title.x = element_text(size = 9)) +
  labs(x = "MR log-OR (95% CI)", y = NULL,
       title = "A. 5p15.33: CLPTM1L rs13170453", subtitle = "50,000-draw local-LD MVN bootstrap")

d16 <- rbind(get_cond_rows("BCAR1", "rs28595463", "FinnGen", c("BCAR1: unconditional" = "UNCOND", "BCAR1: on rs72802365" = "GWAS_on_rs72802365")),
             get_cond_rows("BCAR1", "rs28595463", "MVP", c("BCAR1: unconditional" = "UNCOND", "BCAR1: on rs72802365" = "GWAS_on_rs72802365")),
             get_cond_rows("CFDP1", "rs7201989", "FinnGen", c("CFDP1: unconditional" = "UNCOND", "CFDP1: on rs72802365" = "GWAS_on_rs72802365")),
             get_cond_rows("CFDP1", "rs7201989", "MVP", c("CFDP1: unconditional" = "UNCOND", "CFDP1: on rs72802365" = "GWAS_on_rs72802365")))
lv16 <- c("CFDP1: on rs72802365", "CFDP1: unconditional", "BCAR1: on rs72802365", "BCAR1: unconditional")
d16[, label := factor(label, levels = lv16)]

p4B <- ggplot(d16, aes(x = est, y = label, color = cohort, shape = cohort)) +
  geom_vline(xintercept = 0, linetype = 2, color = "grey45") +
  geom_errorbar(aes(xmin = lo, xmax = hi), orientation = "y", width = 0.15, linewidth = 0.65, position = position_dodge(width = 0.42)) +
  geom_point(size = 2.4, position = position_dodge(width = 0.42)) +
  scale_color_manual(values = c(FinnGen = "#0072B2", MVP = "#D55E00")) +
  theme_bw(base_size = 9.5) +
  theme(legend.position = "top", legend.title = element_blank(), legend.margin = margin(0, 0, 0, 0),
        plot.title = element_text(face = "bold", size = 9.6), plot.subtitle = element_text(size = 8),
        axis.text.y = element_text(size = 8.2), axis.title.x = element_text(size = 9)) +
  labs(x = "MR log-OR (95% CI)", y = NULL,
       title = "B. 16q23.1: BCAR1 / CFDP1", subtitle = "Anchor: CTRB2-region rs72802365")

ld_df <- data.table(
  pair = c("rs13170453-rs401681", "rs13170453-rs2736098", "rs28595463-rs72802365", "rs7201989-rs72802365"),
  r2 = c(0.2791699, 0.0530500, 0.7750566, 0.2060542)
)
ld_df[, pair := factor(pair, levels = rev(pair))]
p4C <- ggplot(ld_df, aes(x = pair, y = r2)) +
  geom_col(fill = "#4C78A8", width = 0.62) +
  geom_text(aes(label = sprintf("%.3f", r2)), hjust = -0.15, size = 3.0) +
  scale_y_continuous(limits = c(0, 0.92), expand = expansion(mult = c(0, 0))) +
  coord_flip() +
  theme_bw(base_size = 9.5) +
  theme(plot.title = element_text(face = "bold", size = 9.8), axis.text.y = element_text(size = 8.2),
        panel.grid.minor = element_blank()) +
  labs(x = NULL, y = "1000G EUR LD r2", title = "C. Lead-anchor linkage disequilibrium (r2)")

fig4 <- (p4A | p4B) / p4C + plot_layout(heights = c(1.5, 1)) +
  plot_annotation(title = "Symmetric locus attribution with local-LD parametric bootstrap uncertainty")
save_fig(fig4, "Fig4", 18.0, 13.5)

# Supplementary Figure S1: Power summary
pw <- fread(file.path(rev, "power_calculations.tsv"))
pw1 <- pw[method_se == "first_order" & context %in% c("lead_single_Wald_meta", "strict_IVW")]
pwL <- pw1[context == "lead_single_Wald_meta"]
pwS <- pw1[context == "strict_IVW"]
plot_pw <- rbind(
  pwL[, .(gene, grp = "Meta lead", alpha_label, power_OR_1.2, min_detectable_OR_80pct)],
  pwS[, .(gene, grp = paste0("Strict IVW (", cohort, ")"), alpha_label, power_OR_1.2, min_detectable_OR_80pct)]
)
plot_pw[, grp := factor(grp, levels = unique(grp))]
plot_pw[, gene := factor(gene, levels = c("CLPTM1L", "BCAR1", "CFDP1", "FAM120A"))]
plA <- ggplot(plot_pw[alpha_label == "nominal"], aes(x = gene, y = power_OR_1.2, fill = grp)) +
  geom_col(position = position_dodge(width = 0.78), width = 0.7) +
  geom_hline(yintercept = 0.8, linetype = 2, color = "grey30") +
  theme_bw(base_size = 9.5) +
  theme(legend.position = "bottom", legend.title = element_blank(), legend.text = element_text(size = 8),
        axis.text.x = element_text(angle = 20, hjust = 1), plot.title = element_text(face = "bold", size = 10)) +
  guides(fill = guide_legend(nrow = 1)) +
  scale_fill_brewer(palette = "Set2") +
  ylim(0, 1.05) +
  labs(x = NULL, y = "Power at OR = 1.2 (nominal alpha = 0.05)", title = "A. Power at OR = 1.2")

pwL2 <- copy(pwL)[, grp := "Meta lead (Wald)"]
pwS2 <- copy(pwS)[, grp := "Strict IVW (unpooled)"]
md_plot <- rbind(
  pwL2[, .(gene, grp, alpha_label, md = pmin(min_detectable_OR_80pct, 100))],
  pwS2[, .(gene, grp, alpha_label, md = pmin(min_detectable_OR_80pct, 100))]
)
md_plot[, gene := factor(gene, levels = c("CLPTM1L", "BCAR1", "CFDP1", "FAM120A"))]
plB <- ggplot(md_plot, aes(x = gene, y = md, fill = alpha_label)) +
  geom_col(position = position_dodge(width = 0.7), width = 0.62) +
  scale_y_log10(breaks = c(1, 2, 5, 10, 100)) +
  geom_hline(yintercept = 1, linetype = 3, color = "grey40") +
  facet_wrap(~ grp) +
  theme_bw(base_size = 9.5) +
  theme(legend.position = "bottom", legend.title = element_blank(), legend.text = element_text(size = 8),
        axis.text.x = element_text(angle = 25, hjust = 1), plot.title = element_text(face = "bold", size = 10)) +
  guides(fill = guide_legend(nrow = 1)) +
  scale_fill_manual(values = c(nominal = "#0072B2", bonferroni_m14714 = "#D55E00"),
                    labels = c(nominal = "Nominal alpha = 0.05", bonferroni_m14714 = "Bonferroni alpha = 3.40e-6")) +
  labs(x = NULL, y = "Min. detectable OR (log scale, cap 100)", title = "B. Minimum OR for 80% power")
figS1 <- (plA | plB) + plot_layout(widths = c(1, 1.25))
save_fig(figS1, "FigS1_Power", 19.0, 9.5)

cat("ALL FIGURES GENERATED OK\n")
