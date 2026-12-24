options(stringsAsFactors = FALSE)
suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(ggplot2)
  library(viridis)
  library(openxlsx)
})

data_root <- "C:/Users/oem/Desktop/SE_Turkiye_Climate_1981_2025"
all_dirs  <- list.dirs(data_root, full.names = TRUE, recursive = FALSE)
run_dirs  <- all_dirs[grepl("^stage10_copula_FINAL_", basename(all_dirs))]

run_dir <- if (length(run_dirs) > 0) {
  sort(run_dirs)[length(run_dirs)]
} else {
  file.path(data_root, paste0("stage10_copula_FINAL_", format(Sys.time(), "%Y%m%d_%H%M%S")))
}
figs_dir   <- file.path(run_dir, "figures")
tables_dir <- file.path(run_dir, "tables")
dir.create(figs_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(tables_dir, recursive = TRUE, showWarnings = FALSE)

if (!exists("cop_df") || !exists("best_df")) {
  xlsx_files <- list.files(tables_dir, pattern = "\\.xlsx$", full.names = TRUE)
  if (length(xlsx_files) == 0) stop("[ERROR] Stage 10 Excel not found.")
  xlsx_path <- sort(xlsx_files)[length(xlsx_files)]
  cop_df    <- openxlsx::read.xlsx(xlsx_path, sheet = "All_Copula_Fits")
  best_df   <- openxlsx::read.xlsx(xlsx_path, sheet = "Best_Copula_By_Province")
}

th <- ggplot2::theme_bw(base_size = 10.5) +
  ggplot2::theme(
    panel.grid.minor = ggplot2::element_blank(),
    strip.background = ggplot2::element_rect(fill = "#ECEFF1", color = "#455A64"),
    strip.text       = ggplot2::element_text(face = "bold"),
    plot.title       = ggplot2::element_text(face = "bold", size = 13),
    legend.position  = "bottom"
  )

p1_dat <- cop_df %>% dplyr::filter(!is.na(AIC))
if (nrow(p1_dat) > 0) {
  p1 <- ggplot2::ggplot(p1_dat, ggplot2::aes(x = family, y = AIC, fill = is_best_aic)) +
    ggplot2::geom_col(width = 0.68) +
    ggplot2::scale_fill_manual(values = c("TRUE" = "#B2182B", "FALSE" = "#90A4AE"),
                               labels = c("Other", "Best AIC"), name = NULL) +
    ggplot2::facet_grid(pair ~ province_en, scales = "free_y") +
    ggplot2::labs(title = "Copula Model Selection (AIC): Gaussian vs. Clayton vs. Gumbel",
                  subtitle = "Dependence assessment only (no causality implied) | 1981-2025",
                  x = NULL, y = "AIC (lower = better fit)") +
    th + ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 25, hjust = 1, size = 8))
  ggplot2::ggsave(file.path(figs_dir, "Fig10_01_Copula_AIC_Comparison.png"), p1, width = 15, height = 7.5, dpi = 300)
  print(p1)
}

j_long <- best_df %>%
  dplyr::select(province_en, pair, emp_jprob_q90, jprob_q90) %>%
  tidyr::pivot_longer(cols = c(emp_jprob_q90, jprob_q90), names_to = "source", values_to = "prob") %>%
  dplyr::mutate(source = dplyr::case_match(source, "emp_jprob_q90" ~ "Empirical", "jprob_q90" ~ "Best Copula"))
p2 <- ggplot2::ggplot(j_long, ggplot2::aes(x = province_en, y = prob, fill = source)) +
  ggplot2::geom_col(position = "dodge", width = 0.72) +
  ggplot2::coord_flip() +
  ggplot2::scale_fill_manual(values = c("Empirical" = "#455A64", "Best Copula" = "#D95F02"), name = NULL) +
  ggplot2::facet_wrap(~ pair, ncol = 2) +
  ggplot2::labs(title = "Joint Exceedance Probability P(TX90p > Q90, Drought > Q90)",
                x = NULL, y = "Joint Exceedance Probability") + th
ggplot2::ggsave(file.path(figs_dir, "Fig10_02_Joint_Exceedance_Q90.png"), p2, width = 12, height = 6.5, dpi = 300)
print(p2)

p3 <- ggplot2::ggplot(best_df, ggplot2::aes(x = pair, y = province_en, fill = emp_kendall_tau)) +
  ggplot2::geom_tile(color = "white", linewidth = 0.8) +
  ggplot2::geom_text(ggplot2::aes(label = sprintf("%s\ntau=%.2f", family, emp_kendall_tau)), size = 3.2, fontface = "bold") +
  viridis::scale_fill_viridis(option = "YlGnBu", direction = 1, name = "Kendall\ntau") +
  ggplot2::labs(title = "Selected Best Copula Family & Empirical Kendall Dependence", x = NULL, y = NULL) + th
ggplot2::ggsave(file.path(figs_dir, "Fig10_03_Best_Copula_Kendall_Matrix.png"), p3, width = 9.5, height = 6.2, dpi = 300)
print(p3)

p4 <- ggplot2::ggplot(best_df, ggplot2::aes(x = reorder(province_en, rp_q90_yrs), y = rp_q90_yrs, fill = pair)) +
  ggplot2::geom_col(position = "dodge", width = 0.7) +
  ggplot2::coord_flip() +
  ggplot2::scale_fill_manual(values = c("TX90p_vs_SPI3_sev" = "#2166AC", "TX90p_vs_SPEI3_sev" = "#B2182B"), name = "Pair") +
  ggplot2::labs(title = "Joint Return Period for Compound Hot-Dry Tail Events (Q90)", x = NULL, y = "Return Period (years)") + th
ggplot2::ggsave(file.path(figs_dir, "Fig10_04_Joint_Return_Period_Q90.png"), p4, width = 11, height = 6.2, dpi = 300)
print(p4)

p5_dat <- cop_df %>% dplyr::filter(!is.na(gof_p))
if (nrow(p5_dat) > 0) {
  p5 <- ggplot2::ggplot(p5_dat, ggplot2::aes(x = family, y = province_en, fill = gof_p)) +
    ggplot2::geom_tile(color = "white", linewidth = 0.8) +
    ggplot2::geom_text(ggplot2::aes(label = sprintf("%.2f", gof_p)), size = 3.2, fontface = "bold") +
    ggplot2::geom_vline(xintercept = 0.05, linetype = "dashed") +
    viridis::scale_fill_viridis(option = "plasma", limits = c(0, 1), name = "GOF\np-value") +
    ggplot2::facet_wrap(~ pair, ncol = 2) +
    ggplot2::labs(title = "Goodness-of-Fit (CvM Multiplier) p-Values by Copula Family",
                  subtitle = "Higher p-values indicate adequate dependence specification",
                  x = "Copula Family", y = NULL) + th
  ggplot2::ggsave(file.path(figs_dir, "Fig10_05_Copula_GOF_Pvalues.png"), p5, width = 11.5, height = 6.2, dpi = 300)
  print(p5)
} else {
  message("[INFO] gof_p is NA for all rows; skipped Fig10_05 safely.")
}

if (.Platform$OS.type == "windows") try(shell.exec(run_dir), silent = TRUE)
cat("[DONE] Stage 10 figures checked in:", figs_dir, "\n")