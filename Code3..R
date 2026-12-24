options(stringsAsFactors = FALSE)
suppressPackageStartupMessages({
  library(ggplot2)
  library(dplyr)
  library(tidyr)
  library(openxlsx)
  library(viridis)
})

data_root <- "C:/Users/oem/Desktop/SE_Turkiye_Climate_1981_2025"
all_dirs  <- list.dirs(data_root, full.names = TRUE, recursive = FALSE)
run_dirs  <- all_dirs[grepl("^stage04_spi_ALL_", basename(all_dirs))]

run_dir <- if (length(run_dirs) > 0) {
  sort(run_dirs)[length(run_dirs)]
} else {
  file.path(data_root, paste0("stage04_spi_ALL_", format(Sys.time(), "%Y%m%d_%H%M%S")))
}

figs_dir   <- file.path(run_dir, "figures")
tables_dir <- file.path(run_dir, "tables")
dir.create(figs_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(tables_dir, recursive = TRUE, showWarnings = FALSE)

# Excel'den veriyi yukle (yoksa bellektekini kullan)
xlsx_files <- list.files(tables_dir, pattern = "\\.xlsx$", full.names = TRUE)
if (length(xlsx_files) > 0) {
  xlsx_path      <- sort(xlsx_files)[length(xlsx_files)]
  spi_monthly_df <- openxlsx::read.xlsx(xlsx_path, sheet = "SPI_Monthly_Series")
  event_df       <- openxlsx::read.xlsx(xlsx_path, sheet = "SPI_Events_Metrics")
  trend_df       <- openxlsx::read.xlsx(xlsx_path, sheet = "SPI_Trends_Pettitt")
  if (is.numeric(spi_monthly_df$ym)) {
    spi_monthly_df$ym <- as.Date(spi_monthly_df$ym, origin = "1899-12-30")
  } else {
    spi_monthly_df$ym <- as.Date(spi_monthly_df$ym)
  }
} else if (!exists("spi_monthly_df") || !exists("event_df") || !exists("trend_df")) {
  stop("[ERROR] Stage 4 Excel or R objects not found.")
}

th <- ggplot2::theme_bw(base_size = 10.5) +
  ggplot2::theme(
    panel.grid.minor = ggplot2::element_blank(),
    strip.background = ggplot2::element_rect(fill = "#ECEFF1", color = "#455A64"),
    strip.text       = ggplot2::element_text(face = "bold"),
    plot.title       = ggplot2::element_text(face = "bold", size = 13),
    legend.position  = "bottom"
  )

# 1. SPI-3 vs SPI-12 Time Series
spi_comp_long <- spi_monthly_df %>%
  dplyr::select(province_en, ym, SPI_3, SPI_12) %>%
  tidyr::pivot_longer(cols = c(SPI_3, SPI_12), names_to = "scale", values_to = "spi")

p1 <- ggplot2::ggplot(spi_comp_long, ggplot2::aes(x = ym, y = spi, color = scale)) +
  ggplot2::geom_hline(yintercept = -1, linetype = "dashed", color = "#C0392B", linewidth = 0.5) +
  ggplot2::geom_hline(yintercept =  0, linetype = "solid",  color = "grey50",  linewidth = 0.45) +
  ggplot2::geom_hline(yintercept =  1, linetype = "dashed", color = "#1F78B4", linewidth = 0.5) +
  ggplot2::geom_line(linewidth = 0.5, alpha = 0.9) +
  ggplot2::scale_color_manual(values = c("SPI_3" = "#E67E22", "SPI_12" = "#1B2631"), name = "Timescale") +
  ggplot2::facet_wrap(~ province_en, ncol = 3) +
  ggplot2::labs(
    title    = "Short-Term (SPI-3) vs. Long-Term (SPI-12) Drought Dynamics (1981-2025)",
    subtitle = "Reference: 1981-2010 | Dashed red line: drought threshold (SPI <= -1.0)",
    x        = "Year",
    y        = "SPI Value"
  ) + th
ggplot2::ggsave(file.path(figs_dir, "Fig04_01_SPI3_vs_SPI12_Timeseries.png"), p1, width = 14, height = 9, dpi = 300)
print(p1)

# 2. Drought Frequency Heatmap
p2 <- ggplot2::ggplot(event_df, ggplot2::aes(x = factor(scale, levels = c("SPI_1", "SPI_3", "SPI_6", "SPI_12")),
                                             y = reorder(province_en, freq_pct), fill = freq_pct)) +
  ggplot2::geom_tile(color = "white", linewidth = 0.8) +
  ggplot2::geom_text(ggplot2::aes(label = sprintf("%.1f%%", freq_pct)), size = 3.4, fontface = "bold") +
  viridis::scale_fill_viridis(option = "YlOrRd", direction = 1, name = "Drought\nFreq (%)") +
  ggplot2::labs(title = "Meteorological Drought Frequency (SPI <= -1.0) Across Timescales", x = NULL, y = NULL) + th
ggplot2::ggsave(file.path(figs_dir, "Fig04_02_SPI_Drought_Frequency_Heatmap.png"), p2, width = 9.5, height = 6.5, dpi = 300)
print(p2)

# 3. Duration vs Maximum Severity (SPI-3 vs SPI-12)
p3 <- ggplot2::ggplot(event_df %>% dplyr::filter(scale %in% c("SPI_3", "SPI_12")),
                      ggplot2::aes(x = mean_dur, y = max_sev, color = scale, shape = scale)) +
  ggplot2::geom_point(size = 3.6, alpha = 0.9) +
  ggplot2::geom_text(ggplot2::aes(label = province_en), vjust = -0.8, size = 3.0, show.legend = FALSE) +
  ggplot2::scale_color_manual(values = c("SPI_3" = "#D95F02", "SPI_12" = "#1F78B4"), name = "Timescale") +
  ggplot2::labs(title = "Drought Duration vs. Maximum Severity: SPI-3 vs. SPI-12",
                x = "Mean Event Duration (months)", y = "Maximum Cumulative Severity") + th
ggplot2::ggsave(file.path(figs_dir, "Fig04_03_Duration_vs_Severity_SPI3_SPI12.png"), p3, width = 10, height = 6.5, dpi = 300)
print(p3)

# 4. Trends & Pettitt Changepoint Matrix
p4 <- ggplot2::ggplot(trend_df, ggplot2::aes(x = factor(scale, levels = c("SPI_1", "SPI_3", "SPI_6", "SPI_12")),
                                             y = province_en, fill = sen_per_decade)) +
  ggplot2::geom_tile(color = "white", linewidth = 0.8) +
  ggplot2::geom_text(ggplot2::aes(label = sprintf("%+.2f%s\n(%s)", sen_per_decade, sig_star,
                                                  ifelse(is.na(pettitt_year), "-", as.character(pettitt_year)))),
                     size = 2.9, fontface = "bold") +
  ggplot2::scale_fill_gradient2(low = "#B2182B", mid = "#F7F7F7", high = "#2166AC", midpoint = 0, name = "Sen/dec") +
  ggplot2::labs(title = "Annual SPI Sen's Slope (per decade), BH Significance (*) & Pettitt Break Year",
                x = NULL, y = NULL) + th
ggplot2::ggsave(file.path(figs_dir, "Fig04_04_SPI_Trends_Pettitt_Matrix.png"), p4, width = 10.5, height = 6.5, dpi = 300)
print(p4)

# 5. SPI-3 Classification Shares
class_df <- spi_monthly_df %>%
  dplyr::filter(spi3_class != "Missing") %>%
  dplyr::count(province_en, spi3_class) %>%
  dplyr::group_by(province_en) %>%
  dplyr::mutate(pct = 100 * n / sum(n)) %>%
  dplyr::ungroup() %>%
  dplyr::mutate(spi3_class = factor(spi3_class, levels = c(
    "Extremely dry", "Severely dry", "Moderately dry", "Near normal",
    "Moderately wet", "Very wet", "Extremely wet"
  )))

p5 <- ggplot2::ggplot(class_df, ggplot2::aes(x = reorder(province_en, pct, FUN = sum), y = pct, fill = spi3_class)) +
  ggplot2::geom_col(width = 0.72) +
  ggplot2::coord_flip() +
  ggplot2::scale_fill_manual(values = c(
    "Extremely dry" = "#7F0000", "Severely dry" = "#D7301F", "Moderately dry" = "#FC8D59",
    "Near normal" = "#F0F0F0", "Moderately wet" = "#91BFDB", "Very wet" = "#4575B4", "Extremely wet" = "#08306B"
  ), name = "SPI-3 Class") +
  ggplot2::labs(title = "SPI-3 Drought and Wetness Regime Shares (1981-2025)", x = NULL, y = "Share of Months (%)") + th
ggplot2::ggsave(file.path(figs_dir, "Fig04_05_SPI3_Classification_Shares.png"), p5, width = 10.5, height = 6.5, dpi = 300)
print(p5)

if (.Platform$OS.type == "windows") try(shell.exec(run_dir), silent = TRUE)
cat("[DONE] 5 figures saved to:", figs_dir, "\n")