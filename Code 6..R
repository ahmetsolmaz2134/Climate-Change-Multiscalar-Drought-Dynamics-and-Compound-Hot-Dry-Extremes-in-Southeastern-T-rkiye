# ==============================================================================
# Stage07_Heat_Extremes_FINAL_Pipeline.R
# 9 Provinces of SE Turkiye (1981-2025, Ref: 1981-2010)
# Daily T2M_MAX Extremes: TX90p, TXx, TXn, WSDI, HWD
# Annual MK, Sen's Slope (C/decade), Pettitt Changepoint & BH Correction
# Creates a brand-new timestamped folder, exports Excel + 5 English 300-DPI PNGs
# ==============================================================================

options(stringsAsFactors = FALSE)

pkgs <- c("nasapower", "dplyr", "tidyr", "lubridate", "openxlsx",
          "ggplot2", "trend", "viridis")
for (p in pkgs) {
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p, dependencies = TRUE)
  suppressPackageStartupMessages(library(p, character.only = TRUE))
}

# 1. Root & BRAND-NEW Stage 7 output folder
data_root  <- "C:/Users/oem/Desktop/SE_Turkiye_Climate_1981_2025"
raw_dir    <- file.path(data_root, "data_raw_daily")
dir.create(raw_dir, recursive = TRUE, showWarnings = FALSE)

run_tag    <- format(Sys.time(), "%Y%m%d_%H%M%S")
run_dir    <- file.path(data_root, paste0("stage07_heat_extremes_FINAL_", run_tag))
figs_dir   <- file.path(run_dir, "figures")
tables_dir <- file.path(run_dir, "tables")
dir.create(figs_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(tables_dir, recursive = TRUE, showWarnings = FALSE)

cat("[NEW STAGE 7 FOLDER]:", run_dir, "\n"); flush.console()

# 2. 9 Provinces (ASCII-safe IDs & English labels)
provinces <- data.frame(
  province_id = c("DIYARBAKIR", "BATMAN", "SIIRT", "MARDIN", "SIRNAK",
                  "GAZIANTEP", "SANLIURFA", "KILIS", "ADIYAMAN"),
  province_en = c("Diyarbakir", "Batman", "Siirt", "Mardin", "Sirnak",
                  "Gaziantep", "Sanliurfa", "Kilis", "Adiyaman"),
  lat = c(37.9144, 37.8812, 37.9333, 37.3131, 37.5164,
          37.0662, 37.1591, 36.7184, 37.7648),
  lon = c(40.2306, 41.1351, 41.9500, 40.7436, 42.4611,
          37.3833, 38.7969, 37.1212, 38.2786),
  stringsAsFactors = FALSE
)

exp_dates <- seq.Date(as.Date("1981-01-01"), as.Date("2025-12-31"), by = "day")

# Helper: circular DOY window (+/- 2 days = 5-day window) reference P90
calc_doy_p90 <- function(dates_vec, vals_vec, ref_start = 1981L, ref_end = 2010L, win = 2L) {
  yr  <- lubridate::year(dates_vec)
  doy <- lubridate::yday(dates_vec)
  doy <- ifelse(doy == 366L, 365L, doy)
  
  ref_mask <- (yr >= ref_start) & (yr <= ref_end) & !is.na(vals_vec)
  ref_doy  <- doy[ref_mask]
  ref_val  <- vals_vec[ref_mask]
  
  p90_by_doy <- numeric(365)
  for (d in 1:365) {
    diffs <- abs(d - ref_doy)
    circ_diffs <- pmin(diffs, 365 - diffs)
    idx <- which(circ_diffs <= win)
    p90_by_doy[d] <- if (length(idx) > 0) as.numeric(stats::quantile(ref_val[idx], probs = 0.90, na.rm = TRUE)) else NA_real_
  }
  p90_by_doy[doy]
}

# Helper: spell duration metrics (WSDI: >= 6 days above P90; HWD: total & max days >= 35 C)
calc_spell_days <- function(flag_vec, min_run = 6L, mode = c("wsdi_total", "hwd_total", "hwd_max")) {
  mode <- match.arg(mode)
  x <- !is.na(flag_vec) & flag_vec
  if (!any(x)) return(0L)
  r <- rle(x)
  runs <- r$lengths[r$values & r$lengths >= min_run]
  if (length(runs) == 0) return(0L)
  if (mode == "hwd_max") as.integer(max(runs)) else as.integer(sum(runs))
}

# Helper: MK, Sen's slope (per decade) & Pettitt
run_mk_sen_pettitt <- function(x, yr) {
  ok <- !is.na(x) & !is.na(yr)
  x  <- as.numeric(x[ok]); yr <- as.integer(yr[ok])
  if (length(x) < 10 || stats::sd(x) == 0) {
    return(data.frame(mk_tau = NA_real_, mk_p = NA_real_, sen_per_decade = NA_real_,
                      pettitt_year = NA_integer_, pettitt_p = NA_real_))
  }
  mk  <- trend::mk.test(x)
  sen <- as.numeric(trend::sens.slope(x)$estimates) * 10
  pet <- tryCatch(trend::pettitt.test(x), error = function(e) NULL)
  idx <- if (!is.null(pet) && length(pet$estimate) >= 1) as.integer(pet$estimate[1]) else NA_integer_
  has <- !is.na(idx) && idx >= 1 && idx <= length(yr)
  
  data.frame(
    mk_tau         = round(as.numeric(mk$estimates["tau"]), 3),
    mk_p           = round(as.numeric(mk$p.value), 4),
    sen_per_decade = round(sen, 3),
    pettitt_year   = if (has) yr[idx] else NA_integer_,
    pettitt_p      = if (!is.null(pet)) round(as.numeric(pet$p.value), 4) else NA_real_
  )
}

monthly_all <- list()
annual_all  <- list()
trend_rows  <- list()

for (i in seq_len(nrow(provinces))) {
  p_id     <- provinces$province_id[i]
  p_en     <- provinces$province_en[i]
  raw_file <- file.path(raw_dir, paste0("raw_", p_id, "_1981_2025.rds"))
  
  if (file.exists(raw_file)) {
    cat(sprintf("(%d/9) Cached T2M_MAX: %s\n", i, p_en)); flush.console()
    raw_df <- readRDS(raw_file)
  } else {
    cat(sprintf("(%d/9) Downloading T2M_MAX: %s\n", i, p_en)); flush.console()
    raw_df <- nasapower::get_power(
      community = "AG",
      lonlat    = c(provinces$lon[i], provinces$lat[i]),
      pars      = "T2M_MAX",
      dates     = c("1981-01-01", "2025-12-31"),
      temporal  = "daily"
    )
    saveRDS(raw_df, raw_file)
    Sys.sleep(2)
  }
  
  raw_df$date <- if ("YYYYMMDD" %in% names(raw_df)) as.Date(raw_df$YYYYMMDD) else as.Date(raw_df$date)
  df_d <- tibble::tibble(date = exp_dates) %>%
    dplyr::left_join(
      raw_df %>% dplyr::arrange(date) %>% dplyr::distinct(date, .keep_all = TRUE) %>% dplyr::select(date, T2M_MAX),
      by = "date"
    ) %>%
    dplyr::mutate(
      T2M_MAX     = ifelse(is.na(T2M_MAX) | T2M_MAX <= -99, NA_real_, as.numeric(T2M_MAX)),
      year        = lubridate::year(date),
      month       = lubridate::month(date),
      province_en = p_en,
      p90_doy     = calc_doy_p90(date, T2M_MAX, ref_start = 1981L, ref_end = 2010L, win = 2L),
      ex_tx90p    = !is.na(T2M_MAX) & !is.na(p90_doy) & (T2M_MAX > p90_doy),
      ex_hwd35    = !is.na(T2M_MAX) & (T2M_MAX >= 35.0)
    )
  
  # Monthly TXx and TXn
  df_m <- df_d %>%
    dplyr::group_by(province_en, year, month) %>%
    dplyr::summarise(
      TXx       = ifelse(all(is.na(T2M_MAX)), NA_real_, max(T2M_MAX, na.rm = TRUE)),
      TXn       = ifelse(all(is.na(T2M_MAX)), NA_real_, min(T2M_MAX, na.rm = TRUE)),
      tx90p_pct = round(100 * mean(ex_tx90p, na.rm = TRUE), 2),
      days_ge35 = sum(ex_hwd35, na.rm = TRUE),
      .groups   = "drop"
    ) %>%
    dplyr::mutate(ym = as.Date(sprintf("%04d-%02d-01", year, month)))
  monthly_all[[p_en]] <- df_m
  
  # Annual indices: TX90p, TXx, TXn, WSDI (>=6d > P90), HWD_total & HWD_max (>=3d >= 35C)
  df_y <- df_d %>%
    dplyr::group_by(province_en, year) %>%
    dplyr::summarise(
      TX90p     = round(100 * mean(ex_tx90p, na.rm = TRUE), 2),
      TXx       = ifelse(all(is.na(T2M_MAX)), NA_real_, max(T2M_MAX, na.rm = TRUE)),
      TXn       = ifelse(all(is.na(T2M_MAX)), NA_real_, min(T2M_MAX, na.rm = TRUE)),
      WSDI      = calc_spell_days(ex_tx90p, min_run = 6L, mode = "wsdi_total"),
      HWD_total = calc_spell_days(ex_hwd35, min_run = 3L, mode = "hwd_total"),
      HWD_max   = calc_spell_days(ex_hwd35, min_run = 3L, mode = "hwd_max"),
      .groups   = "drop"
    )
  annual_all[[p_en]] <- df_y
  
  for (idx_nm in c("TX90p", "TXx", "TXn", "WSDI", "HWD_total", "HWD_max")) {
    tr <- run_mk_sen_pettitt(df_y[[idx_nm]], df_y$year)
    tr$province_en <- p_en
    tr$index       <- idx_nm
    trend_rows[[length(trend_rows) + 1]] <- tr
  }
}

monthly_df <- dplyr::bind_rows(monthly_all)
annual_df  <- dplyr::bind_rows(annual_all)
trend_df   <- dplyr::bind_rows(trend_rows) %>%
  dplyr::group_by(index) %>%
  dplyr::mutate(
    mk_p_bh      = round(p.adjust(mk_p, method = "BH"), 4),
    pettitt_p_bh = round(p.adjust(pettitt_p, method = "BH"), 4),
    sig_star     = ifelse(!is.na(mk_p_bh) & mk_p_bh < 0.05, "*", "")
  ) %>%
  dplyr::ungroup() %>%
  dplyr::select(province_en, index, everything())

summary_df <- annual_df %>%
  dplyr::group_by(province_en) %>%
  dplyr::summarise(
    mean_TX90p     = round(mean(TX90p, na.rm = TRUE), 2),
    max_TXx        = round(max(TXx, na.rm = TRUE), 2),
    min_TXn        = round(min(TXn, na.rm = TRUE), 2),
    mean_WSDI      = round(mean(WSDI, na.rm = TRUE), 2),
    mean_HWD_total = round(mean(HWD_total, na.rm = TRUE), 2),
    max_HWD_spell  = max(HWD_max, na.rm = TRUE),
    .groups        = "drop"
  )

# 3. Export Excel workbook
xlsx_path <- file.path(tables_dir, paste0("Stage07_Heat_Extremes_ALL_", run_tag, ".xlsx"))
wb <- openxlsx::createWorkbook()
for (nm in c("Extremes_Summary", "Trends_Sen_Pettitt", "Annual_Indices", "Monthly_TXx_TXn")) {
  openxlsx::addWorksheet(wb, nm)
}
openxlsx::writeData(wb, "Extremes_Summary",   summary_df)
openxlsx::writeData(wb, "Trends_Sen_Pettitt", trend_df)
openxlsx::writeData(wb, "Annual_Indices",     annual_df)
openxlsx::writeData(wb, "Monthly_TXx_TXn",    monthly_df)
openxlsx::saveWorkbook(wb, xlsx_path, overwrite = TRUE)
cat("[EXCEL SAVED]:", xlsx_path, "\n"); flush.console()

# 4. Academic English Figures (300 DPI PNG + RStudio Plots pane)
th <- ggplot2::theme_bw(base_size = 10.5) +
  ggplot2::theme(
    panel.grid.minor = ggplot2::element_blank(),
    strip.background = ggplot2::element_rect(fill = "#ECEFF1", color = "#455A64"),
    strip.text       = ggplot2::element_text(face = "bold"),
    plot.title       = ggplot2::element_text(face = "bold", size = 13),
    legend.position  = "bottom"
  )

# Fig 1: Annual TX90p (%) time series & linear trend
p1 <- ggplot2::ggplot(annual_df, ggplot2::aes(x = year, y = TX90p)) +
  ggplot2::geom_line(color = "#D95F02", linewidth = 0.65) +
  ggplot2::geom_point(color = "#D95F02", size = 1.2, alpha = 0.7) +
  ggplot2::geom_smooth(method = "lm", se = FALSE, color = "#7F0000", linewidth = 0.6) +
  ggplot2::facet_wrap(~ province_en, ncol = 3) +
  ggplot2::labs(
    title    = "Annual Warm Days Share (TX90p) Across SE Turkiye (1981-2025)",
    subtitle = "Calendar-day 90th percentile reference: 1981-2010 (5-day moving window)",
    x = "Year", y = "TX90p (% of days)"
  ) + th
ggplot2::ggsave(file.path(figs_dir, "Fig07_01_TX90p_Timeseries.png"), p1, width = 14, height = 9, dpi = 300)
print(p1)

# Fig 2: Annual TXx & TXn extremes
tx_long <- annual_df %>%
  dplyr::select(province_en, year, TXx, TXn) %>%
  tidyr::pivot_longer(cols = c(TXx, TXn), names_to = "metric", values_to = "temp_c")
p2 <- ggplot2::ggplot(tx_long, ggplot2::aes(x = year, y = temp_c, color = metric)) +
  ggplot2::geom_line(linewidth = 0.6) +
  ggplot2::scale_color_manual(values = c("TXx" = "#B2182B", "TXn" = "#2166AC"), name = "Extreme") +
  ggplot2::facet_wrap(~ province_en, ncol = 3, scales = "free_y") +
  ggplot2::labs(title = "Annual Maximum (TXx) and Minimum (TXn) of Daily T2M_MAX (1981-2025)",
                x = "Year", y = "Temperature (deg C)") + th
ggplot2::ggsave(file.path(figs_dir, "Fig07_02_TXx_TXn_Timeseries.png"), p2, width = 14, height = 9, dpi = 300)
print(p2)

# Fig 3: WSDI (Warm Spell Duration Index) heatmap across years
p3 <- ggplot2::ggplot(annual_df, ggplot2::aes(x = year, y = province_en, fill = WSDI)) +
  ggplot2::geom_tile(color = NA) +
  viridis::scale_fill_viridis(option = "inferno", direction = 1, name = "WSDI\n(days)") +
  ggplot2::labs(title = "Warm Spell Duration Index (WSDI: >=6 consecutive days > P90)",
                x = "Year", y = NULL) + th
ggplot2::ggsave(file.path(figs_dir, "Fig07_03_WSDI_Year_Province_Heatmap.png"), p3, width = 13, height = 6.2, dpi = 300)
print(p3)

# Fig 4: Heatwave Duration (HWD_total vs HWD_max)
hwd_long <- summary_df %>%
  dplyr::select(province_en, mean_HWD_total, max_HWD_spell) %>%
  tidyr::pivot_longer(cols = c(mean_HWD_total, max_HWD_spell), names_to = "metric", values_to = "days")
p4 <- ggplot2::ggplot(hwd_long, ggplot2::aes(x = reorder(province_en, days, FUN = max), y = days, fill = metric)) +
  ggplot2::geom_col(position = "dodge", width = 0.7) +
  ggplot2::coord_flip() +
  ggplot2::scale_fill_manual(values = c("mean_HWD_total" = "#FC8D59", "max_HWD_spell" = "#990000"),
                             labels = c("Mean Annual HWD Total (days)", "Longest Single HWD Spell (days)"), name = NULL) +
  ggplot2::labs(title = "Heatwave Duration Metrics (T2M_MAX >= 35 deg C, >=3-day spells)",
                x = NULL, y = "Duration (days)") + th
ggplot2::ggsave(file.path(figs_dir, "Fig07_04_HWD_Duration_Comparison.png"), p4, width = 10.5, height = 6.2, dpi = 300)
print(p4)

# Fig 5: Sen's Slope (per decade), BH Significance & Pettitt Break Year Matrix
p5 <- ggplot2::ggplot(trend_df, ggplot2::aes(x = factor(index, levels = c("TX90p", "TXx", "TXn", "WSDI", "HWD_total", "HWD_max")),
                                             y = province_en, fill = sen_per_decade)) +
  ggplot2::geom_tile(color = "white", linewidth = 0.8) +
  ggplot2::geom_text(ggplot2::aes(label = sprintf("%+.2f%s\n(%s)", sen_per_decade, sig_star,
                                                  ifelse(is.na(pettitt_year), "-", as.character(pettitt_year)))),
                     size = 2.7, fontface = "bold") +
  ggplot2::scale_fill_gradient2(low = "#2166AC", mid = "#F7F7F7", high = "#B2182B", midpoint = 0, name = "Sen/dec") +
  ggplot2::labs(title = "Heat Extremes Sen's Slope (per decade), BH Significance (*) & Pettitt Break Year",
                x = NULL, y = NULL) + th + ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 15, hjust = 1))
ggplot2::ggsave(file.path(figs_dir, "Fig07_05_Heat_Trends_Pettitt_Matrix.png"), p5, width = 11.5, height = 6.8, dpi = 300)
print(p5)

if (.Platform$OS.type == "windows") try(shell.exec(run_dir), silent = TRUE)
cat("[DONE] Stage 7 Excel & 5 figures saved to:", run_dir, "\n")