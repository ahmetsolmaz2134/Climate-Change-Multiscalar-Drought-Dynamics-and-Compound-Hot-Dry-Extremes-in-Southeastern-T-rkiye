# ==============================================================================
# Stage09_VPD_Wind_FINAL_Pipeline.R (FIXED: province_en guaranteed in df_d/df_y/df_m)
# 9 Provinces of SE Turkiye (1981-2025, Ref: 1981-2010)
# ==============================================================================

options(stringsAsFactors = FALSE)

pkgs <- c("nasapower", "dplyr", "tidyr", "lubridate", "openxlsx",
          "ggplot2", "trend", "viridis")
for (p in pkgs) {
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p, dependencies = TRUE)
  suppressPackageStartupMessages(library(p, character.only = TRUE))
}

# 1. Root & BRAND-NEW Stage 9 output folder
data_root  <- "C:/Users/oem/Desktop/SE_Turkiye_Climate_1981_2025"
raw_dir    <- file.path(data_root, "data_raw_daily")
dir.create(raw_dir, recursive = TRUE, showWarnings = FALSE)

run_tag    <- format(Sys.time(), "%Y%m%d_%H%M%S")
run_dir    <- file.path(data_root, paste0("stage09_vpd_wind_FINAL_", run_tag))
figs_dir   <- file.path(run_dir, "figures")
tables_dir <- file.path(run_dir, "tables")
dir.create(figs_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(tables_dir, recursive = TRUE, showWarnings = FALSE)

cat("[NEW STAGE 9 FOLDER]:", run_dir, "\n"); flush.console()

# 2. 9 Provinces (requested order, ASCII-safe labels)
provinces <- data.frame(
  province_id = c("GAZIANTEP", "SANLIURFA", "ADIYAMAN", "KILIS", "MARDIN",
                  "DIYARBAKIR", "BATMAN", "SIIRT", "SIRNAK"),
  province_en = c("Gaziantep", "Sanliurfa", "Adiyaman", "Kilis", "Mardin",
                  "Diyarbakir", "Batman", "Siirt", "Sirnak"),
  lat = c(37.0662, 37.1591, 37.7648, 36.7184, 37.3131,
          37.9144, 37.8812, 37.9333, 37.5164),
  lon = c(37.3833, 38.7969, 38.2786, 37.1212, 40.7436,
          40.2306, 41.1351, 41.9500, 42.4611),
  stringsAsFactors = FALSE
)

exp_dates <- seq.Date(as.Date("1981-01-01"), as.Date("2025-12-31"), by = "day")
nasa_pars <- c("T2M", "T2MDEW", "RH2M", "WS10M")

calc_doy_p90 <- function(dates_vec, vals_vec, ref_start = 1981L, ref_end = 2010L, win = 2L) {
  yr  <- lubridate::year(dates_vec)
  doy <- lubridate::yday(dates_vec)
  doy <- ifelse(doy == 366L, 365L, doy)
  ref_mask <- (yr >= ref_start) & (yr <= ref_end) & !is.na(vals_vec)
  ref_doy  <- doy[ref_mask]; ref_val <- vals_vec[ref_mask]
  p90_by_doy <- numeric(365)
  for (d in 1:365) {
    diffs <- abs(d - ref_doy)
    idx   <- which(pmin(diffs, 365 - diffs) <= win)
    p90_by_doy[d] <- if (length(idx) > 0) as.numeric(stats::quantile(ref_val[idx], probs = 0.90, na.rm = TRUE)) else NA_real_
  }
  p90_by_doy[doy]
}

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
meta_rows   <- list()

for (i in seq_len(nrow(provinces))) {
  p_id <- provinces$province_id[i]; p_en <- provinces$province_en[i]
  raw_file <- file.path(raw_dir, paste0("raw_", p_id, "_1981_2025.rds"))
  
  raw_df <- if (file.exists(raw_file)) {
    readRDS(raw_file)
  } else {
    d <- nasapower::get_power(community = "AG", lonlat = c(provinces$lon[i], provinces$lat[i]),
                              pars = nasa_pars, dates = c("1981-01-01", "2025-12-31"), temporal = "daily")
    saveRDS(d, raw_file); Sys.sleep(2); d
  }
  
  raw_df$date <- if ("YYYYMMDD" %in% names(raw_df)) as.Date(raw_df$YYYYMMDD) else as.Date(raw_df$date)
  df_d <- tibble::tibble(date = exp_dates) %>%
    dplyr::left_join(
      raw_df %>% dplyr::arrange(date) %>% dplyr::distinct(date, .keep_all = TRUE) %>%
        dplyr::select(date, dplyr::any_of(nasa_pars)),
      by = "date"
    )
  
  if (!"T2MDEW" %in% names(df_d) || mean(!is.na(df_d$T2MDEW)) < 0.90) {
    cat(sprintf("(%d/9) Fetching T2MDEW for %s...\n", i, p_en)); flush.console()
    dew_raw <- tryCatch(
      nasapower::get_power(community = "AG", lonlat = c(provinces$lon[i], provinces$lat[i]),
                           pars = "T2MDEW", dates = c("1981-01-01", "2025-12-31"), temporal = "daily"),
      error = function(e) NULL
    )
    if (!is.null(dew_raw)) {
      dew_raw$date <- if ("YYYYMMDD" %in% names(dew_raw)) as.Date(dew_raw$YYYYMMDD) else as.Date(dew_raw$date)
      dew_tbl <- dew_raw %>% dplyr::arrange(date) %>% dplyr::distinct(date, .keep_all = TRUE) %>% dplyr::select(date, T2MDEW)
      df_d <- df_d %>% dplyr::select(-dplyr::any_of("T2MDEW")) %>% dplyr::left_join(dew_tbl, by = "date")
      raw_df <- dplyr::left_join(raw_df %>% dplyr::select(-dplyr::any_of("T2MDEW")), dew_tbl, by = "date")
      saveRDS(raw_df, raw_file)
      Sys.sleep(1.5)
    }
  }
  
  for (v in nasa_pars) {
    if (!v %in% names(df_d)) df_d[[v]] <- NA_real_
    df_d[[v]] <- ifelse(is.na(df_d[[v]]) | df_d[[v]] <= -99, NA_real_, as.numeric(df_d[[v]]))
  }
  
  es_kpa  <- 0.6108 * exp((17.27 * df_d$T2M) / (df_d$T2M + 237.3))
  has_dew <- mean(!is.na(df_d$T2MDEW)) > 0.90
  ea_dew  <- 0.6108 * exp((17.27 * df_d$T2MDEW) / (df_d$T2MDEW + 237.3))
  ea_rh   <- es_kpa * (pmin(pmax(df_d$RH2M, 0), 100) / 100)
  
  vpd_dew <- pmax(0, es_kpa - ea_dew)
  vpd_rh  <- pmax(0, es_kpa - ea_rh)
  
  df_d$province_en <- p_en
  df_d$VPD_kpa     <- ifelse(has_dew & !is.na(vpd_dew), vpd_dew, vpd_rh)
  df_d$vpd_source  <- ifelse(has_dew, "T2MDEW", "RH2M_fallback")
  
  ws90_thresh  <- calc_doy_p90(df_d$date, df_d$WS10M, ref_start = 1981L, ref_end = 2010L, win = 2L)
  df_d$ws90_flag <- !is.na(df_d$WS10M) & !is.na(ws90_thresh) & (df_d$WS10M > ws90_thresh)
  df_d$year      <- lubridate::year(df_d$date)
  df_d$month     <- lubridate::month(df_d$date)
  
  meta_rows[[p_en]] <- data.frame(
    province_en = p_en,
    vpd_method  = ifelse(has_dew, "T2MDEW", "RH2M_fallback"),
    na_T2MDEW   = round(100 * mean(is.na(df_d$T2MDEW)), 2),
    na_RH2M     = round(100 * mean(is.na(df_d$RH2M)), 2),
    na_WS10M    = round(100 * mean(is.na(df_d$WS10M)), 2)
  )
  
  # Monthly aggregation & climatological anomalies (Ref: 1981-2010)
  df_m <- df_d %>%
    dplyr::group_by(province_en, year, month) %>%
    dplyr::summarise(
      VPD_kpa   = mean(VPD_kpa, na.rm = TRUE),
      RH2M_pct  = mean(RH2M, na.rm = TRUE),
      WS10M_ms  = mean(WS10M, na.rm = TRUE),
      WS90p_pct = 100 * mean(ws90_flag, na.rm = TRUE),
      .groups   = "drop"
    ) %>%
    dplyr::arrange(year, month) %>%
    dplyr::group_by(month) %>%
    dplyr::mutate(
      VPD_anom_kpa  = VPD_kpa  - mean(VPD_kpa[year >= 1981 & year <= 2010], na.rm = TRUE),
      RH_anom_pct   = RH2M_pct - mean(RH2M_pct[year >= 1981 & year <= 2010], na.rm = TRUE),
      WS10M_anom_ms = WS10M_ms - mean(WS10M_ms[year >= 1981 & year <= 2010], na.rm = TRUE)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::mutate(
      province_en = p_en,
      ym          = as.Date(sprintf("%04d-%02d-01", year, month))
    )
  monthly_all[[p_en]] <- df_m
  
  # Annual aggregation
  df_y <- df_d %>%
    dplyr::group_by(province_en, year) %>%
    dplyr::summarise(
      VPD_mean_kpa = round(mean(VPD_kpa, na.rm = TRUE), 3),
      RH_mean_pct  = round(mean(RH2M, na.rm = TRUE), 2),
      WS10M_mean   = round(mean(WS10M, na.rm = TRUE), 2),
      WS90p_ann    = round(100 * mean(ws90_flag, na.rm = TRUE), 2),
      .groups      = "drop"
    ) %>%
    dplyr::mutate(
      province_en  = p_en,
      RH_anom_ann  = round(RH_mean_pct - mean(RH_mean_pct[year >= 1981 & year <= 2010], na.rm = TRUE), 2),
      VPD_anom_ann = round(VPD_mean_kpa - mean(VPD_mean_kpa[year >= 1981 & year <= 2010], na.rm = TRUE), 3)
    )
  annual_all[[p_en]] <- df_y
  
  for (idx_nm in c("VPD_mean_kpa", "RH_mean_pct", "WS10M_mean", "WS90p_ann")) {
    tr <- run_mk_sen_pettitt(df_y[[idx_nm]], df_y$year)
    tr$province_en <- p_en
    tr$variable    <- idx_nm
    trend_rows[[length(trend_rows) + 1]] <- tr
  }
}

meta_df    <- dplyr::bind_rows(meta_rows)
monthly_df <- dplyr::bind_rows(monthly_all)
annual_df  <- dplyr::bind_rows(annual_all)
trend_df   <- dplyr::bind_rows(trend_rows) %>%
  dplyr::group_by(variable) %>%
  dplyr::mutate(
    mk_p_bh      = round(p.adjust(mk_p, method = "BH"), 4),
    pettitt_p_bh = round(p.adjust(pettitt_p, method = "BH"), 4),
    sig_star     = ifelse(!is.na(mk_p_bh) & mk_p_bh < 0.05, "*", "")
  ) %>%
  dplyr::ungroup() %>%
  dplyr::select(province_en, variable, dplyr::everything())

summary_df <- annual_df %>%
  dplyr::group_by(province_en) %>%
  dplyr::summarise(
    mean_VPD_kpa   = round(mean(VPD_mean_kpa, na.rm = TRUE), 3),
    mean_RH_pct    = round(mean(RH_mean_pct, na.rm = TRUE), 2),
    mean_WS10M_ms  = round(mean(WS10M_mean, na.rm = TRUE), 2),
    mean_WS90p_pct = round(mean(WS90p_ann, na.rm = TRUE), 2),
    .groups        = "drop"
  )

# 3. Export Excel workbook
xlsx_path <- file.path(tables_dir, paste0("Stage09_VPD_Wind_ALL_", run_tag, ".xlsx"))
wb <- openxlsx::createWorkbook()
for (nm in c("Metadata_VPD_Source", "Summary_9Provinces", "Trends_Sen_Pettitt", "Annual_Series", "Monthly_Anomalies")) {
  openxlsx::addWorksheet(wb, nm)
}
openxlsx::writeData(wb, "Metadata_VPD_Source", meta_df)
openxlsx::writeData(wb, "Summary_9Provinces",  summary_df)
openxlsx::writeData(wb, "Trends_Sen_Pettitt",  trend_df)
openxlsx::writeData(wb, "Annual_Series",     annual_df)
openxlsx::writeData(wb, "Monthly_Anomalies", monthly_df)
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

p1 <- ggplot2::ggplot(annual_df, ggplot2::aes(x = year, y = VPD_mean_kpa)) +
  ggplot2::geom_line(color = "#B2182B", linewidth = 0.65) +
  ggplot2::geom_smooth(method = "lm", se = FALSE, color = "#1B2631", linewidth = 0.55) +
  ggplot2::facet_wrap(~ province_en, ncol = 3, scales = "free_y") +
  ggplot2::labs(title = "Annual Vapor Pressure Deficit (VPD) Across SE Turkiye (1981-2025)",
                subtitle = "Magnus-Tetens formulation (T2MDEW primary, RH2M fallback)",
                x = "Year", y = "Mean Annual VPD (kPa)") + th
ggplot2::ggsave(file.path(figs_dir, "Fig09_01_Annual_VPD_Timeseries.png"), p1, width = 14, height = 9, dpi = 300)
print(p1)

p2 <- ggplot2::ggplot(monthly_df, ggplot2::aes(x = ym, y = province_en, fill = RH_anom_pct)) +
  ggplot2::geom_tile() +
  ggplot2::scale_fill_gradient2(low = "#8C510A", mid = "#F5F5F5", high = "#01665E", midpoint = 0, name = "RH Anom\n(% pts)") +
  ggplot2::labs(title = "Monthly Relative Humidity Anomaly (Ref: 1981-2010)", x = "Year", y = NULL) + th
ggplot2::ggsave(file.path(figs_dir, "Fig09_02_RH_Anomaly_Heatmap.png"), p2, width = 13, height = 6.2, dpi = 300)
print(p2)

p3 <- ggplot2::ggplot(annual_df, ggplot2::aes(x = year, y = WS90p_ann)) +
  ggplot2::geom_line(color = "#2166AC", linewidth = 0.65) +
  ggplot2::geom_smooth(method = "lm", se = FALSE, color = "#7F0000", linewidth = 0.55) +
  ggplot2::facet_wrap(~ province_en, ncol = 3) +
  ggplot2::labs(title = "Annual High-Wind Days Share (WS90p) Across 9 Provinces (1981-2025)",
                subtitle = "Calendar-day 90th percentile of WS10M (5-day window, Ref: 1981-2010)",
                x = "Year", y = "WS90p (% of days)") + th
ggplot2::ggsave(file.path(figs_dir, "Fig09_03_WS90p_Timeseries.png"), p3, width = 14, height = 9, dpi = 300)
print(p3)

p4 <- ggplot2::ggplot(annual_df, ggplot2::aes(x = year, y = WS10M_mean)) +
  ggplot2::geom_line(color = "#006D77", linewidth = 0.65) +
  ggplot2::geom_smooth(method = "lm", se = FALSE, color = "#D95F02", linewidth = 0.55) +
  ggplot2::facet_wrap(~ province_en, ncol = 3, scales = "free_y") +
  ggplot2::labs(title = "Mean Annual 10-m Wind Speed (WS10M) Regimes (1981-2025)",
                x = "Year", y = "Mean Wind Speed (m/s)") + th
ggplot2::ggsave(file.path(figs_dir, "Fig09_04_WS10M_Timeseries.png"), p4, width = 14, height = 9, dpi = 300)
print(p4)

p5 <- ggplot2::ggplot(trend_df, ggplot2::aes(x = factor(variable, levels = c("VPD_mean_kpa", "RH_mean_pct", "WS10M_mean", "WS90p_ann")),
                                             y = province_en, fill = sen_per_decade)) +
  ggplot2::geom_tile(color = "white", linewidth = 0.8) +
  ggplot2::geom_text(ggplot2::aes(label = sprintf("%+.2f%s\n(%s)", sen_per_decade, sig_star,
                                                  ifelse(is.na(pettitt_year), "-", as.character(pettitt_year)))),
                     size = 3.0, fontface = "bold") +
  ggplot2::scale_fill_gradient2(low = "#2166AC", mid = "#F7F7F7", high = "#B2182B", midpoint = 0, name = "Sen/dec") +
  ggplot2::labs(title = "Atmospheric Aridity & Wind Trends: Sen's Slope, BH Sig (*) & Pettitt Break",
                x = NULL, y = NULL) + th
ggplot2::ggsave(file.path(figs_dir, "Fig09_05_VPD_Wind_Trends_Pettitt_Matrix.png"), p5, width = 10.5, height = 6.5, dpi = 300)
print(p5)

if (.Platform$OS.type == "windows") try(shell.exec(run_dir), silent = TRUE)
cat("[DONE] Stage 9 Excel & 5 figures saved to:", run_dir, "\n")