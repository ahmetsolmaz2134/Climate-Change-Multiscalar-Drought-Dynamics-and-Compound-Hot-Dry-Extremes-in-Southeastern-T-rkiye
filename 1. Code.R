# ==============================================================================
# 01_data_download_qc.R
# Southeastern Turkiye (9 Provinces) - NASA POWER Daily Data Download & QC
# Period: 1981-01-01 to 2025-12-31 (Separate download per province)
# ==============================================================================

options(stringsAsFactors = FALSE)

# 1. Required packages
pkgs <- c("nasapower", "dplyr", "tidyr", "lubridate", "openxlsx", "readr")
missing_pkgs <- pkgs[!pkgs %in% rownames(installed.packages())]
if (length(missing_pkgs) > 0) {
  install.packages(missing_pkgs, dependencies = TRUE)
}
lapply(pkgs, library, character.only = TRUE)

# 2. Output directories (ASCII-safe paths)
base_dir   <- file.path(Sys.getenv("USERPROFILE"), "Desktop", "SE_Turkiye_Climate_1981_2025")
raw_dir    <- file.path(base_dir, "data_raw_daily")
qc_dir     <- file.path(base_dir, "data_qc_daily")
tables_dir <- file.path(base_dir, "outputs_tables")
logs_dir   <- file.path(base_dir, "logs")

dir.create(raw_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(qc_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(tables_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(logs_dir, recursive = TRUE, showWarnings = FALSE)

# 3. Provinces (9 provinces, ASCII-safe IDs & labels)
provinces <- data.frame(
  province_id = c("SANLIURFA", "GAZIANTEP", "ADIYAMAN", "KILIS", "SIIRT",
                  "MARDIN", "SIRNAK", "BATMAN", "DIYARBAKIR"),
  province_en = c("Sanliurfa", "Gaziantep", "Adiyaman", "Kilis", "Siirt",
                  "Mardin", "Sirnak", "Batman", "Diyarbakir"),
  lat = c(37.1591, 37.0662, 37.7648, 36.7184, 37.9333,
          37.3131, 37.5164, 37.8812, 37.9144),
  lon = c(38.7969, 37.3833, 38.2786, 37.1212, 41.9500,
          40.7436, 42.4611, 41.1351, 40.2306),
  stringsAsFactors = FALSE
)

start_date <- "1981-01-01"
end_date   <- "2025-12-31"

nasa_pars <- c(
  "T2M",
  "T2M_MAX",
  "T2M_MIN",
  "PRECTOTCORR",
  "RH2M",
  "WS10M",
  "ALLSKY_SFC_SW_DWN"
)

# 4. Helper: Download single province with retry
download_province_power <- function(prov_id, lat, lon, pars, d_start, d_end, max_tries = 3) {
  for (attempt in seq_len(max_tries)) {
    res <- tryCatch({
      nasapower::get_power(
        community = "AG",
        lonlat    = c(lon, lat),
        pars      = pars,
        dates     = c(d_start, d_end),
        temporal  = "daily"
      )
    }, error = function(e) e)
    
    if (!inherits(res, "error") && is.data.frame(res) && nrow(res) > 0) {
      return(res)
    }
    message(sprintf("[WARN] %s attempt %d failed. Retrying...", prov_id, attempt))
    Sys.sleep(5 * attempt)
  }
  stop(sprintf("[ERROR] Failed to download NASA POWER data for %s", prov_id))
}

# 5. Loop over all 9 provinces separately
qc_summary_list <- list()
all_qc_list     <- list()
qc_log_lines    <- c(paste("QC Log Started:", Sys.time()))

for (i in seq_len(nrow(provinces))) {
  p_id  <- provinces$province_id[i]
  p_en  <- provinces$province_en[i]
  p_lat <- provinces$lat[i]
  p_lon <- provinces$lon[i]
  
  message(sprintf("[INFO] (%d/9) Downloading %s (%.4f, %.4f)...", i, p_en, p_lat, p_lon))
  raw_df <- download_province_power(p_id, p_lat, p_lon, nasa_pars, start_date, end_date)
  
  # Save raw RDS
  raw_rds_path <- file.path(raw_dir, paste0("raw_", p_id, "_1981_2025.rds"))
  saveRDS(raw_df, raw_rds_path)
  
  # Standardize date column
  df <- raw_df %>%
    mutate(date = as.Date(YYYYMMDD)) %>%
    select(date, all_of(nasa_pars))
  
  # Complete daily calendar check (1981-01-01 to 2025-12-31)
  expected_dates <- seq.Date(as.Date(start_date), as.Date(end_date), by = "day")
  missing_dates  <- setdiff(expected_dates, df$date)
  
  df <- tibble(date = expected_dates) %>%
    left_join(df, by = "date") %>%
    arrange(date)
  
  # Replace NASA POWER missing sentinels (-999 or <= -99) with NA
  df <- df %>%
    mutate(across(all_of(nasa_pars), ~ ifelse(is.na(.) | . <= -99, NA_real_, as.numeric(.))))
  
  # Physical range checks
  n_neg_precip   <- sum(!is.na(df$PRECTOTCORR) & df$PRECTOTCORR < 0)
  n_bad_rh       <- sum(!is.na(df$RH2M) & (df$RH2M < 0 | df$RH2M > 100))
  n_bad_ws       <- sum(!is.na(df$WS10M) & df$WS10M < 0)
  n_bad_rad      <- sum(!is.na(df$ALLSKY_SFC_SW_DWN) & df$ALLSKY_SFC_SW_DWN < 0)
  n_inv_temp     <- sum(!is.na(df$T2M_MIN) & !is.na(df$T2M_MAX) & df$T2M_MIN > df$T2M_MAX)
  n_temp_outlier <- sum(!is.na(df$T2M) & (df$T2M < -40 | df$T2M > 55))
  
  # Clean physically impossible values to NA (keep flags in summary)
  df <- df %>%
    mutate(
      PRECTOTCORR       = ifelse(!is.na(PRECTOTCORR) & PRECTOTCORR < 0, NA_real_, PRECTOTCORR),
      RH2M              = ifelse(!is.na(RH2M) & (RH2M < 0 | RH2M > 100), NA_real_, RH2M),
      WS10M             = ifelse(!is.na(WS10M) & WS10M < 0, NA_real_, WS10M),
      ALLSKY_SFC_SW_DWN = ifelse(!is.na(ALLSKY_SFC_SW_DWN) & ALLSKY_SFC_SW_DWN < 0, NA_real_, ALLSKY_SFC_SW_DWN),
      province_id       = p_id,
      province_en       = p_en,
      lat               = p_lat,
      lon               = p_lon,
      year              = year(date),
      month             = month(date),
      doy               = yday(date),
      ref_period_81_10  = year >= 1981 & year <= 2010
    )
  
  # Save QC province RDS
  qc_rds_path <- file.path(qc_dir, paste0("qc_", p_id, "_1981_2025.rds"))
  saveRDS(df, qc_rds_path)
  all_qc_list[[p_id]] <- df
  
  # Summary metrics per province
  na_counts <- sapply(nasa_pars, function(v) sum(is.na(df[[v]])))
  
  qc_summary_list[[p_id]] <- data.frame(
    province_id        = p_id,
    province_en        = p_en,
    lat                = p_lat,
    lon                = p_lon,
    total_days         = nrow(df),
    missing_dates_init = length(missing_dates),
    na_T2M             = na_counts["T2M"],
    na_T2M_MAX         = na_counts["T2M_MAX"],
    na_T2M_MIN         = na_counts["T2M_MIN"],
    na_PRECTOTCORR     = na_counts["PRECTOTCORR"],
    na_RH2M            = na_counts["RH2M"],
    na_WS10M           = na_counts["WS10M"],
    na_ALLSKY_SW       = na_counts["ALLSKY_SFC_SW_DWN"],
    flag_neg_precip    = n_neg_precip,
    flag_bad_rh        = n_bad_rh,
    flag_bad_ws        = n_bad_ws,
    flag_bad_rad       = n_bad_rad,
    flag_inv_tmin_tmax = n_inv_temp,
    flag_temp_outlier  = n_temp_outlier,
    mean_T2M_C         = round(mean(df$T2M, na.rm = TRUE), 2),
    annual_PREC_mm     = round(sum(df$PRECTOTCORR, na.rm = TRUE) / 45, 1),
    stringsAsFactors   = FALSE
  )
  
  qc_log_lines <- c(
    qc_log_lines,
    sprintf("%s: rows=%d, missing_dates=%d, inv_temp=%d, neg_precip=%d",
            p_id, nrow(df), length(missing_dates), n_inv_temp, n_neg_precip)
  )
  
  Sys.sleep(2)
}

# 6. Combine all 9 provinces & export
combined_qc <- bind_rows(all_qc_list)
qc_summary  <- bind_rows(qc_summary_list)

saveRDS(combined_qc, file.path(base_dir, "SE_Turkiye_NASA_POWER_1981_2025_QC.rds"))

wb <- createWorkbook()
addWorksheet(wb, "QC_Summary")
writeData(wb, "QC_Summary", qc_summary)
addWorksheet(wb, "Provinces_Coords")
writeData(wb, "Provinces_Coords", provinces)
saveWorkbook(wb, file.path(tables_dir, "01_NASA_POWER_QC_Summary.xlsx"), overwrite = TRUE)

writeLines(qc_log_lines, file.path(logs_dir, "01_download_qc_log.txt"))

message("[DONE] Stage 1 completed. Files saved to: ", base_dir)