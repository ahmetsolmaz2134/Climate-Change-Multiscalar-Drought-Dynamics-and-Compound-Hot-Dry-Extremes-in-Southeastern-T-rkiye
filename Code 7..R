# ==============================================================================
# Stage08_Compound_Hot_Dry_FINAL_Pipeline.R
# 9 Provinces of SE Turkiye (1981-2025, Ref: 1981-2010)
# Compound Hot-Dry Extremes: Daily T2M_MAX (TX90p) matched to Monthly SPI-3 & SPEI-3
#   - Frequency, Duration (consecutive months), Intensity, Annual Trend (MK/Sen/Pettitt/BH)
#   - Seasonal distribution (DJF, MAM, JJA, SON) & Inter-province differences
#   - SPI-3 vs. SPEI-3 compound event comparison (Jaccard & divergence)
# Creates a brand-new timestamped folder, exports Excel + 5 English 300-DPI PNGs
# ==============================================================================

options(stringsAsFactors = FALSE)

pkgs <- c("nasapower", "dplyr", "tidyr", "lubridate", "openxlsx",
          "ggplot2", "SPEI", "trend", "viridis")
for (p in pkgs) {
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p, dependencies = TRUE)
  suppressPackageStartupMessages(library(p, character.only = TRUE))
}

# 1. Root & BRAND-NEW Stage 8 output folder
data_root  <- "C:/Users/oem/Desktop/SE_Turkiye_Climate_1981_2025"
raw_dir    <- file.path(data_root, "data_raw_daily")
dir.create(raw_dir, recursive = TRUE, showWarnings = FALSE)

run_tag    <- format(Sys.time(), "%Y%m%d_%H%M%S")
run_dir    <- file.path(data_root, paste0("stage08_compound_hot_dry_FINAL_", run_tag))
figs_dir   <- file.path(run_dir, "figures")
tables_dir <- file.path(run_dir, "tables")
dir.create(figs_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(tables_dir, recursive = TRUE, showWarnings = FALSE)

cat("[NEW STAGE 8 FOLDER]:", run_dir, "\n"); flush.console()

# 2. 9 Provinces (ASCII-safe IDs & English labels)
provinces <- data.frame(
  province_id = c("DIYARBAKIR", "BATMAN", "SIIRT", "MARDIN", "SIRNAK",
                  "GAZIANTEP", "SANLIURFA", "KILIS", "ADIYAMAN"),
  province_en = c("Diyarbakir", "Batman", "Siirt", "Mardin", "Sirnak",
                  "Gaziantep", "Sanliurfa", "Kilis", "Adiyaman"),
  lat    = c(37.9144, 37.8812, 37.9333, 37.3131, 37.5164,
             37.0662, 37.1591, 36.7184, 37.7648),
  lon    = c(40.2306, 41.1351, 41.9500, 40.7436, 42.4611,
             37.3833, 38.7969, 37.1212, 38.2786),
  elev_m = c(674, 550, 895, 1040, 1300, 855, 549, 640, 672),
  stringsAsFactors = FALSE
)

exp_dates <- seq.Date(as.Date("1981-01-01"), as.Date("2025-12-31"), by = "day")
nasa_pars <- c("T2M", "T2M_MAX", "T2M_MIN", "PRECTOTCORR", "RH2M", "WS10M", "ALLSKY_SFC_SW_DWN")

find_latest_xlsx <- function(prefix) {
  dirs <- list.dirs(data_root, full.names = TRUE, recursive = FALSE)
  hits <- dirs[grepl(prefix, basename(dirs))]
  if (length(hits) == 0) return(NA_character_)
  latest_dir <- sort(hits)[length(hits)]
  files <- list.files(file.path(latest_dir, "tables"), pattern = "\\.xlsx$", full.names = TRUE)
  if (length(files) == 0) return(NA_character_)
  sort(files)[length(files)]
}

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

calc_compound_spells <- function(flag_vec, idx_vec, tx90_vec) {
  n <- length(flag_vec)
  ok_flag <- !is.na(flag_vec) & flag_vec
  if (!any(ok_flag)) {
    return(data.frame(
      n_months = 0L, freq_pct = 0, n_spells = 0L,
      mean_dur_m = 0, max_dur_m = 0, mean_intensity = 0, max_intensity = 0
    ))
  }
  r <- rle(ok_flag)
  ends <- cumsum(r$lengths); starts <- ends - r$lengths + 1
  ev_idx <- which(r$values)
  durs <- r$lengths[ev_idx]
  
  # Composite intensity per compound month: |drought_index| * (TX90p / 100)
  m_int <- ifelse(ok_flag, abs(pmin(idx_vec, 0)) * (pmax(tx90_vec, 0) / 100), NA_real_)
  spell_ints <- sapply(ev_idx, function(k) mean(m_int[starts[k]:ends[k]], na.rm = TRUE))
  
  data.frame(
    n_months       = as.integer(sum(ok_flag)),
    freq_pct       = round(100 * sum(ok_flag) / n, 2),
    n_spells       = as.integer(length(ev_idx)),
    mean_dur_m     = round(mean(durs), 2),
    max_dur_m      = as.integer(max(durs)),
    mean_intensity = round(mean(spell_ints, na.rm = TRUE), 3),
    max_intensity  = round(max(spell_ints, na.rm = TRUE), 3)
  )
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

# 3. Load Stage 4 & Stage 5 monthly SPI-3 / SPEI-3 if available
spi_xlsx  <- find_latest_xlsx("^stage04_spi_")
spei_xlsx <- find_latest_xlsx("^stage05_pet_spei_")
has_cached_indices <- (!is.na(spi_xlsx) && !is.na(spei_xlsx))

spi_cache <- if (has_cached_indices) {
  d <- openxlsx::read.xlsx(spi_xlsx, sheet = "SPI_Monthly_Series")
  d %>% dplyr::select(province_en, year, month, SPI_3)
} else NULL

spei_cache <- if (has_cached_indices) {
  d <- openxlsx::read.xlsx(spei_xlsx, sheet = "Monthly_SPEI_Series")
  d %>% dplyr::select(province_en, year, month, SPEI_3)
} else NULL

pen_args <- names(formals(SPEI::penman))
monthly_cd_list <- list()
summary_rows    <- list()
trend_rows      <- list()
comp_rows       <- list()

for (i in seq_len(nrow(provinces))) {
  p_id <- provinces$province_id[i]; p_en <- provinces$province_en[i]
  raw_file <- file.path(raw_dir, paste0("raw_", p_id, "_1981_2025.rds"))
  
  if (file.exists(raw_file)) {
    cat(sprintf("(%d/9) Cached NASA POWER: %s\n", i, p_en)); flush.console()
    raw_df <- readRDS(raw_file)
  } else {
    cat(sprintf("(%d/9) Downloading NASA POWER: %s\n", i, p_en)); flush.console()
    raw_df <- nasapower::get_power(community = "AG", lonlat = c(provinces$lon[i], provinces$lat[i]),
                                   pars = nasa_pars, dates = c("1981-01-01", "2025-12-31"), temporal = "daily")
    saveRDS(raw_df, raw_file); Sys.sleep(2)
  }
  
  raw_df$date <- if ("YYYYMMDD" %in% names(raw_df)) as.Date(raw_df$YYYYMMDD) else as.Date(raw_df$date)
  df_d <- tibble::tibble(date = exp_dates) %>%
    dplyr::left_join(raw_df %>% dplyr::arrange(date) %>% dplyr::distinct(date, .keep_all = TRUE) %>%
                       dplyr::select(date, dplyr::any_of(nasa_pars)), by = "date")
  for (v in nasa_pars) {
    if (!v %in% names(df_d)) df_d[[v]] <- NA_real_
    df_d[[v]] <- ifelse(is.na(df_d[[v]]) | df_d[[v]] <= -99, NA_real_, as.numeric(df_d[[v]]))
  }
  
  p90_doy <- calc_doy_p90(df_d$date, df_d$T2M_MAX, ref_start = 1981L, ref_end = 2010L, win = 2L)
  df_d$hot_day <- !is.na(df_d$T2M_MAX) & !is.na(p90_doy) & (df_d$T2M_MAX > p90_doy)
  df_d$year    <- lubridate::year(df_d$date)
  df_d$month   <- lubridate::month(df_d$date)
  
  df_m <- df_d %>%
    dplyr::group_by(year, month) %>%
    dplyr::summarise(
      tx90p_pct = round(100 * mean(hot_day, na.rm = TRUE), 2),
      hot_days  = sum(hot_day, na.rm = TRUE),
      tmax_mean = round(mean(T2M_MAX, na.rm = TRUE), 2),
      prec_mm   = sum(PRECTOTCORR, na.rm = TRUE),
      .groups   = "drop"
    ) %>%
    dplyr::arrange(year, month)
  
  # Match SPI-3 & SPEI-3 by (year, month)
  if (has_cached_indices) {
    df_m <- df_m %>%
      dplyr::left_join(spi_cache  %>% dplyr::filter(province_en == p_en) %>% dplyr::select(year, month, SPI_3),  by = c("year", "month")) %>%
      dplyr::left_join(spei_cache %>% dplyr::filter(province_en == p_en) %>% dplyr::select(year, month, SPEI_3), by = c("year", "month"))
  }
  
  if (!"SPI_3" %in% names(df_m) || all(is.na(df_m$SPI_3))) {
    ts_p <- ts(df_m$prec_mm, start = c(1981, 1), frequency = 12)
    df_m$SPI_3 <- as.numeric(suppressMessages(SPEI::spi(ts_p, scale = 3, ref.start = c(1981, 1), ref.end = c(2010, 12), na.rm = TRUE)$fitted))
  }
  if (!"SPEI_3" %in% names(df_m) || all(is.na(df_m$SPEI_3))) {
    lat_rad <- provinces$lat[i] * pi / 180
    doy     <- lubridate::yday(df_d$date)
    dr      <- 1 + 0.033 * cos(2 * pi * doy / 365)
    delta   <- 0.409 * sin(2 * pi * doy / 365 - 1.39)
    ws      <- acos(pmax(pmin(-tan(lat_rad) * tan(delta), 1), -1))
    ra_mj   <- (24 * 60 / pi) * 0.0820 * dr * (ws * sin(lat_rad) * sin(delta) + cos(lat_rad) * cos(delta) * sin(ws))
    rs_mj   <- df_d$ALLSKY_SFC_SW_DWN * 3.6
    u2_ms   <- df_d$WS10M * (4.87 / log(67.8 * 10 - 5.42))
    pet_d   <- tryCatch({
      ca <- list(Tmin = df_d$T2M_MIN, Tmax = df_d$T2M_MAX, U2 = u2_ms, Rs = rs_mj, Ra = ra_mj, lat = lat_rad, z = provinces$elev_m[i], na.rm = TRUE)
      if ("Tmed" %in% pen_args) ca$Tmed <- df_d$T2M
      if ("ts"   %in% pen_args) ca$ts   <- df_d$T2M
      if ("RH"   %in% pen_args) ca$RH   <- df_d$RH2M
      ca <- ca[names(ca) %in% pen_args]
      pmax(0, suppressMessages(as.numeric(do.call(SPEI::penman, ca))))
    }, error = function(e) pmax(0, suppressMessages(as.numeric(SPEI::hargreaves(df_d$T2M_MIN, df_d$T2M_MAX, Ra = ra_mj, na.rm = TRUE)))))
    pet_m <- df_d %>% dplyr::mutate(pet = pet_d) %>% dplyr::group_by(year, month) %>% dplyr::summarise(pet_mm = sum(pet, na.rm = TRUE), .groups = "drop")
    df_m <- df_m %>% dplyr::left_join(pet_m, by = c("year", "month")) %>% dplyr::arrange(year, month)
    ts_d <- ts(df_m$prec_mm - df_m$pet_mm, start = c(1981, 1), frequency = 12)
    df_m$SPEI_3 <- as.numeric(suppressMessages(SPEI::spei(ts_d, scale = 3, ref.start = c(1981, 1), ref.end = c(2010, 12), na.rm = TRUE)$fitted))
  }
  
  # Compound hot-dry flags (threshold: drought <= -1.0 & TX90p >= 10%)
  df_m <- df_m %>%
    dplyr::mutate(
      province_en = p_en,
      ym          = as.Date(sprintf("%04d-%02d-01", year, month)),
      season      = dplyr::case_when(
        month %in% c(12, 1, 2) ~ "DJF",
        month %in% c(3, 4, 5)  ~ "MAM",
        month %in% c(6, 7, 8)  ~ "JJA",
        TRUE                   ~ "SON"
      ),
      cd_spi3  = !is.na(SPI_3)  & (SPI_3  <= -1.0) & (tx90p_pct >= 10),
      cd_spei3 = !is.na(SPEI_3) & (SPEI_3 <= -1.0) & (tx90p_pct >= 10),
      cd_both  = cd_spi3 & cd_spei3
    )
  monthly_cd_list[[p_en]] <- df_m
  
  # Summary metrics for CD_SPI3, CD_SPEI3, CD_BOTH
  for (cfg in list(
    list(name = "CD_SPI3",  flag = df_m$cd_spi3,  idx = df_m$SPI_3),
    list(name = "CD_SPEI3", flag = df_m$cd_spei3, idx = df_m$SPEI_3),
    list(name = "CD_BOTH",  flag = df_m$cd_both,  idx = pmin(df_m$SPI_3, df_m$SPEI_3, na.rm = TRUE))
  )) {
    st <- calc_compound_spells(cfg$flag, cfg$idx, df_m$tx90p_pct)
    st$province_en <- p_en
    st$type        <- cfg$name
    summary_rows[[length(summary_rows) + 1]] <- st
  }
  
  # Annual trends on compound months per year
  ann_cd <- df_m %>%
    dplyr::group_by(year) %>%
    dplyr::summarise(
      cd_spi3_m  = sum(cd_spi3,  na.rm = TRUE),
      cd_spei3_m = sum(cd_spei3, na.rm = TRUE),
      .groups    = "drop"
    )
  for (col_nm in c("cd_spi3_m", "cd_spei3_m")) {
    tr <- run_mk_sen_pettitt(ann_cd[[col_nm]], ann_cd$year)
    tr$province_en <- p_en
    tr$type        <- col_nm
    trend_rows[[length(trend_rows) + 1]] <- tr
  }
  
  # SPI-3 vs SPEI-3 compound comparison
  u_n <- sum(df_m$cd_spi3 | df_m$cd_spei3, na.rm = TRUE)
  b_n <- sum(df_m$cd_both, na.rm = TRUE)
  comp_rows[[length(comp_rows) + 1]] <- data.frame(
    province_en      = p_en,
    cd_spi3_months   = sum(df_m$cd_spi3, na.rm = TRUE),
    cd_spei3_months  = sum(df_m$cd_spei3, na.rm = TRUE),
    cd_both_months   = b_n,
    spi3_only_months = sum(df_m$cd_spi3 & !df_m$cd_spei3, na.rm = TRUE),
    spei3_only_m     = sum(!df_m$cd_spi3 & df_m$cd_spei3, na.rm = TRUE),
    diff_spei_m_spi  = sum(df_m$cd_spei3, na.rm = TRUE) - sum(df_m$cd_spi3, na.rm = TRUE),
    jaccard_cd       = if (u_n > 0) round(b_n / u_n, 3) else NA_real_
  )
}

monthly_cd_df <- dplyr::bind_rows(monthly_cd_list)
summary_df    <- dplyr::bind_rows(summary_rows) %>% dplyr::select(province_en, type, dplyr::everything())
trend_df      <- dplyr::bind_rows(trend_rows) %>%
  dplyr::group_by(type) %>%
  dplyr::mutate(
    mk_p_bh      = round(p.adjust(mk_p, method = "BH"), 4),
    pettitt_p_bh = round(p.adjust(pettitt_p, method = "BH"), 4),
    sig_star     = ifelse(!is.na(mk_p_bh) & mk_p_bh < 0.05, "*", "")
  ) %>%
  dplyr::ungroup() %>%
  dplyr::select(province_en, type, dplyr::everything())
comp_df       <- dplyr::bind_rows(comp_rows)

seasonal_df <- monthly_cd_df %>%
  dplyr::group_by(province_en, season) %>%
  dplyr::summarise(
    cd_spi3_m  = sum(cd_spi3, na.rm = TRUE),
    cd_spei3_m = sum(cd_spei3, na.rm = TRUE),
    cd_both_m  = sum(cd_both, na.rm = TRUE),
    .groups    = "drop"
  )

annual_cd_df <- monthly_cd_df %>%
  dplyr::group_by(province_en, year) %>%
  dplyr::summarise(
    cd_spi3_m  = sum(cd_spi3, na.rm = TRUE),
    cd_spei3_m = sum(cd_spei3, na.rm = TRUE),
    cd_both_m  = sum(cd_both, na.rm = TRUE),
    .groups    = "drop"
  )

# 4. Export Excel workbook
xlsx_path <- file.path(tables_dir, paste0("Stage08_Compound_Hot_Dry_ALL_", run_tag, ".xlsx"))
wb <- openxlsx::createWorkbook()
for (nm in c("Compound_Summary", "SPI3_vs_SPEI3_Compound", "Seasonal_Distribution", "Annual_Trends_Pettitt", "Annual_Counts", "Monthly_Series")) {
  openxlsx::addWorksheet(wb, nm)
}
openxlsx::writeData(wb, "Compound_Summary",       summary_df)
openxlsx::writeData(wb, "SPI3_vs_SPEI3_Compound", comp_df)
openxlsx::writeData(wb, "Seasonal_Distribution",  seasonal_df)
openxlsx::writeData(wb, "Annual_Trends_Pettitt",  trend_df)
openxlsx::writeData(wb, "Annual_Counts",          annual_cd_df)
openxlsx::writeData(wb, "Monthly_Series",         monthly_cd_df)
openxlsx::saveWorkbook(wb, xlsx_path, overwrite = TRUE)
cat("[EXCEL SAVED]:", xlsx_path, "\n"); flush.console()

# 5. Academic English Figures (300 DPI PNG + RStudio Plots pane)
th <- ggplot2::theme_bw(base_size = 10.5) +
  ggplot2::theme(
    panel.grid.minor = ggplot2::element_blank(),
    strip.background = ggplot2::element_rect(fill = "#ECEFF1", color = "#455A64"),
    strip.text       = ggplot2::element_text(face = "bold"),
    plot.title       = ggplot2::element_text(face = "bold", size = 13),
    legend.position  = "bottom"
  )

# Fig 1: Annual compound hot-dry months (SPI-3 vs SPEI-3)
ann_long <- annual_cd_df %>%
  tidyr::pivot_longer(cols = c(cd_spi3_m, cd_spei3_m), names_to = "basis", values_to = "months") %>%
  dplyr::mutate(basis = dplyr::case_match(basis, "cd_spi3_m" ~ "CD (TX90p & SPI-3)", "cd_spei3_m" ~ "CD (TX90p & SPEI-3)"))

p1 <- ggplot2::ggplot(ann_long, ggplot2::aes(x = year, y = months, fill = basis)) +
  ggplot2::geom_col(position = "dodge", width = 0.78) +
  ggplot2::scale_fill_manual(values = c("CD (TX90p & SPI-3)" = "#E67E22", "CD (TX90p & SPEI-3)" = "#B2182B"), name = NULL) +
  ggplot2::facet_wrap(~ province_en, ncol = 3) +
  ggplot2::labs(title = "Annual Compound Hot-Dry Months: SPI-3 vs. SPEI-3 Basis (1981-2025)",
                subtitle = "Matched temporal resolution: daily T2M_MAX (>P90, >=10% month) & monthly drought (<= -1.0)",
                x = "Year", y = "Compound Months / Year") + th
ggplot2::ggsave(file.path(figs_dir, "Fig08_01_Annual_Compound_Months_SPI_vs_SPEI.png"), p1, width = 14, height = 9, dpi = 300)
print(p1)

# Fig 2: Seasonal distribution heatmap (DJF, MAM, JJA, SON)
seas_long <- seasonal_df %>%
  tidyr::pivot_longer(cols = c(cd_spi3_m, cd_spei3_m), names_to = "basis", values_to = "months") %>%
  dplyr::mutate(basis = dplyr::case_match(basis, "cd_spi3_m" ~ "SPI-3 Basis", "cd_spei3_m" ~ "SPEI-3 Basis"))

p2 <- ggplot2::ggplot(seas_long, ggplot2::aes(x = factor(season, levels = c("DJF", "MAM", "JJA", "SON")),
                                              y = province_en, fill = months)) +
  ggplot2::geom_tile(color = "white", linewidth = 0.8) +
  ggplot2::geom_text(ggplot2::aes(label = months), size = 3.3, fontface = "bold") +
  viridis::scale_fill_viridis(option = "YlOrRd", direction = 1, name = "Months\n(1981-2025)") +
  ggplot2::facet_wrap(~ basis, ncol = 2) +
  ggplot2::labs(title = "Seasonal Distribution of Compound Hot-Dry Events Across 9 Provinces",
                x = "Season", y = NULL) + th
ggplot2::ggsave(file.path(figs_dir, "Fig08_02_Seasonal_Compound_Heatmap.png"), p2, width = 11, height = 6.5, dpi = 300)
print(p2)

# Fig 3: Frequency, Duration & Intensity summary (SPI-3 vs SPEI-3)
p3 <- ggplot2::ggplot(summary_df %>% dplyr::filter(type %in% c("CD_SPI3", "CD_SPEI3")),
                      ggplot2::aes(x = mean_dur_m, y = mean_intensity, color = type, size = freq_pct)) +
  ggplot2::geom_point(alpha = 0.85) +
  ggplot2::geom_text(ggplot2::aes(label = province_en), vjust = -1.0, size = 2.9, show.legend = FALSE) +
  ggplot2::scale_color_manual(values = c("CD_SPI3" = "#D95F02", "CD_SPEI3" = "#7F0000"), name = "Basis") +
  ggplot2::scale_size_continuous(range = c(2.5, 7.5), name = "Freq (%)") +
  ggplot2::labs(title = "Compound Event Duration vs. Intensity (Bubble Size = Frequency %)",
                x = "Mean Spell Duration (consecutive months)", y = "Mean Composite Intensity") + th
ggplot2::ggsave(file.path(figs_dir, "Fig08_03_Duration_vs_Intensity_Bubble.png"), p3, width = 10.5, height = 6.8, dpi = 300)
print(p3)

# Fig 4: SPI-3 vs SPEI-3 Compound Comparison (Counts & Jaccard)
comp_long <- comp_df %>%
  dplyr::select(province_en, cd_spi3_months, cd_spei3_months, cd_both_months) %>%
  tidyr::pivot_longer(cols = c(cd_spi3_months, cd_spei3_months, cd_both_months), names_to = "metric", values_to = "n_m")
p4 <- ggplot2::ggplot(comp_long, ggplot2::aes(x = reorder(province_en, n_m, FUN = max), y = n_m, fill = metric)) +
  ggplot2::geom_col(position = "dodge", width = 0.72) +
  ggplot2::coord_flip() +
  ggplot2::scale_fill_manual(values = c("cd_spi3_months" = "#E67E22", "cd_spei3_months" = "#B2182B", "cd_both_months" = "#2C3E50"),
                             labels = c("CD_SPI3", "CD_SPEI3", "CD_BOTH"), name = NULL) +
  ggplot2::labs(title = "Compound Hot-Dry Event Counts: SPI-3 vs. SPEI-3 vs. Joint Overlap",
                x = NULL, y = "Total Compound Months (1981-2025)") + th
ggplot2::ggsave(file.path(figs_dir, "Fig08_04_SPI3_vs_SPEI3_Compound_Counts.png"), p4, width = 10.5, height = 6.5, dpi = 300)
print(p4)

# Fig 5: Annual Compound Trend Matrix (Sen's Slope, BH Sig & Pettitt Break)
p5 <- ggplot2::ggplot(trend_df, ggplot2::aes(x = type, y = province_en, fill = sen_per_decade)) +
  ggplot2::geom_tile(color = "white", linewidth = 0.8) +
  ggplot2::geom_text(ggplot2::aes(label = sprintf("%+.2f%s\n(%s)", sen_per_decade, sig_star,
                                                  ifelse(is.na(pettitt_year), "-", as.character(pettitt_year)))),
                     size = 3.2, fontface = "bold") +
  ggplot2::scale_fill_gradient2(low = "#2166AC", mid = "#F7F7F7", high = "#B2182B", midpoint = 0, name = "Sen/dec") +
  ggplot2::labs(title = "Annual Compound Hot-Dry Trends: Sen's Slope, BH Significance (*) & Pettitt Break",
                x = NULL, y = NULL) + th
ggplot2::ggsave(file.path(figs_dir, "Fig08_05_Compound_Trends_Pettitt_Matrix.png"), p5, width = 9.5, height = 6.5, dpi = 300)
print(p5)

if (.Platform$OS.type == "windows") try(shell.exec(run_dir), silent = TRUE)
cat("[DONE] Stage 8 Excel & 5 figures saved to:", run_dir, "\n")