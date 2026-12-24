# ==============================================================================
# Stage11_Interprovincial_Comparison_STANDALONE.R
# 9 Provinces of SE Turkiye (1981-2025, Ref: 1981-2010)
# Standalone, safe openxlsx::sheets() reader + RDS/SPEI fallback
# Creates a brand-new folder, exports Excel + 5 English 300-DPI PNGs
# ==============================================================================

options(stringsAsFactors = FALSE)
suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(lubridate)
  library(openxlsx)
  library(ggplot2)
  library(trend)
  library(viridis)
  library(SPEI)
})

data_root  <- "C:/Users/oem/Desktop/SE_Turkiye_Climate_1981_2025"
raw_dir    <- file.path(data_root, "data_raw_daily")
run_tag    <- format(Sys.time(), "%Y%m%d_%H%M%S")
run_dir    <- file.path(data_root, paste0("stage11_interprovincial_comparison_FINAL_", run_tag))
figs_dir   <- file.path(run_dir, "figures")
tables_dir <- file.path(run_dir, "tables")
dir.create(figs_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(tables_dir, recursive = TRUE, showWarnings = FALSE)

cat("[NEW STAGE 11 FOLDER]:", run_dir, "\n"); flush.console()

provinces <- data.frame(
  province_id = c("ADIYAMAN", "BATMAN", "DIYARBAKIR", "GAZIANTEP", "KILIS",
                  "MARDIN", "SIIRT", "SANLIURFA", "SIRNAK"),
  province_en = c("Adiyaman", "Batman", "Diyarbakir", "Gaziantep", "Kilis",
                  "Mardin", "Siirt", "Sanliurfa", "Sirnak"),
  lat    = c(37.7648, 37.8812, 37.9144, 37.0662, 36.7184,
             37.3131, 37.9333, 37.1591, 37.5164),
  lon    = c(38.2786, 41.1351, 40.2306, 37.3833, 37.1212,
             40.7436, 41.9500, 38.7969, 42.4611),
  elev_m = c(672, 550, 674, 855, 640, 1040, 895, 549, 1300),
  stringsAsFactors = FALSE
)

find_latest_xlsx <- function(prefix) {
  dirs <- list.dirs(data_root, full.names = TRUE, recursive = FALSE)
  hits <- dirs[grepl(prefix, basename(dirs))]
  if (length(hits) == 0) return(NA_character_)
  latest_dir <- sort(hits)[length(hits)]
  files <- list.files(file.path(latest_dir, "tables"), pattern = "\\.xlsx$", full.names = TRUE)
  if (length(files) == 0) return(NA_character_)
  sort(files)[length(files)]
}

safe_read_sheet <- function(xlsx_path, sheet_name) {
  if (is.na(xlsx_path) || !file.exists(xlsx_path)) return(NULL)
  sh <- tryCatch(openxlsx::sheets(xlsx_path), error = function(e) character(0))
  if (!(sheet_name %in% sh)) return(NULL)
  tryCatch(openxlsx::read.xlsx(xlsx_path, sheet = sheet_name), error = function(e) NULL)
}

ensure_col <- function(df, col_name, default_val = NA_real_) {
  if (!col_name %in% names(df)) df[[col_name]] <- default_val
  df
}

minmax_norm <- function(x) {
  if (all(is.na(x))) return(rep(0.5, length(x)))
  rng <- range(x, na.rm = TRUE)
  if (diff(rng) == 0) return(rep(0.5, length(x)))
  (x - rng[1]) / diff(rng)
}

run_mk_sen_pettitt <- function(x, yr) {
  ok <- !is.na(x) & !is.na(yr)
  x  <- as.numeric(x[ok]); yr <- as.integer(yr[ok])
  if (length(x) < 10 || stats::sd(x) == 0) {
    return(data.frame(mk_tau = NA_real_, mk_p = NA_real_, sen_per_decade = NA_real_, pettitt_year = NA_integer_))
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
    pettitt_year   = if (has) yr[idx] else NA_integer_
  )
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

# 1. Core temperature & precipitation trends + fallback TX90p / SPEI-3 from RDS
exp_dates <- seq.Date(as.Date("1981-01-01"), as.Date("2025-12-31"), by = "day")
nasa_pars <- c("T2M", "T2M_MAX", "T2M_MIN", "PRECTOTCORR", "RH2M", "WS10M", "ALLSKY_SFC_SW_DWN")
pen_args  <- names(formals(SPEI::penman))

clim_means <- list(); clim_trends <- list(); fb_metrics <- list()

for (i in seq_len(nrow(provinces))) {
  p_id <- provinces$province_id[i]; p_en <- provinces$province_en[i]
  raw_file <- file.path(raw_dir, paste0("raw_", p_id, "_1981_2025.rds"))
  if (!file.exists(raw_file)) {
    cat(sprintf("[WARN] Missing RDS for %s\n", p_en)); next
  }
  raw_df <- readRDS(raw_file)
  raw_df$date <- if ("YYYYMMDD" %in% names(raw_df)) as.Date(raw_df$YYYYMMDD) else as.Date(raw_df$date)
  df_d <- tibble::tibble(date = exp_dates) %>%
    dplyr::left_join(raw_df %>% dplyr::arrange(date) %>% dplyr::distinct(date, .keep_all = TRUE) %>%
                       dplyr::select(date, dplyr::any_of(nasa_pars)), by = "date")
  for (v in c("T2M", "T2M_MAX", "PRECTOTCORR")) {
    if (!v %in% names(df_d)) df_d[[v]] <- NA_real_
    df_d[[v]] <- ifelse(is.na(df_d[[v]]) | df_d[[v]] <= -99, NA_real_, as.numeric(df_d[[v]]))
  }
  
  ann <- df_d %>%
    dplyr::mutate(year = lubridate::year(date)) %>%
    dplyr::group_by(year) %>%
    dplyr::summarise(tmean_c = mean(T2M, na.rm = TRUE), tmax_c = mean(T2M_MAX, na.rm = TRUE),
                     prec_mm = sum(PRECTOTCORR, na.rm = TRUE), .groups = "drop")
  
  clim_means[[p_en]] <- data.frame(
    province_en     = p_en,
    mean_tmean_c    = round(mean(ann$tmean_c, na.rm = TRUE), 2),
    mean_tmax_c     = round(mean(ann$tmax_c,  na.rm = TRUE), 2),
    mean_prec_mm_yr = round(mean(ann$prec_mm, na.rm = TRUE), 1)
  )
  tr_t <- run_mk_sen_pettitt(ann$tmean_c, ann$year); tr_t$province_en <- p_en; tr_t$variable <- "T2M_mean"
  tr_p <- run_mk_sen_pettitt(ann$prec_mm, ann$year); tr_p$province_en <- p_en; tr_p$variable <- "PREC_ann"
  clim_trends[[length(clim_trends) + 1]] <- tr_t
  clim_trends[[length(clim_trends) + 1]] <- tr_p
  
  p90_doy <- calc_doy_p90(df_d$date, df_d$T2M_MAX, 1981L, 2010L, 2L)
  hot_day <- !is.na(df_d$T2M_MAX) & !is.na(p90_doy) & (df_d$T2M_MAX > p90_doy)
  tx90_fb <- round(100 * mean(hot_day, na.rm = TRUE), 2)
  
  df_m <- df_d %>%
    dplyr::mutate(year = lubridate::year(date), month = lubridate::month(date), hot_day = hot_day) %>%
    dplyr::group_by(year, month) %>%
    dplyr::summarise(p_mm = sum(PRECTOTCORR, na.rm = TRUE), tx90_m = 100 * mean(hot_day, na.rm = TRUE), .groups = "drop") %>%
    dplyr::arrange(year, month)
  
  sp3_fb <- NA_real_; cd_fb <- NA_integer_
  if (all(c("T2M_MIN", "RH2M", "WS10M", "ALLSKY_SFC_SW_DWN") %in% names(df_d))) {
    lat_rad <- provinces$lat[i] * pi / 180; doy <- lubridate::yday(df_d$date)
    dr <- 1 + 0.033 * cos(2 * pi * doy / 365); delta <- 0.409 * sin(2 * pi * doy / 365 - 1.39)
    ws <- acos(pmax(pmin(-tan(lat_rad) * tan(delta), 1), -1))
    ra_mj <- (24 * 60 / pi) * 0.0820 * dr * (ws * sin(lat_rad) * sin(delta) + cos(lat_rad) * cos(delta) * sin(ws))
    rs_mj <- as.numeric(df_d$ALLSKY_SFC_SW_DWN) * 3.6
    u2_ms <- as.numeric(df_d$WS10M) * (4.87 / log(67.8 * 10 - 5.42))
    pet_d <- tryCatch({
      ca <- list(Tmin = as.numeric(df_d$T2M_MIN), Tmax = as.numeric(df_d$T2M_MAX), U2 = u2_ms,
                 Rs = rs_mj, Ra = ra_mj, lat = lat_rad, z = provinces$elev_m[i], na.rm = TRUE)
      if ("Tmed" %in% pen_args) ca$Tmed <- as.numeric(df_d$T2M)
      if ("ts"   %in% pen_args) ca$ts   <- as.numeric(df_d$T2M)
      if ("RH"   %in% pen_args) ca$RH   <- as.numeric(df_d$RH2M)
      ca <- ca[names(ca) %in% pen_args]
      pmax(0, suppressMessages(as.numeric(do.call(SPEI::penman, ca))))
    }, error = function(e) pmax(0, suppressMessages(as.numeric(SPEI::hargreaves(as.numeric(df_d$T2M_MIN), as.numeric(df_d$T2M_MAX), Ra = ra_mj, na.rm = TRUE)))))
    pet_m <- df_d %>% dplyr::mutate(year = lubridate::year(date), month = lubridate::month(date), pet = pet_d) %>%
      dplyr::group_by(year, month) %>% dplyr::summarise(pet_mm = sum(pet, na.rm = TRUE), .groups = "drop")
    df_m <- df_m %>% dplyr::left_join(pet_m, by = c("year", "month")) %>% dplyr::arrange(year, month)
    spei3 <- as.numeric(suppressMessages(SPEI::spei(ts(df_m$p_mm - df_m$pet_mm, start = c(1981, 1), frequency = 12),
                                                    scale = 3, ref.start = c(1981, 1), ref.end = c(2010, 12), na.rm = TRUE)$fitted))
    sp3_fb <- round(100 * mean(!is.na(spei3) & spei3 <= -1.0), 2)
    cd_fb  <- as.integer(sum(!is.na(spei3) & spei3 <= -1.0 & df_m$tx90_m >= 10))
  }
  fb_metrics[[p_en]] <- data.frame(province_en = p_en, tx90p_fb = tx90_fb, freq_spei3_fb = sp3_fb, cd_spei3_fb = cd_fb)
}

clim_means_df  <- dplyr::bind_rows(clim_means)
clim_trends_df <- dplyr::bind_rows(clim_trends) %>%
  dplyr::group_by(variable) %>%
  dplyr::mutate(mk_p_bh = round(p.adjust(mk_p, method = "BH"), 4)) %>%
  dplyr::ungroup()
clim_wide <- clim_trends_df %>%
  dplyr::select(province_en, variable, sen_per_decade, mk_p_bh, pettitt_year) %>%
  tidyr::pivot_wider(names_from = variable, values_from = c(sen_per_decade, mk_p_bh, pettitt_year))
fb_df <- dplyr::bind_rows(fb_metrics)

# 2. Load prior stage sheets safely via openxlsx::sheets()
spi_xlsx  <- find_latest_xlsx("^stage04_spi_")
spei_xlsx <- find_latest_xlsx("^stage05_pet_spei_")
heat_xlsx <- find_latest_xlsx("^stage07_heat_extremes_")
cd_xlsx   <- find_latest_xlsx("^stage08_compound_hot_dry_")
cop_xlsx  <- find_latest_xlsx("^stage10_copula_")

d_spi_ev <- safe_read_sheet(spi_xlsx, "SPI_Events_Metrics")
spi_ev <- if (!is.null(d_spi_ev) && all(c("province_en", "scale", "freq_pct") %in% names(d_spi_ev))) {
  d_spi_ev %>% dplyr::filter(scale %in% c("SPI_3", "SPI_12")) %>%
    dplyr::select(province_en, scale, freq_pct) %>%
    tidyr::pivot_wider(names_from = scale, values_from = freq_pct, names_prefix = "freq_pct_")
} else data.frame(province_en = provinces$province_en)

d_spei_ev <- safe_read_sheet(spei_xlsx, "SPEI_Events_Metrics")
spei_ev <- if (!is.null(d_spei_ev) && all(c("province_en", "scale", "freq_pct") %in% names(d_spei_ev))) {
  d_spei_ev %>% dplyr::filter(scale %in% c("SPEI_3", "SPEI_12")) %>%
    dplyr::select(province_en, scale, freq_pct) %>%
    tidyr::pivot_wider(names_from = scale, values_from = freq_pct, names_prefix = "freq_pct_")
} else data.frame(province_en = provinces$province_en)

d_heat <- safe_read_sheet(heat_xlsx, "Extremes_Summary")
heat_sum <- if (!is.null(d_heat)) d_heat else data.frame(province_en = provinces$province_en)

d_cd <- safe_read_sheet(cd_xlsx, "SPI3_vs_SPEI3_Compound")
cd_comp <- if (!is.null(d_cd)) d_cd else data.frame(province_en = provinces$province_en)

d_cop <- safe_read_sheet(cop_xlsx, "Best_Copula_By_Province")
cop_best <- if (!is.null(d_cop) && "pair" %in% names(d_cop)) {
  d_cop %>% dplyr::filter(pair == "TX90p_vs_SPEI3_sev") %>%
    dplyr::select(province_en, best_copula_spei3 = family, jprob_q90_spei3 = jprob_q90, rp_q90_yrs_spei3 = rp_q90_yrs)
} else data.frame(province_en = provinces$province_en)

# 3. Master table + CFI
master_df <- provinces %>%
  dplyr::select(province_en, elev_m) %>%
  dplyr::left_join(clim_means_df, by = "province_en") %>%
  dplyr::left_join(clim_wide,      by = "province_en") %>%
  dplyr::left_join(fb_df,          by = "province_en") %>%
  dplyr::left_join(spi_ev,         by = "province_en") %>%
  dplyr::left_join(spei_ev,        by = "province_en") %>%
  dplyr::left_join(heat_sum,       by = "province_en") %>%
  dplyr::left_join(cd_comp,        by = "province_en") %>%
  dplyr::left_join(cop_best,       by = "province_en")

master_df <- ensure_col(master_df, "sen_per_decade_T2M_mean", 0)
master_df <- ensure_col(master_df, "sen_per_decade_PREC_ann", 0)
master_df <- ensure_col(master_df, "freq_pct_SPEI_3", NA_real_)
master_df <- ensure_col(master_df, "freq_pct_SPI_3",  NA_real_)
master_df <- ensure_col(master_df, "mean_TX90p",      NA_real_)
master_df <- ensure_col(master_df, "cd_spei3_months", NA_real_)
master_df <- ensure_col(master_df, "cd_spi3_months",  NA_real_)

master_df <- master_df %>%
  dplyr::mutate(
    tx90p_eff  = dplyr::coalesce(as.numeric(mean_TX90p), as.numeric(tx90p_fb), 0),
    spei3_eff  = dplyr::coalesce(as.numeric(freq_pct_SPEI_3), as.numeric(freq_spei3_fb), 0),
    cd_eff     = dplyr::coalesce(as.numeric(cd_spei3_months), as.numeric(cd_spei3_fb), 0),
    n_warm     = minmax_norm(sen_per_decade_T2M_mean),
    n_dry      = minmax_norm(-sen_per_decade_PREC_ann),
    n_spei3    = minmax_norm(spei3_eff),
    n_tx90p    = minmax_norm(tx90p_eff),
    n_cd       = minmax_norm(cd_eff),
    CFI_score  = round(rowMeans(cbind(n_warm, n_dry, n_spei3, n_tx90p, n_cd), na.rm = TRUE), 3),
    cfi_rank   = rank(-CFI_score, ties.method = "min")
  ) %>%
  dplyr::arrange(cfi_rank)

# 4. Export Excel
xlsx_path <- file.path(tables_dir, paste0("Stage11_Interprovincial_Comparison_ALL_", run_tag, ".xlsx"))
wb <- openxlsx::createWorkbook()
openxlsx::addWorksheet(wb, "Master_Comparison_CFI")
openxlsx::addWorksheet(wb, "Climate_Means_Trends")
openxlsx::writeData(wb, "Master_Comparison_CFI", master_df)
openxlsx::writeData(wb, "Climate_Means_Trends",  clim_means_df %>% dplyr::left_join(clim_wide, by = "province_en"))
openxlsx::saveWorkbook(wb, xlsx_path, overwrite = TRUE)
cat("[EXCEL SAVED]:", xlsx_path, "\n"); flush.console()

# 5. Figures (300 DPI PNG + RStudio Plots)
th <- ggplot2::theme_bw(base_size = 10.5) +
  ggplot2::theme(panel.grid.minor = ggplot2::element_blank(), plot.title = ggplot2::element_text(face = "bold", size = 13))

p1 <- ggplot2::ggplot(master_df, ggplot2::aes(x = reorder(province_en, CFI_score), y = CFI_score, fill = CFI_score)) +
  ggplot2::geom_col(width = 0.7) +
  ggplot2::geom_text(ggplot2::aes(label = sprintf("%.3f (#%d)", CFI_score, cfi_rank)), hjust = -0.1, size = 3.4, fontface = "bold") +
  ggplot2::coord_flip() + ggplot2::expand_limits(y = max(master_df$CFI_score, na.rm = TRUE) * 1.18) +
  viridis::scale_fill_viridis(option = "inferno", direction = 1, guide = "none") +
  ggplot2::labs(title = "Composite Hydro-Climatic Vulnerability Ranking Across 9 Provinces (1981-2025)", x = NULL, y = "CFI Score") + th
ggplot2::ggsave(file.path(figs_dir, "Fig11_01_Composite_Vulnerability_Ranking.png"), p1, width = 10.5, height = 6.2, dpi = 300)
print(p1)

hm_long <- master_df %>%
  dplyr::select(province_en, n_warm, n_dry, n_spei3, n_tx90p, n_cd) %>%
  tidyr::pivot_longer(cols = -province_en, names_to = "indicator", values_to = "norm_val")
p2 <- ggplot2::ggplot(hm_long, ggplot2::aes(x = indicator, y = factor(province_en, levels = rev(master_df$province_en)), fill = norm_val)) +
  ggplot2::geom_tile(color = "white", linewidth = 0.8) +
  ggplot2::geom_text(ggplot2::aes(label = sprintf("%.2f", norm_val)), size = 3.3, fontface = "bold") +
  viridis::scale_fill_viridis(option = "YlOrRd", limits = c(0, 1), name = "Score") +
  ggplot2::labs(title = "Normalized Multi-Dimension Climate Risk Profile (9 Provinces)", x = NULL, y = NULL) + th
ggplot2::ggsave(file.path(figs_dir, "Fig11_02_Normalized_Risk_Heatmap.png"), p2, width = 10.5, height = 6.2, dpi = 300)
print(p2)

p3 <- ggplot2::ggplot(master_df, ggplot2::aes(x = sen_per_decade_T2M_mean, y = sen_per_decade_PREC_ann, color = CFI_score)) +
  ggplot2::geom_hline(yintercept = 0, linetype = "dashed", color = "grey50") +
  ggplot2::geom_point(size = 4.2) +
  ggplot2::geom_text(ggplot2::aes(label = province_en), vjust = -0.9, size = 3.2, fontface = "bold", show.legend = FALSE) +
  viridis::scale_color_viridis(option = "magma", direction = -1, name = "CFI") +
  ggplot2::labs(title = "Mean Temperature vs. Annual Precipitation Trends (Sen's Slope / Decade)",
                x = "T2M Sen's Slope (deg C / decade)", y = "Precipitation Sen's Slope (mm / decade)") + th
ggplot2::ggsave(file.path(figs_dir, "Fig11_03_Temp_vs_Precip_Trends.png"), p3, width = 10.5, height = 6.2, dpi = 300)
print(p3)

p4 <- ggplot2::ggplot(master_df, ggplot2::aes(x = reorder(province_en, spei3_eff), y = spei3_eff)) +
  ggplot2::geom_col(fill = "#B2182B", width = 0.68) +
  ggplot2::coord_flip() +
  ggplot2::labs(title = "SPEI-3 Drought Frequency Across 9 Provinces (1981-2025)", x = NULL, y = "Drought Frequency (%)") + th
ggplot2::ggsave(file.path(figs_dir, "Fig11_04_SPEI3_Drought_Frequency.png"), p4, width = 10.5, height = 6.2, dpi = 300)
print(p4)

p5 <- ggplot2::ggplot(master_df, ggplot2::aes(x = reorder(province_en, cd_eff), y = cd_eff)) +
  ggplot2::geom_col(fill = "#D95F02", width = 0.68) +
  ggplot2::coord_flip() +
  ggplot2::labs(title = "Compound Hot-Dry Months (SPEI-3 Basis, 1981-2025)", x = NULL, y = "Months") + th
ggplot2::ggsave(file.path(figs_dir, "Fig11_05_Compound_Months_Comparison.png"), p5, width = 10.5, height = 6.2, dpi = 300)
print(p5)

if (.Platform$OS.type == "windows") try(shell.exec(run_dir), silent = TRUE)
cat("[DONE] Stage 11 Excel & 5 figures saved to:", run_dir, "\n")