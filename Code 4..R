# ==============================================================================
# Stage05_PET_SPEI_FINAL_Pipeline.R (FIXED: removed SPEI::extradien call)
# 9 Provinces of SE Turkiye (1981-2025, Ref: 1981-2010)
# FAO-56 Penman-Monteith PET (primary) + Hargreaves (sensitivity)
# D = P - PET | SPEI-1, SPEI-3, SPEI-6, SPEI-12
# ==============================================================================

options(stringsAsFactors = FALSE)

pkgs <- c("nasapower", "dplyr", "tidyr", "lubridate", "openxlsx",
          "ggplot2", "SPEI", "trend", "viridis")
for (p in pkgs) {
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p, dependencies = TRUE)
  suppressPackageStartupMessages(library(p, character.only = TRUE))
}

# 1. Root data & BRAND-NEW Stage 5 output folder
data_root  <- "C:/Users/oem/Desktop/SE_Turkiye_Climate_1981_2025"
raw_dir    <- file.path(data_root, "data_raw_daily")
dir.create(raw_dir, recursive = TRUE, showWarnings = FALSE)

run_tag    <- format(Sys.time(), "%Y%m%d_%H%M%S")
run_dir    <- file.path(data_root, paste0("stage05_pet_spei_FINAL_", run_tag))
figs_dir   <- file.path(run_dir, "figures")
tables_dir <- file.path(run_dir, "tables")
dir.create(figs_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(tables_dir, recursive = TRUE, showWarnings = FALSE)

cat("[NEW STAGE 5 FOLDER]:", run_dir, "\n"); flush.console()

# 2. 9 Provinces (ASCII-safe IDs & English labels)
provinces <- data.frame(
  province_id = c("DIYARBAKIR", "BATMAN", "MARDIN", "SIRNAK", "GAZIANTEP",
                  "SANLIURFA", "ADIYAMAN", "KILIS", "SIIRT"),
  province_en = c("Diyarbakir", "Batman", "Mardin", "Sirnak", "Gaziantep",
                  "Sanliurfa", "Adiyaman", "Kilis", "Siirt"),
  lat = c(37.9144, 37.8812, 37.3131, 37.5164, 37.0662,
          37.1591, 37.7648, 36.7184, 37.9333),
  lon = c(40.2306, 41.1351, 40.7436, 42.4611, 37.3833,
          38.7969, 38.2786, 37.1212, 41.9500),
  elev_m = c(674, 550, 1040, 1300, 855, 549, 672, 640, 895),
  stringsAsFactors = FALSE
)

nasa_pars <- c("T2M", "T2M_MAX", "T2M_MIN", "PRECTOTCORR", "RH2M", "WS10M", "ALLSKY_SFC_SW_DWN")
exp_dates <- seq.Date(as.Date("1981-01-01"), as.Date("2025-12-31"), by = "day")
scales    <- c(1, 3, 6, 12)

calc_drought_events <- function(idx_vec, thresh = -1.0) {
  n     <- length(idx_vec)
  in_ev <- !is.na(idx_vec) & idx_vec <= thresh
  if (!any(in_ev)) {
    return(data.frame(n_events = 0, total_months = 0, freq_pct = 0,
                      mean_dur = 0, max_dur = 0, mean_sev = 0, max_sev = 0, mean_int = 0))
  }
  r      <- rle(in_ev)
  ends   <- cumsum(r$lengths)
  starts <- ends - r$lengths + 1
  ev_idx <- which(r$values)
  
  ev_df <- dplyr::bind_rows(lapply(ev_idx, function(k) {
    seg <- idx_vec[starts[k]:ends[k]]
    dur <- length(seg)
    sev <- sum(abs(seg), na.rm = TRUE)
    data.frame(dur = dur, sev = sev, intensity = sev / dur)
  }))
  
  data.frame(
    n_events     = nrow(ev_df),
    total_months = sum(in_ev),
    freq_pct     = round(100 * sum(in_ev) / n, 2),
    mean_dur     = round(mean(ev_df$dur), 2),
    max_dur      = max(ev_df$dur),
    mean_sev     = round(mean(ev_df$sev), 2),
    max_sev      = round(max(ev_df$sev), 2),
    mean_int     = round(mean(ev_df$intensity), 3)
  )
}

run_mk_sen_pettitt <- function(x, yr, scale_factor = 10) {
  ok <- !is.na(x) & !is.na(yr)
  x  <- as.numeric(x[ok]); yr <- as.integer(yr[ok])
  mk  <- trend::mk.test(x)
  sen <- as.numeric(trend::sens.slope(x)$estimates) * scale_factor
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

avail_report     <- list()
spei_monthly_all <- list()
pet_annual_all   <- list()
event_rows       <- list()
trend_rows       <- list()

for (i in seq_len(nrow(provinces))) {
  p_id     <- provinces$province_id[i]
  p_en     <- provinces$province_en[i]
  p_lat    <- provinces$lat[i]
  p_elev   <- provinces$elev_m[i]
  raw_file <- file.path(raw_dir, paste0("raw_", p_id, "_1981_2025.rds"))
  
  if (file.exists(raw_file)) {
    cat(sprintf("(%d/9) Cached NASA POWER: %s\n", i, p_en)); flush.console()
    raw_df <- readRDS(raw_file)
  } else {
    cat(sprintf("(%d/9) Downloading NASA POWER: %s\n", i, p_en)); flush.console()
    raw_df <- nasapower::get_power(
      community = "AG",
      lonlat    = c(provinces$lon[i], p_lat),
      pars      = nasa_pars,
      dates     = c("1981-01-01", "2025-12-31"),
      temporal  = "daily"
    )
    saveRDS(raw_df, raw_file)
    Sys.sleep(2)
  }
  
  raw_df$date <- if ("YYYYMMDD" %in% names(raw_df)) as.Date(raw_df$YYYYMMDD) else as.Date(raw_df$date)
  df_d <- tibble::tibble(date = exp_dates) %>%
    dplyr::left_join(raw_df %>% dplyr::arrange(date) %>% dplyr::distinct(date, .keep_all = TRUE) %>%
                       dplyr::select(date, dplyr::any_of(nasa_pars)), by = "date")
  
  for (v in nasa_pars) {
    if (!v %in% names(df_d)) df_d[[v]] <- NA_real_
    df_d[[v]] <- ifelse(is.na(df_d[[v]]) | df_d[[v]] <= -99, NA_real_, as.numeric(df_d[[v]]))
  }
  
  pm_ready <- all(c("T2M", "T2M_MAX", "T2M_MIN", "RH2M", "WS10M", "ALLSKY_SFC_SW_DWN") %in% names(df_d)) &&
    all(sapply(c("T2M", "T2M_MAX", "T2M_MIN", "RH2M", "WS10M", "ALLSKY_SFC_SW_DWN"),
               function(v) mean(!is.na(df_d[[v]])) > 0.90))
  
  avail_report[[p_en]] <- data.frame(
    province_en = p_en,
    pm_ready    = pm_ready,
    na_pct_T2M  = round(100 * mean(is.na(df_d$T2M)), 2),
    na_pct_RH2M = round(100 * mean(is.na(df_d$RH2M)), 2),
    na_pct_WS10 = round(100 * mean(is.na(df_d$WS10M)), 2),
    na_pct_RAD  = round(100 * mean(is.na(df_d$ALLSKY_SFC_SW_DWN)), 2),
    na_pct_PREC = round(100 * mean(is.na(df_d$PRECTOTCORR)), 2)
  )
  
  # FAO-56 extraterrestrial radiation Ra (MJ/m2/day)
  lat_rad <- p_lat * pi / 180
  doy     <- lubridate::yday(df_d$date)
  dr      <- 1 + 0.033 * cos(2 * pi * doy / 365)
  delta   <- 0.409 * sin(2 * pi * doy / 365 - 1.39)
  ws      <- acos(pmax(pmin(-tan(lat_rad) * tan(delta), 1), -1))
  ra_mj   <- (24 * 60 / pi) * 0.0820 * dr * (ws * sin(lat_rad) * sin(delta) + cos(lat_rad) * cos(delta) * sin(ws))
  
  # NASA POWER ALLSKY_SFC_SW_DWN (kWh/m2/day -> MJ/m2/day) & WS10M -> WS2M
  rs_mj   <- df_d$ALLSKY_SFC_SW_DWN * 3.6
  u2_ms   <- df_d$WS10M * (4.87 / log(67.8 * 10 - 5.42))
  
  pet_pm_d <- if (pm_ready) {
    tryCatch(
      as.numeric(SPEI::penman(
        Tmin = df_d$T2M_MIN, Tmax = df_d$T2M_MAX, Tmed = df_d$T2M,
        RH = df_d$RH2M, U2 = u2_ms, Rs = rs_mj, Ra = ra_mj,
        lat = lat_rad, z = p_elev, na.rm = TRUE
      )),
      error = function(e) rep(NA_real_, nrow(df_d))
    )
  } else {
    rep(NA_real_, nrow(df_d))
  }
  pet_pm_d <- ifelse(!is.na(pet_pm_d) & pet_pm_d < 0, 0, pet_pm_d)
  
  pet_hg_d <- tryCatch(
    as.numeric(SPEI::hargreaves(
      Tmin = df_d$T2M_MIN, Tmax = df_d$T2M_MAX, Ra = ra_mj, na.rm = TRUE
    )),
    error = function(e) rep(NA_real_, nrow(df_d))
  )
  pet_hg_d <- ifelse(!is.na(pet_hg_d) & pet_hg_d < 0, 0, pet_hg_d)
  
  df_d$PET_PM_mm <- pet_pm_d
  df_d$PET_HG_mm <- pet_hg_d
  df_d$year      <- lubridate::year(df_d$date)
  df_d$month     <- lubridate::month(df_d$date)
  
  df_m <- df_d %>%
    dplyr::group_by(year, month) %>%
    dplyr::summarise(
      P_mm      = ifelse(all(is.na(PRECTOTCORR)), NA_real_, sum(PRECTOTCORR, na.rm = TRUE)),
      PET_PM_mm = ifelse(all(is.na(PET_PM_mm)), NA_real_, sum(PET_PM_mm, na.rm = TRUE)),
      PET_HG_mm = ifelse(all(is.na(PET_HG_mm)), NA_real_, sum(PET_HG_mm, na.rm = TRUE)),
      .groups   = "drop"
    ) %>%
    dplyr::arrange(year, month) %>%
    dplyr::mutate(
      ym          = as.Date(sprintf("%04d-%02d-01", year, month)),
      province_en = p_en,
      PET_used    = ifelse(pm_ready && mean(!is.na(PET_PM_mm)) > 0.9, "FAO56_PM", "Hargreaves"),
      PET_mm      = ifelse(PET_used == "FAO56_PM", PET_PM_mm, PET_HG_mm),
      D_mm        = P_mm - PET_mm,
      D_HG_mm     = P_mm - PET_HG_mm
    )
  
  ts_d    <- ts(df_m$D_mm,    start = c(1981, 1), frequency = 12)
  ts_d_hg <- ts(df_m$D_HG_mm, start = c(1981, 1), frequency = 12)
  
  for (sc in scales) {
    sp_pm <- SPEI::spei(ts_d,    scale = sc, ref.start = c(1981, 1), ref.end = c(2010, 12), na.rm = TRUE)
    sp_hg <- SPEI::spei(ts_d_hg, scale = sc, ref.start = c(1981, 1), ref.end = c(2010, 12), na.rm = TRUE)
    
    v_pm <- as.numeric(sp_pm$fitted)
    v_hg <- as.numeric(sp_hg$fitted)
    
    df_m[[paste0("SPEI_", sc)]]    <- v_pm
    df_m[[paste0("SPEI_HG_", sc)]] <- v_hg
    
    ev <- calc_drought_events(v_pm, thresh = -1.0)
    ev$province_en <- p_en
    ev$scale       <- paste0("SPEI_", sc)
    event_rows[[length(event_rows) + 1]] <- ev
  }
  
  spei_monthly_all[[p_en]] <- df_m
  
  ann_m <- df_m %>%
    dplyr::group_by(year) %>%
    dplyr::summarise(
      PET_PM_ann = sum(PET_PM_mm, na.rm = TRUE),
      PET_HG_ann = sum(PET_HG_mm, na.rm = TRUE),
      D_ann      = sum(D_mm, na.rm = TRUE),
      SPEI_1     = mean(SPEI_1, na.rm = TRUE),
      SPEI_3     = mean(SPEI_3, na.rm = TRUE),
      SPEI_6     = mean(SPEI_6, na.rm = TRUE),
      SPEI_12    = mean(SPEI_12, na.rm = TRUE),
      .groups    = "drop"
    ) %>%
    dplyr::mutate(province_en = p_en)
  pet_annual_all[[p_en]] <- ann_m
  
  for (col_nm in c("PET_PM_ann", "PET_HG_ann", "SPEI_1", "SPEI_3", "SPEI_6", "SPEI_12")) {
    tr <- run_mk_sen_pettitt(ann_m[[col_nm]], ann_m$year)
    tr$province_en <- p_en
    tr$variable    <- col_nm
    trend_rows[[length(trend_rows) + 1]] <- tr
  }
}

avail_df        <- dplyr::bind_rows(avail_report)
spei_monthly_df <- dplyr::bind_rows(spei_monthly_all)
pet_annual_df   <- dplyr::bind_rows(pet_annual_all)
event_df        <- dplyr::bind_rows(event_rows) %>% dplyr::select(province_en, scale, dplyr::everything())
trend_df        <- dplyr::bind_rows(trend_rows) %>%
  dplyr::group_by(variable) %>%
  dplyr::mutate(
    mk_p_bh      = round(p.adjust(mk_p, method = "BH"), 4),
    pettitt_p_bh = round(p.adjust(pettitt_p, method = "BH"), 4),
    sig_star     = ifelse(!is.na(mk_p_bh) & mk_p_bh < 0.05, "*", "")
  ) %>%
  dplyr::ungroup() %>%
  dplyr::select(province_en, variable, dplyr::everything())

xlsx_path <- file.path(tables_dir, paste0("Stage05_PET_SPEI_ALL_", run_tag, ".xlsx"))
wb <- openxlsx::createWorkbook()
for (nm in c("PM_Availability", "PET_SPEI_Trends", "SPEI_Events_Metrics", "Annual_PET_SPEI", "Monthly_SPEI_Series")) {
  openxlsx::addWorksheet(wb, nm)
}
openxlsx::writeData(wb, "PM_Availability",     avail_df)
openxlsx::writeData(wb, "PET_SPEI_Trends",     trend_df)
openxlsx::writeData(wb, "SPEI_Events_Metrics", event_df)
openxlsx::writeData(wb, "Annual_PET_SPEI",     pet_annual_df)
openxlsx::writeData(wb, "Monthly_SPEI_Series", spei_monthly_df)
openxlsx::saveWorkbook(wb, xlsx_path, overwrite = TRUE)
cat("[EXCEL SAVED]:", xlsx_path, "\n"); flush.console()

th <- ggplot2::theme_bw(base_size = 10.5) +
  ggplot2::theme(
    panel.grid.minor = ggplot2::element_blank(),
    strip.background = ggplot2::element_rect(fill = "#ECEFF1", color = "#455A64"),
    strip.text       = ggplot2::element_text(face = "bold"),
    plot.title       = ggplot2::element_text(face = "bold", size = 13),
    legend.position  = "bottom"
  )

pet_long <- pet_annual_df %>%
  dplyr::select(province_en, year, PET_PM_ann, PET_HG_ann) %>%
  tidyr::pivot_longer(cols = c(PET_PM_ann, PET_HG_ann), names_to = "method", values_to = "pet_mm") %>%
  dplyr::mutate(method = dplyr::case_match(method, "PET_PM_ann" ~ "FAO-56 Penman-Monteith", "PET_HG_ann" ~ "Hargreaves"))

p1 <- ggplot2::ggplot(pet_long, ggplot2::aes(x = year, y = pet_mm, color = method)) +
  ggplot2::geom_line(linewidth = 0.65) +
  ggplot2::geom_smooth(method = "lm", se = FALSE, linewidth = 0.45) +
  ggplot2::scale_color_manual(values = c("FAO-56 Penman-Monteith" = "#B2182B", "Hargreaves" = "#2166AC"), name = NULL) +
  ggplot2::facet_wrap(~ province_en, ncol = 3, scales = "free_y") +
  ggplot2::labs(title = "Annual Potential Evapotranspiration: FAO-56 PM vs. Hargreaves (1981-2025)",
                x = "Year", y = "Annual PET (mm/year)") + th
ggplot2::ggsave(file.path(figs_dir, "Fig05_01_Annual_PET_PM_vs_Hargreaves.png"), p1, width = 14, height = 9, dpi = 300)
print(p1)

spei_long <- spei_monthly_df %>%
  dplyr::select(province_en, ym, SPEI_3, SPEI_12) %>%
  tidyr::pivot_longer(cols = c(SPEI_3, SPEI_12), names_to = "scale", values_to = "spei")

p2 <- ggplot2::ggplot(spei_long, ggplot2::aes(x = ym, y = spei, color = scale)) +
  ggplot2::geom_hline(yintercept = -1, linetype = "dashed", color = "#C0392B", linewidth = 0.5) +
  ggplot2::geom_hline(yintercept =  0, linetype = "solid",  color = "grey50",  linewidth = 0.45) +
  ggplot2::geom_hline(yintercept =  1, linetype = "dashed", color = "#1F78B4", linewidth = 0.5) +
  ggplot2::geom_line(linewidth = 0.5, alpha = 0.9) +
  ggplot2::scale_color_manual(values = c("SPEI_3" = "#E67E22", "SPEI_12" = "#1B2631"), name = "Timescale") +
  ggplot2::facet_wrap(~ province_en, ncol = 3) +
  ggplot2::labs(title = "Hydroclimatic Drought Dynamics: SPEI-3 vs. SPEI-12 (1981-2025)",
                subtitle = "Reference: 1981-2010 | D = P - PET (FAO-56 Penman-Monteith)",
                x = "Year", y = "SPEI Value") + th
ggplot2::ggsave(file.path(figs_dir, "Fig05_02_SPEI3_vs_SPEI12_Timeseries.png"), p2, width = 14, height = 9, dpi = 300)
print(p2)

p3 <- ggplot2::ggplot(event_df, ggplot2::aes(x = factor(scale, levels = c("SPEI_1", "SPEI_3", "SPEI_6", "SPEI_12")),
                                             y = reorder(province_en, freq_pct), fill = freq_pct)) +
  ggplot2::geom_tile(color = "white", linewidth = 0.8) +
  ggplot2::geom_text(ggplot2::aes(label = sprintf("%.1f%%", freq_pct)), size = 3.4, fontface = "bold") +
  viridis::scale_fill_viridis(option = "inferno", direction = -1, name = "Drought\nFreq (%)") +
  ggplot2::labs(title = "Hydroclimatic Drought Frequency (SPEI <= -1.0) Across Timescales", x = NULL, y = NULL) + th
ggplot2::ggsave(file.path(figs_dir, "Fig05_03_SPEI_Drought_Frequency_Heatmap.png"), p3, width = 9.5, height = 6.5, dpi = 300)
print(p3)

p4 <- ggplot2::ggplot(event_df %>% dplyr::filter(scale %in% c("SPEI_3", "SPEI_12")),
                      ggplot2::aes(x = mean_dur, y = max_sev, color = scale, shape = scale)) +
  ggplot2::geom_point(size = 3.6, alpha = 0.9) +
  ggplot2::geom_text(ggplot2::aes(label = province_en), vjust = -0.8, size = 3.0, show.legend = FALSE) +
  ggplot2::scale_color_manual(values = c("SPEI_3" = "#D95F02", "SPEI_12" = "#1B2631"), name = "Timescale") +
  ggplot2::labs(title = "SPEI Drought Duration vs. Maximum Severity (1981-2025)",
                x = "Mean Event Duration (months)", y = "Maximum Cumulative Severity") + th
ggplot2::ggsave(file.path(figs_dir, "Fig05_04_SPEI_Duration_vs_Severity.png"), p4, width = 10, height = 6.5, dpi = 300)
print(p4)

p5 <- ggplot2::ggplot(trend_df, ggplot2::aes(x = factor(variable, levels = c("PET_PM_ann", "PET_HG_ann", "SPEI_1", "SPEI_3", "SPEI_6", "SPEI_12")),
                                             y = province_en, fill = sen_per_decade)) +
  ggplot2::geom_tile(color = "white", linewidth = 0.8) +
  ggplot2::geom_text(ggplot2::aes(label = sprintf("%+.2f%s\n(%s)", sen_per_decade, sig_star,
                                                  ifelse(is.na(pettitt_year), "-", as.character(pettitt_year)))),
                     size = 2.7, fontface = "bold") +
  ggplot2::scale_fill_gradient2(low = "#B2182B", mid = "#F7F7F7", high = "#2166AC", midpoint = 0, name = "Sen/dec") +
  ggplot2::labs(title = "PET & SPEI Sen's Slope (per decade), BH Significance (*) & Pettitt Break Year",
                x = NULL, y = NULL) + th + ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 15, hjust = 1))
ggplot2::ggsave(file.path(figs_dir, "Fig05_05_PET_SPEI_Trends_Pettitt_Matrix.png"), p5, width = 11.5, height = 6.8, dpi = 300)
print(p5)

if (.Platform$OS.type == "windows") try(shell.exec(run_dir), silent = TRUE)
cat("[DONE] Stage 5 Excel & 5 figures saved to:", run_dir, "\n")