# ==============================================================================
# Stage06_SPI_vs_SPEI_FINAL_ALL.R
# 9 Provinces of SE Turkiye (1981-2025, Ref: 1981-2010)
# SPI-3/6/12 vs. SPEI-3/6/12 | Correlations, Agreement, Overlap & Attribution
# Brand-new timestamped folder + Excel + 5 English 300-DPI PNGs
# ==============================================================================

options(stringsAsFactors = FALSE)

pkgs <- c("dplyr", "tidyr", "lubridate", "openxlsx", "ggplot2", "viridis", "SPEI", "nasapower")
for (p in pkgs) {
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p, dependencies = TRUE)
  suppressPackageStartupMessages(library(p, character.only = TRUE))
}

# 1. Root & BRAND-NEW Stage 6 output folder
data_root  <- "C:/Users/oem/Desktop/SE_Turkiye_Climate_1981_2025"
raw_dir    <- file.path(data_root, "data_raw_daily")
dir.create(raw_dir, recursive = TRUE, showWarnings = FALSE)

run_tag    <- format(Sys.time(), "%Y%m%d_%H%M%S")
run_dir    <- file.path(data_root, paste0("stage06_spi_spei_FINAL_", run_tag))
figs_dir   <- file.path(run_dir, "figures")
tables_dir <- file.path(run_dir, "tables")
dir.create(figs_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(tables_dir, recursive = TRUE, showWarnings = FALSE)

cat("[NEW STAGE 6 FOLDER]:", run_dir, "\n"); flush.console()

# 2. 9 Provinces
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

# Helper: find latest Excel matching prefix
find_latest_xlsx <- function(prefix) {
  dirs <- list.dirs(data_root, full.names = TRUE, recursive = FALSE)
  hits <- dirs[grepl(prefix, basename(dirs))]
  if (length(hits) == 0) return(NA_character_)
  latest_dir <- sort(hits)[length(hits)]
  files <- list.files(file.path(latest_dir, "tables"), pattern = "\\.xlsx$", full.names = TRUE)
  if (length(files) == 0) return(NA_character_)
  sort(files)[length(files)]
}

spi_xlsx  <- find_latest_xlsx("^stage04_spi_")
spei_xlsx <- find_latest_xlsx("^stage05_pet_spei_")

# 3. Load Stage 4 & Stage 5 Excel OR compute from cached daily RDS
if (!is.na(spi_xlsx) && !is.na(spei_xlsx)) {
  cat("[INFO] Loading Stage 4:", basename(spi_xlsx), "\n")
  cat("[INFO] Loading Stage 5:", basename(spei_xlsx), "\n"); flush.console()
  
  spi_df  <- openxlsx::read.xlsx(spi_xlsx, sheet = "SPI_Monthly_Series")
  spei_df <- openxlsx::read.xlsx(spei_xlsx, sheet = "Monthly_SPEI_Series")
  spi_df$ym  <- if (is.numeric(spi_df$ym))  as.Date(spi_df$ym, origin = "1899-12-30")  else as.Date(spi_df$ym)
  spei_df$ym <- if (is.numeric(spei_df$ym)) as.Date(spei_df$ym, origin = "1899-12-30") else as.Date(spei_df$ym)
  
  merged_df <- spi_df %>%
    dplyr::select(province_en, year, month, ym, prec_mm, SPI_1, SPI_3, SPI_6, SPI_12) %>%
    dplyr::inner_join(
      spei_df %>% dplyr::select(province_en, year, month, P_mm, PET_mm, PET_PM_mm, PET_HG_mm, D_mm, SPEI_1, SPEI_3, SPEI_6, SPEI_12),
      by = c("province_en", "year", "month")
    )
} else {
  cat("[INFO] Computing SPI & SPEI from cached NASA POWER RDS...\n"); flush.console()
  exp_dates <- seq.Date(as.Date("1981-01-01"), as.Date("2025-12-31"), by = "day")
  nasa_pars <- c("T2M", "T2M_MAX", "T2M_MIN", "PRECTOTCORR", "RH2M", "WS10M", "ALLSKY_SFC_SW_DWN")
  pen_args  <- names(formals(SPEI::penman))
  m_list    <- list()
  
  for (i in seq_len(nrow(provinces))) {
    p_id <- provinces$province_id[i]; p_en <- provinces$province_en[i]
    cat(sprintf("  (%d/9) %s\n", i, p_en)); flush.console()
    raw_file <- file.path(raw_dir, paste0("raw_", p_id, "_1981_2025.rds"))
    raw_df <- if (file.exists(raw_file)) {
      readRDS(raw_file)
    } else {
      d <- nasapower::get_power(community = "AG", lonlat = c(provinces$lon[i], provinces$lat[i]),
                                pars = nasa_pars, dates = c("1981-01-01", "2025-12-31"), temporal = "daily")
      saveRDS(d, raw_file); d
    }
    raw_df$date <- if ("YYYYMMDD" %in% names(raw_df)) as.Date(raw_df$YYYYMMDD) else as.Date(raw_df$date)
    df_d <- tibble::tibble(date = exp_dates) %>%
      dplyr::left_join(raw_df %>% dplyr::arrange(date) %>% dplyr::distinct(date, .keep_all = TRUE) %>%
                         dplyr::select(date, dplyr::any_of(nasa_pars)), by = "date")
    for (v in nasa_pars) {
      if (!v %in% names(df_d)) df_d[[v]] <- NA_real_
      df_d[[v]] <- ifelse(is.na(df_d[[v]]) | df_d[[v]] <= -99, NA_real_, as.numeric(df_d[[v]]))
    }
    lat_rad <- provinces$lat[i] * pi / 180
    doy     <- lubridate::yday(df_d$date)
    dr      <- 1 + 0.033 * cos(2 * pi * doy / 365)
    delta   <- 0.409 * sin(2 * pi * doy / 365 - 1.39)
    ws      <- acos(pmax(pmin(-tan(lat_rad) * tan(delta), 1), -1))
    ra_mj   <- (24 * 60 / pi) * 0.0820 * dr * (ws * sin(lat_rad) * sin(delta) + cos(lat_rad) * cos(delta) * sin(ws))
    rs_mj   <- df_d$ALLSKY_SFC_SW_DWN * 3.6
    u2_ms   <- df_d$WS10M * (4.87 / log(67.8 * 10 - 5.42))
    
    pet_pm <- tryCatch({
      call_args <- list(
        Tmin = df_d$T2M_MIN, Tmax = df_d$T2M_MAX, U2 = u2_ms,
        Rs = rs_mj, Ra = ra_mj, lat = lat_rad, z = as.numeric(provinces$elev_m[i]), na.rm = TRUE
      )
      if ("Tmed" %in% pen_args) call_args$Tmed <- df_d$T2M
      if ("ts"   %in% pen_args) call_args$ts   <- df_d$T2M
      if ("RH"   %in% pen_args) call_args$RH   <- df_d$RH2M
      call_args <- call_args[names(call_args) %in% pen_args]
      pmax(0, suppressMessages(as.numeric(do.call(SPEI::penman, call_args))))
    }, error = function(e) {
      pmax(0, suppressMessages(as.numeric(SPEI::hargreaves(Tmin = df_d$T2M_MIN, Tmax = df_d$T2M_MAX, Ra = ra_mj, na.rm = TRUE))))
    })
    pet_hg <- pmax(0, suppressMessages(as.numeric(SPEI::hargreaves(Tmin = df_d$T2M_MIN, Tmax = df_d$T2M_MAX, Ra = ra_mj, na.rm = TRUE))))
    
    df_m <- df_d %>%
      dplyr::mutate(year = lubridate::year(date), month = lubridate::month(date), PET_PM = pet_pm, PET_HG = pet_hg) %>%
      dplyr::group_by(year, month) %>%
      dplyr::summarise(prec_mm = sum(PRECTOTCORR, na.rm = TRUE), PET_PM_mm = sum(PET_PM, na.rm = TRUE), PET_HG_mm = sum(PET_HG, na.rm = TRUE), .groups = "drop") %>%
      dplyr::arrange(year, month) %>%
      dplyr::mutate(ym = as.Date(sprintf("%04d-%02d-01", year, month)), province_en = p_en,
                    PET_mm = PET_PM_mm, P_mm = prec_mm, D_mm = P_mm - PET_mm)
    
    ts_p <- ts(df_m$prec_mm, start = c(1981, 1), frequency = 12)
    ts_d <- ts(df_m$D_mm,    start = c(1981, 1), frequency = 12)
    for (sc in c(1, 3, 6, 12)) {
      df_m[[paste0("SPI_", sc)]]  <- as.numeric(suppressMessages(SPEI::spi(ts_p,  scale = sc, ref.start = c(1981, 1), ref.end = c(2010, 12), na.rm = TRUE)$fitted))
      df_m[[paste0("SPEI_", sc)]] <- as.numeric(suppressMessages(SPEI::spei(ts_d, scale = sc, ref.start = c(1981, 1), ref.end = c(2010, 12), na.rm = TRUE)$fitted))
    }
    m_list[[p_en]] <- df_m
  }
  merged_df <- dplyr::bind_rows(m_list)
}

# 4. Analysis helpers
classify_index <- function(x) {
  dplyr::case_when(
    is.na(x) ~ NA_character_,
    x >= 2.0 ~ "Extremely wet",
    x >= 1.5 ~ "Very wet",
    x >= 1.0 ~ "Moderately wet",
    x > -1.0 ~ "Near normal",
    x > -1.5 ~ "Moderately dry",
    x > -2.0 ~ "Severely dry",
    TRUE     ~ "Extremely dry"
  )
}

cohens_kappa <- function(a, b) {
  ok <- !is.na(a) & !is.na(b)
  a <- a[ok]; b <- b[ok]
  if (length(a) == 0) return(NA_real_)
  lvls <- sort(unique(c(a, b)))
  tab  <- table(factor(a, levels = lvls), factor(b, levels = lvls))
  n    <- sum(tab)
  po   <- sum(diag(tab)) / n
  pe   <- sum(rowSums(tab) * colSums(tab)) / (n^2)
  if (abs(1 - pe) < 1e-12) return(NA_real_)
  round((po - pe) / (1 - pe), 3)
}

scales <- c(3, 6, 12)
corr_rows <- list(); overlap_rows <- list(); attr_rows <- list(); diff_series_list <- list()

for (p in unique(merged_df$province_en)) {
  sub <- merged_df %>%
    dplyr::filter(province_en == p) %>%
    dplyr::arrange(year, month) %>%
    dplyr::group_by(month) %>%
    dplyr::mutate(
      PET_anom_mm = PET_mm - mean(PET_mm[year >= 1981 & year <= 2010], na.rm = TRUE),
      D_anom_mm   = D_mm   - mean(D_mm[year >= 1981 & year <= 2010], na.rm = TRUE)
    ) %>%
    dplyr::ungroup()
  
  for (sc in scales) {
    s_vec <- sub[[paste0("SPI_", sc)]]
    e_vec <- sub[[paste0("SPEI_", sc)]]
    ok    <- !is.na(s_vec) & !is.na(e_vec)
    s_ok  <- s_vec[ok]; e_ok <- e_vec[ok]
    
    cls_s <- classify_index(s_vec)
    cls_e <- classify_index(e_vec)
    
    corr_rows[[length(corr_rows) + 1]] <- data.frame(
      province_en     = p,
      scale           = paste0("Scale_", sc),
      n_months        = sum(ok),
      pearson_r       = round(suppressWarnings(cor(s_ok, e_ok, method = "pearson")), 3),
      spearman_rho    = round(suppressWarnings(cor(s_ok, e_ok, method = "spearman")), 3),
      kendall_tau_b   = round(suppressWarnings(cor(s_ok, e_ok, method = "kendall")), 3),
      bias_spei_m_spi = round(mean(e_ok - s_ok), 3),
      rmse            = round(sqrt(mean((e_ok - s_ok)^2)), 3),
      mae             = round(mean(abs(e_ok - s_ok)), 3),
      class_agree_pct = round(100 * mean(cls_s[ok] == cls_e[ok]), 1),
      cohens_kappa    = cohens_kappa(cls_s, cls_e)
    )
    
    d_spi <- ok & (s_vec <= -1.0)
    d_spei <- ok & (e_vec <= -1.0)
    both_n <- sum(d_spi & d_spei)
    union_n <- sum(d_spi | d_spei)
    diff_vec <- e_vec - s_vec
    
    overlap_rows[[length(overlap_rows) + 1]] <- data.frame(
      province_en        = p,
      scale              = paste0("Scale_", sc),
      both_drought_m     = both_n,
      spi_only_m         = sum(d_spi & !d_spei),
      spei_only_m        = sum(!d_spi & d_spei),
      jaccard_index      = if (union_n > 0) round(both_n / union_n, 3) else NA_real_,
      spei_drier_gt05_m  = sum(ok & (diff_vec <= -0.5)),
      spei_wetter_gt05_m = sum(ok & (diff_vec >= 0.5))
    )
    
    pet_a <- sub$PET_anom_mm[ok]; d_a <- sub$D_anom_mm[ok]
    attr_rows[[length(attr_rows) + 1]] <- data.frame(
      province_en          = p,
      scale                = paste0("Scale_", sc),
      rho_delta_vs_PETanom = round(suppressWarnings(cor(e_ok - s_ok, pet_a, method = "spearman")), 3),
      rho_delta_vs_Danom   = round(suppressWarnings(cor(e_ok - s_ok, d_a,   method = "spearman")), 3),
      mean_PET_anom_div_mm = round(if (any(ok & (diff_vec <= -0.5))) mean(sub$PET_anom_mm[ok & (diff_vec <= -0.5)], na.rm = TRUE) else NA_real_, 2),
      mean_D_anom_div_mm   = round(if (any(ok & (diff_vec <= -0.5))) mean(sub$D_anom_mm[ok & (diff_vec <= -0.5)],   na.rm = TRUE) else NA_real_, 2)
    )
    
    diff_series_list[[paste(p, sc, sep = "_")]] <- data.frame(
      province_en = p, year = sub$year, month = sub$month, ym = sub$ym,
      scale = paste0("Scale_", sc), SPI = s_vec, SPEI = e_vec,
      delta_SPEI_minus_SPI = diff_vec, PET_anom_mm = sub$PET_anom_mm, D_anom_mm = sub$D_anom_mm,
      regime_flag = dplyr::case_when(
        !ok ~ "Missing",
        d_spi & d_spei ~ "Both_Drought",
        d_spi & !d_spei ~ "SPI_Only",
        !d_spi & d_spei ~ "SPEI_Only",
        TRUE ~ "Non_Drought"
      )
    )
  }
}

corr_df    <- dplyr::bind_rows(corr_rows)
overlap_df <- dplyr::bind_rows(overlap_rows)
attr_df    <- dplyr::bind_rows(attr_rows)
diff_df    <- dplyr::bind_rows(diff_series_list)
regime_summary <- diff_df %>%
  dplyr::filter(regime_flag != "Missing") %>%
  dplyr::count(province_en, scale, regime_flag) %>%
  dplyr::group_by(province_en, scale) %>%
  dplyr::mutate(pct = round(100 * n / sum(n), 2)) %>%
  dplyr::ungroup()

# 5. Export Excel
xlsx_path <- file.path(tables_dir, paste0("Stage06_SPI_vs_SPEI_ALL_", run_tag, ".xlsx"))
wb <- openxlsx::createWorkbook()
for (nm in c("Corr_Agreement_Metrics", "Drought_Overlap_Jaccard", "PET_WaterBalance_Attribution", "Regime_Shares", "SPI_SPEI_Diff_Series")) {
  openxlsx::addWorksheet(wb, nm)
}
openxlsx::writeData(wb, "Corr_Agreement_Metrics",     corr_df)
openxlsx::writeData(wb, "Drought_Overlap_Jaccard",    overlap_df)
openxlsx::writeData(wb, "PET_WaterBalance_Attribution", attr_df)
openxlsx::writeData(wb, "Regime_Shares",              regime_summary)
openxlsx::writeData(wb, "SPI_SPEI_Diff_Series",       diff_df)
openxlsx::saveWorkbook(wb, xlsx_path, overwrite = TRUE)
cat("[EXCEL SAVED]:", xlsx_path, "\n"); flush.console()

# 6. 5 Academic English Figures (300 DPI PNG + RStudio Plots pane)
th <- ggplot2::theme_bw(base_size = 10.5) +
  ggplot2::theme(
    panel.grid.minor = ggplot2::element_blank(),
    strip.background = ggplot2::element_rect(fill = "#ECEFF1", color = "#455A64"),
    strip.text       = ggplot2::element_text(face = "bold"),
    plot.title       = ggplot2::element_text(face = "bold", size = 13),
    legend.position  = "bottom"
  )

p1 <- ggplot2::ggplot(diff_df %>% dplyr::filter(scale == "Scale_12"), ggplot2::aes(x = ym, y = delta_SPEI_minus_SPI)) +
  ggplot2::geom_hline(yintercept = 0, color = "grey40", linewidth = 0.5) +
  ggplot2::geom_hline(yintercept = -0.5, linetype = "dashed", color = "#B2182B", linewidth = 0.5) +
  ggplot2::geom_area(ggplot2::aes(fill = delta_SPEI_minus_SPI < 0), alpha = 0.65, show.legend = FALSE) +
  ggplot2::scale_fill_manual(values = c("TRUE" = "#B2182B", "FALSE" = "#2166AC")) +
  ggplot2::facet_wrap(~ province_en, ncol = 3) +
  ggplot2::labs(title = "Long-Term Divergence: SPEI-12 minus SPI-12 (1981-2025)",
                subtitle = "Red shading: SPEI indicates drier conditions than SPI | Dashed line: -0.5 threshold",
                x = "Year", y = "Delta (SPEI-12 - SPI-12)") + th
ggplot2::ggsave(file.path(figs_dir, "Fig06_01_Delta_SPEI12_minus_SPI12.png"), p1, width = 14, height = 9, dpi = 300)
print(p1)

corr_long <- corr_df %>%
  tidyr::pivot_longer(cols = c(pearson_r, spearman_rho, kendall_tau_b), names_to = "metric", values_to = "val")
p2 <- ggplot2::ggplot(corr_long, ggplot2::aes(x = factor(scale, levels = c("Scale_3", "Scale_6", "Scale_12")),
                                              y = province_en, fill = val)) +
  ggplot2::geom_tile(color = "white", linewidth = 0.8) +
  ggplot2::geom_text(ggplot2::aes(label = sprintf("%.2f", val)), size = 3.2, fontface = "bold") +
  viridis::scale_fill_viridis(option = "mako", direction = 1, limits = c(0.4, 1.0), name = "Correlation") +
  ggplot2::facet_wrap(~ metric, ncol = 3) +
  ggplot2::labs(title = "SPI vs. SPEI Rank & Linear Correlation Across Timescales", x = NULL, y = NULL) + th
ggplot2::ggsave(file.path(figs_dir, "Fig06_02_SPI_SPEI_Correlations_Heatmap.png"), p2, width = 12, height = 6.5, dpi = 300)
print(p2)

ov_long <- overlap_df %>%
  dplyr::select(province_en, scale, both_drought_m, spi_only_m, spei_only_m) %>%
  tidyr::pivot_longer(cols = c(both_drought_m, spi_only_m, spei_only_m), names_to = "type", values_to = "months") %>%
  dplyr::mutate(type = dplyr::case_match(type,
                                         "both_drought_m" ~ "Both Drought",
                                         "spi_only_m"     ~ "SPI Only",
                                         "spei_only_m"    ~ "SPEI Only"))
p3 <- ggplot2::ggplot(ov_long, ggplot2::aes(x = province_en, y = months, fill = type)) +
  ggplot2::geom_col(position = "stack", width = 0.72) +
  ggplot2::coord_flip() +
  ggplot2::scale_fill_manual(values = c("Both Drought" = "#4D4D4D", "SPI Only" = "#2166AC", "SPEI Only" = "#B2182B"), name = NULL) +
  ggplot2::facet_wrap(~ factor(scale, levels = c("Scale_3", "Scale_6", "Scale_12")), ncol = 3) +
  ggplot2::labs(title = "Co-Occurring vs. Divergent Drought Months (Threshold <= -1.0)", x = NULL, y = "Number of Months") + th
ggplot2::ggsave(file.path(figs_dir, "Fig06_03_Drought_Event_Overlap.png"), p3, width = 13, height = 6.8, dpi = 300)
print(p3)

p4 <- ggplot2::ggplot(corr_df, ggplot2::aes(x = factor(scale, levels = c("Scale_3", "Scale_6", "Scale_12")),
                                            y = province_en, fill = cohens_kappa)) +
  ggplot2::geom_tile(color = "white", linewidth = 0.8) +
  ggplot2::geom_text(ggplot2::aes(label = sprintf("k=%.2f\n(%.0f%%)", cohens_kappa, class_agree_pct)), size = 3.1, fontface = "bold") +
  viridis::scale_fill_viridis(option = "cividis", name = "Cohen's\nKappa") +
  ggplot2::labs(title = "Drought Classification Agreement: Cohen's Kappa & Exact Match (%)", x = NULL, y = NULL) + th
ggplot2::ggsave(file.path(figs_dir, "Fig06_04_Class_Agreement_Kappa.png"), p4, width = 9.5, height = 6.5, dpi = 300)
print(p4)

p5 <- ggplot2::ggplot(attr_df, ggplot2::aes(x = rho_delta_vs_PETanom, y = rho_delta_vs_Danom, color = scale)) +
  ggplot2::geom_hline(yintercept = 0, linetype = "dashed", color = "grey50") +
  ggplot2::geom_vline(xintercept = 0, linetype = "dashed", color = "grey50") +
  ggplot2::geom_point(size = 3.5, alpha = 0.9) +
  ggplot2::geom_text(ggplot2::aes(label = province_en), vjust = -0.8, size = 2.9, show.legend = FALSE) +
  ggplot2::scale_color_manual(values = c("Scale_3" = "#E67E22", "Scale_6" = "#2166AC", "Scale_12" = "#1B2631"), name = "Timescale") +
  ggplot2::labs(title = "Physical Attribution of SPI-SPEI Divergence (Spearman rho)",
                subtitle = "Relationship of (SPEI - SPI) with PET Anomaly (mm) and Water Balance Anomaly D = P - PET (mm)",
                x = "Spearman rho: (SPEI - SPI) vs. PET Anomaly",
                y = "Spearman rho: (SPEI - SPI) vs. Water Balance Anomaly (D)") + th
ggplot2::ggsave(file.path(figs_dir, "Fig06_05_PET_WaterBalance_Attribution.png"), p5, width = 10.5, height = 6.8, dpi = 300)
print(p5)

if (.Platform$OS.type == "windows") try(shell.exec(run_dir), silent = TRUE)
cat("[DONE] Stage 6 Excel & 5 figures saved to:", run_dir, "\n")