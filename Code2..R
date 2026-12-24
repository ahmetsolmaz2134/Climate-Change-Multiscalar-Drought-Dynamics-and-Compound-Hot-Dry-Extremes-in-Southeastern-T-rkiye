options(stringsAsFactors = FALSE)
for (p in c("dplyr", "tidyr", "lubridate", "openxlsx", "ggplot2", "trend", "modifiedmk", "viridis")) {
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p)
  suppressPackageStartupMessages(library(p, character.only = TRUE))
}

data_root <- "C:/Users/oem/Desktop/SE_Turkiye_Climate_1981_2025"
raw_dir   <- file.path(data_root, "data_raw_daily")
run_tag   <- format(Sys.time(), "%Y%m%d_%H%M%S")
run_dir   <- file.path(data_root, paste0("stage03_outputs_", run_tag))
figs_dir  <- file.path(run_dir, "figures")
tables_dir <- file.path(run_dir, "tables")
dir.create(figs_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(tables_dir, recursive = TRUE, showWarnings = FALSE)

provinces <- data.frame(
  province_id = c("SANLIURFA", "GAZIANTEP", "ADIYAMAN", "KILIS", "SIIRT",
                  "MARDIN", "SIRNAK", "BATMAN", "DIYARBAKIR"),
  province_en = c("Sanliurfa", "Gaziantep", "Adiyaman", "Kilis", "Siirt",
                  "Mardin", "Sirnak", "Batman", "Diyarbakir"),
  stringsAsFactors = FALSE
)
nasa_pars <- c("T2M", "T2M_MAX", "T2M_MIN", "PRECTOTCORR", "RH2M", "WS10M", "ALLSKY_SFC_SW_DWN")
exp_dates <- seq.Date(as.Date("1981-01-01"), as.Date("2025-12-31"), by = "day")

ann_list <- list()
for (i in seq_len(nrow(provinces))) {
  p_id <- provinces$province_id[i]; p_en <- provinces$province_en[i]
  raw_df <- readRDS(file.path(raw_dir, paste0("raw_", p_id, "_1981_2025.rds")))
  raw_df$date <- if ("YYYYMMDD" %in% names(raw_df)) as.Date(raw_df$YYYYMMDD) else as.Date(raw_df$date)
  df <- tibble(date = exp_dates) %>%
    left_join(raw_df %>% arrange(date) %>% distinct(date, .keep_all = TRUE) %>% select(date, any_of(nasa_pars)), by = "date")
  for (v in nasa_pars) df[[v]] <- ifelse(is.na(df[[v]]) | df[[v]] <= -99, NA_real_, as.numeric(df[[v]]))
  if (mean(df$T2M, na.rm = TRUE) > 200) df[c("T2M", "T2M_MAX", "T2M_MIN")] <- lapply(df[c("T2M", "T2M_MAX", "T2M_MIN")], `-`, 273.15)
  bad_t <- !is.na(df$T2M_MIN) & !is.na(df$T2M_MAX) & df$T2M_MIN > df$T2M_MAX
  df$T2M_MAX[bad_t] <- NA_real_; df$T2M_MIN[bad_t] <- NA_real_
  df$PRECTOTCORR <- ifelse(!is.na(df$PRECTOTCORR) & df$PRECTOTCORR < 0, NA_real_, df$PRECTOTCORR)
  ann_list[[p_en]] <- df %>%
    mutate(year = year(date), month = month(date)) %>%
    group_by(year, month) %>%
    summarise(prec_m = ifelse(all(is.na(PRECTOTCORR)), NA_real_, sum(PRECTOTCORR, na.rm = TRUE)),
              t2m_m = mean(T2M, na.rm = TRUE), tmax_m = mean(T2M_MAX, na.rm = TRUE), tmin_m = mean(T2M_MIN, na.rm = TRUE), .groups = "drop") %>%
    group_by(year) %>%
    summarise(prec_ann_mm = sum(prec_m, na.rm = TRUE), t2m_ann_C = mean(t2m_m, na.rm = TRUE),
              tmax_ann_C = mean(tmax_m, na.rm = TRUE), tmin_ann_C = mean(tmin_m, na.rm = TRUE), .groups = "drop") %>%
    mutate(province_en = p_en)
}
all_annual <- bind_rows(ann_list)

ref_df <- all_annual %>% filter(year >= 1981 & year <= 2010) %>%
  group_by(province_en) %>%
  summarise(t2m_ref = mean(t2m_ann_C), tmax_ref = mean(tmax_ann_C), tmin_ref = mean(tmin_ann_C), prec_ref = mean(prec_ann_mm), .groups = "drop")

anom_df <- all_annual %>% left_join(ref_df, by = "province_en") %>%
  mutate(t2m_anom_C = t2m_ann_C - t2m_ref, tmax_anom_C = tmax_ann_C - tmax_ref,
         tmin_anom_C = tmin_ann_C - tmin_ref, prec_anom_pct = 100 * (prec_ann_mm - prec_ref) / prec_ref) %>%
  group_by(province_en) %>% arrange(year) %>%
  mutate(prec_roll5 = as.numeric(stats::filter(prec_anom_pct, rep(1/5, 5), sides = 1))) %>% ungroup()

run_stats <- function(x, yr) {
  mk <- trend::mk.test(x)
  mmk <- tryCatch(modifiedmk::mmky(x), error = function(e) rep(NA_real_, 7))
  sen <- as.numeric(trend::sens.slope(x)$estimates) * 10
  pet <- tryCatch(trend::pettitt.test(x), error = function(e) NULL)
  idx <- if (!is.null(pet) && length(pet$estimate) >= 1) as.integer(pet$estimate[1]) else NA_integer_
  ok  <- !is.na(idx) && idx >= 1 && idx <= length(yr)
  data.frame(mk_tau = round(as.numeric(mk$estimates["tau"]), 3), mk_p = round(as.numeric(mk$p.value), 4),
             mmk_z = round(as.numeric(mmk[2]), 3), mmk_p = round(as.numeric(mmk[3]), 4),
             sen_per_decade = round(sen, 3), pettitt_year = if (ok) yr[idx] else NA_integer_,
             pettitt_p = if (!is.null(pet)) round(as.numeric(pet$p.value), 4) else NA_real_,
             shift_mag = if (ok && idx > 1 && idx < length(x)) round(mean(x[(idx+1):length(x)]) - mean(x[1:idx]), 2) else NA_real_)
}

specs <- list(list(col="t2m_ann_C", code="T2M", lbl="Mean Temp (T2M)"),
              list(col="tmax_ann_C", code="T2M_MAX", lbl="Max Temp (T2M_MAX)"),
              list(col="tmin_ann_C", code="T2M_MIN", lbl="Min Temp (T2M_MIN)"),
              list(col="prec_ann_mm", code="PRECTOTCORR", lbl="Precipitation"))

stats_df <- bind_rows(lapply(unique(anom_df$province_en), function(p) {
  sub <- anom_df %>% filter(province_en == p) %>% arrange(year)
  bind_rows(lapply(specs, function(sp) cbind(province_en=p, variable=sp$code, var_label=sp$lbl, run_stats(sub[[sp$col]], sub$year))))
})) %>% group_by(variable) %>%
  mutate(mmk_p_bh = round(p.adjust(mmk_p, "BH"), 4), pettitt_p_bh = round(p.adjust(pettitt_p, "BH"), 4),
         sig_star = ifelse(!is.na(mmk_p_bh) & mmk_p_bh < 0.001, "***", ifelse(!is.na(mmk_p_bh) & mmk_p_bh < 0.01, "**", ifelse(!is.na(mmk_p_bh) & mmk_p_bh < 0.05, "*", "")))) %>% ungroup()

wb <- createWorkbook()
for (nm in c("Trends_Changepoints", "Ref_1981_2010", "Annual_Anomalies")) addWorksheet(wb, nm)
writeData(wb, "Trends_Changepoints", stats_df); writeData(wb, "Ref_1981_2010", ref_df); writeData(wb, "Annual_Anomalies", anom_df)
saveWorkbook(wb, file.path(tables_dir, paste0("Stage03_Trends_", run_tag, ".xlsx")), overwrite = TRUE)

th <- theme_bw(base_size = 11) + theme(panel.grid.minor = element_blank(), strip.background = element_rect(fill = "#ECEFF1"),
                                       strip.text = element_text(face = "bold"), plot.title = element_text(face = "bold"), legend.position = "bottom")

p1 <- anom_df %>% select(province_en, year, t2m_anom_C, tmax_anom_C, tmin_anom_C) %>%
  pivot_longer(-c(province_en, year), names_to = "m", values_to = "v") %>%
  mutate(m = dplyr::case_match(m, "t2m_anom_C"~"T2M (Mean)", "tmax_anom_C"~"T2M_MAX (Day)", "tmin_anom_C"~"T2M_MIN (Night)")) %>%
  ggplot(aes(year, v, color = m)) + geom_hline(yintercept = 0, linetype = "dashed", color = "grey45") +
  geom_line(linewidth = 0.65) + geom_smooth(method = "lm", se = FALSE, linewidth = 0.45) +
  scale_color_manual(values = c("T2M (Mean)"="#1B2631", "T2M_MAX (Day)"="#D35400", "T2M_MIN (Night)"="#C0392B"), name = NULL) +
  facet_wrap(~ province_en, ncol = 3) + labs(title = "Annual Temperature Anomalies (1981-2025, Ref: 1981-2010)", x = "Year", y = "Anomaly (deg C)") + th
ggsave(file.path(figs_dir, "Fig01_Temp_Anomalies.png"), p1, width = 13.5, height = 9, dpi = 300); print(p1)

p2 <- ggplot(anom_df, aes(year)) + geom_hline(yintercept = 0, linetype = "dashed", color = "grey45") +
  geom_col(aes(y = prec_anom_pct, fill = prec_anom_pct >= 0), width = 0.72, show.legend = FALSE) +
  geom_line(aes(y = prec_roll5), color = "#111111", linewidth = 0.85) +
  scale_fill_manual(values = c("TRUE"="#1F78B4", "FALSE"="#D95F02")) +
  facet_wrap(~ province_en, ncol = 3) + labs(title = "Annual Precipitation Anomalies & 5-Yr Rolling Mean (1981-2025)", x = "Year", y = "Anomaly (%)") + th
ggsave(file.path(figs_dir, "Fig02_Prec_Anomalies.png"), p2, width = 13.5, height = 9, dpi = 300); print(p2)

p3 <- stats_df %>% group_by(variable) %>% mutate(z_sen = as.numeric(scale(sen_per_decade))) %>% ungroup() %>%
  ggplot(aes(var_label, reorder(province_en, sen_per_decade), fill = z_sen)) + geom_tile(color = "white", linewidth = 0.8) +
  geom_text(aes(label = paste0(sprintf("%.2f", sen_per_decade), sig_star)), size = 3.3, fontface = "bold") +
  scale_fill_gradient2(low = "#2166AC", mid = "#F7F7F7", high = "#B2182B", midpoint = 0, name = "Z-Sen") +
  labs(title = "Sen's Slope (per decade) & MMK BH Significance", x = NULL, y = NULL) + th + theme(axis.text.x = element_text(angle = 15, hjust = 1))
ggsave(file.path(figs_dir, "Fig03_Sens_Heatmap.png"), p3, width = 10, height = 6.5, dpi = 300); print(p3)

p4 <- stats_df %>% mutate(lbl = ifelse(is.na(pettitt_year), "NA", ifelse(!is.na(pettitt_p_bh) & pettitt_p_bh < 0.05, paste0(pettitt_year, "*"), as.character(pettitt_year)))) %>%
  ggplot(aes(var_label, province_en, fill = pettitt_year)) + geom_tile(color = "white", linewidth = 0.8) +
  geom_text(aes(label = lbl), size = 3.4, fontface = "bold") + viridis::scale_fill_viridis(option = "C", na.value = "grey85", name = "Break Year") +
  labs(title = "Pettitt Change-Point Years (1981-2025)", subtitle = "* BH p < 0.05", x = NULL, y = NULL) + th + theme(axis.text.x = element_text(angle = 15, hjust = 1))
ggsave(file.path(figs_dir, "Fig04_Pettitt_Matrix.png"), p4, width = 10, height = 6.5, dpi = 300); print(p4)

if (.Platform$OS.type == "windows") try(shell.exec(run_dir), silent = TRUE)
cat("[DONE]", run_dir, "\n")