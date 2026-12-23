# Climate Change, Multiscalar Drought Dynamics and Compound Hot–Dry Extremes in Southeastern Türkiye (1981–2025)

### A NASA POWER-Based Assessment

**Prepared by: Ahmet Solmaz**

---

## 1. Research Overview

Climate change is altering temperature and precipitation regimes, increasing the potential for more frequent and persistent drought conditions and extreme heat events in many regions. The interaction between elevated temperatures and precipitation deficits can intensify hydroclimatic stress and produce compound hot–dry extremes.

Southeastern Türkiye is an important geographical setting for investigating these processes because of its climatic characteristics, seasonal precipitation variability, and exposure to high temperatures and water-related environmental pressures.

This research investigates the temporal dynamics of climate variability, meteorological drought, hydroclimatic drought, and compound hot–dry extremes across nine provinces of Southeastern Türkiye during the 1981–2025 period.

The study uses daily meteorological data obtained from the NASA Prediction of Worldwide Energy Resources (NASA POWER) database. Multiple drought indicators, climate extreme indices, non-parametric trend tests, change-point detection, and dependence analysis will be integrated into a consistent analytical framework.

The primary objective is to determine how drought characteristics and compound hot–dry conditions have evolved over the study period and whether their temporal behaviour differs among the provinces.

## 2. Research Area

The study covers nine provinces in Southeastern Türkiye:

- Adıyaman
- Batman
- Diyarbakır
- Gaziantep
- Kilis
- Mardin
- Siirt
- Şanlıurfa
- Şırnak

The analysis will be conducted separately for each province to identify regional differences in temperature trends, precipitation variability, drought characteristics, and compound extreme events.

Provincial coordinates and corresponding NASA POWER grid locations will be documented to ensure reproducibility.

## 3. Research Period

**1981–2025**

The study will use daily meteorological data wherever available. Daily observations will be aggregated into monthly and annual series when required by the statistical methods.

The 1981–2010 period will be used as the reference period for calculating climate anomalies and percentile-based temperature thresholds, subject to data availability and quality control.

## 4. Data Source

### NASA POWER

The sole primary meteorological data source for the research is the NASA Prediction of Worldwide Energy Resources (NASA POWER) project.

Official data portal:

https://power.larc.nasa.gov/

NASA POWER provides meteorological and solar-related datasets that can be accessed through its application programming interface (API). The daily data will be downloaded programmatically using the R statistical environment.

### Meteorological Variables

| Variable | NASA POWER Parameter | Application |
|---|---|---|
| Daily mean temperature | T2M | Temperature variability |
| Daily maximum temperature | T2M_MAX | Heat extremes |
| Daily minimum temperature | T2M_MIN | Nighttime temperature |
| Daily precipitation | PRECTOTCORR | Meteorological drought |
| Relative humidity | RH2M | Atmospheric moisture |
| Wind speed at 10 m | WS10M | Supporting atmospheric analysis |
| Surface solar radiation | ALLSKY_SFC_SW_DWN | Evapotranspiration estimation |

The availability, temporal coverage, units, and quality of each parameter will be checked before the analysis.

**Data-source principle:** All principal climate and drought analyses will be based on NASA POWER. Other datasets will not be mixed into the primary analysis. Independent datasets may be considered separately for optional validation.

## 5. Research Objectives

The research has the following objectives:

1. To identify long-term temperature and precipitation trends across the nine provinces.
2. To quantify changes in meteorological drought using multiple timescales of the Standardized Precipitation Index (SPI).
3. To investigate hydroclimatic drought using the Standardized Precipitation Evapotranspiration Index (SPEI).
4. To determine changes in drought frequency, duration, severity, and intensity.
5. To evaluate the temporal evolution of extreme temperature conditions.
6. To identify the occurrence and persistence of compound hot–dry events.
7. To examine the dependence structure between temperature extremes and drought conditions.
8. To compare drought and compound extreme characteristics among the nine provinces.
9. To identify possible temporal change points in temperature, precipitation, and drought-index series.

## 6. Methodology

### 6.1. Data Acquisition and Quality Control

Daily meteorological data will be retrieved from NASA POWER using the R environment.

The data-processing stage will include:

- API-based data acquisition.
- Date and temporal consistency checks.
- Missing-value identification.
- Detection of physically implausible values.
- Verification of measurement units.
- Daily-to-monthly and daily-to-annual aggregation.
- Separate provincial datasets and a consolidated analytical dataset.

Precipitation will be aggregated into monthly totals, while temperature variables will be summarized using appropriate monthly statistics.

### 6.2. Temperature and Precipitation Anomaly Analysis

Temperature and precipitation anomalies will be calculated to examine deviations from the reference climatological period.

The analysis will identify:

- Annual temperature anomalies.
- Monthly temperature anomalies.
- Annual precipitation anomalies.
- Monthly precipitation anomalies.
- Temporal variability and differences among provinces.

### 6.3. Mann–Kendall Trend Test

The Mann–Kendall non-parametric test will be applied to evaluate monotonic trends in temperature, precipitation, drought indices, and selected extreme-event indicators.

Statistical significance will be assessed using appropriate significance levels. Autocorrelation effects will be examined to avoid misleading trend interpretations.

### 6.4. Sen's Slope Estimator

Sen's slope will be used to estimate the magnitude and direction of long-term trends.

Results will be reported in suitable units, such as:

- °C per year for temperature.
- mm per year for precipitation.
- Index units per year for standardized drought indicators.

### 6.5. Pettitt Change-Point Test

The Pettitt test will be applied to identify potential change points in the temporal distribution of climate variables and drought indices.

Where statistically supported, pre-change and post-change periods will be compared to investigate shifts in climatic behaviour.

## 7. Multiscalar Drought Assessment

A central component of this research is the combined application of SPI and SPEI.

### 7.1. Standardized Precipitation Index (SPI)

SPI will be calculated using monthly precipitation totals.

The following accumulation timescales will be examined:

- SPI-1
- SPI-3
- SPI-6
- SPI-12

These timescales will provide information about short-, medium-, and long-term meteorological drought variability.

### 7.2. Standardized Precipitation Evapotranspiration Index (SPEI)

SPEI will be calculated using the climatic water balance:

**D = P − PET**

Where:

- P represents precipitation.
- PET represents potential evapotranspiration.
- D represents the climatic water balance.

The following timescales will be evaluated:

- SPEI-1
- SPEI-3
- SPEI-6
- SPEI-12

Potential evapotranspiration will primarily be estimated using the FAO-56 Penman–Monteith approach if the required meteorological variables and temporal inputs are available and suitable. An alternative temperature-based method, such as Hargreaves, will be considered where necessary. PET method sensitivity will be documented.

### 7.3. Drought Classification

SPI and SPEI values will be classified using the following standard categories:

| Index Value | Drought Category |
|---|---|
| ≥ 2.00 | Extremely wet |
| 1.50 to 1.99 | Severely wet |
| 1.00 to 1.49 | Moderately wet |
| −0.99 to 0.99 | Near normal |
| −1.00 to −1.49 | Moderate drought |
| −1.50 to −1.99 | Severe drought |
| ≤ −2.00 | Extreme drought |

### 7.4. Drought Characteristics

Drought events will be evaluated through four principal characteristics:

**Drought frequency:** The number and proportion of drought months within the study period.

**Drought duration:** The number of consecutive months during which the drought threshold is maintained.

**Drought severity:** The cumulative magnitude of negative drought-index values during an event.

**Drought intensity:** The average drought severity per month within an identified drought event.

These indicators will be calculated for SPI and SPEI to identify differences between precipitation-driven drought and drought conditions associated with atmospheric evaporative demand.

## 8. Extreme Temperature Analysis

Temperature extremes will be examined using percentile-based indicators.

### TX90p

The percentage of days when daily maximum temperature exceeds the calendar-day 90th percentile threshold will be calculated.

### Heatwave Characteristics

Heatwave events will be identified using a consistent percentile-based definition and minimum-duration criterion.

The analysis will investigate:

- Heatwave frequency.
- Heatwave duration.
- Heatwave days per year.
- Changes in the temporal distribution of heatwave events.

Temperature thresholds will be calculated using the reference climatological period, with appropriate treatment of seasonal variation.

## 9. Compound Hot–Dry Extreme Analysis

The study will investigate the simultaneous occurrence of extreme heat and drought conditions.

Compound events will be identified by combining:

- Extreme temperature conditions represented by TX90p.
- Drought conditions represented primarily by SPEI-3.
- SPI-3 as a precipitation-based comparison indicator.

A compound hot–dry event will be defined using an explicitly documented temporal matching procedure between monthly drought conditions and daily extreme-temperature occurrences.

The analysis will examine:

- Annual compound-event frequency.
- Number of hot days occurring under drought conditions.
- Duration and persistence of compound conditions.
- Seasonal distribution.
- Differences among the nine provinces.

Alternative drought thresholds will be examined in sensitivity analyses.

## 10. Dependence and Joint Probability Analysis

Copula-based analysis will be used to investigate the statistical dependence between extreme temperature conditions and drought indicators.

Candidate copula families may include:

- Gaussian Copula.
- Clayton Copula.
- Gumbel Copula.

Model selection will consider information criteria such as AIC and BIC, together with goodness-of-fit assessment and the suitability of each model for the observed dependence structure.

The analysis will investigate joint probabilities and the potential differences in dependence between selected subperiods.

Copula results will be interpreted as statistical dependence, not as evidence of causality.

## 11. Statistical Comparison and Robustness

To improve the reliability of the results, the study will include:

- Examination of serial autocorrelation.
- Appropriate trend-test corrections where required.
- Multiple-testing adjustment using the Benjamini–Hochberg procedure.
- Sensitivity analysis using alternative drought thresholds.
- Comparison of SPI and SPEI timescales.
- Assessment of alternative PET estimation methods.
- Evaluation of differences between reference and later periods.

## 12. Expected Scientific Contributions

The research is designed to contribute to the understanding of climate-change-related drought and compound extreme events in Southeastern Türkiye.

Its principal contributions will include:

1. A multiscalar assessment of meteorological and hydroclimatic drought across nine provinces.
2. A comparison of precipitation-driven drought and evaporative-demand-related drought.
3. Quantification of drought frequency, duration, severity, and intensity.
4. An assessment of changing extreme-temperature characteristics.
5. Identification of compound hot–dry events and their temporal persistence.
6. An investigation of the dependence between temperature extremes and drought conditions.
7. A comparative regional assessment based on a consistent NASA POWER data framework.

The study will distinguish between observed statistical trends and possible physical explanations. The results will not be interpreted as direct evidence of causality.

## 13. Software and Reproducibility

The analyses will be conducted in R.

The project will include reproducible scripts for:

- NASA POWER API data acquisition.
- Data cleaning and quality control.
- Monthly and annual aggregation.
- Temperature and precipitation anomaly calculations.
- SPI and SPEI estimation.
- PET estimation.
- Mann–Kendall trend analysis.
- Sen's slope estimation.
- Pettitt change-point detection.
- Drought-event characterization.
- Extreme temperature analysis.
- Compound hot–dry event identification.
- Copula-based dependence analysis.
- Statistical visualization and export of results.

All figures, analytical tables, and processed outputs will be organized within the GitHub repository.

## 14. Planned Figures and Tables

The following outputs are planned:

1. Study-area and provincial data description.
2. Annual temperature anomaly time series.
3. Annual precipitation anomaly time series.
4. Mann–Kendall and Sen's slope summary.
5. Pettitt change-point results.
6. SPI-1, SPI-3, SPI-6, and SPI-12 time series.
7. SPEI-1, SPEI-3, SPEI-6, and SPEI-12 time series.
8. Provincial drought-frequency comparisons.
9. Drought-duration and severity comparisons.
10. Heatwave frequency and duration figures.
11. Compound hot–dry event frequency and persistence.
12. Copula dependence and joint probability figures.
13. Comprehensive provincial statistical results.

## 15. Data Limitations

NASA POWER meteorological products are derived from satellite observations, modelling systems, and associated data-assimilation products. They should not be treated as direct equivalents of ground-based meteorological station observations.

The spatial resolution of the selected NASA POWER products may not fully represent local topographic and climatic variability. Provincial point extractions will therefore be interpreted as grid-based estimates rather than complete areal averages.

The study will document the selected coordinates, grid-cell representation, data limitations, and processing procedures.

Independent observational or reanalysis datasets may be used in a separate validation exercise if suitable data become available. They will not be mixed into the primary NASA POWER-based analytical dataset.

## 16. Research Status

This repository documents the research design and planned analytical framework.

Numerical results, statistical interpretations, and conclusions will be added after the completion of data acquisition, quality control, and statistical analyses.

No empirical findings are claimed before the analyses have been completed.

## 17. Researcher

**Prepared by: Ahmet Solmaz**

**Academic Background**

- Dicle University — Geography Teaching (2018–2022)
- Harran University — Master's Degree in Geography (2023–2026)

**Research Interests**

- Geography
- Climatology
- Climate Variability and Change
- Meteorological and Hydroclimatic Drought
- Compound Climate Extremes
- Temperature Anomalies
- Environmental Geography
- Climate Risk Analysis

---

**Primary Data Source:** NASA Prediction of Worldwide Energy Resources (NASA POWER)

**Study Period:** 1981–2025

**Study Region:** Southeastern Türkiye

**Statistical Environment:** R

**Research Focus:** Climate Change, Multiscalar Drought, and Compound Hot–Dry Extremes
