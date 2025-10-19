# Clear environment
rm(list = ls())

# Load required packages
if (!requireNamespace("tidyverse", quietly = TRUE)) install.packages("tidyverse")
if (!requireNamespace("countrycode", quietly = TRUE)) install.packages("countrycode")
if (!requireNamespace("zoo", quietly = TRUE)) install.packages("zoo")
if (!requireNamespace("mice", quietly = TRUE)) install.packages("mice")
if (!requireNamespace("ggplot2", quietly = TRUE)) install.packages("ggplot2")

library(tidyverse)
library(countrycode)
library(zoo)
library(mice)
library(ggplot2)

# Set working directory
setwd("~/R/AI2")

# Verify file exists
if (!file.exists("WDIdataset/WDI_Data.csv")) {
  stop("WDI_Data.csv not found in WDIdataset/. Check path and name.")
}

# Load WDI Data CSV
wdi_data_raw <- tryCatch({
  read.csv("WDIdataset/WDI_Data.csv", stringsAsFactors = FALSE, na.strings = c("", "NA", ".."))
}, error = function(e) {
  stop("Error loading WDI_Data.csv: ", e$message)
})

# Log raw data details
print("WDI Data Raw dimensions:")
print(dim(wdi_data_raw))
print("WDI Data Raw columns:")
print(colnames(wdi_data_raw))
print("WDI Data Raw head:")
print(head(wdi_data_raw))
print("Unique Series.Code values:")
print(unique(wdi_data_raw$Series.Code))

# Pivot to long format
wdi_data_long <- wdi_data_raw %>%
  pivot_longer(cols = matches("^X\\d{4}\\.\\.YR\\d{4}\\.?$"), 
               names_to = "Year_str", 
               values_to = "Value") %>%
  mutate(Year = as.numeric(sub("^X(\\d{4})\\.\\.YR\\d{4}\\.?$", "\\1", Year_str))) %>%
  mutate(Value = suppressWarnings(as.numeric(Value))) %>%
  filter(!is.na(Year), Year >= 2010, Year <= 2024, !is.na(Series.Code)) %>%
  group_by(Country.Name, Country.Code, Series.Code, Year) %>%
  summarise(Value = mean(Value, na.rm = TRUE), .groups = "drop")

# Log long format details
print("Dimensions of wdi_data_long:")
print(dim(wdi_data_long))
print("NA counts in wdi_data_long:")
print(sum(is.na(wdi_data_long$Value)))
print("Unique Series.Code in long format:")
print(unique(wdi_data_long$Series.Code))
print("Head of wdi_data_long:")
print(head(wdi_data_long))

# Pivot wider without dropping series
wdi_data <- wdi_data_long %>%
  pivot_wider(names_from = Series.Code, 
              values_from = Value, 
              values_fill = NA) %>%
  mutate(country_iso = countrycode(Country.Code, "wb", "iso3c", warn = TRUE)) %>%
  filter(!is.na(country_iso), Year >= 2010, Year <= 2024) %>%
  rename(renewable_cons = `EG.FEC.RNEW.ZS`,
         renewable_elec = `EG.ELC.RNEW.ZS`,
         gdp_per_cap = `NY.GDP.PCAP.KD`,
         r_d_exp = `GB.XPD.RSDV.GD.ZS`,
         population = `SP.POP.TOTL`,
         energy_use = `EG.USE.PCAP.KG.OE`,
         co2_pc = `EN.GHG.CO2.PC.CE.AR5`)

# Log post-pivot details
print("Column names after pivot_wider:")
print(colnames(wdi_data))
print("Dimensions before imputation:")
print(dim(wdi_data))
print("NA counts before imputation:")
print(colSums(is.na(wdi_data)))
print("Head of wdi_data:")
print(head(wdi_data))

# Imputation with MICE using robust predictors
mice_data <- wdi_data %>%
  select(country_iso, Year, renewable_cons, renewable_elec, gdp_per_cap, r_d_exp, population, energy_use, co2_pc)

# Define predictor matrix to avoid collinearity
pred_matrix <- quickpred(mice_data, mincor = 0.1, exclude = c("country_iso", "Year"))
print("MICE predictor matrix:")
print(pred_matrix)

# Perform MICE imputation
mice_imp <- tryCatch({
  mice(mice_data, m = 5, maxit = 50, method = "pmm", seed = 123, printFlag = FALSE, predictorMatrix = pred_matrix)
}, error = function(e) {
  warning("MICE imputation failed: ", e$message)
  NULL
})

# If MICE fails or leaves NAs, use group-wise mean and global median imputation
if (is.null(mice_imp)) {
  wdi_data <- wdi_data %>%
    group_by(country_iso) %>%
    mutate(across(c(renewable_cons, renewable_elec, gdp_per_cap, r_d_exp, population, energy_use, co2_pc),
                  ~ifelse(is.na(.), mean(., na.rm = TRUE), .))) %>%
    ungroup() %>%
    mutate(across(c(renewable_cons, renewable_elec, gdp_per_cap, r_d_exp, population, energy_use, co2_pc),
                  ~ifelse(is.na(.), median(., na.rm = TRUE), .)))
} else {
  wdi_data_imputed <- complete(mice_imp) %>%
    mutate(country_iso = mice_data$country_iso, Year = mice_data$Year)
  wdi_data <- wdi_data %>%
    select(Country.Name, Country.Code, country_iso, Year) %>%
    left_join(wdi_data_imputed, by = c("country_iso", "Year")) %>%
    group_by(country_iso) %>%
    mutate(across(c(renewable_cons, renewable_elec, gdp_per_cap, r_d_exp, population, energy_use, co2_pc),
                  ~ifelse(is.na(.), mean(., na.rm = TRUE), .))) %>%
    ungroup() %>%
    mutate(across(c(renewable_cons, renewable_elec, gdp_per_cap, r_d_exp, population, energy_use, co2_pc),
                  ~ifelse(is.na(.), median(., na.rm = TRUE), .)))
}

# Verify data consistency
summary_vars <- wdi_data %>%
  select(renewable_cons, renewable_elec, gdp_per_cap, r_d_exp, co2_pc, population, energy_use)
print("Summary of WDI variables:")
print(summary(summary_vars))

invalid_rows <- wdi_data %>%
  filter(renewable_cons < 0 | renewable_cons > 100 |
           renewable_elec < 0 | renewable_elec > 100 |
           gdp_per_cap < 0 |
           r_d_exp < 0 | r_d_exp > 10 |
           co2_pc < 0 |
           population < 0 |
           energy_use < 0)
print("Number of invalid rows:")
print(nrow(invalid_rows))
if (nrow(invalid_rows) > 0) {
  wdi_data <- wdi_data %>%
    mutate(renewable_cons = ifelse(renewable_cons < 0 | renewable_cons > 100, NA, renewable_cons),
           renewable_elec = ifelse(renewable_elec < 0 | renewable_elec > 100, NA, renewable_elec),
           gdp_per_cap = ifelse(gdp_per_cap < 0, NA, gdp_per_cap),
           r_d_exp = ifelse(r_d_exp < 0 | r_d_exp > 10, NA, r_d_exp),
           co2_pc = ifelse(co2_pc < 0, NA, co2_pc),
           population = ifelse(population < 0, NA, population),
           energy_use = ifelse(energy_use < 0, NA, energy_use))
}

# Winsorize outliers
wdi_data <- wdi_data %>%
  mutate(renewable_cons_winsorized = ifelse(renewable_cons > quantile(renewable_cons, 0.99, na.rm = TRUE),
                                            quantile(renewable_cons, 0.99, na.rm = TRUE),
                                            ifelse(renewable_cons < quantile(renewable_cons, 0.01, na.rm = TRUE),
                                                   quantile(renewable_cons, 0.01, na.rm = TRUE), renewable_cons)),
         renewable_elec_winsorized = ifelse(renewable_elec > quantile(renewable_elec, 0.99, na.rm = TRUE),
                                            quantile(renewable_elec, 0.99, na.rm = TRUE),
                                            ifelse(renewable_elec < quantile(renewable_elec, 0.01, na.rm = TRUE),
                                                   quantile(renewable_elec, 0.01, na.rm = TRUE), renewable_elec)),
         gdp_per_cap_winsorized = ifelse(gdp_per_cap > quantile(gdp_per_cap, 0.99, na.rm = TRUE),
                                         quantile(gdp_per_cap, 0.99, na.rm = TRUE),
                                         ifelse(gdp_per_cap < quantile(gdp_per_cap, 0.01, na.rm = TRUE),
                                                quantile(gdp_per_cap, 0.01, na.rm = TRUE), gdp_per_cap)),
         co2_pc_winsorized = ifelse(co2_pc > quantile(co2_pc, 0.99, na.rm = TRUE),
                                    quantile(co2_pc, 0.99, na.rm = TRUE),
                                    ifelse(co2_pc < quantile(co2_pc, 0.01, na.rm = TRUE),
                                           quantile(co2_pc, 0.01, na.rm = TRUE), co2_pc)),
         r_d_exp_winsorized = ifelse(r_d_exp > quantile(r_d_exp, 0.99, na.rm = TRUE),
                                     quantile(r_d_exp, 0.99, na.rm = TRUE),
                                     ifelse(r_d_exp < quantile(r_d_exp, 0.01, na.rm = TRUE),
                                            quantile(r_d_exp, 0.01, na.rm = TRUE), r_d_exp)),
         population_winsorized = ifelse(population > quantile(population, 0.99, na.rm = TRUE),
                                        quantile(population, 0.99, na.rm = TRUE),
                                        ifelse(population < quantile(population, 0.01, na.rm = TRUE),
                                               quantile(population, 0.01, na.rm = TRUE), population)),
         energy_use_winsorized = ifelse(energy_use > quantile(energy_use, 0.99, na.rm = TRUE),
                                        quantile(energy_use, 0.99, na.rm = TRUE),
                                        ifelse(energy_use < quantile(energy_use, 0.01, na.rm = TRUE),
                                               quantile(energy_use, 0.01, na.rm = TRUE), energy_use)))

# Extrapolate 2025
if (!2025 %in% wdi_data$Year) {
  wdi_2025 <- wdi_data %>%
    group_by(country_iso) %>%
    filter(Year == max(Year)) %>%
    mutate(Year = 2025)
  wdi_data <- bind_rows(wdi_data, wdi_2025) %>%
    arrange(country_iso, Year)
}

# Final checks
na_counts_post <- colSums(is.na(wdi_data))
na_percent_post <- colMeans(is.na(wdi_data)) * 100
print("NA counts after imputation and winsorizing:")
print(na_counts_post)
print("Percentage of missing values after imputation and winsorizing:")
print(na_percent_post)
print("Summary of key variables:")
print(summary(wdi_data[, c("renewable_cons", "gdp_per_cap", "co2_pc")]))

# Visualizations
top_countries <- c("USA", "CHN", "DEU", "GBR", "JPN", "IND", "BRA", "CAN", "AUS", "FRA")
plot_data <- wdi_data %>%
  filter(country_iso %in% top_countries)
ggplot(plot_data, aes(x = Year, y = renewable_cons, color = country_iso)) +
  geom_line() +
  labs(title = "Renewable Energy Consumption Trends (2010–2025)", x = "Year", y = "Renewable Consumption (%)") +
  theme_minimal()
ggsave("WDIdataset/renewable_cons_trends.png")

ggplot(wdi_data, aes(x = renewable_cons)) +
  geom_histogram(bins = 30, fill = "blue", color = "black") +
  labs(title = "Distribution of Renewable Energy Consumption (2010–2025)", x = "Renewable Consumption (%)") +
  theme_minimal()
ggsave("WDIdataset/renewable_cons_histogram.png")

# Export
write.csv(wdi_data, "WDIdataset/preprocessed_wdi_2010_2025_v2.csv", row.names = FALSE)
print("Preprocessed WDI data exported to WDIdataset/preprocessed_wdi_2010_2025_v2.csv")
print("Final data dimensions:")
print(dim(wdi_data))
print("Final variance of renewable_cons:")
print(var(wdi_data$renewable_cons, na.rm = TRUE))