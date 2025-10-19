# Clear environment
rm(list = ls())

# Load required packages
if (!requireNamespace("tidyverse", quietly = TRUE)) install.packages("tidyverse")
if (!requireNamespace("plm", quietly = TRUE)) install.packages("plm")
if (!requireNamespace("forecast", quietly = TRUE)) install.packages("forecast")
if (!requireNamespace("ggplot2", quietly = TRUE)) install.packages("ggplot2")
if (!requireNamespace("countrycode", quietly = TRUE)) install.packages("countrycode")
if (!requireNamespace("zoo", quietly = TRUE)) install.packages("zoo")
if (!requireNamespace("tseries", quietly = TRUE)) install.packages("tseries")
if (!requireNamespace("mice", quietly = TRUE)) install.packages("mice")
if (!requireNamespace("car", quietly = TRUE)) install.packages("car")
if (!requireNamespace("lmtest", quietly = TRUE)) install.packages("lmtest")
if (!requireNamespace("sandwich", quietly = TRUE)) install.packages("sandwich")
if (!requireNamespace("cluster", quietly = TRUE)) install.packages("cluster")
if (!requireNamespace("caret", quietly = TRUE)) install.packages("caret")
if (!requireNamespace("ranger", quietly = TRUE)) install.packages("ranger")
if (!requireNamespace("broom", quietly = TRUE)) install.packages("broom")

library(tidyverse)
library(plm)
library(forecast)
library(ggplot2)
library(countrycode)
library(zoo)
library(tseries)
library(mice)
library(car)
library(lmtest)
library(sandwich)
library(cluster)
library(caret)
library(ranger)
library(broom)

# Set working directory
setwd("~/AI_Renewable_Energy_Project/AI2")

# Create images folder
if (!dir.exists("images")) {
  dir.create("images")
}

# 1. Data Import
if (!file.exists("WDIdataset/preprocessed_wdi_2010_2025_v2.csv")) {
  stop("preprocessed_wdi_2010_2025_v2.csv not found in WDIdataset/. Check path and name.")
}
if (!file.exists("WDIdataset/scopus_data_10000.csv")) {
  stop("Scopus CSV not found. Update path in script.")
}

wdi_data <- tryCatch({
  read.csv("WDIdataset/preprocessed_wdi_2010_2025_v2.csv", stringsAsFactors = FALSE, na.strings = c("", "NA", ".."))
}, error = function(e) {
  stop("Error loading WDI CSV: ", e$message)
})

scopus_data <- tryCatch({
  read.csv("WDIdataset/scopus_data_10000.csv", stringsAsFactors = FALSE, na.strings = c("", "NA"))
}, error = function(e) {
  stop("Error loading Scopus CSV: ", e$message)
})

# 2. Check WDI Data
print("WDI data columns:")
print(colnames(wdi_data))
print("WDI data head:")
print(head(wdi_data))
print("NA counts in WDI data:")
print(colSums(is.na(wdi_data)))
print("Summary of renewable_cons:")
print(summary(wdi_data$renewable_cons))
print("Variance of renewable_cons:")
print(var(wdi_data$renewable_cons, na.rm = TRUE))

# Check if renewable_cons is usable
use_renewable <- sum(!is.na(wdi_data$renewable_cons)) > 0 && var(wdi_data$renewable_cons, na.rm = TRUE) > 0
dependent_var <- if (use_renewable) "renewable_cons" else "co2_pc_winsorized"
print(paste("Dependent variable for modeling:", dependent_var))

# 3. Preprocess WDI Data
wdi_data <- wdi_data %>%
  filter(Year >= 2010 & Year <= 2025) %>%
  mutate(across(c(renewable_cons, renewable_elec, gdp_per_cap, r_d_exp, population, energy_use, co2_pc,
                  renewable_cons_winsorized, renewable_elec_winsorized, gdp_per_cap_winsorized,
                  r_d_exp_winsorized, population_winsorized, energy_use_winsorized, co2_pc_winsorized),
                as.numeric)) %>%
  group_by(country_iso) %>%
  mutate(across(c(renewable_cons, gdp_per_cap, co2_pc, co2_pc_winsorized),
                ~ifelse(is.na(.), mean(., na.rm = TRUE), .), .names = "{.col}_imputed")) %>%
  ungroup() %>%
  mutate(across(c(renewable_cons_imputed, gdp_per_cap_imputed, co2_pc_imputed, co2_pc_winsorized_imputed),
                ~ifelse(is.na(.), mean(., na.rm = TRUE), .))) %>%
  filter(!is.na(!!sym(paste0(dependent_var, "_imputed"))))

print("WDI data after preprocessing:")
print(head(wdi_data))
print("Summary of dependent variable (imputed):")
print(summary(wdi_data[[paste0(dependent_var, "_imputed")]]))
print("Variance of dependent variable (imputed):")
print(var(wdi_data[[paste0(dependent_var, "_imputed")]], na.rm = TRUE))

# 4. Preprocess Scopus Data
print("Scopus data columns:")
print(colnames(scopus_data))

scopus_agg <- scopus_data %>%
  mutate(Year = as.numeric(Year)) %>%
  filter(Year >= 2010 & Year <= 2025, !is.na(Year)) %>%
  mutate(country_iso = countrycode(Affiliations, "country.name", "iso3c", warn = FALSE)) %>%
  filter(!is.na(country_iso)) %>%
  group_by(country_iso, Year) %>%
  summarise(ai_pub_count = n(),
            ai_citations = sum(Cited.by, na.rm = TRUE),
            .groups = "drop") %>%
  mutate(across(c(ai_pub_count, ai_citations), ~ifelse(is.na(.), 0, .))) %>%
  arrange(country_iso, Year) %>%
  group_by(country_iso) %>%
  mutate(ai_pub_lag1 = lag(ai_pub_count, 1, default = 0)) %>%
  ungroup()

print("Scopus aggregated data:")
print(head(scopus_agg))

# 5. Merge Datasets
merged_data <- wdi_data %>%
  left_join(scopus_agg, by = c("country_iso", "Year")) %>%
  mutate(across(c(ai_pub_count, ai_citations, ai_pub_lag1), ~ifelse(is.na(.), 0, .))) %>%
  filter(!is.na(!!sym(paste0(dependent_var, "_imputed"))))

print("Merged data head:")
print(head(merged_data))
print("NA counts in merged data:")
print(colSums(is.na(merged_data)))
print("Summary of dependent variable in merged data:")
print(summary(merged_data[[paste0(dependent_var, "_imputed")]]))
print("Variance of dependent variable in merged data:")
print(var(merged_data[[paste0(dependent_var, "_imputed")]], na.rm = TRUE))

# 6. Additional Preprocessing
merged_data <- merged_data %>%
  mutate(across(c(ai_pub_count, ai_pub_lag1, gdp_per_cap_imputed, co2_pc_imputed),
                ~ifelse(. > quantile(., 0.99, na.rm = TRUE), quantile(., 0.99, na.rm = TRUE),
                        ifelse(. < quantile(., 0.01, na.rm = TRUE), quantile(., 0.01, na.rm = TRUE), .)))) %>%
  mutate(ai_pub_count_log = log(ai_pub_count + 1),
         ai_pub_lag1_log = log(ai_pub_lag1 + 1),
         gdp_per_cap_log = log(gdp_per_cap_imputed + 1),
         dependent_log = log(!!sym(paste0(dependent_var, "_imputed")) + 1)) %>%
  distinct(country_iso, Year, .keep_all = TRUE)

# Balance panel
all_years <- seq(2010, 2025)
all_countries <- unique(merged_data$country_iso)
balanced_grid <- expand.grid(country_iso = all_countries, Year = all_years)
merged_data <- balanced_grid %>%
  left_join(merged_data, by = c("country_iso", "Year")) %>%
  group_by(country_iso) %>%
  mutate(across(where(is.numeric), ~ifelse(is.na(.), mean(., na.rm = TRUE), .))) %>%
  ungroup() %>%
  group_by(country_iso) %>%
  filter(n() >= 3) %>%
  ungroup()

if (var(merged_data[[paste0(dependent_var, "_imputed")]], na.rm = TRUE) == 0) {
  stop("Dependent variable has zero variance after balancing; check input data.")
}

print("Merged data after balancing:")
print(summary(merged_data))
print("Summary of dependent variable after balancing:")
print(summary(merged_data[[paste0(dependent_var, "_imputed")]]))
print("Variance of dependent variable after balancing:")
print(var(merged_data[[paste0(dependent_var, "_imputed")]], na.rm = TRUE))

# 7. Stationarity Test
usa_data <- merged_data %>% filter(country_iso == "USA")
if (nrow(usa_data) > 0 && !all(is.na(usa_data[[paste0(dependent_var, "_imputed")]])) &&
    var(usa_data[[paste0(dependent_var, "_imputed")]], na.rm = TRUE) > 0) {
  print("ADF test for USA dependent variable:")
  suppressWarnings(print(adf.test(na.omit(usa_data[[paste0(dependent_var, "_imputed")]]))))
} else {
  warning("Insufficient data or zero variance for USA stationarity test.")
}

# 8. Correlation Matrix
cor_vars <- merged_data %>%
  select(!!sym(paste0(dependent_var, "_imputed")), gdp_per_cap_imputed, co2_pc_imputed, ai_pub_count, ai_pub_lag1) %>%
  select_if(~var(., na.rm = TRUE) > 0)
if (ncol(cor_vars) > 1) {
  cor_matrix <- cor(cor_vars, use = "pairwise.complete.obs")
  print("Correlation matrix:")
  print(cor_matrix)
} else {
  warning("Too few variables with non-zero variance for correlation matrix.")
}

# 9. MICE Imputation
if (any(is.na(merged_data$gdp_per_cap_imputed)) || any(is.na(merged_data$co2_pc_imputed))) {
  impute_vars <- merged_data %>%
    select(gdp_per_cap_imputed, co2_pc_imputed) %>%
    mice(m = 5, maxit = 5, method = "pmm", seed = 123, print = FALSE) %>%
    complete()
  merged_data$gdp_per_cap_imputed <- impute_vars$gdp_per_cap_imputed
  merged_data$co2_pc_imputed <- impute_vars$co2_pc_imputed
  print("MICE imputation completed successfully.")
} else {
  print("No MICE imputation needed.")
}

# 10. VIF
vif_data <- merged_data %>%
  select(!!sym(paste0(dependent_var, "_imputed")), ai_pub_lag1, gdp_per_cap_imputed, co2_pc_imputed) %>%
  na.omit()
if (nrow(vif_data) >= 10 && var(vif_data[[paste0(dependent_var, "_imputed")]], na.rm = TRUE) > 0) {
  vif_model <- lm(as.formula(paste0(dependent_var, "_imputed ~ ai_pub_lag1 + gdp_per_cap_imputed + co2_pc_imputed")), data = vif_data)
  print("VIF values:")
  print(vif(vif_model))
} else {
  warning("Too few complete cases or zero variance for VIF; proceeding without multicollinearity check.")
}

# 11. Model Data Preparation
model_data <- merged_data %>%
  drop_na(!!sym(paste0(dependent_var, "_imputed")), gdp_per_cap_imputed, co2_pc_imputed, ai_pub_count, ai_pub_lag1) %>%
  group_by(country_iso) %>%
  filter(n() >= 3) %>%
  ungroup() %>%
  distinct(country_iso, Year, .keep_all = TRUE)

print("Model data dimensions:")
print(dim(model_data))
print("Summary of dependent variable in model_data:")
print(summary(model_data[[paste0(dependent_var, "_imputed")]]))
print("Variance of dependent variable in model_data:")
print(var(model_data[[paste0(dependent_var, "_imputed")]], na.rm = TRUE))

# 12. Panel Data
panel_data <- tryCatch({
  pdata.frame(model_data, index = c("country_iso", "Year"))
}, error = function(e) {
  stop("Failed to create panel_data: ", e$message)
})

# 13. High-GDP Subset
high_gdp_countries <- model_data %>%
  group_by(country_iso) %>%
  summarise(mean_gdp = mean(gdp_per_cap_imputed, na.rm = TRUE)) %>%
  filter(mean_gdp > quantile(mean_gdp, 0.1, na.rm = TRUE)) %>%
  pull(country_iso)

model_data_high_gdp <- model_data %>%
  filter(country_iso %in% high_gdp_countries) %>%
  mutate(gdp_per_cap_scaled = scale(gdp_per_cap_imputed),
         co2_pc_scaled = scale(co2_pc_imputed),
         ai_pub_squared = ai_pub_count^2) %>%
  distinct(country_iso, Year, .keep_all = TRUE)

panel_data_high_gdp <- tryCatch({
  pdata.frame(model_data_high_gdp, index = c("country_iso", "Year"))
}, error = function(e) {
  stop("Failed to create panel_data_high_gdp: ", e$message)
})

print("High-GDP model data dimensions:")
print(dim(model_data_high_gdp))
print("Summary of dependent variable in high-GDP data:")
print(summary(model_data_high_gdp[[paste0(dependent_var, "_imputed")]]))

# 14. Visualizations
# Line plot
global_trends <- merged_data %>%
  group_by(Year) %>%
  summarise(mean_dependent = mean(!!sym(paste0(dependent_var, "_imputed")), na.rm = TRUE),
            mean_ai_pub = mean(ai_pub_count, na.rm = TRUE))
ggplot(global_trends, aes(x = Year)) +
  geom_line(aes(y = mean_dependent, color = dependent_var)) +
  geom_line(aes(y = mean_ai_pub / 10, color = "AI Publications (scaled)")) +
  labs(title = paste("Global Trends:", dependent_var, "and AI Research"),
       y = dependent_var, color = "Metric") +
  scale_y_continuous(sec.axis = sec_axis(~ . * 10, name = "AI Publications")) +
  theme_minimal()
ggsave(file.path("images", "global_trends.png"))

# Bar plot
top_countries_ai <- merged_data %>%
  group_by(country_iso) %>%
  summarise(avg_ai_pub = mean(ai_pub_count, na.rm = TRUE)) %>%
  arrange(desc(avg_ai_pub)) %>%
  head(10)
ggplot(top_countries_ai, aes(x = reorder(country_iso, avg_ai_pub), y = avg_ai_pub)) +
  geom_bar(stat = "identity", fill = "steelblue") +
  labs(title = "Top 10 Countries by Average AI Publications", x = "Country", y = "Average Publications") +
  theme_minimal() +
  coord_flip()
ggsave(file.path("images", "top_countries_ai_bar.png"))

# Correlation heatmap
if (ncol(cor_vars) > 1) {
  cor_data <- as.data.frame(cor_matrix)
  cor_data$Var1 <- rownames(cor_data)
  cor_long <- cor_data %>%
    pivot_longer(-Var1, names_to = "Var2", values_to = "Correlation") %>%
    filter(!is.na(Correlation))
  ggplot(cor_long, aes(x = Var1, y = Var2, fill = Correlation)) +
    geom_tile(color = "white") +
    geom_text(aes(label = round(Correlation, 2)), color = "black") +
    scale_fill_gradient2(low = "blue", mid = "white", high = "red", midpoint = 0) +
    labs(title = "Correlation Heatmap of Key Variables") +
    theme_minimal() +
    coord_fixed()
  ggsave(file.path("images", "correlation_heatmap.png"))
}

# 15. Models
# Model 1: High-GDP Fixed Effects
if (nrow(panel_data_high_gdp) > 0) {
  tryCatch({
    regression_high_gdp <- plm(as.formula(paste0(dependent_var, "_imputed ~ ai_pub_count + gdp_per_cap_scaled + co2_pc_scaled")),
                               data = panel_data_high_gdp, model = "within")
    print("Summary of high-GDP fixed effects model:")
    print(summary(regression_high_gdp))
  }, error = function(e) {
    warning("High-GDP model failed: ", e$message, "; trying simplified model.")
    tryCatch({
      regression_high_gdp <- plm(as.formula(paste0(dependent_var, "_imputed ~ ai_pub_count")),
                                 data = panel_data_high_gdp, model = "within")
      print("Summary of simplified high-GDP model:")
      print(summary(regression_high_gdp))
    }, error = function(e2) {
      warning("Simplified high-GDP model failed: ", e2$message)
    })
  })
} else {
  warning("No data in panel_data_high_gdp; skipping high-GDP model.")
  
}




# Model 2: Fixed Effects
if (nrow(panel_data) > 0) {
  tryCatch({
    improved_regression <- plm(as.formula(paste0(dependent_var, "_imputed ~ ai_pub_count + gdp_per_cap_scaled + co2_pc_scaled")),
                               data = panel_data, model = "within")
    print("Summary of fixed effects model:")
    print(summary(improved_regression))
  }, error = function(e) {
    warning("Fixed effects model failed: ", e$message)
  })
} else {
  warning("No data in panel_data; skipping fixed effects model.")
}

# Model 3: Fixed Effects with Lags
if (nrow(panel_data) > 0) {
  tryCatch({
    improved_regression_v2 <- plm(as.formula(paste0(dependent_var, "_imputed ~ ai_pub_lag1 + ai_pub_count + gdp_per_cap_scaled + co2_pc_scaled")),
                                  data = panel_data, model = "within")
    print("Summary of fixed effects with lags model:")
    print(summary(improved_regression_v2))
  }, error = function(e) {
    warning("Fixed effects with lags model failed: ", e$message)
  })
} else {
  warning("No data in panel_data; skipping fixed effects with lags model.")
}

# Model 4: Log-Transformed
model_data_log <- model_data %>%
  drop_na(dependent_log, gdp_per_cap_imputed, co2_pc_imputed) %>%
  group_by(country_iso) %>%
  filter(n() >= 3) %>%
  ungroup()
if (nrow(model_data_log) > 0 && var(model_data_log$dependent_log, na.rm = TRUE) > 0) {
  panel_data_log <- tryCatch({
    pdata.frame(model_data_log, index = c("country_iso", "Year"))
  }, error = function(e) {
    warning("Failed to create panel_data_log: ", e$message)
    NULL
  })
  if (!is.null(panel_data_log)) {
    tryCatch({
      regression_log <- plm(dependent_log ~ ai_pub_count + gdp_per_cap_imputed + co2_pc_imputed,
                            data = panel_data_log, model = "within")
      print("Summary of log-transformed model:")
      print(summary(regression_log))
    }, error = function(e) {
      warning("Log-transformed model failed: ", e$message)
    })
  }
} else {
  warning("No non-NA cases or zero variance for log-transformed model.")
}

# Model 5: Random Effects
if (nrow(panel_data) > 0) {
  tryCatch({
    random_model <- plm(as.formula(paste0(dependent_var, "_imputed ~ ai_pub_count + gdp_per_cap_scaled + co2_pc_scaled")),
                        data = panel_data, model = "random")
    print("Summary of random effects model:")
    print(summary(random_model))
    if (exists("improved_regression")) {
      print("Hausman test:")
      print(phtest(improved_regression, random_model))
    }
  }, error = function(e) {
    warning("Random effects model failed: ", e$message)
  })
} else {
  warning("No data in panel_data; skipping random effects model.")
}

# Model 6: ARIMA for USA
usa_data <- model_data %>% filter(country_iso == "USA") %>% arrange(Year)
if (nrow(usa_data) >= 10 && var(usa_data[[paste0(dependent_var, "_imputed")]], na.rm = TRUE) > 0) {
  ts_data <- ts(usa_data[[paste0(dependent_var, "_imputed")]], start = min(usa_data$Year), frequency = 1)
  tryCatch({
    arima_model <- auto.arima(ts_data, seasonal = FALSE)
    print("Summary of ARIMA model:")
    print(summary(arima_model))
    forecast_arima <- forecast(arima_model, h = 5)
    plot(forecast_arima, main = paste("ARIMA Forecast for USA", dependent_var))
    ggsave(file.path("images", "usa_arima_forecast.png"))
  }, error = function(e) {
    warning("ARIMA model failed: ", e$message)
  })
} else {
  warning("Insufficient data or zero variance for USA ARIMA model.")
}

# Model 7: K-means Clustering
cluster_vars <- c(paste0(dependent_var, "_imputed"), "ai_pub_count", "gdp_per_cap_imputed")
cluster_data <- model_data %>%
  select(all_of(cluster_vars)) %>%
  na.omit() %>%
  scale()
if (nrow(cluster_data) >= 3) {
  wss <- sapply(1:min(10, nrow(cluster_data)), function(k) kmeans(cluster_data, k, nstart = 10)$tot.withinss)
  ggplot(data.frame(k = 1:min(10, nrow(cluster_data)), wss = wss), aes(x = k, y = wss)) +
    geom_line() +
    labs(title = "Elbow Method for Optimal K", x = "Number of Clusters", y = "Within-Cluster Sum of Squares") +
    theme_minimal()
  ggsave(file.path("images", "elbow_plot.png"))
  set.seed(123)
  kmeans_result <- kmeans(cluster_data, centers = 3, nstart = 25)
  model_data$cluster <- as.factor(kmeans_result$cluster)
  sil_score <- silhouette(kmeans_result$cluster, dist(cluster_data))
  print(paste("Average Silhouette Score:", mean(sil_score[, 3])))
  ggplot(model_data, aes(x = ai_pub_count, y = !!sym(paste0(dependent_var, "_imputed")), color = cluster)) +
    geom_point(alpha = 0.5) +
    labs(title = paste("Clusters by AI Publications and", dependent_var),
         x = "AI Publications", y = dependent_var, color = "Cluster") +
    theme_minimal()
  ggsave(file.path("images", "cluster_plot.png"))
} else {
  warning("Insufficient data for clustering; skipping.")
}

# 14. Model Diagnostics
if (exists("improved_regression")) {
  robust_se <- coeftest(improved_regression, vcov = vcovHC(improved_regression, type = "HC1", cluster = "group"))
  print("Robust standard errors:")
  print(robust_se)
  model_summary <- summary(improved_regression)
  print(paste("R-squared:", model_summary$r.squared[1]))
  print(paste("Adjusted R-squared:", model_summary$r.squared[2]))
  residuals <- residuals(improved_regression)
  mse <- mean(residuals^2)
  print(paste("MSE:", mse))
  rmse <- sqrt(mse)
  print(paste("RMSE:", rmse))
  ggplot(data.frame(residuals = residuals), aes(x = residuals)) +
    geom_histogram(bins = 30, fill = "blue", color = "black") +
    labs(title = "Histogram of Fixed Effects Residuals", x = "Residuals") +
    theme_minimal()
  ggsave(file.path("images", "improved_regression_residuals.png"))
}

# 15. Save Outputs
write.csv(model_data, "model_data.csv", row.names = FALSE)
write.csv(model_data_high_gdp, "model_data_high_gdp.csv", row.names = FALSE)
save(list = ls(pattern = "regression_|random_model|arima_model|kmeans_result"), file = "regression_models.RData")

# 16. Model Performance Summary
print("Model Performance Summary:")
if (exists("regression_high_gdp")) print(summary(regression_high_gdp)$r.squared)
if (exists("improved_regression")) print(summary(improved_regression)$r.squared)
if (exists("improved_regression_v2")) print(summary(improved_regression_v2)$r.squared)
if (exists("regression_log")) print(summary(regression_log)$r.squared)
if (exists("random_model")) print(summary(random_model)$r.squared)
if (exists("arima_model")) print(paste("ARIMA AIC:", arima_model$aic))
if (exists("sil_score")) print(paste("Clustering Silhouette Score:", mean(sil_score[, 3])))