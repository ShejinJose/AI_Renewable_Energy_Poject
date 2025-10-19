# Load packages
if (!requireNamespace("shiny", quietly = TRUE)) install.packages("shiny")
if (!requireNamespace("bslib", quietly = TRUE)) install.packages("bslib")
if (!requireNamespace("shinyBS", quietly = TRUE)) install.packages("shinyBS")
if (!requireNamespace("shinycssloaders", quietly = TRUE)) install.packages("shinycssloaders")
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
if (!requireNamespace("DT", quietly = TRUE)) install.packages("DT")
if (!requireNamespace("gganimate", quietly = TRUE)) install.packages("gganimate")

library(shiny)
library(bslib)
library(shinyBS)
library(shinycssloaders)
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
library(DT)
library(gganimate)

# Set working directory
setwd("~/R/AI2")

# Load data and models
tryCatch({
  wdi_data <- read.csv("WDIdataset/preprocessed_wdi_2010_2025_v2.csv", stringsAsFactors = FALSE, na.strings = c("", "NA", ".."))
  scopus_data <- read.csv("WDIdataset/scopus_data_10000.csv", stringsAsFactors = FALSE, na.strings = c("", "NA"))
  load("regression_models.RData")
  model_data <- read.csv("model_data.csv", stringsAsFactors = FALSE)
}, error = function(e) {
  message("Error loading data: ", conditionMessage(e))
  stop("Please ensure all data files are in ~/R/AI2/WDIdataset/ and model_data.csv, regression_models.RData exist.")
})

# Preprocess data
dependent_var_choices <- c("CO2 per Capita" = "co2_pc_winsorized_imputed")
panel_dep_var_choices <- c("Renewable Consumption" = "renewable_cons_winsorized_imputed", "CO2 per Capita" = "co2_pc_winsorized_imputed")
scopus_agg <- scopus_data %>%
  mutate(Year = as.numeric(Year)) %>%
  filter(Year >= 2010 & Year <= 2025, !is.na(Year)) %>%
  mutate(country_iso = countrycode(Affiliations, "country.name", "iso3c", warn = FALSE)) %>%
  filter(!is.na(country_iso)) %>%
  group_by(country_iso, Year) %>%
  summarise(ai_pub_count = n(), ai_citations = sum(Cited.by, na.rm = TRUE), .groups = "drop") %>%
  mutate(across(c(ai_pub_count, ai_citations), ~ifelse(is.na(.), 0, .))) %>%
  arrange(country_iso, Year) %>%
  group_by(country_iso) %>%
  ungroup()

merged_data <- wdi_data %>%
  filter(Year >= 2010 & Year <= 2025) %>%
  mutate(across(c(renewable_cons_winsorized, co2_pc_winsorized, gdp_per_cap_winsorized), as.numeric)) %>%
  group_by(country_iso) %>%
  mutate(renewable_cons_winsorized_imputed = ifelse(is.na(renewable_cons_winsorized), mean(renewable_cons_winsorized, na.rm = TRUE), renewable_cons_winsorized),
         co2_pc_winsorized_imputed = ifelse(is.na(co2_pc_winsorized), mean(co2_pc_winsorized, na.rm = TRUE), co2_pc_winsorized),
         gdp_per_cap_winsorized = ifelse(is.na(gdp_per_cap_winsorized), mean(gdp_per_cap_winsorized, na.rm = TRUE), gdp_per_cap_winsorized)) %>%
  ungroup() %>%
  mutate(renewable_cons_winsorized_imputed = ifelse(is.na(renewable_cons_winsorized_imputed), mean(renewable_cons_winsorized_imputed, na.rm = TRUE), renewable_cons_winsorized_imputed),
         co2_pc_winsorized_imputed = ifelse(is.na(co2_pc_winsorized_imputed), mean(co2_pc_winsorized_imputed, na.rm = TRUE), co2_pc_winsorized_imputed),
         gdp_per_cap_winsorized = ifelse(is.na(gdp_per_cap_winsorized), mean(gdp_per_cap_winsorized, na.rm = TRUE), gdp_per_cap_winsorized)) %>%
  left_join(scopus_agg, by = c("country_iso", "Year")) %>%
  mutate(across(c(ai_pub_count, ai_citations), ~ifelse(is.na(.), 0, .))) %>%
  mutate(ai_pub_count_log = log(ai_pub_count + 1),
         dependent_log = log(co2_pc_winsorized_imputed + 1)) %>%
  mutate(region = countrycode(country_iso, "iso3c", "region", warn = FALSE))

# UI
ui <- fluidPage(
  theme = bs_theme(version = 4, bootswatch = "flatly"),
  titlePanel("AI & Environmental Impact Dashboard"),
  sidebarLayout(
    sidebarPanel(
      selectInput("dep_var", "Dependent Variable:", choices = dependent_var_choices, selected = "co2_pc_winsorized_imputed"),
      bsTooltip("dep_var", "Select the environmental metric to analyze (CO2 emissions).", placement = "right"),
      selectInput("region", "Region Filter:", choices = c("All", unique(merged_data$region[!is.na(merged_data$region)])), selected = "All"),
      bsTooltip("region", "Filter data by world region (e.g., Europe, Asia).", placement = "right"),
      sliderInput("year_range", "Year Range:", min = 2010, max = 2025, value = c(2010, 2025), sep = ""),
      bsTooltip("year_range", "Select the time period for analysis.", placement = "right"),
      width = 3
    ),
    mainPanel(
      tabsetPanel(
        tabPanel("Data Overview",
                 fluidRow(column(12, DTOutput("data_table") %>% withSpinner())),
                 fluidRow(
                   column(6, verbatimTextOutput("data_summary")),
                   column(6, verbatimTextOutput("na_counts"))
                 ),
                 downloadButton("download_data", "Download Data")
        ),
        tabPanel("Visualizations",
                 fluidRow(
                   column(6, plotOutput("global_trends") %>% withSpinner()),
                   column(6, plotOutput("top_countries") %>% withSpinner())
                 ),
                 fluidRow(
                   column(6, plotOutput("corr_heatmap") %>% withSpinner()),
                   column(6, plotOutput("cluster_plot") %>% withSpinner())
                 ),
                 downloadButton("download_plots", "Download Plots")
        ),
        tabPanel("Panel Regressions",
                 fluidRow(
                   column(6,
                          selectInput("panel_dep_var", "Dependent Variable:", choices = panel_dep_var_choices, selected = "renewable_cons_winsorized_imputed"),
                          bsTooltip("panel_dep_var", "Select the dependent variable for regression (Renewable Consumption or CO2 per Capita).", placement = "top"),
                          selectInput("predictors", "Select Predictors:", choices = c("AI Publications" = "ai_pub_count", "GDP per Capita" = "gdp_per_cap_winsorized"), multiple = TRUE, selected = c("ai_pub_count", "gdp_per_cap_winsorized")),
                          bsTooltip("predictors", "Choose variables to include in regression models.", placement = "top"),
                          checkboxInput("detailed_output", "Show Detailed Output", FALSE)
                   ),
                   column(6, plotOutput("coef_plot") %>% withSpinner())
                 ),
                 fluidRow(
                   column(12, DTOutput("regression_summary") %>% withSpinner())
                 ),
                 downloadButton("download_models", "Download Model Summaries")
        ),
        tabPanel("Prediction Tool",
                 fluidRow(
                   column(6,
                          numericInput("ai_pub_input", "AI Publications:", value = 0, min = 0),
                          bsTooltip("ai_pub_input", "Enter a hypothetical number of AI publications to predict CO2 emissions.", placement = "top"),
                          numericInput("gdp_input", "GDP per Capita:", value = 0, min = 0),
                          bsTooltip("gdp_input", "Enter a hypothetical GDP per capita to predict CO2 emissions.", placement = "top")
                   ),
                   column(6, verbatimTextOutput("prediction_output"))
                 )
        ),
        tabPanel("ARIMA Forecast",
                 fluidRow(
                   column(4, selectInput("country", "Country:", choices = unique(model_data$country_iso), selected = "USA")),
                   column(8, plotOutput("arima_forecast") %>% withSpinner())
                 ),
                 fluidRow(column(12, verbatimTextOutput("arima_summary"))),
                 downloadButton("download_arima", "Download ARIMA Forecast")
        ),
        tabPanel("Clustering",
                 fluidRow(
                   column(4, sliderInput("k_clusters", "Number of Clusters:", min = 2, max = 10, value = 3)),
                   column(8, plotOutput("dynamic_cluster_plot") %>% withSpinner())
                 ),
                 fluidRow(
                   column(6, verbatimTextOutput("silhouette_score")),
                   column(6, DTOutput("cluster_profile"))
                 ),
                 downloadButton("download_clusters", "Download Cluster Data")
        )
      )
    )
  )
)

# Server
server <- function(input, output) {
  # Reactive data with robust filtering
  filtered_data <- reactive({
    data <- merged_data
    if (input$region != "All") {
      data <- data %>% filter(region == input$region)
    }
    data <- data %>% filter(Year >= input$year_range[1], Year <= input$year_range[2])
    if (nrow(data) == 0) {
      message("Warning: Filtered data is empty.")
      return(data.frame())
    }
    data
  })
  
  # Data Overview
  output$data_table <- renderDT({
    data <- filtered_data()
    if (nrow(data) > 0) {
      datatable(data %>% select(country_iso, Year, co2_pc_winsorized_imputed, ai_pub_count, gdp_per_cap_winsorized),
                options = list(pageLength = 10))
    } else {
      datatable(data.frame(Message = "No data available after filtering."))
    }
  })
  
  output$data_summary <- renderPrint({
    data <- filtered_data()
    if (nrow(data) > 0) {
      summary(data %>% select(co2_pc_winsorized_imputed, ai_pub_count, gdp_per_cap_winsorized))
    } else {
      cat("No data available after filtering.\n")
    }
  })
  
  output$na_counts <- renderPrint({
    data <- filtered_data()
    if (nrow(data) > 0) {
      colSums(is.na(data %>% select(co2_pc_winsorized_imputed, ai_pub_count, gdp_per_cap_winsorized)))
    } else {
      cat("No data available after filtering.\n")
    }
  })
  
  output$download_data <- downloadHandler(
    filename = "filtered_data.csv",
    content = function(file) {
      data <- filtered_data()
      if (nrow(data) > 0) {
        write.csv(data, file, row.names = FALSE)
      }
    }
  )
  
  # Visualizations
  output$global_trends <- renderPlot({
    data <- filtered_data()
    if (nrow(data) == 0) {
      plot.new()
      text(0.5, 0.5, "No data available for plot", cex = 1.5)
      return(NULL)
    }
    global_trends <- data %>%
      group_by(Year) %>%
      summarise(mean_dependent = mean(co2_pc_winsorized_imputed, na.rm = TRUE),
                mean_ai_pub = mean(ai_pub_count, na.rm = TRUE))
    p <- ggplot(global_trends, aes(x = Year)) +
      geom_line(aes(y = mean_dependent, color = "CO2 per Capita")) +
      geom_line(aes(y = mean_ai_pub / 10, color = "AI Publications (scaled)")) +
      labs(title = "Global Trends: CO2 per Capita and AI Research",
           y = "CO2 per Capita", color = "Metric") +
      scale_y_continuous(sec.axis = sec_axis(~ . * 10, name = "AI Publications")) +
      theme_minimal()
    if (requireNamespace("gganimate", quietly = TRUE) && nrow(global_trends) > 1) {
      p <- p + transition_reveal(Year) + labs(subtitle = "Year: {frame_along}")
      tryCatch({
        animate(p, nframes = 50, fps = 5, renderer = gifski_renderer())
      }, error = function(e) {
        message("Animation failed: ", conditionMessage(e))
        p # Fallback to static plot
      })
    } else {
      p
    }
  })
  
  output$top_countries <- renderPlot({
    data <- filtered_data()
    if (nrow(data) == 0) {
      plot.new()
      text(0.5, 0.5, "No data available for plot", cex = 1.5)
      return(NULL)
    }
    top_countries_ai <- data %>%
      group_by(country_iso) %>%
      summarise(avg_ai_pub = mean(ai_pub_count, na.rm = TRUE)) %>%
      arrange(desc(avg_ai_pub)) %>%
      head(10)
    if (nrow(top_countries_ai) == 0) {
      plot.new()
      text(0.5, 0.5, "No data available for plot", cex = 1.5)
      return(NULL)
    }
    ggplot(top_countries_ai, aes(x = reorder(country_iso, avg_ai_pub), y = avg_ai_pub)) +
      geom_bar(stat = "identity", fill = "steelblue") +
      labs(title = "Top 10 Countries by Average AI Publications", x = "Country", y = "Average Publications") +
      theme_minimal() +
      coord_flip()
  })
  
  output$corr_heatmap <- renderPlot({
    data <- filtered_data()
    if (nrow(data) == 0) {
      plot.new()
      text(0.5, 0.5, "No data available for plot", cex = 1.5)
      return(NULL)
    }
    cor_vars <- data %>% select(co2_pc_winsorized_imputed, ai_pub_count, gdp_per_cap_winsorized) %>% na.omit()
    if (nrow(cor_vars) < 2 || any(sapply(cor_vars, function(x) var(x, na.rm = TRUE) == 0))) {
      plot.new()
      text(0.5, 0.5, "Insufficient data or zero variance for correlation", cex = 1.5)
      return(NULL)
    }
    cor_matrix <- cor(cor_vars, use = "pairwise.complete.obs")
    cor_data <- as.data.frame(cor_matrix)
    cor_data$Var1 <- rownames(cor_matrix)
    cor_long <- cor_data %>%
      pivot_longer(-Var1, names_to = "Var2", values_to = "Correlation") %>%
      filter(!is.na(Correlation))
    if (nrow(cor_long) == 0) {
      plot.new()
      text(0.5, 0.5, "No valid correlations to display", cex = 1.5)
      return(NULL)
    }
    ggplot(cor_long, aes(x = Var1, y = Var2, fill = Correlation)) +
      geom_tile(color = "white") +
      geom_text(aes(label = round(Correlation, 2)), color = "black") +
      scale_fill_gradient2(low = "blue", mid = "white", high = "red", midpoint = 0) +
      labs(title = "Correlation Heatmap of Key Variables") +
      theme_minimal() +
      coord_fixed()
  })
  
  output$cluster_plot <- renderPlot({
    data <- filtered_data()
    if (nrow(data) == 0) {
      plot.new()
      text(0.5, 0.5, "No data available for clustering", cex = 1.5)
      return(NULL)
    }
    cluster_data <- data %>% select(co2_pc_winsorized_imputed, ai_pub_count, gdp_per_cap_winsorized) %>% na.omit()
    if (nrow(cluster_data) < 3) {
      plot.new()
      text(0.5, 0.5, "Insufficient data for clustering", cex = 1.5)
      return(NULL)
    }
    cluster_data_scaled <- scale(cluster_data)
    if (any(is.na(cluster_data_scaled))) {
      plot.new()
      text(0.5, 0.5, "Scaling failed due to zero variance", cex = 1.5)
      return(NULL)
    }
    set.seed(123)
    kmeans_result <- kmeans(cluster_data_scaled, centers = 3, nstart = 25)
    data$cluster <- as.factor(kmeans_result$cluster[match(rownames(cluster_data), rownames(data))])
    ggplot(data, aes(x = ai_pub_count, y = co2_pc_winsorized_imputed, color = cluster)) +
      geom_point(alpha = 0.5) +
      labs(title = "Clusters by AI Publications and CO2 per Capita",
           x = "AI Publications", y = "CO2 per Capita", color = "Cluster") +
      theme_minimal()
  })
  
  output$download_plots <- downloadHandler(
    filename = "visualizations.zip",
    content = function(file) {
      tmpdir <- tempdir()
      tryCatch({
        ggsave(file.path(tmpdir, "global_trends.png"), plot = output$global_trends())
        ggsave(file.path(tmpdir, "top_countries.png"), plot = output$top_countries())
        ggsave(file.path(tmpdir, "corr_heatmap.png"), plot = output$corr_heatmap())
        ggsave(file.path(tmpdir, "cluster_plot.png"), plot = output$cluster_plot())
        zip(file, files = file.path(tmpdir, c("global_trends.png", "top_countries.png", "corr_heatmap.png", "cluster_plot.png")))
      }, error = function(e) {
        message("Error saving plots: ", conditionMessage(e))
      })
    }
  )
  
  # Panel Regressions
  regression_data <- reactive({
    data <- filtered_data()
    if (nrow(data) == 0) return(NULL)
    panel_data <- pdata.frame(data, index = c("country_iso", "Year"))
    predictors <- input$predictors
    if (length(predictors) == 0) predictors <- c("ai_pub_count", "gdp_per_cap_winsorized")
    formula <- as.formula(paste(input$panel_dep_var, "~", paste(predictors, collapse = " + ")))
    tryCatch({
      plm(formula, data = panel_data, model = "within")
    }, error = function(e) {
      message("Regression error: ", conditionMessage(e))
      NULL
    })
  })
  
  output$coef_plot <- renderPlot({
    model <- regression_data()
    if (!is.null(model)) {
      coef_data <- data.frame(
        Variable = names(coef(model)),
        Estimate = coef(model),
        StdError = summary(model)$coefficients[, 2],
        PValue = summary(model)$coefficients[, 4]
      )
      coef_data <- coef_data %>% mutate(
        CI_Lower = Estimate - 1.96 * StdError,
        CI_Upper = Estimate + 1.96 * StdError,
        Significant = PValue < 0.05
      )
      ggplot(coef_data, aes(x = Variable, y = Estimate, color = Significant)) +
        geom_point(size = 3) +
        geom_errorbar(aes(ymin = CI_Lower, ymax = CI_Upper), width = 0.2) +
        labs(title = "Regression Coefficients with 95% CI", y = "Coefficient Estimate") +
        theme_minimal() +
        coord_flip()
    } else {
      plot.new()
      text(0.5, 0.5, "Model failed to run with selected predictors.", cex = 1.5)
    }
  })
  
  output$regression_summary <- renderDT({
    model <- regression_data()
    if (!is.null(model)) {
      if (input$detailed_output) {
        datatable(as.data.frame(summary(model)$coefficients), options = list(pageLength = 5))
      } else {
        coef_data <- data.frame(
          Variable = names(coef(model)),
          Effect = sprintf("%.4f", coef(model)),
          PValue = sprintf("%.4f", summary(model)$coefficients[, 4]),
          Significance = ifelse(summary(model)$coefficients[, 4] < 0.05, "Significant", "Not Significant"),
          R_Squared = sprintf("%.4f", summary(model)$r.squared[1]),
          Adj_R_Squared = sprintf("%.4f", summary(model)$r.squared[2])
        )
        datatable(coef_data, options = list(pageLength = 5))
      }
    } else {
      datatable(data.frame(Message = "Model failed to run with selected predictors."))
    }
  })
  
  output$download_models <- downloadHandler(
    filename = "regression_summary.csv",
    content = function(file) {
      model <- regression_data()
      if (!is.null(model)) {
        coef_data <- data.frame(
          Variable = names(coef(model)),
          Effect = coef(model),
          PValue = summary(model)$coefficients[, 4],
          Significance = ifelse(summary(model)$coefficients[, 4] < 0.05, "Significant", "Not Significant"),
          R_Squared = summary(model)$r.squared[1],
          Adj_R_Squared = summary(model)$r.squared[2]
        )
        write.csv(coef_data, file, row.names = FALSE)
      }
    }
  )
  
  # Prediction Tool
  output$prediction_output <- renderPrint({
    model <- regression_data()
    if (!is.null(model)) {
      new_data <- data.frame(ai_pub_count = input$ai_pub_input, gdp_per_cap_winsorized = input$gdp_input)
      pred <- predict(model, newdata = new_data)
      cat(sprintf("Predicted %s: %.2f\n", input$panel_dep_var, pred[1]))
    } else {
      cat("Model not available for prediction.\n")
    }
  })
  
  # ARIMA Forecast
  output$arima_forecast <- renderPlot({
    data <- filtered_data()
    country_data <- data %>% filter(country_iso == input$country) %>% arrange(Year)
    if (nrow(country_data) >= 10 && var(country_data$co2_pc_winsorized_imputed, na.rm = TRUE) > 0) {
      ts_data <- ts(country_data$co2_pc_winsorized_imputed, start = min(country_data$Year), frequency = 1)
      arima_model <- auto.arima(ts_data, seasonal = FALSE)
      forecast_arima <- forecast(arima_model, h = 5)
      plot(forecast_arima, main = paste("ARIMA Forecast for", input$country, "CO2 per Capita"))
    } else {
      plot.new()
      text(0.5, 0.5, "Insufficient data for ARIMA forecast", cex = 1.5)
    }
  })
  
  output$arima_summary <- renderPrint({
    data <- filtered_data()
    country_data <- data %>% filter(country_iso == input$country) %>% arrange(Year)
    if (nrow(country_data) >= 10 && var(country_data$co2_pc_winsorized_imputed, na.rm = TRUE) > 0) {
      ts_data <- ts(country_data$co2_pc_winsorized_imputed, start = min(country_data$Year), frequency = 1)
      arima_model <- auto.arima(ts_data, seasonal = FALSE)
      summary(arima_model)
    } else {
      cat("Insufficient data or zero variance for ARIMA model.\n")
    }
  })
  
  output$download_arima <- downloadHandler(
    filename = "arima_forecast.csv",
    content = function(file) {
      data <- filtered_data()
      country_data <- data %>% filter(country_iso == input$country) %>% arrange(Year)
      if (nrow(country_data) >= 10 && var(country_data$co2_pc_winsorized_imputed, na.rm = TRUE) > 0) {
        ts_data <- ts(country_data$co2_pc_winsorized_imputed, start = min(country_data$Year), frequency = 1)
        arima_model <- auto.arima(ts_data, seasonal = FALSE)
        forecast_arima <- forecast(arima_model, h = 5)
        write.csv(as.data.frame(forecast_arima), file, row.names = FALSE)
      }
    }
  )
  
  # Clustering
  output$dynamic_cluster_plot <- renderPlot({
    data <- filtered_data()
    if (nrow(data) == 0) {
      plot.new()
      text(0.5, 0.5, "No data available for clustering", cex = 1.5)
      return(NULL)
    }
    cluster_data <- data %>% select(co2_pc_winsorized_imputed, ai_pub_count, gdp_per_cap_winsorized) %>% na.omit()
    if (nrow(cluster_data) < input$k_clusters || nrow(cluster_data) < 2) {
      plot.new()
      text(0.5, 0.5, paste("Need at least", input$k_clusters, "rows for clustering"), cex = 1.5)
      return(NULL)
    }
    cluster_data_scaled <- tryCatch({
      scale(cluster_data)
    }, error = function(e) {
      message("Scaling error: ", conditionMessage(e))
      NULL
    })
    if (is.null(cluster_data_scaled) || any(is.na(cluster_data_scaled))) {
      plot.new()
      text(0.5, 0.5, "Scaling failed due to zero variance or NAs", cex = 1.5)
      return(NULL)
    }
    set.seed(123)
    kmeans_result <- tryCatch({
      kmeans(cluster_data_scaled, centers = input$k_clusters, nstart = 25)
    }, error = function(e) {
      message("K-means error: ", conditionMessage(e))
      NULL
    })
    if (is.null(kmeans_result)) {
      plot.new()
      text(0.5, 0.5, "Clustering failed", cex = 1.5)
      return(NULL)
    }
    data$cluster <- as.factor(kmeans_result$cluster[match(rownames(cluster_data), rownames(data))])
    ggplot(data, aes(x = ai_pub_count, y = co2_pc_winsorized_imputed, color = cluster)) +
      geom_point(alpha = 0.5) +
      labs(title = paste("Clusters by AI Publications and CO2 per Capita (k =", input$k_clusters, ")"),
           x = "AI Publications", y = "CO2 per Capita", color = "Cluster") +
      theme_minimal()
  })
  
  output$silhouette_score <- renderPrint({
    data <- filtered_data()
    if (nrow(data) == 0) {
      cat("No data available for clustering.\n")
      return(NULL)
    }
    cluster_data <- data %>% select(co2_pc_winsorized_imputed, ai_pub_count, gdp_per_cap_winsorized) %>% na.omit()
    if (nrow(cluster_data) < input$k_clusters || nrow(cluster_data) < 2) {
      cat("Need at least ", input$k_clusters, " rows for clustering.\n")
      return(NULL)
    }
    cluster_data_scaled <- tryCatch({
      scale(cluster_data)
    }, error = function(e) {
      cat("Scaling failed: ", conditionMessage(e), "\n")
      return(NULL)
    })
    if (is.null(cluster_data_scaled) || any(is.na(cluster_data_scaled))) {
      cat("Scaling failed due to zero variance or NAs.\n")
      return(NULL)
    }
    set.seed(123)
    kmeans_result <- tryCatch({
      kmeans(cluster_data_scaled, centers = input$k_clusters, nstart = 25)
    }, error = function(e) {
      cat("K-means error: ", conditionMessage(e), "\n")
      return(NULL)
    })
    if (!is.null(kmeans_result)) {
      sil_score <- silhouette(kmeans_result$cluster, dist(cluster_data_scaled))
      cat("Average Silhouette Score:", mean(sil_score[, 3], na.rm = TRUE), "\n")
    } else {
      cat("Clustering failed.\n")
    }
  })
  
  output$cluster_profile <- renderDT({
    data <- filtered_data()
    if (nrow(data) == 0) {
      datatable(data.frame(Message = "No data available for clustering."))
      return(NULL)
    }
    cluster_data <- data %>% select(co2_pc_winsorized_imputed, ai_pub_count, gdp_per_cap_winsorized) %>% na.omit()
    if (nrow(cluster_data) < input$k_clusters || nrow(cluster_data) < 2) {
      datatable(data.frame(Message = paste("Need at least", input$k_clusters, "rows for clustering.")))
      return(NULL)
    }
    cluster_data_scaled <- tryCatch({
      scale(cluster_data)
    }, error = function(e) {
      datatable(data.frame(Message = paste("Scaling failed:", conditionMessage(e))))
      return(NULL)
    })
    if (is.null(cluster_data_scaled) || any(is.na(cluster_data_scaled))) {
      datatable(data.frame(Message = "Scaling failed due to zero variance or NAs."))
      return(NULL)
    }
    set.seed(123)
    kmeans_result <- tryCatch({
      kmeans(cluster_data_scaled, centers = input$k_clusters, nstart = 25)
    }, error = function(e) {
      datatable(data.frame(Message = paste("K-means failed:", conditionMessage(e))))
      return(NULL)
    })
    if (!is.null(kmeans_result)) {
      data$cluster <- as.factor(kmeans_result$cluster[match(rownames(cluster_data), rownames(data))])
      profile <- data %>%
        group_by(cluster) %>%
        summarise(
          Mean_CO2 = mean(co2_pc_winsorized_imputed, na.rm = TRUE),
          Mean_AI_Pubs = mean(ai_pub_count, na.rm = TRUE),
          Mean_GDP = mean(gdp_per_cap_winsorized, na.rm = TRUE),
          Countries = paste(unique(country_iso), collapse = ", ")
        )
      datatable(profile, options = list(pageLength = 5))
    } else {
      datatable(data.frame(Message = "Clustering failed."))
    }
  })
  
  output$download_clusters <- downloadHandler(
    filename = "cluster_profile.csv",
    content = function(file) {
      data <- filtered_data()
      if (nrow(data) == 0) return(NULL)
      cluster_data <- data %>% select(co2_pc_winsorized_imputed, ai_pub_count, gdp_per_cap_winsorized) %>% na.omit()
      if (nrow(cluster_data) >= input$k_clusters && nrow(cluster_data) >= 2) {
        cluster_data_scaled <- scale(cluster_data)
        set.seed(123)
        kmeans_result <- kmeans(cluster_data_scaled, centers = input$k_clusters, nstart = 25)
        data$cluster <- as.factor(kmeans_result$cluster[match(rownames(cluster_data), rownames(data))])
        profile <- data %>%
          group_by(cluster) %>%
          summarise(
            Mean_CO2 = mean(co2_pc_winsorized_imputed, na.rm = TRUE),
            Mean_AI_Pubs = mean(ai_pub_count, na.rm = TRUE),
            Mean_GDP = mean(gdp_per_cap_winsorized, na.rm = TRUE),
            Countries = paste(unique(country_iso), collapse = ", ")
          )
        write.csv(profile, file, row.names = FALSE)
      }
    }
  )
}

# Run app
shinyApp(ui, server)