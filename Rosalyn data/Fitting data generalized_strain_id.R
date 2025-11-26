library(ggplot2)
library(dplyr)
library(viridis)
library(tidyr)
library(car)
library(multcompView)
library(agricolae)
library(ggsignif)
library(report)
library(multcomp)
library(growthcurver)
library (gridExtra)
library(caret)


df <- read.csv("Rosalynn Tidy data.csv")


#`````````````````````````` Model Building
#Filter week 1-5, sulluis data up to week 6. 
df_1_5 <- df %>%
  filter(Week %in% 1:5)
# Convert relevant columns to factors
df_1_5$Temperature..Celsius. <- as.factor(df_1_5$Temperature..Celsius.)
#df_1_5$Week <- as.factor(df_1_5$Week)
df_1_5$Species <- as.factor(df_1_5$Species)
# Rename the column
colnames(df_1_5)[colnames(df_1_5) == "Temperature..Celsius."] <- "Temperature"



# Initialize an empty list to store the metric summaries
metric_summaries <- list()

# Step 1: Group data by Species and Temperature
df_grouped <- df_1_5 %>%
  group_by(strain_ID, Temperature)

# Step 2: Loop through each group to fit models and calculate metrics
for(group in unique(df_grouped$strain_ID)) {
  for(temp in unique(df_grouped$Temperature)) {
    
    # Subset data for the current species and temperature
    df_subset <- df_grouped %>%
      filter(strain_ID == group, Temperature == temp)
    
    # Step 2.1: Fit the models
    # Linear Model
    linear_model <- lm(Growth ~ Week, data = df_subset)
    
    # Exponential Model (log-transformed linear model)
    exp_model <- lm(log(Growth) ~ Week, data = df_subset)
    
    # Log-Transformed Model
    log_fit_model <- lm(Growth ~ log(Week), data = df_subset)
    
    # Step 2.2: Calculate the metrics for each model
    
    # Calculate RSS
    rss_linear <- sum(residuals(linear_model)^2)
    rss_exp <- sum(residuals(exp_model)^2)
    rss_log_fit <- sum(residuals(log_fit_model)^2)
    
    # Calculate Adjusted R-squared
    adj_r2_linear <- summary(linear_model)$adj.r.squared
    adj_r2_exp <- summary(exp_model)$adj.r.squared
    adj_r2_log_fit <- summary(log_fit_model)$adj.r.squared
    
    # Calculate AIC and BIC
    aic_linear <- AIC(linear_model)
    bic_linear <- BIC(linear_model)
    aic_exp <- AIC(exp_model)
    bic_exp <- BIC(exp_model)
    aic_log_fit <- AIC(log_fit_model)
    bic_log_fit <- BIC(log_fit_model)
    
    # Step 2.3: Determine the best model for each metric
    best_rss <- ifelse(rss_linear == min(rss_linear, rss_exp, rss_log_fit), "Linear Model",
                       ifelse(rss_exp == min(rss_linear, rss_exp, rss_log_fit), "Exponential Model", "Log Fit Model"))
    
    best_adj_r2 <- ifelse(adj_r2_linear == max(adj_r2_linear, adj_r2_exp, adj_r2_log_fit), "Linear Model",
                          ifelse(adj_r2_exp == max(adj_r2_linear, adj_r2_exp, adj_r2_log_fit), "Exponential Model", "Log Fit Model"))
    
    best_aic <- ifelse(aic_linear == min(aic_linear, aic_exp, aic_log_fit), "Linear Model",
                       ifelse(aic_exp == min(aic_linear, aic_exp, aic_log_fit), "Exponential Model", "Log Fit Model"))
    
    best_bic <- ifelse(bic_linear == min(bic_linear, bic_exp, bic_log_fit), "Linear Model",
                       ifelse(bic_exp == min(bic_linear, bic_exp, bic_log_fit), "Exponential Model", "Log Fit Model"))
    
    # Step 2.4: Add a description for each metric
    description <- c(
      "Lower RSS indicates a better fit (less discrepancy between the model and actual data).",
      "Higher Adjusted R-squared indicates a better fit (more variance explained by the model).",
      "Lower AIC indicates a better model fit with consideration of model complexity.",
      "Lower BIC indicates a better model fit, penalizing model complexity more heavily than AIC."
    )
    
    # Step 2.5: Store the metrics and best model in a data frame
    metric_summary <- data.frame(
      strain_ID = group,
      Temperature = temp,
      Metric = c("RSS", "Adjusted R-squared", "AIC", "BIC"),
      Linear_Model = c(rss_linear, adj_r2_linear, aic_linear, bic_linear),
      Exponential_Model = c(rss_exp, adj_r2_exp, aic_exp, bic_exp),
      Log_Fit_Model = c(rss_log_fit, adj_r2_log_fit, aic_log_fit, bic_log_fit),
      Best_Model = c(best_rss, best_adj_r2, best_aic, best_bic),
      Description = description
    )
    
    # Append the summary to the list
    metric_summaries[[paste(group, temp, sep = "_")]] <- metric_summary
  }
}

# Step 3: Combine all metric summaries into one data frame
final_metric_summary <- bind_rows(metric_summaries)


