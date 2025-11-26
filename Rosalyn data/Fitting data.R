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


# Filter the data for Cenococcum geophilum at 15°C
df_cg_15 <- df_1_5 %>%
  filter(Species == "Rhizopogon idahoensis" & Temperature == 15)

# Plot growth vs. week for Cenococcum geophilum at 15°C
ggplot(df_cg_15, aes(x = Week, y = Growth)) +
  geom_line(aes(group = Plate, color = as.factor(Plate)), size = 1) +
  geom_point(aes(color = as.factor(Plate)), size = 2) +
  labs(title = "Growth of Cenococcum geophilum at 15°C",
       x = "Week",
       y = "Growth",
       color = "Plate") +
  theme_minimal()

# Load necessary libraries
library(ggplot2)
library(dplyr)

# Assuming df_cg_15 is your dataset

# Step 1: Create the models
# 1.1 Original Linear Model
linear_model <- lm(Growth ~ Week, data = df_cg_15)

# 1.2 Exponential Model (log-transformed linear model)
exp_model <- lm(log(Growth) ~ Week, data = df_cg_15)

# 1.3 Log-Transformed Model (Growth ~ log(Week))
log_fit_model <- lm(Growth ~ log(Week), data = df_cg_15)

# Step 2: Extract coefficients and generate equations

# Linear Model Equation
linear_coef <- coef(linear_model)
linear_equation <- paste0("Growth = ", round(linear_coef[1], 4), " + ", round(linear_coef[2], 4), " * Week")

# Exponential Model Equation (log-transformed)
exp_coef <- coef(exp_model)
exp_equation <- paste0("log(Growth) = ", round(exp_coef[1], 4), " + ", round(exp_coef[2], 4), " * Week")

# Log-Transformed Model Equation
log_fit_coef <- coef(log_fit_model)
log_fit_equation <- paste0("Growth = ", round(log_fit_coef[1], 4), " + ", round(log_fit_coef[2], 4), " * log(Week)")

# Display the equations
cat("Linear Model Equation: ", linear_equation, "\n")
cat("Exponential Model Equation: ", exp_equation, "\n")
cat("Log-Transformed Model Equation: ", log_fit_equation, "\n")

# Step 3: Calculate the fitted values for each model
df_cg_15$linear_fitted <- predict(linear_model)
df_cg_15$exp_fitted <- exp(predict(exp_model))  # Exponentiate to get back to original scale
df_cg_15$log_fit_fitted <- predict(log_fit_model)

# Step 4: Graph the three fits on the same graph
ggplot(df_cg_15, aes(x = Week, y = Growth)) +
  geom_point(aes(color = as.factor(Plate)), size = 2) +  # Plot the original data points
  geom_line(aes(y = linear_fitted), color = "blue", size = 1, linetype = "dashed") +  # Linear fit
  geom_line(aes(y = exp_fitted), color = "red", size = 1) +  # Exponential fit
  geom_line(aes(y = log_fit_fitted), color = "green", size = 1, linetype = "dotdash") +  # Log fit
  labs(title = "Comparison of Linear, Exponential, and Log-Transformed Models",
       x = "Week",
       y = "Growth",
       color = "Plate") +
  theme_minimal() +
  scale_color_discrete(name = "Plate") +
  theme(legend.position = "bottom")

# Step 5: Generate the comparison metrics between the models

# Calculate RSS for each model
rss_linear <- sum(residuals(linear_model)^2)
rss_exp <- sum(residuals(exp_model)^2)
rss_log_fit <- sum(residuals(log_fit_model)^2)

# Calculate Adjusted R-squared for each model
adj_r2_linear <- summary(linear_model)$adj.r.squared
adj_r2_exp <- summary(exp_model)$adj.r.squared
adj_r2_log_fit <- summary(log_fit_model)$adj.r.squared

# Calculate AIC and BIC for each model
aic_linear <- AIC(linear_model)
aic_exp <- AIC(exp_model)
bic_linear <- BIC(linear_model)
bic_exp <- BIC(exp_model)
aic_log_fit <- AIC(log_fit_model)
bic_log_fit <- BIC(log_fit_model)

# Create a description column to explain the application of the metrics
description <- c(
  "Lower RSS indicates a better fit (less discrepancy between the model and actual data).",
  "Higher Adjusted R-squared indicates a better fit (more variance explained by the model).",
  "Lower AIC indicates a better model fit with consideration of model complexity.",
  "Lower BIC indicates a better model fit, penalizing model complexity more heavily than AIC."
)

# Determine the best model for each metric
best_model <- c(
  ifelse(rss_linear == min(rss_linear, rss_exp, rss_log_fit), "Linear Model",
         ifelse(rss_exp == min(rss_linear, rss_exp, rss_log_fit), "Exponential Model", "Log Fit Model")),
  ifelse(adj_r2_linear == max(adj_r2_linear, adj_r2_exp, adj_r2_log_fit), "Linear Model",
         ifelse(adj_r2_exp == max(adj_r2_linear, adj_r2_exp, adj_r2_log_fit), "Exponential Model", "Log Fit Model")),
  ifelse(aic_linear == min(aic_linear, aic_exp, aic_log_fit), "Linear Model",
         ifelse(aic_exp == min(aic_linear, aic_exp, aic_log_fit), "Exponential Model", "Log Fit Model")),
  ifelse(bic_linear == min(bic_linear, bic_exp, bic_log_fit), "Linear Model",
         ifelse(bic_exp == min(bic_linear, bic_exp, bic_log_fit), "Exponential Model", "Log Fit Model"))
)

# Summarize all metrics in a table, including the best model
metrics_summary <- data.frame(
  Metric = c("RSS", "Adjusted R-squared", "AIC", "BIC"),
  Linear_Model = c(rss_linear, adj_r2_linear, aic_linear, bic_linear),
  Exponential_Model = c(rss_exp, adj_r2_exp, aic_exp, bic_exp),
  Log_Fit_Model = c(rss_log_fit, adj_r2_log_fit, aic_log_fit, bic_log_fit),
  Best_Model = best_model,
  Description = description
)

# Print the summary table
print(metrics_summary)

# Step 6: Graph the residuals of each model

# Residuals for each model
df_cg_15$linear_residuals <- residuals(linear_model)
df_cg_15$exp_residuals <- residuals(exp_model)
df_cg_15$log_fit_residuals <- residuals(log_fit_model)

# Plot the residuals
p1 <- ggplot(df_cg_15, aes(x = linear_fitted, y = linear_residuals)) +
  geom_point(color = "blue") +
  geom_hline(yintercept = 0, linetype = "dashed") +
  labs(title = "Residuals vs Fitted - Linear Model",
       x = "Fitted Values",
       y = "Residuals") +
  theme_minimal()

p2 <- ggplot(df_cg_15, aes(x = exp_fitted, y = exp_residuals)) +
  geom_point(color = "red") +
  geom_hline(yintercept = 0, linetype = "dashed") +
  labs(title = "Residuals vs Fitted - Exponential Model",
       x = "Fitted Values",
       y = "Residuals") +
  theme_minimal()

p3 <- ggplot(df_cg_15, aes(x = log_fit_fitted, y = log_fit_residuals)) +
  geom_point(color = "green") +
  geom_hline(yintercept = 0, linetype = "dashed") +
  labs(title = "Residuals vs Fitted - Log-Transformed Model",
       x = "Fitted Values",
       y = "Residuals") +
  theme_minimal()

# Arrange the residual plots side by side

grid.arrange(p1, p2, p3, ncol = 3)

##--------------

# Linear Model Equation
linear_coef <- coef(linear_model)
linear_equation <- paste0("Growth = ", round(linear_coef[1], 4), " + ", round(linear_coef[2], 4), " * Week")

# Exponential Model Equation (log-transformed)
exp_coef <- coef(exp_model)
exp_equation <- paste0("log(Growth) = ", round(exp_coef[1], 4), " + ", round(exp_coef[2], 4), " * Week")

# Log-Transformed Model Equation
log_fit_coef <- coef(log_fit_model)
log_fit_equation <- paste0("Growth = ", round(log_fit_coef[1], 4), " + ", round(log_fit_coef[2], 4), " * log(Week)")

# Step 2: Extract F-values and p-values directly from the model summaries

# Linear Model F-value and p-value
summary_linear <- summary(linear_model)
f_value_linear <- summary_linear$fstatistic[1]
p_value_linear <- summary_linear$coefficients[2, 4]  # Extracting p-value for the Week coefficient

# Exponential Model F-value and p-value
summary_exp <- summary(exp_model)
f_value_exp <- summary_exp$fstatistic[1]
p_value_exp <- summary_exp$coefficients[2, 4]  # Extracting p-value for the Week coefficient

# Log-Transformed Model F-value and p-value
summary_log_fit <- summary(log_fit_model)
f_value_log_fit <- summary_log_fit$fstatistic[1]
p_value_log_fit <- summary_log_fit$coefficients[2, 4]  # Extracting p-value for the log(Week) coefficient

# Step 3: Create the model_summary data frame
model_summaries <- data.frame(
  Model = c("Linear Model", "Exponential Model", "Log-Transformed Model"),
  Equation = c(linear_equation, exp_equation, log_fit_equation),
  F_Value = c(f_value_linear, f_value_exp, f_value_log_fit),
  P_Value = c(p_value_linear, p_value_exp, p_value_log_fit)
)

# Print the model_summary data frame
print(model_summaries)
