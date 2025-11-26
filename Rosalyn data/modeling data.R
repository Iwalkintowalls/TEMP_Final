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

# Initialize an empty list to store the models
exponential_models <- list()

# Step 1: Group data by Species and Temperature
df_grouped <- df_1_5 %>%
  group_by(Species, Temperature)

# Step 2: Loop through each group to fit an exponential model
for(group in unique(df_grouped$Species)) {
  for(temp in unique(df_grouped$Temperature)) {
    
    # Subset data for the current species and temperature
    df_subset <- df_grouped %>%
      filter(Species == group, Temperature == temp)
    
    # Step 2.1: Fit the exponential model (log-transformed linear model)
    exp_model <- lm(log(Growth) ~ Week, data = df_subset)
    
    # Store the model in the list with a descriptive name
    model_name <- paste("Exp_Model", group, temp, sep = "_")
    exponential_models[[model_name]] <- exp_model
  }
}
print(names(exponential_models))

# Initialize an empty data frame to store the model summary
model_summary <- data.frame()

# Step 3: Loop through the models to extract required information
for(model_name in names(exponential_models)) {
  
  # Extract the model
  model <- exponential_models[[model_name]]
  
  # Extract the summary of the model
  model_summary_info <- summary(model)
  
  # Extract F-value, p-value, and degrees of freedom
  f_value <- model_summary_info$fstatistic[1]
  p_value <- pf(f_value, model_summary_info$fstatistic[2], model_summary_info$fstatistic[3], lower.tail = FALSE)
  df <- model_summary_info$df[2]
  
  # Generate the equation for the model
  coefficients <- coef(model)
  equation <- paste0("log(Growth) = ", round(coefficients[1], 4), " + ", round(coefficients[2], 4), " * Week")
  
  # Extract species and temperature from the model name
  model_info <- strsplit(model_name, "_")[[1]]
  species <- model_info[3]
  temperature <- model_info[4]
  
  # Add the extracted information to the model_summary data frame
  model_summary <- rbind(model_summary, data.frame(
    Species = species,
    Temperature = temperature,
    F_Value = f_value,
    P_Value = p_value,
    Degrees_of_Freedom = df,
    Equation = equation
  ))
}

# Print the model_summary data frame
print(model_summary)

#--------generate data model test confirm exponential-----
exp_model <- exponential_models[["Exp_Model_Laccaria bicolor_20"]]
#exp_model <- exponential_models[["Exp_Model_Laccaria_bicolor_25"]] #COPY DIRECTLY FROM THE LIST, typing out word for word does not work, maybe invisible character????
#Summary of the model to confirm
summary(exp_model)

# Generate a sequence of "Week" values for prediction
new_weeks <- seq(min(df_1_5$Week), max(df_1_5$Week), length.out = 100)

# Use the model to predict log(Growth) for the new Week values
predicted_log_growth <- predict(exp_model, newdata = data.frame(Week = new_weeks))

# Convert log(Growth) back to original Growth scale
predicted_growth <- exp(predicted_log_growth)

# Create a new data frame with the generated data
generated_data <- data.frame(Week = new_weeks, Predicted_Growth = predicted_growth)

# Print the generated data to confirm
print(head(generated_data))

ggplot(generated_data, aes(x = Week, y = Predicted_Growth)) +
  geom_line(color = "blue", size = 1) +
  labs(title = "Growth Prediction using Exp_Model_Laccaria_bicolor_20",
       x = "Week",
       y = "Predicted Growth") +
  theme_minimal()

#Plotting actual and fitted data together
LC_20 <- df_1_5 %>%
  filter(Species == "Laccaria bicolor", Temperature == "20")

LC_20$exp_fitted <- exp(predict(exponential_models[["Exp_Model_Laccaria bicolor_20"]]))

ggplot(LC_20, aes(x = Week, y = Growth))+
  geom_point(aes(color = as.factor(Plate)), size = 2) +  # Plot the original data points
  geom_line(aes(y = exp_fitted), color = "red", size = 1) +  # Exponential fit
  labs(title = "Exponential fitted Growth of Laccaria bicolor at 25C",
       x = "Week",
       y = "Growth",
       color = "Plate") +
  theme_minimal() +
  scale_color_discrete(name = "Plate") +
  theme(legend.position = "bottom")


generated_data_growth_rate <- generated_data %>%
  arrange(Week) %>%
  mutate(
    Previous_Week = lag(Week),
    Previous_Growth = lag(Predicted_Growth),
    Growth_Rate = ifelse(is.na(Previous_Week) | is.na(Previous_Growth), 0, (Predicted_Growth - Previous_Growth) / (Week - Previous_Week))
  )
# Plot the growth rate
ggplot(generated_data_growth_rate, aes(x = Week, y = Growth_Rate)) +
  geom_line(color = "red", size = 1) +
  labs(title = "Growth Rate per Week using Exp_Model_Laccaria_bicolor_25",
       x = "Week",
       y = "Growth Rate") +
  theme_minimal()

LC_20_growth_rate <- LC_20 %>%
  group_by(strain_ID, Temperature, Plate) %>%
  arrange(strain_ID, Temperature, Plate, Week) %>%
  mutate(
    Previous_Week = lag(Week),
    Previous_Growth = lag(Growth),
    Growth_Rate = ifelse(is.na(Previous_Week) | is.na(Previous_Growth), 0, (Growth - Previous_Growth) / (Week - Previous_Week))
  ) %>%
  ungroup()

ggplot(LC_20_growth_rate, aes(x = Week, y = Growth_Rate)) +
  geom_point() +
  theme_minimal()

#--------deritive function generation/ growth rate

# Initialize an empty data frame to store the model derivatives
model_derivatives <- data.frame()

# Step 1: Loop through the models to compute derivatives
for(model_name in names(exponential_models)) {
  
  # Extract the model
  model <- exponential_models[[model_name]]
  
  # Extract the coefficients (intercept and slope)
  coefficients <- coef(model)
  intercept <- coefficients[1]
  slope <- coefficients[2]
  
  # Derivative equation for Growth in terms of Week
  derivative_equation <- paste0("Growth * ", round(slope, 4))
  
  # Extract species and temperature from the model name
  model_info <- strsplit(model_name, "_")[[1]]
  species <- model_info[3]
  temperature <- model_info[4]
  
  # Add the derivative equation to the model_derivatives data frame
  model_derivatives <- rbind(model_derivatives, data.frame(
    Species = species,
    Temperature = temperature,
    Derivative_Equation = derivative_equation
  ))
}

# Print the model_derivatives data frame
print(model_derivatives)


# Step 1: Retrieve the model for Laccaria bicolor at 20°C

exp_model <- exponential_models[["Exp_Model_Laccaria bicolor_20"]]

# Step 2: Extract the slope (from the model coefficients)
coefficients <- coef(exp_model)
slope <- coefficients[2]  # This is the slope of the Week variable

# Step 3: Generate new Week values for prediction
new_weeks <- seq(min(df_1_5$Week), max(df_1_5$Week), length.out = 100)

# Step 4: Predict log(Growth) using the model and convert to Growth
predicted_log_growth <- predict(exp_model, newdata = data.frame(Week = new_weeks))
predicted_growth <- exp(predicted_log_growth)

# Step 5: Calculate the derivative (growth rate) using the formula Growth * slope
predicted_growth_rate <- predicted_growth * slope

# Step 6: Create a data frame for plotting
derivative_data <- data.frame(
  Week = new_weeks,
  Growth_Rate = predicted_growth_rate
)

# Step 7: Plot the derivative (growth rate) function
ggplot(derivative_data, aes(x = Week, y = Growth_Rate)) +
  geom_line(color = "blue", size = 1) +
  labs(title = "Derivative (Growth Rate) for Laccaria bicolor at 20°C",
       x = "Week",
       y = "Growth Rate") +
  theme_minimal()
#---------------------maximum growth rate

# Initialize an empty data frame to store the maximum growth rates
maximum_growth_rate <- data.frame()

# Step 1: Loop through each model in the exponential_models list
for(model_name in names(exponential_models)) {
  
  # Extract the model
  model <- exponential_models[[model_name]]
  
  # Extract the coefficients (slope for calculating growth rate)
  coefficients <- coef(model)
  slope <- coefficients[2]
  
  # Step 2: Predict log(Growth) at week 5 using the model
  log_growth_at_week_5 <- predict(model, newdata = data.frame(Week = 3))
  growth_at_week_5 <- exp(log_growth_at_week_5)  # Convert back to Growth
  
  # Step 3: Calculate the growth rate using the derivative formula
  growth_rate_at_week_5 <- growth_at_week_5 * slope
  
  # Step 4: Extract species and temperature from the model name
  model_info <- strsplit(model_name, "_")[[1]]
  species <- model_info[3]
  temperature <- model_info[4]
  
  # Step 5: Add the calculated growth rate to the maximum_growth_rate data frame
  maximum_growth_rate <- rbind(maximum_growth_rate, data.frame(
    Species = species,
    Temperature = temperature,
    Week = 3,
    Growth_Rate = growth_rate_at_week_5
  ))
}

# Print the maximum_growth_rate data frame
print(maximum_growth_rate)

ggplot(maximum_growth_rate, aes(x = Temperature, y = Growth_Rate, group = Species, color = Species)) +
  geom_line(size = 1.5, alpha = 0.7) + # Add lines
  geom_point(size = 4, alpha = 0.7) + # Add points
  scale_color_viridis_d(option = "viridis", begin = 0, end = 0.85)+
  labs(title = "Highest Growth Rate of Fungi by Temperature",
       x = "Temperature (Celsius)",
       y = "Highest Growth Rate",
       color = "Species") +
  theme_minimal()
