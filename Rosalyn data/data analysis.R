library(ggplot2)
library(dplyr)
library(viridis)
library(tidyr)
# Create the boxp"viridis"# Create the boxplot

df <- read.csv("Rosalynn Data - Long format all data.csv")
df <- df %>%
  mutate(Species = gsub("\\s+", "", Species))
#Average temp per week summary
df_summary <- df %>%
  group_by(Species, Week, Temperature..Celsius.) %>%
  summarize(Average_Growth = mean(Growth), .groups = 'drop')

#boxplot
ggplot(df_summary, aes(x = as.factor(Week), y = Average_Growth, fill = as.factor(Temperature..Celsius.))) +
  geom_boxplot() +
  facet_wrap(~ Species) +
  labs(x = "Week", y = "Average Growth", title = "Average Growth by Week for Each Species and Temperature") +
  theme_minimal() +
  scale_fill_viridis(discrete = TRUE, option = "D", name = "Temperature (°C)")


# Create the line plot
ggplot(df_summary, aes(x = Week, y = Average_Growth, color = as.factor(Temperature..Celsius.), shape = Species, group = interaction(Species, Temperature..Celsius.))) +
  geom_line() +
  geom_point(size = 3) +
  labs(x = "Week", y = "Average Growth", title = "Average Growth by Week for Each Species and Temperature") +
  theme_minimal() +
  scale_color_viridis(discrete = TRUE, option = "D", name = "Temperature (°C)") +
  scale_shape_manual(values = 1:length(unique(df_summary$Species)), name = "Species")

# Calculate the rate of growth for each week
df_rate_of_growth <- df_summary %>%
  arrange(Species, Temperature..Celsius., Week) %>%
  group_by(Species, Temperature..Celsius.) %>%
  mutate(
    Previous_Week = lag(Week),
    Previous_Growth = lag(Average_Growth),
    Rate_of_Growth = (Average_Growth - Previous_Growth) / (Week - Previous_Week)
  ) %>%
  ungroup() %>%
  replace_na(list(Rate_of_Growth = 0))

# Create the line plot for growth rate
ggplot(df_rate_of_growth, aes(x = Week, y = Rate_of_Growth, color = as.factor(Temperature..Celsius.), shape = Species, group = interaction(Species, Temperature..Celsius.))) +
  geom_line() +
  geom_point(size = 3) +
  labs(x = "Week", y = "Rate of Growth", title = "Rate of Growth by Week for Each Species and Temperature") +
  theme_minimal() +
  scale_color_viridis(discrete = TRUE, option = "D", name = "Temperature (°C)") +
  scale_shape_manual(values = 1:length(unique(df_summary$Species)), name = "Species")


# Find the highest growth rate for each species
highest_growth_rate <- df_rate_of_growth %>%
  group_by(Species, Temperature..Celsius.) %>%
  filter(Rate_of_Growth == max(Rate_of_Growth)) %>%
  select(Species, Temperature..Celsius., Week, Rate_of_Growth) %>%
  arrange(Species, Temperature..Celsius., desc(Rate_of_Growth))


# Find the highest growth rate for each species at each temperature
highest_growth_rate <- df_rate_of_growth %>%
  group_by(Species, Temperature..Celsius.) %>%
  summarize(Max_Growth_Rate = max(Rate_of_Growth), .groups = 'drop')

#growth curve
ggplot(highest_growth_rate, aes(x = Temperature..Celsius., y = Max_Growth_Rate, color = Species, group = Species)) +
  geom_line() +
  geom_point(size = 3) +
  labs(x = "Temperature (°C)", y = "Maximum Growth Rate", title = "Maximum Growth Rate by Temperature for Each Species") +
  theme_minimal() +
  scale_color_viridis(discrete = TRUE, option = "D", name = "Species")


# Create the line plot for the maximum growth rate
ggplot(highest_growth_rate, aes(x = Temperature..Celsius., y = Max_Growth_Rate, shape = Species, group = Species)) +
  geom_line() +
  geom_point(size = 3) +
  labs(x = "Temperature (°C)", y = "Maximum Growth Rate", title = "Maximum Growth Rate by Temperature for Each Species") +
  theme_minimal() +
  scale_shape_manual(values = 1:length(unique(highest_growth_rate$Species)), name = "Species")

output_file_path <- "C:/Users/sarif/OneDrive/Desktop/Rosalyn data/highest growth rate for each temp.csv"

# Save the new data frame to a CSV file
write.csv(highest_growth_rate, file = output_file_path, row.names = FALSE)
