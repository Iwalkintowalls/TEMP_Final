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
library(multcomp)



df <- read.csv("Rosalynn Tidy data.csv")
df <-df %>%
  filter(Week %in% 1:5, strain_ID != "Suilla ")
df <-df %>%
  mutate(Temperature = as.factor(Temperature..Celsius.))


df_1_5 <- df %>%
  filter(Week %in% 1:5, strain_ID != "Suilla ")
# Convert relevant columns to factors
df_1_5$Temperature..Celsius. <- as.factor(df_1_5$Temperature..Celsius.)
#df_1_5$Week <- as.factor(df_1_5$Week)
df_1_5$Species <- as.factor(df_1_5$Species)

df_1_5 <- df_1_5 %>%
  mutate(Temperature = as.factor(Temperature..Celsius.))

final_week_data <- df %>%
  filter(Week == 5)


initial_growth <- df_1_5[df_1_5$Week == 1, c("strain_ID", "Growth")]
colnames(initial_growth)[colnames(initial_growth) == "Growth"] <- "Initial_Growth"

# Merge the initial growth back into the main dataset
df_1_5 <- merge(df_1_5, initial_growth, by = "strain_ID")

# Subset data for Laccaria bicolor and exclude Week 1
df_1_5 <- subset(df_1_5, Week != 1)


run_ancova_for_species <- function(data, species_name) {
  # Filter the data for the given species and exclude Week 1
  species_data <- subset(data, Species == species_name & Week != 1)
  
  # Run the ANCOVA model
  ancova_model <- lm(Growth ~ Temperature + Initial_Growth, data = species_data)
  
  # Extract the p-values for the temperature effect
  coefficients_summary <- summary(ancova_model)$coefficients
  p_value_20 <- coefficients_summary["Temperature20", "Pr(>|t|)", drop = TRUE]  # For Temperature 20C
  p_value_25 <- coefficients_summary["Temperature25", "Pr(>|t|)", drop = TRUE]  # For Temperature 25C
  initial_size_effect <- coefficients_summary["Initial_Growth", "Pr(>|t|)", drop = TRUE]
  
  # Return a data frame with the species, p-values for both comparisons, and relevant comparisons
  return(data.frame(Species = species_name,initial_size_effect, p_value_20 = p_value_20, p_value_25 = p_value_25))
}

perform_tukey_test <- function(species_data) {
  anova_model <- aov(Growth ~ Temperature, data = species_data)
  tukey_result <- TukeyHSD(anova_model)
  
  # Extract Tukey's HSD test results
  tukey_letters <- multcompLetters4(anova_model, tukey_result)$Temperature
  
  # Convert the Tukey letters into a data frame
  letters_df <- as.data.frame(tukey_letters$Letters)
  letters_df$Temperature <- rownames(letters_df)
  colnames(letters_df)[1] <- "letters"
  
  # Merge letters with the species data
  species_data <- merge(species_data, letters_df, by.x = "Temperature", by.y = "Temperature")
  
  # Create a summary data frame for text annotations
  letters_summary <- species_data %>%
    group_by(Temperature) %>%
    summarise(letters = unique(letters), .groups = 'drop')
  
  return(list(data = species_data, summary = letters_summary))
}

plot_list <- lapply(tukey_results, function(result) {
  species_data <- result$data
  letters_summary <- result$summary
  species_name <- unique(species_data$Species)
  
  p <- ggplot(species_data, aes(x = factor(Temperature), y = Growth, fill = factor(Temperature))) +
    geom_boxplot() +
    labs(title = paste("Final Growth of", species_name, "by Temperature"),
         x = "Temperature (Celsius)",
         y = "Final Growth (cm^2)") +
    theme_minimal() +
    scale_fill_viridis_d(option = "C", begin = 0, end = 0.85)
  
  # Add Tukey's HSD letters as annotations using the summary data
  p <- p + geom_text(data = letters_summary, aes(x = factor(Temperature), y = max(species_data$Growth) + 0.1, label = letters), size = 5)
  
  return(p)
})
# List of species names in your dataset
species_list <- unique(df$Species)

# Run ANCOVA for each species and store the results in a data frame
ancova_results <- do.call(rbind, lapply(species_list, function(species) {
  run_ancova_for_species(df_1_5, species)
}))

tukey_results <- lapply(species_list, function(species) {
  species_data <- final_week_data %>%
    filter(Species == species)
  perform_tukey_test(species_data)
})

# Add significance level annotations
#ancova_results <- ancova_results %>%
  #mutate(significance_20 = ifelse(p_value_20 < 0.05, "B", ""),
        # significance_25 = ifelse(p_value_25 < 0.05, "C", ""))

summary_df <- df_1_5 %>%
  group_by(Week, Temperature, Species) %>%
  summarise(
    mean_growth = mean(Growth, na.rm = TRUE),
    sd_growth = sd(Growth, na.rm = TRUE)
  )

# Filter the data for the last week
summary_last_week <- summary_df %>%
  filter(Week == 5)


summary_last_week <- merge(summary_last_week, ancova_results, by = "Species")

# Merge summary with tukey results for significant differences
significant_comparisons <- tukey_results %>%
  filter(`p adj` < 0.05) %>%
  mutate(
    Temperature1 = sub("-.*", "", comparison),
    Temperature2 = sub(".*-", "", comparison),
    y_position =  max(summary_last_week$mean_growth) + 2  # Adjust this value depending on your data
  )


# Create the bar plot
p <- ggplot(summary_last_week, aes(x = factor(Temperature), y = mean_growth, fill = factor(Temperature))) +
  geom_bar(stat = "identity", position = position_dodge(0.9), width = 0.7) +
  geom_errorbar(aes(ymin = mean_growth - sd_growth, ymax = mean_growth + sd_growth),
                width = 0.2, position = position_dodge(0.9)) +
  facet_wrap(~ Species, scales = "free_y") +
  scale_fill_viridis_d(option = "C", begin = 0, end = 0.85) +
  labs(title = "Average Growth of Fungi at Different Temperatures (Last Week)",
       x = "Temperature (Celsius)",
       y = "Average Growth (cm^2)") +
  theme_minimal()
p

# Combine all species plots together into one page
combined_final_growth_plot <- grid.arrange(grobs = plot_list, nrow = 2, ncol =3 )

# Save the combined plot if needed
ggsave("final_growth_combined_plot.png", combined_final_growth_plot, width = 8, height = 12)

#####Stats on acclimation data

df_acclim <- read.csv("acclimation data.csv")
cleaned_data <- df_acclim %>%
  na.omit()

non_acclimated_data_15 <- cleaned_data %>%
  filter(temp_init_C == 25 & temp_final_C == 15)

acclimated_data_15 <- cleaned_data %>%
  filter(temp_init_C == 15 & temp_final_C == 15)


# Combine the filtered data
combined_data_15 <- bind_rows(
  acclimated_data_15 %>% mutate(condition = "Acclimated (15->15°C)"),
  non_acclimated_data_15 %>% mutate(condition = "Non-Acclimated (25->15°C)")
)

non_acclimated_data_25 <- cleaned_data %>%
  filter(temp_init_C == 15 & temp_final_C == 25)

acclimated_data_25 <- cleaned_data %>%
  filter(temp_init_C == 25 & temp_final_C == 25)

# Combine the filtered data
combined_data_25 <- bind_rows(
  acclimated_data_25 %>% mutate(condition = "Acclimated (25->25°C)"),
  non_acclimated_data_25 %>% mutate(condition = "Non-Acclimated (15->25°C)")
)
#Combined comparison
combined_data_15_25 <- bind_rows(combined_data_15,combined_data_25)

initial_growth_acclim <- combined_data_15_25[combined_data_15_25$Days == 0, c("strain_ID", "colony_area_cm2")]
colnames(initial_growth_acclim)[colnames(initial_growth_acclim) == "colony_area_cm2"] <- "Initial_Growth"

# Merge the initial growth back into the main dataset
combined_data_15_25 <- merge(combined_data_15_25, initial_growth_acclim, by = "strain_ID")

# Subset data for Laccaria bicolor and exclude Week 1
combined_data_15_25 <- subset(combined_data_15_25, Days != 0)

species_list_acclim <- unique(combined_data_15_25$strain_sp)

ancova_results <- do.call(rbind, lapply(species_list_acclim, function(strain_sp) {
  run_ancova_for_species(combined_data_15_25, strain_sp)
}))

