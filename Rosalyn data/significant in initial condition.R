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
library(gridExtra)



df <- read.csv("Rosalynn Tidy data.csv")
df <-df %>%
  filter(Week %in% 1:5, strain_ID != "Suilla ")
df <-df %>%
  mutate(Temperature = as.factor(Temperature..Celsius.))

# Function to perform analysis and create a plot for each species
create_species_plot <- function(species_name, df) {
  
  # Filter data for the species and initial growth (Week 1)
  species_data <- df %>%
    filter(Species == species_name & Week == 1)
  
  # Perform ANOVA
  anova_model <- aov(Growth ~ Temperature, data = species_data)
  
  # Perform Tukey's HSD test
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
  
  # Create the boxplot
  p <- ggplot(species_data, aes(x = factor(Temperature), y = Growth, fill = factor(Temperature))) +
    geom_boxplot() +
    labs(title = paste("Initial Growth of", species_name, "by Temperature"),
         x = "Temperature (Celsius)",
         y = "Initial Growth (cm^2)") +
    theme_minimal() +
    scale_fill_viridis_d(option = "C", begin = 0, end = 0.85)
  
  # Add Tukey's HSD letters as annotations using the summary data
  p <- p + geom_text(data = letters_summary, aes(x = factor(Temperature), y = max(species_data$Growth) + 0.1, label = letters), size = 5)
  
  return(p)
}

# Create plots for each species
plot_rhizopogon_idahoensis <- create_species_plot("Rhizopogon idahoensis", df)
plot_rhizopogon_evadens <- create_species_plot("Rhizopogon Evadens", df)
plot_suillus_lakei <- create_species_plot("Suillus lakei", df)

# Combine all three plots
combined_plot <- grid.arrange(plot_rhizopogon_idahoensis, plot_rhizopogon_evadens, plot_suillus_lakei, ncol = 1)

# Save the combined plot if needed
ggsave("combined_plot.png", combined_plot, width = 8, height = 12)


# Filter data for Rhizopogon idahoensis and initial growth (assuming initial growth is in Week 1)
rhizopogon_initial_growth <- df %>%
  filter(Species == "Rhizopogon Evadens" & Week == 1)
# Perform ANOVA
anova_model <- aov(Growth ~ Temperature, data = rhizopogon_initial_growth)

# Perform Tukey's HSD test
tukey_result <- TukeyHSD(anova_model)

# Print the Tukey HSD results
print(tukey_result$Temperature)
plot(tukey_result)
