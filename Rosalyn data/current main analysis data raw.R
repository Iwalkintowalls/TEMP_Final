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
df <- read.csv("Rosalynn Tidy data.csv")


#`````````````````````````` SECTION A FIGURES
#Filter week 1-5, sulluis data up to week 6. 
df_1_5 <- df %>%
  filter(Week %in% 1:5)
# Convert relevant columns to factors
df_1_5$Temperature..Celsius. <- as.factor(df_1_5$Temperature..Celsius.)
#df_1_5$Week <- as.factor(df_1_5$Week)
df_1_5$Species <- as.factor(df_1_5$Species)

# Summarize data to get the mean and standard deviation of growth per week, species, and temperature
#Aggregated average according to species, average out all strains from all plate per week per species
summary_df <- df_1_5 %>%
  group_by(Week, Temperature..Celsius., Species) %>%
  summarise(
    mean_growth = mean(Growth, na.rm = TRUE),
    sd_growth = sd(Growth, na.rm = TRUE)
  )

#Figure 1A
ggplot(summary_df, aes(x = Week, y = mean_growth, color = Species)) +
  geom_line(aes(group = Species), size = 1.5, alpha = 0.7) + # Increase line size and add transparency
  geom_point(size = 4, alpha = 0.7) + # Increase point size and add transparency
  geom_errorbar(aes(ymin = mean_growth - sd_growth, ymax = mean_growth + sd_growth),
                width = 1, position = position_dodge(0.2), alpha = 0.7) + # Offset error bars and add transparency
  scale_color_viridis_d(option = "C", begin = 0, end = 0.85) + # Use viridis color palette
  labs(title = "Average Growth of Fungi at Different Temperatures",
       x = "Week",
       y = "Average Growth (cm^2)",
       color = "Species") +
  theme_minimal() +
  facet_wrap(~ Temperature..Celsius., scales = "fixed") # Use fixed y-axis scaling

#Figure 1B
ggplot(summary_df, aes(x = Week, y = mean_growth, color = Temperature..Celsius.)) +
  geom_line(aes(group = Temperature..Celsius.), size = 1.5, alpha = 0.7) + # Increase line size and add transparency
  geom_point(size = 4, alpha = 0.7) + # Increase point size and add transparency
  geom_errorbar(aes(ymin = mean_growth - sd_growth, ymax = mean_growth + sd_growth),
                width = 0.2, position = position_dodge(0.1), alpha = 0.7) + # Offset error bars and add transparency
  scale_color_viridis_d(option = "C", begin = 0, end = 0.85) + # Use viridis color palette
  labs(title = "Average Growth of Fungi at Different Temperatures",
       x = "Week",
       y = "Average Growth (cm^2)",
       color = "Temperature (Celsius)") +
  theme_minimal() +
  facet_wrap(~ Species, scales = "fixed") # Facet by species with free y-axis scaling

#Figure1C
ggplot(summary_df, aes(x = Week, y = mean_growth, color = Species)) +
  geom_line(size = 1.5, alpha = 0.7) + # Add lines and transparency
  geom_point(size = 4, alpha = 0.7) + # Add points and transparency
  geom_errorbar(aes(ymin = mean_growth - sd_growth, ymax = mean_growth + sd_growth),
                width = 0.2, position = position_dodge(0.1), alpha = 0.7) + # Offset error bars and add transparency
  scale_color_viridis_d(option = "inferno", begin = 0, end = 0.85) + # Use viridis color palette
  labs(title = "Average Growth of Fungi at Different Temperatures",
       x = "Week",
       y = "Average Growth (cm^2)",
       color = "Species") +
  theme_minimal() +
  facet_grid(rows = vars(Temperature..Celsius.), cols = vars(Species), scales = "free_y") #Y scale fix across temp
#facet_grid(rows = vars(Temperature..Celsius.), cols = vars(Species), scales = "free_y") #free y scale on across temp


# Calculate the rate of growth for each week
# Calculating growth from the raw data. Using (y2-y1)/(x2-x1) on each strains for each plate for each species
#check the data frame for structure
df_growth_rate <- df_1_5 %>%
  group_by(strain_ID, Temperature..Celsius., Plate) %>%
  arrange(strain_ID, Temperature..Celsius., Plate, Week) %>%
  mutate(
    Previous_Week = lag(Week),
    Previous_Growth = lag(Growth),
    Growth_Rate = ifelse(is.na(Previous_Week) | is.na(Previous_Growth), 0, (Growth - Previous_Growth) / (Week - Previous_Week))
  ) %>%
  ungroup()

# Finding average and standard deviation
summary_df_growth_rate <- df_growth_rate %>%
  group_by(Week, Temperature..Celsius., Species,) %>%
  summarise(
    mean_growth_rate = mean(Growth_Rate, na.rm = TRUE),
    sd_growth_rate = sd(Growth_Rate, na.rm = TRUE)
  )

#Figure 2A
ggplot(summary_df, aes(x = Week, y = mean_growth_rate, color = Species)) +
  geom_line(aes(group = Species), size = 1.5, alpha = 0.7) + # Increase line size and add transparency
  geom_point(size = 4, alpha = 0.7) + # Increase point size and add transparency
  geom_errorbar(aes(ymin = mean_growth_rate - sd_growth_rate, ymax = mean_growth_rate + sd_growth_rate),
                width = 0.2, position = position_dodge(0.1), alpha = 0.7) + # Offset error bars and add transparency
  scale_color_viridis_d(option = "inferno", begin = 0, end = 0.85) + # Use viridis color palette
  labs(title = "Rate of Growth of Fungi at Different Temperatures",
       x = "Week",
       y = "Rate of Growth (cm^2/week)",
       color = "Species") +
  theme_minimal() +
  facet_wrap(~ Temperature..Celsius., scales = "fixed") # Use fixed y-axis scaling

#Figure 2B
ggplot(summary_df, aes(x = Week, y = mean_growth_rate, color = Temperature..Celsius.)) +
  geom_line(aes(group = Temperature..Celsius.), size = 1.5, alpha = 0.7) + # Increase line size and add transparency
  geom_point(size = 4, alpha = 0.7) + # Increase point size and add transparency
  geom_errorbar(aes(ymin = mean_growth_rate - sd_growth_rate, ymax = mean_growth_rate + sd_growth_rate),
                width = 0.2, position = position_dodge(0.1), alpha = 0.7) + # Offset error bars and add transparency
  scale_color_viridis_d(option = "inferno", begin = 0, end = 0.85) + # Use viridis color palette
  labs(title = "Rate of Growth of Fungi by Species",
       x = "Week",
       y = "Rate of Growth (cm^2/week)",
       color = "Temperature (Celsius)") +
  theme_minimal() +
  facet_wrap(~ Species, scales = "fixed") # Facet by species with free y-axis scaling

#Determining highest growth rate
#Select the highest growth rate available from the growth rate calculation
highest_growth_rate <- summary_df %>%
  group_by(Temperature..Celsius., Species) %>%
  filter(mean_growth_rate == max(mean_growth_rate)) %>%
  ungroup()

#Figure 3
# Create line graph of the highest growth rate by temperature
ggplot(highest_growth_rate, aes(x = Temperature..Celsius., y = mean_growth_rate, group = Species, color = Species)) +
  geom_line(size = 1.5, alpha = 0.7) + # Add lines
  geom_point(size = 4, alpha = 0.7) + # Add points
  geom_errorbar(aes(ymin = mean_growth_rate - sd_growth_rate, ymax = mean_growth_rate + sd_growth_rate), 
                width = 0.2, position = position_dodge(0.1), alpha = 0.7) + # Add error bars
  scale_color_viridis_d(option = "viridis", begin = 0, end = 0.85)+
  labs(title = "Highest Growth Rate of Fungi by Temperature",
       x = "Temperature (Celsius)",
       y = "Highest Growth Rate",
       color = "Species") +
  theme_minimal()

####Figure 3 further analysis

# Finding average and standard deviation
summary_df_growth_rate <- df_growth_rate %>%
  group_by(Week, Temperature..Celsius., Species,) %>%
  summarise(
    mean_growth_rate = mean(Growth_Rate, na.rm = TRUE),
    sd_growth_rate = sd(Growth_Rate, na.rm = TRUE)
  )
highest_growth_rate <- summary_df_growth_rate %>%
  group_by(Temperature..Celsius., Species) %>%
  filter(mean_growth_rate == max(mean_growth_rate)) %>%
  ungroup()

raw_growth_data <- df_growth_rate %>%
  semi_join(highest_growth_rate, by = c("Species", "Week", "Temperature..Celsius."))


# Create the boxplot with jittered points for each species
a<-ggplot(raw_growth_data, aes(x = factor(Temperature..Celsius.), y = Growth_Rate, color = Species)) +
  geom_boxplot(aes(group = interaction(Species, Temperature..Celsius.)), outlier.shape = NA, alpha = 0.5, position = position_dodge(width = 0.75)) +
  geom_jitter(aes(shape = strain_ID), size = 2, alpha = 0.7, position = position_dodge(width = 0.75)) +
  scale_color_viridis_d(option = "C", begin = 0, end = 0.85) +
  scale_shape_manual(values = 1:length(unique(df_growth_rate$strain_ID))) +  # Assign different shapes for each strain
  labs(title = "Highest Growth Rate of Fungi by Temperature",
       x = "Temperature (Celsius)",
       y = "Highest Growth Rate at Any Week (cm^2/week") +
  theme_minimal() +
  coord_cartesian(ylim = c(0, 6.3))+
  facet_wrap(~ Species, scales = "fixed") +  # Facet by species with free y-axis scaling
  theme(legend.position = "right")



b<-ggplot(highest_growth_rate, aes(x = Temperature..Celsius., y = mean_growth_rate, group = Species, color = Species)) +
  geom_line(size = 1.5, alpha = 0.7) + # Add lines
  geom_point(size = 4, alpha = 0.7) + # Add points
  geom_errorbar(aes(ymin = mean_growth_rate - sd_growth_rate, ymax = mean_growth_rate + sd_growth_rate), 
                width = 0.2, position = position_dodge(0.1), alpha = 0.7) + # Add error bars
  scale_color_viridis_d(option = "C", begin = 0, end = 0.85)+
  labs(title = "Highest Growth Rate of Fungi by Temperature",
       x = "Temperature (Celsius)",
       y = "Highest Growth Rate at Any Week (cm^2/week",
       color = "Species") +
  coord_cartesian(ylim = c(0, 6.3))+
  facet_wrap(~ Species, scales = "fixed")+
  theme_minimal()

grid.arrange(a, b, ncol=2)
######INTRASPECIES ANALYSIS##############
#Cenococcum and Laccaria species only have one strain each, filter out for other strain analysis
df_strain <- df %>%
  filter(Week %in% 1:5) %>%
  filter(!Species %in% c("Cenococcum geophilum", "Laccaria bicolor"))

# Convert relevant columns to factors, except Week and Growth which should be numeric for calculation
df_strain$Temperature..Celsius. <- as.factor(df_strain$Temperature..Celsius.)
df_strain$Species <- as.factor(df_strain$Species)
df_strain$strain_ID <- as.factor(df_strain$strain_ID)
df_strain$Week <- as.numeric(df_strain$Week)
df_strain$Growth <- as.numeric(df_strain$Growth)

# Summarize data to get the mean and standard deviation of growth per week, strain_ID, species, and temperature
summary_df_strain <- df_strain%>%
  group_by(Week, Temperature..Celsius., Species, strain_ID) %>%
  summarise(
    mean_growth = mean(Growth, na.rm = TRUE),
    sd_growth = sd(Growth, na.rm = TRUE)
  ) %>%
  ungroup()

#Figure 4
# Create line graph of the average growth per strain per week for each species, faceted by temperature
ggplot(summary_df_strain, aes(x = Week, y = mean_growth, color = strain_ID, group = strain_ID)) +
  geom_line(size = 1.5, alpha = 0.7) + # Add lines and transparency
  geom_point(size = 4, alpha = 0.7) + # Add points and transparency
  geom_errorbar(aes(ymin = mean_growth - sd_growth, ymax = mean_growth + sd_growth),
                width = 0.2, position = position_dodge(0.1), alpha = 0.7) + # Offset error bars and add transparency
  scale_color_viridis_d(option = "inferno", begin = 0, end = 0.85) + # Use viridis color palette
  labs(title = "Average Growth of Strains per Week per Species",
       x = "Week",
       y = "Average Growth",
       color = "Strain ID") +
  theme_minimal() +
  facet_grid(rows = vars(Temperature..Celsius.), cols = vars(Species), scales = "free_y") # Facet by temperature and species with free y-axis scaling

# Calculate growth rates for each plate
df_strain_growth_rate <- df_strain %>%
  group_by(Species, Temperature..Celsius., strain_ID, Plate) %>%
  arrange(Species, Temperature..Celsius., strain_ID, Plate, Week) %>%
  mutate(
    Previous_Week = lag(Week),
    Previous_Growth = lag(Growth),
    Growth_Rate = ifelse(is.na(Previous_Week) | is.na(Previous_Growth), 0, (Growth - Previous_Growth) / (Week - Previous_Week))
  ) %>%
  ungroup()

# Summarize data to get the mean and standard deviation of growth rate per week, strain_ID, species, and temperature
summary_strain_growth_rate_df <- df_strain_growth_rate %>%
  group_by(Week, Temperature..Celsius., Species, strain_ID) %>%
  summarise(
    mean_growth_rate = mean(Growth_Rate, na.rm = TRUE),
    sd_growth_rate = sd(Growth_Rate, na.rm = TRUE)
  ) %>%
  ungroup()

#Figure5
ggplot(summary_strain_growth_rate_df, aes(x = Week, y = mean_growth_rate, color = strain_ID, group = strain_ID)) +
  geom_line(size = 1.5, alpha = 0.7) + # Add lines and transparency
  geom_point(size = 4, alpha = 0.7) + # Add points and transparency
  geom_errorbar(aes(ymin = mean_growth_rate - sd_growth_rate, ymax = mean_growth_rate + sd_growth_rate),
                width = 0.2, position = position_dodge(0.1), alpha = 0.7) + # Offset error bars and add transparency
  scale_color_viridis_d(option = "inferno", begin = 0, end = 0.85) + # Use viridis color palette
  labs(title = "Average Growth Rate of Strains per Week per Species",
       x = "Week",
       y = "Average Growth Rate",
       color = "Strain ID") +
  theme_minimal() +
  facet_grid(rows = vars(Temperature..Celsius.), cols = vars(Species), scales = "free_y") # Facet by temperature and species with free y-axis scaling

#find highest growth rate
highest_growth_rate_strain <- summary_strain_growth_rate_df %>%
  group_by(Temperature..Celsius., strain_ID) %>%
  filter(mean_growth_rate == max(mean_growth_rate)) %>%
  ungroup()

#Figure6
ggplot(highest_growth_rate_strain, aes(x = Temperature..Celsius., y = mean_growth_rate, color = strain_ID, group = strain_ID)) +
  geom_line(size = 1.5, alpha = 0.7) + # Add lines and transparency
  geom_point(size = 4, alpha = 0.7) + # Add points and transparency
  geom_errorbar(aes(ymin = mean_growth_rate - sd_growth_rate, ymax = mean_growth_rate + sd_growth_rate),
                width = 0.2, position = position_dodge(0.1), alpha = 0.7) + # Offset error bars and add transparency
  scale_color_viridis_d(option = "inferno", begin = 0, end = 0.85) + # Use viridis color palette
  labs(title = "Highest Growth Rate of Strains at Each Temperature",
       x = "Temperature (Celsius)",
       y = "Highest Growth Rate",
       color = "Strain ID") +
  theme_minimal() +
  facet_wrap(~ Species, scales = "free_y", ncol = 3, nrow = 1) # Facet by species with free y-axis scaling

####relative growth#####
df_1_5 <- df %>%
  filter(Week %in% 1:5, strain_ID != "Suilla ")
df_max_growth <- df_1_5 %>%
  group_by(strain_ID, Temperature..Celsius., Plate) %>%
  summarise(Max_Growth = max(Growth, na.rm = TRUE)) %>%
  ungroup()

# Join the max growth data back to the original data frame to calculate the relative size
df_relative_size <- df_1_5 %>%
  left_join(df_max_growth, by = c("strain_ID", "Temperature..Celsius.", "Plate")) %>%
  mutate(Relative_Size =  Growth /Max_Growth) # Optionally remove the Max_Growth column if not needed

# View the df_relative_size data frame
head(df_relative_size)

# Custom labeller function to add "C" after temperature values

summary_relative_size_df <- df_relative_size %>%
  group_by(Week, Temperature..Celsius., Species) %>%
  summarise(
    mean_relative_size = mean(Relative_Size, na.rm = TRUE),
    sd_relative_size = sd(Relative_Size, na.rm = TRUE)
  ) %>%
  ungroup()
#figure1D
ggplot(summary_relative_size_df, aes(x = Week, y = mean_relative_size, color = Species, group = Species)) +
  geom_line(size = 1.5, alpha = 0.7) + # Add lines and transparency
  geom_point(size = 4, alpha = 0.7) + # Add points and transparency
  geom_errorbar(aes(ymin = mean_relative_size - sd_relative_size, ymax = mean_relative_size + sd_relative_size),
                width = 0.2, position = position_dodge(0.1), alpha = 0.7) + # Offset error bars and add transparency
  scale_color_viridis_d(option = "inferno", begin = 0, end = 0.85) + # Use viridis color palette
  labs(title = "Average Relative Size of Strains per Week per Species",
       x = "Week",
       y = "Average Relative Size",
       color = "Strain ID") +
  theme_minimal() +
  facet_grid(rows = vars(Temperature..Celsius.), cols = vars(Species), scales = "free_y")

# Calculate growth rates for each plate
df_strain_growth_rate <- df_relative_size %>%
  group_by(Species, Temperature..Celsius., strain_ID, Plate) %>%
  arrange(Species, Temperature..Celsius., strain_ID, Plate, Week) %>%
  mutate(
    Previous_Week = lag(Week),
    Previous_Growth = lag(Growth),
    Growth_Rate = ifelse(is.na(Previous_Week) | is.na(Previous_Growth), 0, (Growth - Previous_Growth) / (Week - Previous_Week))
  ) %>%
  ungroup()

# Summarize data to get the mean and standard deviation of growth rate per week, strain_ID, species, and temperature
summary_strain_growth_rate_df <- df_strain_growth_rate %>%
  group_by(Week, Temperature..Celsius., Species) %>%
  summarise(
    mean_growth_rate = mean(Growth_Rate, na.rm = TRUE),
    sd_growth_rate = sd(Growth_Rate, na.rm = TRUE)
  ) %>%
  ungroup()

#Figure5
ggplot(summary_strain_growth_rate_df, aes(x = Week, y = mean_growth_rate, color = Species, group = Species)) +
  geom_line(size = 1.5, alpha = 0.7) + # Add lines and transparency
  geom_point(size = 4, alpha = 0.7) + # Add points and transparency
  geom_errorbar(aes(ymin = mean_growth_rate - sd_growth_rate, ymax = mean_growth_rate + sd_growth_rate),
                width = 0.2, position = position_dodge(0.1), alpha = 0.7) + # Offset error bars and add transparency
  scale_color_viridis_d(option = "inferno", begin = 0, end = 0.85) + # Use viridis color palette
  labs(title = "Average Growth Rate of Strains per Week per Species",
       x = "Week",
       y = "Average Growth Rate",
       color = "Strain ID") +
  theme_minimal() +
  facet_grid(rows = vars(Temperature..Celsius.), cols = vars(Species), scales = "free_y") # Facet by temperature and species with free y-axis scaling

####Relative Growth Rate

relative_growth_rate <- df_1_5 %>%
  group_by(strain_ID, Temperature..Celsius., Plate) %>%
  arrange(strain_ID, Temperature..Celsius., Plate, Week) %>%
  mutate(
    Previous_Week = lag(Week),
    Previous_Growth = lag(Growth),
    Growth_Rate = ifelse(
      is.na(Previous_Week) | is.na(Previous_Growth), 
      0, 
      (log(Growth) - log(Previous_Growth)) / (Week - Previous_Week)
    )
  ) %>%
  ungroup()

# Calculate mean and standard deviation of relative growth rate
summary_relative_growth_rate <- relative_growth_rate %>%
  group_by(Week, Temperature..Celsius., Species) %>%
  summarize(
    mean_growth = mean(Growth_Rate, na.rm = TRUE),
    sd_growth = sd(Growth_Rate, na.rm = TRUE)
  ) %>%
  ungroup()

#Relative growth rate graph
ggplot(summary_relative_growth_rate, aes(x = Week, y = mean_growth, color = Temperature..Celsius.)) +
  geom_line(aes(group = Temperature..Celsius.), size = 1.5, alpha = 0.7) + # Increase line size and add transparency
  geom_point(size = 4, alpha = 0.7) + # Increase point size and add transparency
  geom_errorbar(aes(ymin = mean_growth - sd_growth, ymax = mean_growth + sd_growth),
                width = 0.2, position = position_dodge(0.1), alpha = 0.7) + # Offset error bars and add transparency
  scale_color_viridis_d(option = "C", begin = 0, end = 0.85) + # Use viridis color palette
  labs(title = "Average Relative Growth Rate of Fungi at Different Temperatures",
       x = "Week",
       y = "Average Relative Growth Rate (cm^2/(cm^2*Week))",
       color = "Temperature (Celsius)") +
  theme_minimal() +
  facet_wrap(~ Species, scales = "fixed") # Facet by species with fixed y-axis scaling


##relative growth rate strain
summary_relative_growth_rate_strain <- relative_growth_rate %>%
  group_by(Week, Temperature..Celsius., strain_ID, Species) %>%
  summarize(
    mean_growth = mean(Growth_Rate, na.rm = TRUE),
    sd_growth = sd(Growth_Rate, na.rm = TRUE)
  ) %>%
  ungroup()

summary_relative_growth_rate_strain <- summary_relative_growth_rate_strain %>%
  filter(Species != "Cenococcum geophilum" & Species != "Laccaria bicolor")

ggplot(summary_relative_growth_rate_strain, aes(x = Week, y = mean_growth, color = strain_ID, group = strain_ID)) +
  geom_line(size = 1.5, alpha = 0.7) + # Add lines and transparency
  geom_point(size = 4, alpha = 0.7) + # Add points and transparency
  geom_errorbar(aes(ymin = mean_growth - sd_growth, ymax = mean_growth + sd_growth),
                width = 0.2, position = position_dodge(0.1), alpha = 0.7) + # Offset error bars and add transparency
  scale_color_viridis_d(option = "inferno", begin = 0, end = 0.85) + # Use viridis color palette
  labs(title = "Average Relative Growth Rate of Fungal Strains",
       x = "Week",
       y = "Average Relative Growth Rate (cm^2/(cm^2*Week))",
       color = "Strain ID") +
  theme_minimal() +
  facet_grid(rows = vars(Temperature..Celsius.), cols = vars(Species), scales = "free_y")





###acclimation 
df_acclim <- read.csv("acclimation data.csv")

df_acclim <- df_acclim %>%
  mutate(strain_ID = gsub("\\s+", "", strain_ID))
df_acclim$strain_ID <- as.factor(df_acclim$strain_ID)

df_acclim <- df_acclim %>%
  mutate(strain_sp = gsub("\\s+", "", strain_sp))
df_acclim$strain_sp <- as.factor(df_acclim$strain_sp)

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

df_acclim_growth_rate <- combined_data_15_25 %>%
  group_by(strain_ID,condition, temp_final_C, strain_sp, plate_no) %>%
  arrange(strain_ID,condition, temp_final_C, strain_sp, plate_no, week) %>%
  mutate(
    Previous_Week = lag(week),
    Previous_Colony_Area = lag(colony_area_cm2),
    Growth_Rate = ifelse(is.na(Previous_Week) | is.na(Previous_Colony_Area), 0, (colony_area_cm2 - Previous_Colony_Area) / (week - Previous_Week))
  ) %>%
  ungroup()

# Summarize the growth rate for each strain
acclim_summary_growth_rate <- df_acclim_growth_rate %>%
  group_by(strain_sp, condition, Days) %>%
  summarise(
    mean_growth_rate = mean(Growth_Rate, na.rm = TRUE),
    sd_growth_rate = sd(Growth_Rate, na.rm = TRUE)
  )

ggplot(acclim_summary_growth_rate, aes(x = Days, y = mean_growth_rate, color = condition, group = condition)) +
  geom_point(size = 4, alpha = 0.7) +
  geom_line(aes(group = condition), alpha = 0.7) +
  geom_errorbar(aes(ymin = mean_growth_rate - sd_growth_rate, ymax = mean_growth_rate + sd_growth_rate),
                width = 0.2, position = position_dodge(0.1), alpha = 0.7) +
  facet_wrap(~ strain_sp) +
  scale_color_viridis_d(option = "inferno", begin = 0, end = 0.85) +
  labs(
    title = "Comparison of Fungal Growth Rate in Acclimated and Non-Acclimated Conditions",
    x = "Days",
    y = "Colony Area (cm²)/Days",
    color = "Condition"
  ) +
  theme_minimal()

df_acclim_relative_growth_rate <- combined_data_15_25 %>%
  group_by(strain_ID,condition, temp_final_C, strain_sp, plate_no) %>%
  arrange(strain_ID,condition, temp_final_C, strain_sp, plate_no, week) %>%
  mutate(
    Previous_Week = lag(week),
    Previous_Colony_Area = lag(colony_area_cm2),
    Growth_Rate = ifelse(is.na(Previous_Week) | is.na(Previous_Colony_Area), 0, (log(colony_area_cm2) - log(Previous_Colony_Area)) / (week - Previous_Week))
  ) %>%
  ungroup()

acclim_summary_growth_rate <- df_acclim_relative_growth_rate %>%
  group_by(strain_sp, condition, Days) %>%
  summarise(
    mean_growth_rate = mean(Growth_Rate, na.rm = TRUE),
    sd_growth_rate = sd(Growth_Rate, na.rm = TRUE)
  )

ggplot(acclim_summary_growth_rate, aes(x = Days, y = mean_growth_rate, color = condition, group = condition)) +
  geom_point(size = 4, alpha = 0.7) +
  geom_line(aes(group = condition), alpha = 0.7) +
  geom_errorbar(aes(ymin = mean_growth_rate - sd_growth_rate, ymax = mean_growth_rate + sd_growth_rate),
                width = 0.2, position = position_dodge(0.1), alpha = 0.7) +
  facet_wrap(~ strain_sp) +
  scale_color_viridis_d(option = "inferno", begin = 0, end = 0.85) +
  labs(
    title = "Relative Growth Rate in Acclimated and Non-Acclimated Conditions",
    x = "Days",
    y = "Relative growth rate (cm²)/(cm^2*(Days)",
    color = "Condition"
  ) +
  theme_minimal()

acclim_summary_growth_rate <- df_acclim_relative_growth_rate %>%
  group_by(strain_ID, strain_sp ,condition, Days) %>%
  summarise(
    mean_growth_rate = mean(Growth_Rate, na.rm = TRUE),
    sd_growth_rate = sd(Growth_Rate, na.rm = TRUE)
  )

acclim_summary_growth_rate <- acclim_summary_growth_rate %>%
  filter(strain_sp == "Suilluslakei")

ggplot(acclim_summary_growth_rate, aes(x = Days, y = mean_growth_rate, color = condition, group = condition)) +
  geom_point(size = 4, alpha = 0.7) +
  geom_line(aes(group = condition), alpha = 0.7) +
  geom_errorbar(aes(ymin = mean_growth_rate - sd_growth_rate, ymax = mean_growth_rate + sd_growth_rate),
                width = 0.2, position = position_dodge(0.1), alpha = 0.7) +
  facet_wrap(~ strain_ID) +
  scale_color_viridis_d(option = "inferno", begin = 0, end = 0.85) +
  labs(
    title = "Relative Growth Rate in Acclimated and Non-Acclimated Conditions",
    x = "Days",
    y = "Relative growth rate (cm²)/(cm^2*(Days)",
    color = "Condition"
  ) +
  theme_minimal()
