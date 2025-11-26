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

df <- read.csv("acclimation data.csv")
#acclimation 15C base comparision-----------------------------------------------------
cleaned_data <- df %>%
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

# Calculate mean and standard deviation for each combination of species, week, and condition
summary_data_15 <- combined_data_15 %>%
  group_by(strain_sp,Days, condition) %>%
  summarise(
    mean_colony_area = mean(colony_area_cm2, na.rm = TRUE),
    sd_colony_area = sd(colony_area_cm2, na.rm = TRUE)
  )

# Create the graph
ggplot(summary_data_15, aes(x = Days, y = mean_colony_area, color = condition)) +
  geom_point(size = 4, alpha = 0.7) +
  geom_line(aes(group = condition), alpha = 0.7) +
  geom_errorbar(aes(ymin = mean_colony_area - sd_colony_area, ymax = mean_colony_area + sd_colony_area),
                width = 0.2, position = position_dodge(0.1), alpha = 0.7) +
  facet_wrap(~ strain_sp) +
  scale_color_viridis_d(option = "inferno", begin = 0, end = 0.85) +
  labs(
    title = "Comparison of Fungal Growth in Acclimated and Non-Acclimated Conditions",
    x = "Week",
    y = "Mean Colony Area (cm²)",
    color = "Condition"
  ) +
  theme_minimal()

#acclimation 25C base comparision-----------------------------------------------------

non_acclimated_data_25 <- cleaned_data %>%
  filter(temp_init_C == 15 & temp_final_C == 25)

acclimated_data_25 <- cleaned_data %>%
  filter(temp_init_C == 25 & temp_final_C == 25)

# Combine the filtered data
combined_data_25 <- bind_rows(
  acclimated_data_25 %>% mutate(condition = "Acclimated (25->25°C)"),
  non_acclimated_data_25 %>% mutate(condition = "Non-Acclimated (15->25°C)")
)

# Calculate mean and standard deviation for each combination of species, week, and condition
summary_data_25 <- combined_data_25 %>%
  group_by(strain_sp,Days, condition) %>%
  summarise(
    mean_colony_area = mean(colony_area_cm2, na.rm = TRUE),
    sd_colony_area = sd(colony_area_cm2, na.rm = TRUE)
  )

# Create the graph
ggplot(summary_data_25, aes(x = Days, y = mean_colony_area, color = condition)) +
  geom_point(size = 4, alpha = 0.7) +
  geom_line(aes(group = condition), alpha = 0.7) +
  geom_errorbar(aes(ymin = mean_colony_area - sd_colony_area, ymax = mean_colony_area + sd_colony_area),
                width = 0.2, position = position_dodge(0.1), alpha = 0.7) +
  facet_wrap(~ strain_sp) +
  scale_color_viridis_d(option = "viridis", begin = 0, end = 0.85) +
  labs(
    title = "Comparison of Fungal Growth in Acclimated and Non-Acclimated Conditions",
    x = "Days",
    y = "Mean Colony Area (cm²)",
    color = "Condition"
  ) +
  theme_minimal()

#Combined comparison
combined_data_15_25 <- bind_rows(combined_data_15,combined_data_25)
summary_data_15_25 <- combined_data_15_25 %>%
  group_by(strain_sp,Days, condition) %>%
  summarise(
    mean_colony_area = mean(colony_area_cm2, na.rm = TRUE),
    sd_colony_area = sd(colony_area_cm2, na.rm = TRUE)
  )

ggplot(summary_data_15_25, aes(x = Days, y = mean_colony_area, color = condition)) +
  geom_point(size = 4, alpha = 0.7) +
  geom_line(aes(group = condition), alpha = 0.7) +
  geom_errorbar(aes(ymin = mean_colony_area - sd_colony_area, ymax = mean_colony_area + sd_colony_area),
                width = 0.2, position = position_dodge(0.1), alpha = 0.7) +
  facet_wrap(~ strain_sp) +
  scale_color_viridis_d(option = "inferno", begin = 0, end = 0.85) +
  labs(
    title = "Comparison of Fungal Growth in Acclimated and Non-Acclimated Conditions",
    x = "Days",
    y = "Mean Colony Area (cm²)",
    color = "Condition"
  ) +
  theme_minimal()


#############Intraspecies#####################
#suillius lakei is the only one with strains
strain_combined_data <-combined_data_15_25%>% 
  filter(strain_sp == "Suillus lakei")


strain_ID_summary_data_15_25 <- strain_combined_data %>%
  group_by(strain_ID, strain_sp,Days, condition) %>%
  summarise(
    mean_colony_area = mean(colony_area_cm2, na.rm = TRUE),
    sd_colony_area = sd(colony_area_cm2, na.rm = TRUE)
  )

#Figure 10
ggplot(strain_ID_summary_data_15_25, aes(x = Days, y = mean_colony_area, color = condition, group = condition)) +
  geom_point(size = 4, alpha = 0.7) +
  geom_line(aes(group = condition), alpha = 0.7) +
  geom_errorbar(aes(ymin = mean_colony_area - sd_colony_area, ymax = mean_colony_area + sd_colony_area),
                width = 0.2, position = position_dodge(0.1), alpha = 0.7) +
  facet_wrap(~ strain_ID) +
  scale_color_viridis_d(option = "inferno", begin = 0, end = 0.85) +
  labs(
    title = "Comparison of Fungal Growth in Acclimated and Non-Acclimated Conditions",
    x = "Days",
    y = "Mean Colony Area (cm²)",
    color = "Condition"
  ) +
  theme_minimal()

# Calculate the growth rate
df_strain_growth_rate <- strain_combined_data %>%
  group_by(strain_ID,condition, temp_final_C, strain_sp, plate_no) %>%
  arrange(strain_ID,condition, temp_final_C, strain_sp, plate_no, week) %>%
  mutate(
    Previous_Week = lag(week),
    Previous_Colony_Area = lag(colony_area_cm2),
    Growth_Rate = ifelse(is.na(Previous_Week) | is.na(Previous_Colony_Area), 0, (colony_area_cm2 - Previous_Colony_Area) / (week - Previous_Week))
  ) %>%
  ungroup()

# Summarize the growth rate for each strain
strain_ID_summary_growth_rate <- df_strain_growth_rate %>%
  group_by(strain_sp, condition, Days, strain_ID) %>%
  summarise(
    mean_growth_rate = mean(Growth_Rate, na.rm = TRUE),
    sd_growth_rate = sd(Growth_Rate, na.rm = TRUE)
  )

ggplot(strain_ID_summary_growth_rate, aes(x = Days, y = mean_growth_rate, color = condition, group = condition)) +
  geom_point(size = 4, alpha = 0.7) +
  geom_line(aes(group = condition), alpha = 0.7) +
  geom_errorbar(aes(ymin = mean_growth_rate - sd_growth_rate, ymax = mean_growth_rate + sd_growth_rate),
                width = 0.2, position = position_dodge(0.1), alpha = 0.7) +
  facet_wrap(~ strain_ID) +
  scale_color_viridis_d(option = "inferno", begin = 0, end = 0.85) +
  labs(
    title = "Comparison of Fungal Growth Rate in Acclimated and Non-Acclimated Conditions",
    x = "Days",
    y = "Colony Area (cm²)/Days",
    color = "Condition"
  ) +
  theme_minimal()

