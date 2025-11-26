library(ggplot2)
library(dplyr)
library(nortest)


raw <- read.csv("Rosalynn Tidy data.csv")
names(raw)[1] <- "Temperature"
str(raw)

raw$Temperature <- as.factor(raw$Temperature)
raw$Species <- as.factor(raw$Species)
raw$strain_ID <- as.factor(raw$strain_ID)
raw$Week <- as.factor(raw$Week)
raw$Plate <- as.factor(raw$Plate)
raw$Growth <- as.numeric(raw$Growth)


# Calculate growth rate for each strain and plate within temperature treatment
df_growth_rate <- raw %>%
  group_by(strain_ID, Temperature, Plate) %>%
  arrange(strain_ID, Temperature, Plate, as.numeric(as.character(Week))) %>%
  mutate(
    Previous_Week = lag(as.numeric(as.character(Week))),
    Previous_Growth = lag(Growth),
    Growth_Rate = ifelse(is.na(Previous_Week) | is.na(Previous_Growth), NA, 
                         (Growth - Previous_Growth) / (as.numeric(as.character(Week)) - Previous_Week))
  ) %>%
  ungroup() %>%
  mutate(Growth_Rate = ifelse(is.na(Growth_Rate), 0, Growth_Rate))

# Use dplyr::select to subset only the relevant factors and growth rate
df_growth_clean <- df_growth_rate %>%
  dplyr::select(Temperature, Species, strain_ID, Week, Plate,Growth, Growth_Rate)

#Not enough data at week 6
df_growth_clean <- df_growth_clean %>% filter(Week != 6)

#########################acceleration
library(dplyr)

df_accel <- df_growth_clean %>%
  group_by(strain_ID, Temperature, Plate) %>%
  arrange(strain_ID, Temperature, Plate, as.numeric(as.character(Week))) %>%
  mutate(
    Previous_Week = lag(as.numeric(as.character(Week))),
    Previous_Growth_Rate = lag(Growth_Rate),
    Accel_Rate = ifelse(is.na(Previous_Week) | is.na(Previous_Growth_Rate), NA, 
                         (Growth_Rate - Previous_Growth_Rate) / (as.numeric(as.character(Week)) - Previous_Week))
  ) %>%
  ungroup() %>%
  mutate(Accel_Rate = ifelse(is.na(Accel_Rate), 0, Accel_Rate))

df_accel <- df_accel %>%
  dplyr::select(Temperature, Species, strain_ID, Week, Plate, Growth, Growth_Rate, Accel_Rate)
##########Jerk
df_jerk <- df_accel %>%
  group_by(strain_ID, Temperature, Plate) %>%
  arrange(strain_ID, Temperature, Plate, as.numeric(as.character(Week))) %>%
  mutate(
    Previous_Week = lag(as.numeric(as.character(Week))),
    Previous_Accel_Rate = lag(Accel_Rate),
    Jerk_Rate = ifelse(is.na(Previous_Week) | is.na(Previous_Accel_Rate), NA, 
                        (Accel_Rate - Previous_Accel_Rate) / (as.numeric(as.character(Week)) - Previous_Week))
  ) %>%
  ungroup() %>%
  mutate(Jerk_Rate = ifelse(is.na(Jerk_Rate), 0, Jerk_Rate))

df_jerk <- df_jerk %>%
  dplyr::select(Temperature, Species, strain_ID, Week, Plate, Growth, Growth_Rate, Accel_Rate, Jerk_Rate)
####

hist(df_growth_clean$Growth_Rate)


df_week5 <- df_growth_rate %>%
  filter(Week == 5)
df_total_week5 <- df_week5%>%
  mutate(Species = "Total")
df_week5_combined <-bind_rows(df_total_week5, df_week5)
  
accel_week5 <- df_accel %>%
  filter(Week == 5)
hist(df_week5$Growth_Rate)
hist(accel_week5$Growth_Rate)



df_summary <- df_jerk %>%
  group_by(Species, strain_ID, Temperature, Plate) %>%
  summarise(
    Total_Jerk_Rate   = sum(Jerk_Rate, na.rm= TRUE),
    Total_Growth_Rate = sum(Growth_Rate, na.rm = TRUE),
    Total_Accel_Rate  = sum(Accel_Rate, na.rm = TRUE),
    Total_Growth      = sum(Growth, na.rm = TRUE),
    .groups = "drop"
  )
df_null_strain <- df_summary %>%
  mutate(Species = "Total")

# 2. Combine it with the original df_summary
df_combined <- bind_rows(df_summary, df_null_strain)
###remove outlier
#df_summary <- df_summary %>%
  filter(!(strain_ID == "SL08" & Plate == 2))
hist(df_summary$Total_Growth_Rate)
hist(df_summary$Total_Accel_Rate)

ggplot(df_combined, aes(x = Total_Jerk_Rate)) +
  geom_histogram(binwidth = 0.1, fill = "skyblue", color = "black") +
  facet_wrap(~ Species, scales = "free_y") +
  labs(
    title = "Histogram of Total Jerk Rate (Week 1–5) by Species",
    x = "Total Acceleration Rate",
    y = "Number of Plates"
  ) +
  theme_minimal()

ggplot(df_combined, aes(x = Total_Accel_Rate)) +
  geom_histogram(binwidth = 0.1, fill = "skyblue", color = "black") +
  facet_wrap(~ Species, scales = "free_y") +
  labs(
    title = "Histogram of Total Acceleration Rate (Week 1–5) by Species",
    x = "Total Acceleration Rate",
    y = "Number of Plates"
  ) +
  theme_minimal()

ggplot(df_combined, aes(x = Total_Growth_Rate)) +
  geom_histogram(binwidth = 0.1, fill = "skyblue", color = "black") +
  facet_wrap(~ Species, scales = "free_y") +
  labs(
    title = "Histogram of Total Growth Rate (Week 1–5) by Species",
    x = "Total Acceleration Rate",
    y = "Number of Plates"
  ) +
  theme_minimal()

ggplot(df_combined, aes(x = Total_Growth)) +
  geom_histogram(binwidth = 0.1, fill = "skyblue", color = "black") +
  facet_wrap(~ Species, scales = "free_y") +
  labs(
    title = "Histogram of Combined Total Growth (Week 1–5) by Species",
    x = "Combined Total Growth",
    y = "Number of Plates"
  ) +
  theme_minimal()

ggplot(df_week5_combined, aes(x = Growth)) +
  geom_histogram(binwidth = 0.1, fill = "skyblue", color = "black") +
  facet_wrap(~ Species, scales = "free_y") +
  labs(
    title = "Histogram of Final Growth (Week 5) by Species",
    x = "Total Acceleration Rate",
    y = "Number of Plates"
  ) +
  theme_minimal()

hist(df_summary$Total_Jerk_Rate)
hist(df_summary$Total_Accel_Rate)
hist(df_summary$Total_Growth_Rate)
hist(df_week5$Growth)
hist(df_growth_clean$Growth)

ad.test(df_summary$Total_Jerk_Rate)
ad.test(df_summary$Total_Accel_Rate)
ad.test(df_summary$Total_Growth_Rate)
ad.test(df_week5$Growth)


############### simulation
df_noise <- df_jerk %>%
  dplyr::select(Temperature, Species, strain_ID, Week, Plate, Jerk_Rate)


# Set seed for reproducibility
set.seed(123)

# Standard deviation of Brownian increments
sigma <- 0.5

# Function to add Brownian noise to Jerk_Rate
add_brownian_noise <- function(df, sigma, replicate_id) {
  df$Jerk_Rate <- df$Jerk_Rate + cumsum(rnorm(nrow(df), mean = 0, sd = sigma))
  df$Replicate <- replicate_id
  return(df)
}

# Create a list of 10 noisy replicate data frames
rep_list <- lapply(1:20, function(i) {
  add_brownian_noise(df_noise, sigma, i)
})

# Combine all replicates into one data frame
df_combined_noise <- bind_rows(rep_list)

# View result
head(df_combined_noise)

df_summary_noise <- df_combined_noise %>%
  group_by(Species, strain_ID, Temperature, Plate) %>%
  summarise(
    Total_Jerk_Rate   = sum(Jerk_Rate, na.rm= TRUE),
    .groups = "drop"
  )
df_null_strain_noise <- df_summary_noise %>%
  mutate(Species = "Total")

# 2. Combine it with the original df_summary
df_final_noise <- bind_rows(df_summary_noise, df_null_strain_noise)

ggplot(df_final_noise, aes(x = Total_Jerk_Rate)) +
  geom_histogram(binwidth = 0.1, fill = "skyblue", color = "black") +
  facet_wrap(~ Species, scales = "free_y") +
  labs(
    title = "Histogram of Total Jerk Rate (Week 1–5) by Species",
    x = "Total Acceleration Rate",
    y = "Number of Plates"
  ) +
  theme_minimal()

hist(df_final_noise$Total_Jerk_Rate)
ad.test(df_final_noise$Total_Jerk_Rate)


###back transform

df_denoised <- df_combined_noise %>%
  group_by(Replicate) %>%
  arrange(Week) %>%
  mutate(
    Jerk_Rate_Smooth = rollmean(Jerk_Rate, k = 3, fill = NA, align = "center")
  ) %>%
  ungroup()

df_combined <- df_denoised %>%
  arrange(Replicate, Week) %>%
  group_by(Replicate) %>%
  mutate(
    Acceleration = cumsum(Jerk_Rate),
    Growth_Rate = cumsum(Acceleration),
    Growth = cumsum(Growth_Rate)
  ) %>%
  ungroup()

# Combine all replicates into one data frame
df_combined <- bind_rows(rep_list)

# View result
head(df_combined_noise)
df_summary <- df_combined %>%
  group_by(Species, strain_ID, Temperature, Plate) %>%
  summarise(
    Total_Growth_Rate = sum(Growth_Rate, na.rm = TRUE),
    Total_Accel_Rate  = sum(Acceleration, na.rm = TRUE),
    Total_Growth      = sum(Growth, na.rm = TRUE),
    .groups = "drop"
  )
df_null_strain <- df_summary %>%
  mutate(Species = "Total")

# 2. Combine it with the original df_summary
df_combined <- bind_rows(df_summary, df_null_strain)


ggplot(df_combined, aes(x = Total_Accel_Rate)) +
  geom_histogram(binwidth = 0.1, fill = "skyblue", color = "black") +
  facet_wrap(~ Species, scales = "free_y") +
  labs(
    title = "Histogram of Total Acceleration Rate (Week 1–5) by Species",
    x = "Total Acceleration Rate",
    y = "Number of Plates"
  ) +
  theme_minimal()

ggplot(df_combined, aes(x = Total_Growth_Rate)) +
  geom_histogram(binwidth = 0.1, fill = "skyblue", color = "black") +
  facet_wrap(~ Species, scales = "free_y") +
  labs(
    title = "Histogram of Total Growth Rate (Week 1–5) by Species",
    x = "Total Acceleration Rate",
    y = "Number of Plates"
  ) +
  theme_minimal()

ggplot(df_combined, aes(x = Total_Growth)) +
  geom_histogram(binwidth = 0.1, fill = "skyblue", color = "black") +
  facet_wrap(~ Species, scales = "free_y") +
  labs(
    title = "Histogram of Combined Total Growth (Week 1–5) by Species",
    x = "Combined Total Growth",
    y = "Number of Plates"
  ) +
  theme_minimal()

ggplot(df_week5_combined, aes(x = Growth)) +
  geom_histogram(binwidth = 0.1, fill = "skyblue", color = "black") +
  facet_wrap(~ Species, scales = "free_y") +
  labs(
    title = "Histogram of Final Growth (Week 5) by Species",
    x = "Total Acceleration Rate",
    y = "Number of Plates"
  ) +
  theme_minimal()
