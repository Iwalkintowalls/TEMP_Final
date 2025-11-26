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
library(car)
library(emmeans)  # For adjusted means
library(nlme)
library(lme4)
library(car)


df <- read.csv("Rosalynn Tidy data.csv")
df <- df %>%
  filter(Week %in% 1:5 & strain_ID != "Suilla")

laccaria_data <- df %>%
  filter(Species == "Suillus lakei")

laccaria_data <- laccaria_data %>%
  mutate(Temperature = as.factor(Temperature..Celsius.))

write.csv(laccaria_data,"C:/Users/sarif/OneDrive/Desktop/Rosalyn data/laccaria_data.csv", row.names = FALSE)

# Extract initial growth (assuming Week 1 as initial growth)
initial_growth <- laccaria_data[laccaria_data$Week == 1, c("strain_ID", "Growth")]
colnames(initial_growth)[colnames(initial_growth) == "Growth"] <- "Initial_Growth"

# Merge the initial growth back into the main dataset
laccaria_data <- merge(laccaria_data, initial_growth, by = "strain_ID")

# Subset data for Laccaria bicolor and exclude Week 1
laccaria_final_growth <- subset(laccaria_data, Week != 1)

# Run the ANCOVA model
ancova_model <- lm(Growth ~ Temperature + Initial_Growth, data = laccaria_final_growth)

# Summarize the ANCOVA model
summary(ancova_model)

# ANOVA table to see the significance of the factors
anova_results <- Anova(ancova_model, type = "II")
print(anova_results)

# Plotting adjusted means
ggplot(laccaria_final_growth, aes(x = Initial_Growth, y = Growth, color = as.factor(Temperature))) +
  geom_point() +
  geom_smooth(method = "lm", se = FALSE) +
  labs(title = "Adjusted Final Growth by Temperature",
       x = "Initial Growth (cm^2)",
       y = "Final Growth (cm^2)") +
  theme_minimal()

plot(ancova_model, which = 1)  # Residuals vs. Fitted

plot(ancova_model$residuals)# Just plot residuals to see any patterns
durbinWatsonTest(ancova_model)

plot(ancova_model, which = 3)  # Scale-Location plot (also known as Spread-Location plot)
bptest(ancova_model)  # Breusch-Pagan test

plot(ancova_model, which = 2)  # Normal Q-Q plot
shapiro.test(residuals(ancova_model))  # Shapiro-Wilk test for normality

vif(ancova_model)
# Produce a 2x2 grid of diagnostic plots
par(mfrow = c(2, 2))
plot(ancova_model)

# Reset the plotting layout to default
par(mfrow = c(1, 1))
