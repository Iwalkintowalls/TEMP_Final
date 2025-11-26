library(ggplot2)
library(viridis)
df<-read.csv("highest growth rate for each temp_fixed_sullia_being_seperated.csv")
df <- df %>%
  mutate(Species = gsub("\\s+", "", Species))


# Define the colors and shapes for each species using a color-blind friendly palette
species_colors <- c(
  "CengeV1" = viridis::viridis(6)[1],  # Unique color for CengeV1
  "LacbV1" = viridis::viridis(6)[2],   # Unique color for LacbV1
  "RP05" = viridis::viridis(6)[3],     # Same color for RP group
  "RP06" = viridis::viridis(6)[3],     # Same color for RP group
  "RP07" = viridis::viridis(6)[3],     # Same color for RP group
  "RZ04" = viridis::viridis(6)[4],     # Same color for RZ group
  "RZ13" = viridis::viridis(6)[4],     # Same color for RZ group
  "RZ18" = viridis::viridis(6)[4],     # Same color for RZ group
  "SL04" = viridis::viridis(6)[5],     # Same color for SL group
  "SL08" = viridis::viridis(6)[5],     # Same color for SL group
  "SL10" = viridis::viridis(6)[5],     # Same color for SL group
  "Suilla" = viridis::viridis(6)[6]    # Unique color for Suilla
)

species_shapes <- c(
  "CengeV1" = 16,  # Circle
  "LacbV1" = 17,   # Triangle
  "RP05" = 18,     # Diamond
  "RP06" = 15,     # Square
  "RP07" = 3,      # Plus
  "RZ04" = 4,      # Cross
  "RZ13" = 8,      # Star
  "RZ18" = 10,     # Star filled
  "SL04" = 7,      # Square cross
  "SL08" = 12,     # Square plus
  "SL10" = 11,     # Circle plus
  "Suilla" = 9     # Circle cross
)

# Create the plot
ggplot(df, aes(x = Temperature..Celsius., y = Max_Growth_Rate, color = Species, shape = Species)) +
  geom_line(aes(group = Species), size = 1) +
  geom_point(size = 3) +
  scale_color_manual(values = species_colors) +
  scale_shape_manual(values = species_shapes) +
  labs(title = "Maximum Growth Rate by Temperature for Each Species",
       x = "Temperature (°C)",
       y = "Maximum Growth Rate") +
  theme_minimal()
