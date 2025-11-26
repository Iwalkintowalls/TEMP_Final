library(tidyr)
library(dplyr)

# Read the data
data <- read.csv("Rosalynn Data - Sheet1.csv", header = FALSE)

# Initialize empty lists to store the new data
species <- c()
week <- c()
plate <- c()
growth <- c()

# Loop through the data to populate the lists
for (i in 1:nrow(data)) {
  if (grepl("^[0-9]+- ", data[i, 1])) {
    current_species <- gsub("^[0-9]+- ", "", data[i, 1])
  } else if (data[i, 1] == "Week #") {
    next
  } else {
    for (j in 2:ncol(data)) {
      species <- c(species, current_species)
      week <- c(week, data[i, 1])
      plate <- c(plate, j - 1)
      growth <- c(growth, data[i, j])
    }
  }
}

# Create a new data frame
long_format_data <- data.frame(Species = species, Week = as.numeric(week), Plate = plate, Growth = as.numeric(growth))

output_file_path <- "C:/Users/sarif/OneDrive/Desktop/Rosalyn data/long_format_data.csv"

# Save the new data frame to a CSV file
write.csv(long_format_data, file = output_file_path, row.names = FALSE)

# Print a message indicating the file has been saved
cat("File saved to", output_file_path, "\n")



