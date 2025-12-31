# Load tidyverse 
library(tidyverse)

# Import data
data <- read.csv("ubcsecure_data.csv")

# Convert to factors
data$Location <- as.factor(data$Location)
data$isWeekend <- as.factor(data$isWeekend)
data

# Rename locations
data$Location <- recode(data$Location,
                        "ICCS" = "Indoor Space",
                        "Fountain" = "Outdoor Space",
                        "Bus Loop" = "Transit Exchange",
                        "Hospital" = "Common Space")

# Fit linear model
model <- lm(download_speed.Mbps. ~ Location + isWeekend, data = data)
model

# Boxcox check
MASS::boxcox(model)

# Diagnostic plots
plot(model)

# Model summary
summary(model)

# Main-effects plot
plot.design(download_speed.Mbps. ~ Location + isWeekend, data = data)

# Create histogram of residuals
hist(model$residuals, breaks = 15)
