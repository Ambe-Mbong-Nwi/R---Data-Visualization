# Load libraries
library(ggplot2)   # For visualization
library(dplyr)     # For data manipulation
library(tidyr)     # For reshaping data

# Dataset Columns: State, and Injuries reported for 2020, 2021, 2022
injuries <- data.frame(
  State = c("Alabama", "California", "Florida", "Georgia", "Illinois", 
            "Iowa", "Montana", "Ohio", "Texas"),
  x2020 = c(24, 25, 22, 23, 27, 21, 31, 29, 19),
  x2021 = c(19, 20, 23, 25, 26, 20, 22, 21, 25),
  x2022 = c(11, 9, 14, 10, 8, 11, 11, 6, 12)
)

#Reshape from wide format (years in columns) to long format (Year, Value)
injuries_long <- injuries %>%
  pivot_longer(cols = c(x2020, x2021, x2022),
               names_to = "Year", values_to = "Injuries")

#Plot line graph
ggplot(injuries_long, aes(x = State, y = Injuries, group = Year, color = Year)) +
  geom_line(size = 1.2) +                # Draw lines for each year
  geom_point(size = 3) +                 # Add points to highlight values
  labs(
    title = "Automobile Manufacturing Plant Injury Incident Report",
    subtitle = "Trends of Injuries Reported Across States (2020–2022)",
    x = "State in USA",
    y = "Injuries Reported",
    color = "Year"
  ) +
  scale_y_continuous(breaks = seq(0, 40, by = 5), limits = c(0, 40)) + #y-axis in 5s
  theme_minimal(base_size = 14)       
  #theme(axis.text.x = element_text(angle = 45, hjust = 1))  # Rotate x labels

