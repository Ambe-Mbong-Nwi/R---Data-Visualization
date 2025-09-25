#libraries
library(ggplot2) #plotting
library(dplyr) # for data manipulation (select, arrange, mutate)
library(plotly)
library(hrbrthemes)
library(tidyr) # for reshaping data (pivot_longer)
library(gghighlight)
library(tidyverse) 

#load dataset from github ie raw data. Header = T/TRUE ie first row is column names
data <- read.csv("https://raw.githubusercontent.com/mwaskom/seaborn-data/refs/heads/master/car_crashes.csv", header=T)
#print(data)

#display structure of the R object ie data types
str(data)

# Creating a mapping of state abbreviations to full state names
state_names <- c(
  AL = "Alabama",
  AK = "Alaska",
  AZ = "Arizona",
  AR = "Arkansas",
  CA = "California",
  CO = "Colorado",
  CT = "Connecticut",
  DE = "Delaware",
  DC = "District of Columbia",
  FL = "Florida",
  GA = "Georgia",
  HI = "Hawaii",
  ID = "Idaho",
  IL = "Illinois",
  IN = "Indiana",
  IA = "Iowa",
  KS = "Kansas",
  KY = "Kentucky",
  LA = "Louisiana",
  ME = "Maine",
  MD = "Maryland",
  MA = "Massachusetts",
  MI = "Michigan",
  MN = "Minnesota",
  MS = "Mississippi",
  MO = "Missouri",
  MT = "Montana",
  NE = "Nebraska",
  NV = "Nevada",
  NH = "New Hampshire",
  NJ = "New Jersey",
  NM = "New Mexico",
  NY = "New York",
  NC = "North Carolina",
  ND = "North Dakota",
  OH = "Ohio",
  OK = "Oklahoma",
  OR = "Oregon",
  PA = "Pennsylvania",
  RI = "Rhode Island",
  SC = "South Carolina",
  SD = "South Dakota",
  TN = "Tennessee",
  TX = "Texas",
  UT = "Utah",
  VT = "Vermont",
  VA = "Virginia",
  WA = "Washington",
  WV = "West Virginia",
  WI = "Wisconsin",
  WY = "Wyoming"
)

# Replace abbreviations with full names
data$state_full <- state_names[data$abbrev]

# 1 - Create a dot plot1. Reorder in ascending order (state vs total crashes)
ggplot(data, aes(x = total, y = reorder(state_full, total))) +
  geom_point(color = "steelblue", size = 3) +
  labs(
    x = "Drivers in fatal collisions (per billion miles)",
    y = "States",
    title = "Total Fatal Car Collisions by State in 2012"
  ) + 
  xlim(0, max(data$total)) + #force x axis to start at 0
  theme_minimal(base_size = 14)


# 2 -Create a grouped/dodged bar chart2 (for stack, use position = stack)
# Reshape dataset into long format and reorder states by total collisions
long_data <- data %>%
  arrange(desc(total)) %>%                       # sort data so 'total' is descending
  select(state_full, total, alcohol) %>%         # keep only needed columns
  pivot_longer(cols = c(total, alcohol),         # reshape wide → long format
               names_to = "type",                # new column = variable name ('total' or 'alcohol')
               values_to = "value") %>%          # new column = numeric value
  mutate(state_full = fct_reorder(state_full,    # reorder states (y-axis)
                                  value,         # use collision values
                                  .fun = max))   # order by max value (ensures 'total' drives the order)

# Bar chart with light color for total collisions
ggplot(long_data, aes(x = state_full, y = value, fill = type)) +
  geom_bar(stat = "identity", position = "dodge") +  # side-by-side bars for total vs alcohol
  scale_fill_manual(values = c("total" = "lightblue", 
                               "alcohol" = "darkblue")) +  # custom colors
  labs(
    x = "State", 
    y = "Fatal Collisions per Billion Miles", 
    title = "Comparison of Total and Alcohol-Related Fatal Car Collisions by State (2012)"
  ) +
  theme_minimal(base_size = 14) +  # clean background, bigger text for readability
  coord_flip()
