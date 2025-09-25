# ----------------------------------------------------
# Load Packages
# ----------------------------------------------------
# Load tidyverse for data wrangling and visualization
# Load scales for formatting percentages and labels
library(tidyverse)
library(scales)

# ----------------------------------------------------
# 1 Generate Fake Survey Data
# ----------------------------------------------------
set.seed(1234)   # Make random sampling reproducible

school_quality <- tibble(
  id = seq(1, 300, 1),   # Assign a unique ID to each of 300 responses
  school = rep(c("ECU", "ASU", "FSU", 
                 "NCSU", "ECSU", "UNCA"), 50), 
  # Repeat 6 school names 50 times each = 300 total rows
  opinion = sample(c("Very bad", "Bad", "Good", "Very Good"), 
                   300, replace = TRUE)   
  # Randomly assign one of four opinions to each row
)
school_quality   # Print the dataset

# ----------------------------------------------------
# 2 Summarize: Percentages of Each Opinion per School
# ----------------------------------------------------
school_quality_summary <- school_quality %>% 
  group_by(school, opinion) %>%                  # Group by school and opinion
  count(name = "n_answers") %>%                  # Count responses for each combo
  group_by(school) %>%                           # Regroup by school only
  mutate(percent_answers = n_answers / sum(n_answers)) %>% # Compute % share
  ungroup() %>%                                  # Remove grouping
  mutate(percent_answers_label = percent(percent_answers, accuracy = 1)) 
# Create pretty % labels for plotting
school_quality_summary   # Print summary table

# # ----------------------------------------------------
# Improve Colors (Custom Manual Palette)
# ----------------------------------------------------
school_quality_summary_diverging_right_order %>%
  ggplot(aes(x = school, y = percent_answers, fill = opinion)) +
  geom_col() +
  geom_text(aes(label = percent_answers_label),
            position = position_stack(vjust = 0.5),
            color = "white", fontface = "bold") +
  coord_flip() +
  scale_x_discrete() +
  scale_fill_manual(breaks = c("Very bad", "Bad", "Good", "Very Good"),
                    values = c("Very bad" = "darkorange3",
                               "Bad" = "orange",
                               "Good" = "deepskyblue",
                               "Very Good" = "deepskyblue4")) +
  # Assign custom colors: oranges for negative, blues for positive
  labs(title = "How good is the education at your school?",
       x = NULL, fill = NULL) +
  theme_minimal() +
  theme(axis.text.x = element_blank(),
        axis.title.x = element_blank(),
        panel.grid = element_blank(),
        legend.position = "top")

