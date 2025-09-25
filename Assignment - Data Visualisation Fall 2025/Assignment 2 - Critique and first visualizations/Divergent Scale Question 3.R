# ----------------------------------------------------
# Load Packages
# ----------------------------------------------------
# Load tidyverse for data wrangling and visualization
# Load scales for formatting percentages and labels
library(tidyverse)
library(scales)

# ----------------------------------------------------
# Generate Fake Survey Data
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
# Summarize: Percentages of Each Opinion per School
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

# ----------------------------------------------------
# Create Diverging Data (Good = Positive, Bad = Negative)
# ----------------------------------------------------
school_quality_summary_diverging <- school_quality_summary %>%
  mutate(percent_answers = if_else(opinion %in% c("Very Good", "Good"), 
                                   percent_answers, -percent_answers)) %>% 
  # Flip "Bad" opinions negative, leave "Good" opinions positive
  mutate(percent_answers_label = percent(percent_answers, accuracy = 1)) 
# Keep labels formatted as percentages
school_quality_summary_diverging   # Print diverging dataset

# ----------------------------------------------------
# Basic Diverging Bar Chart
# ----------------------------------------------------
# school_quality_summary_diverging %>%
#   ggplot(aes(x = school, y = percent_answers, fill = opinion)) +
#   geom_col() +
#   geom_text(aes(label = percent_answers_label),
#             position = position_stack(vjust = 0.5),
#             color = "white", fontface = "bold") +
#   coord_flip() +
#   scale_x_discrete() +
#   scale_fill_viridis_d() +
#   labs(title = "How good is the education at your school?",
#        x = NULL, fill = NULL) +
#   theme_minimal() +
#   theme(axis.text.x = element_blank(),
#         axis.title.x = element_blank(),
#         panel.grid = element_blank(),
#         legend.position = "top")

# ----------------------------------------------------
# Positive Labels Only (Remove Negative Signs)
# ----------------------------------------------------
school_quality_summary_diverging_good_labels <- school_quality_summary_diverging %>%
  mutate(percent_answers_label = abs(percent_answers)) %>%   # Take absolute values
  mutate(percent_answers_label = percent(percent_answers_label, accuracy = 1)) 
# Reformat as % strings
school_quality_summary_diverging_good_labels

# Plot again with cleaned labels
school_quality_summary_diverging_good_labels %>% 
  ggplot(aes(x = school, y = percent_answers, fill = opinion)) +
  geom_col() +
  geom_text(aes(label = percent_answers_label),
            position = position_stack(vjust = 0.5),
            color = "white", fontface = "bold") +
  coord_flip() +
  scale_x_discrete() +
  scale_fill_viridis_d() +
  labs(title = "How good is the education at your school?",
       x = NULL, fill = NULL) +
  theme_minimal() +
  theme(axis.text.x = element_blank(),
        axis.title.x = element_blank(),
        panel.grid = element_blank(),
        legend.position = "top")

# ----------------------------------------------------
# Reorder Bars (Custom Order of Opinions)
# ----------------------------------------------------
school_quality_summary_diverging_right_order <- school_quality_summary_diverging_good_labels %>% 
  mutate(opinion = fct_relevel(opinion, "Bad", "Very bad", "Good", "Very Good"), 
         # Reorder factor levels
         opinion = fct_rev(opinion))   # Reverse order for plotting
school_quality_summary_diverging_right_order

# Plot with reordered bars
school_quality_summary_diverging_right_order %>%
  ggplot(aes(x = school, y = percent_answers, fill = opinion)) +
  geom_col() +
  geom_text(aes(label = percent_answers_label),
            position = position_stack(vjust = 0.5),
            color = "white", fontface = "bold") +
  coord_flip() +
  scale_x_discrete() +
  scale_fill_viridis_d() +
  labs(title = "How good is the education at your school?",
       x = NULL, fill = NULL) +
  theme_minimal() +
  theme(axis.text.x = element_blank(),
        axis.title.x = element_blank(),
        panel.grid = element_blank(),
        legend.position = "top")

# ----------------------------------------------------
# Make Legend Order Match Bar Order
# ----------------------------------------------------
school_quality_summary_diverging_right_order %>%
  ggplot(aes(x = school, y = percent_answers, fill = opinion)) +
  geom_col() +
  geom_text(aes(label = percent_answers_label),
            position = position_stack(vjust = 0.5),
            color = "white", fontface = "bold") +
  coord_flip() +
  scale_x_discrete() +
  scale_fill_viridis_d(breaks = c("Very bad", "Bad", "Good", "Very Good")) +
  # Force legend to follow same custom order
  labs(title = "How good is the education at your school?",
       x = NULL, fill = NULL) +
  theme_minimal() +
  theme(axis.text.x = element_blank(),
        axis.title.x = element_blank(),
        panel.grid = element_blank(),
        legend.position = "top")

# ----------------------------------------------------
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
