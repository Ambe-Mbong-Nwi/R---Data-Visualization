# Load the libraries
library(ggplot2)
library(palmerpenguins)

# Using the `penguins` dataset for the plot
ggplot(data = penguins, aes(x = flipper_length_mm, y = body_mass_g,
                            color = species, shape = sex, size = bill_depth_mm)) +
  geom_point(alpha = 0.7) + # Add points with some transparency
  labs(
    title = "Penguin Size by Species and Sex",
    subtitle = "Fliper length and body mass in Palmer Archipelago",
    x = "Flipper Length (mm)",
    y = "Body Mass (g)",
    color = "Species",
    shape = "Sex",
    size = "Bill Depth (mm)"
  ) +
  theme_minimal()
