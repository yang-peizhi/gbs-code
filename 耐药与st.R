# Load the required packages
library(ggplot2)
library(dplyr)
library(tidyr)
library(viridis)

# 1. Data input and preparation (This part remains the same)
data_string <- "
Erythromycin Clindamycin Tetracycline Levofloxacin ST
R S R S 529
R S R R 529
R R S R 10
S S S S 1
R R R R 1
S S R S 17
S S R R 19
I S R R 19
S S R R 19
S S R R 19
R R S R 10
R R S R 10
R R R R 19
R R S R 10
R R R S 890
R R S R 10
I S S R 19
R S I R 19
R R S R 10
R R R R 19
S S R S 498
R S R R 19
R R R S 890
S S S I 1
R R S S 88
R R R R 19
R R S R 10
R R I R 10
R R R S 27
R R S R 10
S S R S 1
R S R R 19
S S S R 10
R S R R 19
R R S S 88
"
df <- read.table(text = data_string, header = TRUE, stringsAsFactors = FALSE)

df_long <- df %>%
  pivot_longer(cols = c("Erythromycin", "Clindamycin", "Tetracycline", "Levofloxacin"),
               names_to = "Drug",
               values_to = "Resistance")

resistance_summary <- df_long %>%
  filter(Resistance == "R") %>%
  group_by(Drug, ST) %>%
  summarise(Count = n(), .groups = 'drop') %>%
  group_by(Drug) %>%
  mutate(Proportion = Count / sum(Count)) %>%
  ungroup()

resistance_summary$ST <- as.factor(resistance_summary$ST)


# 2. Create the final plot with all requested modifications
final_plot_english <- ggplot(resistance_summary, aes(x = ST, y = Drug)) +
  geom_point(aes(size = Count, color = Proportion), alpha = 0.8) +
  
  # Color scale for proportion (legend title is now in English)
  scale_color_viridis_c(option = "D", name = "Proportion") +
  
  # Size scale for count (legend title is now in English)
  scale_size_continuous(range = c(2, 12), name = "Count") +
  
  # *** NEW: Modify legends ***
  # The size legend guide is updated to override the color of its keys to grey
  guides(
    color = guide_colorbar(order = 1), 
    size = guide_legend(order = 2, override.aes = list(color = "grey50"))
  ) +
  
  # All labels are now in English
  labs(
    title = "Antibiotic Resistance Analysis by Drug and ST Type",
    x = "ST Type",
    y = "Drug",
    caption = "Bubble size represents resistance count, color represents resistance proportion"
  ) +
  
  # A minimal theme is the base
  theme_minimal(base_size = 14) +
  
  # *** NEW: Add plot border and other theme adjustments ***
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1, color = "black"),
    axis.text.y = element_text(color = "black"),
    plot.title = element_text(hjust = 0.5),
    legend.position = "right",
    # Add a black border around the plotting area
    panel.border = element_rect(color = "black", fill = NA, size = 1.2), 
    panel.grid.major = element_line(color = "grey92"),
    panel.grid.minor = element_blank()
  )

# Print the final plot
print(final_plot_english)

# To save the plot to a file, uncomment and run the line below
# ggsave("antibiotic_resistance_final_english.png", plot = final_plot_english, width = 11, height = 7, dpi = 300)