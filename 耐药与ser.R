# Load the required packages
library(ggplot2)
library(dplyr)
library(tidyr)
library(viridis)

# 1. New serotype data input and preparation
data_string <- "
Erythromycin Clindamycin Tetracycline Levofloxacin Serotype
R S R S V
R S R R V
R R S R IB
S S S S VI
R R R R V
S S R S III
S S R R III
I S R R V
S S R R III
S S R R III
R R S R IB
R R S R IB
R R R R III
R R S R IB
R R R S V
R R S R IB
I S S R III
R S I R V
R R S R IB
R R R R V
S S R S V
R S R R V
R R R S V
S S S I VI
R R S S IA
R R R R III
R R S R IB
R R I R IB
R R R S III
R R S R IB
S S R S V
R S R R V
S S S R IB
R S R R III
R R S S IA
"
# Read the data into a data frame
df <- read.table(text = data_string, header = TRUE, stringsAsFactors = FALSE)

# Reshape the data from wide to long format
df_long <- df %>%
  pivot_longer(cols = c("Erythromycin", "Clindamycin", "Tetracycline", "Levofloxacin"),
               names_to = "Drug",
               values_to = "Resistance")

# Process the data to calculate counts and proportions for resistant strains
resistance_summary <- df_long %>%
  filter(Resistance == "R") %>%
  group_by(Drug, Serotype) %>%
  summarise(Count = n(), .groups = 'drop') %>%
  group_by(Drug) %>%
  mutate(Proportion = Count / sum(Count)) %>%
  ungroup()

# Convert Serotype to a factor for correct ordering on the plot
resistance_summary$Serotype <- as.factor(resistance_summary$Serotype)


# 2. Create the final plot
serotype_plot <- ggplot(resistance_summary, aes(x = Serotype, y = Drug)) +
  geom_point(aes(size = Count, color = Proportion), alpha = 0.8) +
  
  # Color scale for proportion
  scale_color_viridis_c(option = "D", name = "Proportion") +
  
  # Size scale for count
  scale_size_continuous(range = c(2, 12), name = "Count") +
  
  # Modify legend appearance: grey bubbles for the size legend
  guides(
    color = guide_colorbar(order = 1), 
    size = guide_legend(order = 2, override.aes = list(color = "grey50"))
  ) +
  
  # English labels, with "ST Type" updated to "Serotype"
  labs(
    title = "Antibiotic Resistance Analysis by Drug and Serotype",
    x = "Serotype",
    y = "Drug",
    caption = "Bubble size represents resistance count, color represents resistance proportion"
  ) +
  
  # Theme adjustments, including the black plot border
  theme_minimal(base_size = 14) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1, color = "black"),
    axis.text.y = element_text(color = "black"),
    plot.title = element_text(hjust = 0.5),
    legend.position = "right",
    panel.border = element_rect(color = "black", fill = NA, size = 1.2), 
    panel.grid.major = element_line(color = "grey92"),
    panel.grid.minor = element_blank()
  )

# Print the final plot
print(serotype_plot)

# To save the plot to a file, uncomment and run the line below
# ggsave("serotype_resistance_plot.png", plot = serotype_plot, width = 11, height = 7, dpi = 300)