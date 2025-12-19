library(tidyverse)

# Original data
df <- tribble(
  ~Pilus, ~Serotype,
  "PI-1,PI-2a", "V",
  "PI-1,PI-2a", "V",
  "PI-1,PI-2a", "IB",
  "PI-1,PI-2a", "VI",
  "PI-1", "V",
  "PI-1,PI-2b", "III",
  "PI-1,PI-2a", "III",
  "PI-1,PI-2a", "V",
  "PI-1,PI-2a", "III",
  "PI-1,PI-2a", "III",
  "PI-1,PI-2a", "IB",
  "PI-1,PI-2a", "IB",
  "PI-1,PI-2a", "III",
  "PI-1,PI-2a", "III",
  "PI-1,PI-2a", "IB",
  "PI-2a", "V",
  "PI-1,PI-2a", "IB",
  "PI-1,PI-2a", "III",
  "PI-1,PI-2a", "V",
  "PI-1,PI-2a", "IB",
  "PI-1,PI-2a", "V",
  "PI-1,PI-2a", "V",
  "PI-1,PI-2a", "V",
  "PI-2a", "V",
  "PI-1,PI-2a", "VI",
  "PI-1,PI-2a", "IA",
  "PI-1,PI-2a", "III",
  "PI-1,PI-2a", "IB",
  "PI-1,PI-2a", "IB",
  "PI-1,PI-2a", "III",
  "PI-1,PI-2a", "IB",
  "PI-1,PI-2a", "V",
  "PI-1,PI-2a", "V",
  "PI-1,PI-2a", "IB",
  "PI-1,PI-2a", "III",
  "PI-1,PI-2a", "IA"
)

# Long format
df_long <- df %>%
  separate_rows(Pilus, sep = ",") %>%
  group_by(Serotype, Pilus) %>%
  summarise(Count = n(), .groups = "drop")

# Plot
ggplot(df_long, aes(x = Serotype, y = Count, fill = Pilus)) +
  geom_bar(
    stat = "identity",
    position = position_dodge(width = 0.6),
    width = 0.6
  ) +
  # Add labels on top of bars
  geom_text(
    aes(label = Count),
    position = position_dodge(width = 0.6),
    vjust = -0.4,
    size = 4
  ) +
  labs(
    x = "Serotype",
    y = "Number of Pili Islands",
    fill = "Pilus Type"
  ) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.1))) +  # bottom 0, top 10%
  theme_classic(base_size = 14) +
  theme(
    axis.line = element_line(color = "black"),
    panel.background = element_blank(),
    legend.position = "right"
  ) +
  scale_fill_brewer(palette = "Set2")
