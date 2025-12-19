library(tidyverse)

# 原始数据
df <- tribble(
  ~CC, ~ST, ~IA, ~IB, ~III, ~V, ~VI,
  12, 10, NA, 11, NA, NA, NA,
  327, 529, NA, NA, NA, NA, NA,
  1, 1, NA, NA, NA, 2, 2,
  17, 27, NA, NA, 1, NA, NA,
  19, 19, NA, NA, 7, NA, 5,
  17, 17, NA, NA, 1, NA, NA,
  23, 88, 2, NA, NA, NA, NA,
  452, 890, NA, NA, NA, NA, 2,
  452, 498, NA, NA, NA, NA, 2
)

# 整理数据并计算每层总和
df_long <- df %>%
  pivot_longer(cols = IA:VI, names_to = "Serotype", values_to = "Count") %>%
  filter(!is.na(Count)) %>%
  mutate(
    CC = as.character(CC),
    ST = as.character(ST),
    Serotype = factor(Serotype, levels = c("IA", "IB", "III", "V", "VI"))
  )

# 计算每层的累积总和用于绘图
circle_data <- df_long %>%
  group_by(CC, ST, Serotype) %>%
  summarise(Count = sum(Count), .groups = "drop") %>%
  arrange(CC, ST, Serotype) %>%
  group_by(CC) %>%
  mutate(CC_total = sum(Count)) %>%
  group_by(CC, ST) %>%
  mutate(ST_total = sum(Count)) %>%
  ungroup() %>%
  mutate(
    CC = fct_reorder(CC, -CC_total),
    ST = fct_reorder(ST, -ST_total),
    Serotype = fct_reorder(Serotype, -Count)
  )

# 创建旭日图
ggplot(circle_data) +
  # 最外层 - CC
  geom_rect(
    aes(
      xmin = 1,
      xmax = 2,
      ymin = 0,
      ymax = CC_total,
      fill = CC
    ),
    color = "white"
  ) +
  # 中间层 - ST
  geom_rect(
    aes(
      xmin = 2,
      xmax = 3,
      ymin = 0,
      ymax = ST_total,
      fill = ST
    ),
    color = "white"
  ) +
  # 最内层 - Serotype
  geom_rect(
    aes(
      xmin = 3,
      xmax = 4,
      ymin = 0,
      ymax = Count,
      fill = Serotype
    ),
    color = "white"
  ) +
  coord_polar(theta = "y") +
  xlim(c(0, 4)) +
  theme_void() +
  theme(legend.position = "right") +
  guides(fill = guide_legend(title = NULL))