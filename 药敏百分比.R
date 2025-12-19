library(ggplot2)
library(dplyr)
library(forcats)

# 原始数据
resistance_data <- data.frame(
  Antibiotic = c("Penicillin", 
                 "Erythromycin", "Erythromycin", "Erythromycin",
                 "Clindamycin", "Clindamycin", "Clindamycin",
                 "Tetracycline", "Tetracycline", "Tetracycline",
                 "Levofloxacin", "Levofloxacin", "Levofloxacin"),
  Phenotype = c("S", "S", "I", "R", "S", "I", "R", "S", "I", "R", "S", "I", "R"),
  Number = c(36, 9, 2, 25, 18, 0, 18, 14, 2, 20, 11, 1, 24),
  Percentage = c(60, 25, 5, 70, 50, 0, 50, 39, 5, 55, 30, 2, 66.7)
)

# 去除中介为0的情况，避免出现空行
resistance_data <- resistance_data %>%
  filter(Number > 0)

# 添加分组标签（抗生素 + 表型），并人为制造间隔
resistance_data <- resistance_data %>%
  mutate(
    Phenotype = factor(Phenotype, levels = c("S", "I", "R"),
                       labels = c("Susceptible", "Intermediate", "Resistant")),
    Antibiotic = factor(Antibiotic, levels = c("Penicillin", "Erythromycin", "Clindamycin", "Tetracycline", "Levofloxacin")),
    label = paste0(Number, " (", sprintf("%.1f", Percentage), "%)")
  ) %>%
  arrange(Antibiotic, Phenotype) %>%
  group_by(Antibiotic) %>%
  mutate(AntibioticPhenotype = paste(Antibiotic, Phenotype, sep = " - ")) %>%
  ungroup()

# 为了加间距，在每种抗生素后插入空行
gap_rows <- data.frame(
  Antibiotic = NA,
  Phenotype = NA,
  Number = NA,
  Percentage = NA,
  label = NA,
  AntibioticPhenotype = paste0(" "),  # 空字符导致空行
  stringsAsFactors = FALSE
)

# 拆分每种药物添加空行
plot_data <- resistance_data %>%
  group_split(Antibiotic) %>%
  purrr::map_dfr(~bind_rows(.x, gap_rows)) %>%
  filter(!is.na(AntibioticPhenotype)) %>%
  mutate(AntibioticPhenotype = factor(AntibioticPhenotype, levels = rev(unique(AntibioticPhenotype))))

# 绘图
ggplot(plot_data, aes(y = AntibioticPhenotype, x = Percentage, fill = Phenotype)) +
  geom_col(width = 0.6, na.rm = TRUE) +
  geom_text(aes(label = label), hjust = -0.1, size = 3.5, color = "black", na.rm = TRUE) +
  scale_fill_manual(values = c("Susceptible" = "#4575b4",    # 蓝色
                               "Intermediate" = "#999999",   # 灰色
                               "Resistant" = "#d73027")) +   # 红色
  scale_x_continuous(expand = expansion(mult = c(0, 0.15)),
                     limits = c(0, 100),
                     breaks = seq(0, 100, 20)) +
  labs(
    y = NULL,
    x = "Percentage (%)",
    title = "Antibiotic resistance profile of GBS isolates",
    fill = "Resistance Category"
  ) +
  theme_classic() +
  theme(
    axis.line = element_line(color = "black", linewidth = 0.6),
    axis.ticks = element_line(color = "black", linewidth = 0.4),
    panel.grid = element_blank(),
    axis.text.y = element_text(size = 10),
    plot.title = element_text(hjust = 0.5, face = "bold", size = 14),
    legend.position = "bottom",
    plot.margin = margin(1, 2, 1, 1, "cm")
  )
