library(dplyr)
library(ggplot2)
library(readr)

# --- 1. 读取数据 ---
df <- read_csv("st分型菌毛岛.csv")

# --- 2. 数据整理 ---
df_summary <- df %>%
  group_by(ST, 菌毛分型) %>%
  summarise(Count = n(), .groups = "drop") %>%
  mutate(ST_label = paste0("ST", ST))  # 加上“ST”前缀

# --- 3. 绘图 ---
ggplot(df_summary, aes(x = ST_label, y = Count, fill = 菌毛分型)) +
  geom_bar(
    stat = "identity",
    position = position_dodge(width = 0.7),  # 控制分组间距
    color = "white",
    width = 0.7  # 控制柱子宽度（越小越瘦）
  ) +
  scale_fill_manual(values = c("#DEB887", "#87CEEB", "#CD5C5C", "#90EE90")) +
  scale_y_continuous(
    breaks = seq(0, 13, 1),  # y轴以整数间隔显示
    limits = c(0, 13)        # 最大值为15
  ) +
  theme_minimal(base_size = 14) +
  labs(
    title = "不同ST分型中菌毛岛类型的数量分布",
    x = "ST分型",
    y = "菌株数量",
    fill = "菌毛分型"
  ) +
  theme(
    axis.line = element_line(color = "black", linewidth = 0.6),   # 显示x、y轴线
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),
    panel.grid = element_blank(),
    panel.background = element_blank(),
    
    legend.position = "right"
  )

