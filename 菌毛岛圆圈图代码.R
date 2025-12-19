library(ggplot2)

# 创建数据框
data <- data.frame(
  Type = c("PI-1", "PI-1 + PI-2a", "PI-1 + PI-2b", "PI-2a"),
  Count = c(1, 32, 1, 2)
)

# 计算百分比并创建标签
data$Percent <- round(data$Count / sum(data$Count) * 100, 1)
data$Label <- paste0(data$Percent, "%")

# 绘制饼图（自定义颜色）
ggplot(data, aes(x = 1, y = Count, fill = Type)) +
  geom_bar(stat = "identity", width = 1, color = "white") +
  coord_polar(theta = "y") +
  scale_fill_manual(
    values = c(
      "PI-1" = "#66C2A5",
      "PI-1 + PI-2a" = "#87CEEB",
      "PI-1 + PI-2b" = "#FC8D62",
      "PI-2a" = "#E78AC3"
    )
  ) +
  theme_void() +
  xlim(0.5, 2) +  # 缩小圆圈
  geom_text(
    aes(label = Label),
    position = position_stack(vjust = 0.5),
    size = 3
  ) +
  theme(legend.title = element_blank())

