# 安装包（如未安装过）
# install.packages("ggplot2")
# install.packages("dplyr")
# install.packages("tidyr")

library(ggplot2)
library(dplyr)
library(tidyr)

# 读取整理好的数据（用排序后的csv）
df <- read.csv("ST男女数量汇总排序.csv", stringsAsFactors = FALSE)

# 确保 ST 是因子，并按照总数排序
df$ST <- factor(df$ST, levels = df$ST)

# 增加差值列（女 - 男）
df$差值 <- df$女 - df$男

ggplot(df) +
  # 连线
  geom_segment(aes(y = ST, yend = ST, x = 男, xend = 女), color = "grey70", size = 1.5) +
  # 男性点（蓝色）
  geom_point(aes(x = 男, y = ST), color = "#DEB887", size = 10) +
  # 女性点（红色）
  geom_point(aes(x = 女, y = ST), color = "#87CEEB", size = 10) +
  
  # 坐标 & 标题
  scale_x_continuous(breaks = seq(0, max(df$女, df$男), by = 1)) +
  scale_y_discrete(labels = function(x) paste0("ST", x)) +
  theme_minimal() +
  theme(
    panel.grid = element_blank(),  # 去掉所有背景网格线
    axis.text.y = element_text(size = 15),
    axis.text.x = element_text(size = 15)
  )
