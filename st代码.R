# 第一步：加载包
library(dplyr)
library(ggplot2)

# 第二步：读取您的CSV数据文件 (请确保 'st.csv' 在工作目录下)
df <- read.csv("st.csv")

# 第三步：将ST分型转换为因子(factor)类型
df$ST <- as.factor(df$ST)

# 第四步：定义您的科研配色方案
st_types_count <- length(unique(df$ST))
scientific_colors <- c(
  "#DC143C", "#0000FF", "#228B22", "#FFD700", "#ADFF2F", "#BA55D3",
  "#FF69B4", "#87CEEB", "#CD5C5C", "#FFA500", "#7FFF00", "#DA70D6"
)
final_colors <- rep(scientific_colors, length.out = st_types_count)

# 新增代码：定义条形图的透明度
# 透明度的取值范围是 0 (完全透明) 到 1 (完全不透明)
# 这里我保留了你原先设置的 0.7
bar_alpha <- 0.65

# 第五步：创建最终的图表
plot_bordered <- ggplot(data = df, aes(x = disease, y = Count, fill = ST)) +
  
  # 关键修改：使用 bar_alpha 变量来控制透明度
  # color="blue" 是条形图的边框颜色，linewidth控制边框粗细
  geom_bar(stat = "identity", position = "stack", 
           alpha = bar_alpha, 
           color = "white", size = 0.001,
           linewidth = 0.5) +
  
  scale_fill_manual(values = final_colors) + scale_y_continuous(
    limits = c(0, 10), 
    breaks = seq(from = 0, to = 10, by = 2)
  ) +
  theme_classic() +
  labs(
    title = "各疾病的ST分型数量分布 (带边框与透明度)",
    x = "Disease",
    y = "Number",
    fill = "ST"
  ) +
  theme(
    plot.title = element_text(hjust = 0.5, size=20, face="bold"),
    axis.text.x = element_text(angle = 45, size = 15, hjust = 1, color="black"),
    axis.text.y = element_text(color="black",size = 15)
  )

print(plot_bordered)

