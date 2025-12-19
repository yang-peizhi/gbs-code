# 第一步：加载必要的包
library(dplyr)
library(ggplot2)

# 第二步：读取您的英文版汇总文件
# 请确保 "ser1.csv" 在工作目录中
df_ser <- read.csv("ser1.csv") # 使用您代码中的文件名 ser1.csv

# 第三步和第四步的前半部分 (与您的代码一致)
df_ser$Serotype <- as.factor(df_ser$Serotype)
serotype_count <- length(unique(df_ser$Serotype))
scientific_colors <- c(
  "#DC143C", "#0000FF", "#228B22", "#FFD700", "#ADFF2F", "#BA55D3",
  "#FF69B4", "#87CEEB", "#CD5C5C", "#FFA500", "#7FFF00", "#DA70D6"
)
final_colors_ser <- rep(scientific_colors, length.out = serotype_count)

# 新增代码：定义条形图的透明度
# 透明度的取值范围是 0 (完全透明) 到 1 (完全不透明)
# 这里我保留了你原先设置的 0.7
bar_alpha <- 0.65

# --- 创建最终的图表 ---
plot2_ser_final <- ggplot(data = df_ser, aes(x = disease, y = Count, fill = Serotype)) +
  
  # 关键修改：使用 bar_alpha 变量来控制透明度
  # color="blue" 设置了条形的边框颜色
  geom_bar(stat = "identity", 
           position = "stack",alpha = bar_alpha, 
           color = "white", size = 0.001,
           linewidth = 0.5) +
  
  scale_fill_manual(values = final_colors_ser) +
  
  # ------------------- Y轴设置 -------------------
# 设置Y轴的范围和刻度间隔
scale_y_continuous(
  limits = c(0, 10), 
  breaks = seq(from = 0, to = 10, by = 2)
) +
  # -----------------------------------------------

labs(
  title = "Serotype Distribution by Disease",
  x = "Disease",
  y = "Total Count",
  fill = "Serotype"
) +
  theme_classic() +
  theme(
    plot.title = element_text(hjust = 0.5, size=16, face="bold"),
    axis.text.x = element_text(angle = 45, hjust = 1, size = 15, color="black"),
    axis.text.y = element_text(color="black", size = 15) # 建议将 Y 轴字体大小调大，与 X 轴一致
  )

# 显示最终的图表
print(plot2_ser_final)
