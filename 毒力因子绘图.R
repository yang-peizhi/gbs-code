# 加载ggplot2包
library(ggplot2)
library(dplyr)
# 创建数据框
data <- data.frame(
  Gene = c("cfb-IA", "cfb-IB", "cfb-III", "cfb-V", "cfb-VI", "",  # cfb后空格
           "cylE-IA", "cylE-IB", "cylE-III", "cylE-V","cylE-VI", "",  # cylE后空格
           "fbsA-IA", "fbsA-IB", "fbsA-III", "fbsA-V", "fbsA-VI", "",  # fbsA后空格
           "hylB-IA", "hylB-IB", "hylB-III", "hylB-V", "hylB-VI", "",  # hylB后空格
           "lmb-IA", "lmb-IB", "lmb-III", "lmb-V", "lmb-VI", "",  # lmb后空格
           "pavA-IA", "pavA-IB", "pavA-III", "pavA-V", "pavA-VI", "",  # pavA后空格
           "scpB-IA", "scpB-IB", "scpB-III", "scpB-V", "scpB-VI", "",  # scpB后空格
           "hvg-IA", "hvg-IB", "hvg-III", "hvg-V", "hvg-VI"  # 最后一组无空格
  ),
  Isolates = c(1,9,9,12,2, NA,  
               1,9,9,12,2, NA,  
               0,0,0,0,0, NA,  
               0,0,1,11,2, NA,  
               0,9,9,12,2, NA,  
               1,9,9,12,2, NA,  
               1,8,9,12,2, NA,  
               1,0,4,3,0  # 最后一组无NA
  )
)

# 定义颜色
colors <- c(
  # cfb 子类别颜色
  "cfb-IA" = "#1f77b4",  # 蓝色
  "cfb-IB" = "#ff7f0e",  # 橙色
  "cfb-III" = "#2ca02c", # 绿色
  "cfb-V" = "#d62728",   # 红色
  "cfb-VI" = "#9467bd",  # 紫色
  
  # cylE 子类别颜色
  "cylE-IA" = "#1f77b4",  # 蓝色
  "cylE-IB" = "#ff7f0e",  # 橙色
  "cylE-III" = "#2ca02c", # 绿色
  "cylE-V" = "#d62728",   # 红色
  "cylE-VI" = "#9467bd",  # 紫色
  
  # fbsA 子类别颜色
  "fbsA-IA" = "#1f77b4",  # 蓝色
  "fbsA-IB" = "#ff7f0e",  # 橙色
  "fbsA-III" = "#2ca02c", # 绿色
  "fbsA-V" = "#d62728",   # 红色
  "fbsA-VI" = "#9467bd",  # 紫色
  
  # hylB 子类别颜色
  "hylB-IA" = "#1f77b4",  # 蓝色
  "hylB-IB" = "#ff7f0e",  # 橙色
  "hylB-III" = "#2ca02c", # 绿色
  "hylB-V" = "#d62728",   # 红色
  "hylB-VI" = "#9467bd",  # 紫色
  
  # lmb 子类别颜色
  "lmb-IA" = "#1f77b4",  # 蓝色
  "lmb-IB" = "#ff7f0e",  # 橙色
  "lmb-III" = "#2ca02c", # 绿色
  "lmb-V" = "#d62728",   # 红色
  "lmb-VI" = "#9467bd",  # 紫色
  
  # pavA 子类别颜色
  "pavA-IA" = "#1f77b4",  # 蓝色
  "pavA-IB" = "#ff7f0e",  # 橙色
  "pavA-III" = "#2ca02c", # 绿色
  "pavA-V" = "#d62728",   # 红色
  "pavA-VI" = "#9467bd",  # 紫色
  
  # scpB 子类别颜色
  "scpB-IA" = "#1f77b4",  # 蓝色
  "scpB-IB" = "#ff7f0e",  # 橙色
  "scpB-III" = "#2ca02c", # 绿色
  "scpB-V" = "#d62728",   # 红色
  "scpB-VI" = "#9467bd",  # 紫色
  
  # hvg 子类别颜色
  "hvg-IA" = "#1f77b4",  # 蓝色
  "hvg-IB" = "#ff7f0e",  # 橙色
  "hvg-III" = "#2ca02c", # 绿色
  "hvg-V" = "#d62728",   # 红色
  "hvg-VI" = "#9467bd"   # 紫色
)
# 提取血清型
data$Serotype <- ifelse(data$Gene == "", NA, sub(".*-", "", data$Gene))

# 提取毒力因子名称（去掉后面的血清型）
data$VirulenceFactor <- ifelse(data$Gene == "", "", sub("-.*", "", data$Gene))

 
# 确保 X 轴只显示毒力因子名称
x_labels <- data %>%
  group_by(VirulenceFactor) %>%
  summarise(Gene = first(Gene)) %>%
  pull(Gene)

# 绘制条形图
ggplot(data, aes(x = Gene, y = Isolates, fill = Serotype)) +
  geom_bar(stat = "identity") +
  scale_fill_manual(values = serotype_colors) +  
  scale_x_discrete(
    limits = data$Gene, 
    labels = ifelse(data$Gene %in% x_labels, data$VirulenceFactor, "")
  ) +  
  scale_y_continuous(expand = c(0, 0)) +  # **让Y轴从0开始，不留空隙**
  labs(title = "Number of Isolates by Virulence Genes (按毒力因子分组)",
       x = "",  # 移除X轴标签
       y = "Number of Isolates") +
  theme_minimal() +  
  theme(
    panel.grid.major = element_blank(),  # 去掉背景主网格线
    panel.grid.minor = element_blank(),  # 去掉背景次网格线
    panel.border = element_blank(),      # 去掉默认边框
    axis.line.x = element_line(color = "black", size = 1.2),  # X 轴加粗黑色实线
    axis.line.y = element_line(color = "black", size = 1.2),  # Y 轴加粗黑色实线
    axis.ticks.y = element_line(color = "black", size = 1),   # 仅保留 Y 轴刻度
    axis.ticks.x = element_blank(),  # **去掉 X 轴刻度分隔符**
    axis.text.x = element_text(size = 14, face = "bold", vjust = 0.5),  # **加大 X 轴字体**
    axis.text.y = element_text(size = 12),  # Y 轴字体大小适中
    plot.title = element_text(hjust = 0.5, face = "bold", size = 16)  # 标题居中加粗
  )

