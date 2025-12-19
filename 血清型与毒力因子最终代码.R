library(ggplot2)
library(dplyr)

# 数据
data <- data.frame(
  Gene = c("cfb-IA", "cfb-IB", "cfb-III", "cfb-V", "cfb-VI", "",  
           "cylE-IA", "cylE-IB", "cylE-III", "cylE-V","cylE-VI", "",  
           "fbsA-IA", "fbsA-IB", "fbsA-III", "fbsA-V", "fbsA-VI", "",  
           "hylB-IA", "hylB-IB", "hylB-III", "hylB-V", "hylB-VI", "",  
           "lmb-IA", "lmb-IB", "lmb-III", "lmb-V", "lmb-VI", "",  
           "pavA-IA", "pavA-IB", "pavA-III", "pavA-V", "pavA-VI", "",  
           "scpB-IA", "scpB-IB", "scpB-III", "scpB-V", "scpB-VI", "",  
           "hvg-IA", "hvg-IB", "hvg-III", "hvg-V", "hvg-VI"),
  Isolates = c(1,9,9,12,2, NA,  
               1,9,9,12,2, NA,  
               0,1,0,0,0, NA,  
               0,0,1,11,2, NA,  
               0,9,9,12,2, NA,  
               1,9,9,12,2, NA,  
               1,8,9,12,2, NA,  
               1,0,4,3,0)
)

# 提取变量
data$Serotype <- ifelse(data$Gene == "", NA, sub(".*-", "", data$Gene))
data$VirulenceFactor <- ifelse(data$Gene == "", "", sub("-.*", "", data$Gene))

# 科研配色（色盲友好，Set1风格）
serotype_colors <- c(
  "IA" = "#4E79A7",   # 深蓝
  "IB" = "#F28E2B",   # 橘黄
  "III" = "#E15759",  # 珊瑚红
  "V" = "#76B7B2",    # 青绿色
  "VI" = "#59A14F"    # 草绿色
)

# 控制 X 轴标签显示
x_labels <- data %>%
  group_by(VirulenceFactor) %>%
  summarise(Gene = first(Gene)) %>%
  pull(Gene)

# 绘图
ggplot(data, aes(x = Gene, y = Isolates, fill = Serotype)) +
  geom_bar(stat = "identity") +
  scale_fill_manual(values = serotype_colors) +  
  scale_x_discrete(
    limits = data$Gene, 
    labels = ifelse(data$Gene %in% x_labels, data$VirulenceFactor, "")
  ) +  
  scale_y_continuous(expand = c(0, 0), limits = c(0, 15)) +  # Y轴从0到20
  labs(title = "Number of Isolates by Virulence Genes (按毒力因子分组)",
       x = "", y = "Number of Isolates") +
  theme_minimal() +  
  theme(
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    panel.border = element_blank(),
    axis.line.x = element_line(color = "black", size = 1.2),
    axis.line.y = element_line(color = "black", size = 1.2),
    axis.ticks.y = element_line(color = "black", size = 1),
    axis.ticks.x = element_blank(),
    axis.text.x = element_text(size = 14, face = "bold", vjust = 0.5),
    axis.text.y = element_text(size = 12),
    plot.title = element_text(hjust = 0.5, face = "bold", size = 16, margin = margin(b = 20))
  )
