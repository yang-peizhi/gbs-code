# ---------------------------------------------------------------- #
#                  第一步: 环境准备 (安装和加载R包)
# ---------------------------------------------------------------- #
# 如果这是您第一次运行此代码，请务必取消下面代码的注释并运行来安装R包
# install.packages("dplyr")
# install.packages("tidyr")
# install.packages("circlize")
# install.packages("RColorBrewer")

# 加载我们将要使用的包
library(dplyr)
library(tidyr)
library(circlize)
library(RColorBrewer)


# ---------------------------------------------------------------- #
#                  第二步: 准确输入您的血清型数据
# ---------------------------------------------------------------- #
# (此部分与之前完全相同)
data_string <- "
Weak Moderate Strong Serotype
1 NA NA V
1 NA NA V
NA NA 1 IB
NA NA 1 VI
1 NA NA V
1 NA NA III
1 NA NA III
1 NA NA V
1 NA NA III
1 NA NA III
NA NA 1 IB
NA 1 NA IB
NA 1 NA III
1 NA NA IB
1 NA NA V
NA 1 NA IB
1 NA NA III
1 NA NA V
NA 1 NA IB
1 NA NA V
1 NA NA V
1 NA NA V
NA 1 NA V
NA NA 1 VI
NA 1 NA IA
NA 1 NA III
NA NA 1 IB
NA NA 1 IB
1 NA NA III
NA NA 1 IB
1 NA NA V
1 NA NA V
NA 1 NA IB
1 NA NA III
NA NA 1 IA
"
original_data <- read.table(text = data_string, header = TRUE, sep = "")


# ---------------------------------------------------------------- #
#           第三步: 数据转换 (将您的格式变为标准格式)
# ---------------------------------------------------------------- #
# (此部分与之前完全相同)
clean_data <- original_data %>%
  pivot_longer(
    cols = c("Weak", "Moderate", "Strong"),
    names_to = "biofilm",
    values_to = "value"
  ) %>%
  filter(!is.na(value)) %>%
  select(Serotype, biofilm) %>%
  mutate(Serotype = as.character(Serotype)) %>%
  mutate(biofilm = factor(biofilm, levels = c("Weak", "Moderate", "Strong")))


# ---------------------------------------------------------------- #
#            第四步: 创建弦图所需的“邻接矩阵”
# ---------------------------------------------------------------- #
# (此部分与之前完全相同)
adjacency_matrix <- clean_data %>%
  group_by(Serotype, biofilm) %>%
  summarise(count = n(), .groups = 'drop') %>%
  pivot_wider(
    names_from = "biofilm",
    values_from = "count",
    values_fill = 0
  ) %>%
  as.data.frame()
rownames(adjacency_matrix) <- adjacency_matrix$Serotype
adjacency_matrix <- adjacency_matrix[, -1]


# ---------------------------------------------------------------- #
#                第五步: 绘制弦图 (应用新的明快颜色)
# ---------------------------------------------------------------- #
# 为避免R的绘图设备残留设置，先清理画布
circos.clear()

# ==================== 颜色修改在这里 ==================== #
serotype_names <- rownames(adjacency_matrix)
biofilm_names <- colnames(adjacency_matrix)

# 【修改点1】为Serotype选择一套更鲜明的'Accent'调色板
serotype_colors <- colorRampPalette(brewer.pal(8, "Accent"))(length(serotype_names))

# 【修改点2】为生物膜能力选择一套专业且亮丽的组合
biofilm_colors <- c("Weak" = "#56B4E9",     # 天蓝色 (Sky Blue)
                    "Moderate" = "#009E73", # 蓝绿色 (Bluish Green)
                    "Strong" = "#E69F00")   # 橘色 (Orange/Vermillion)

# 将颜色名称与类别名称对应起来
names(serotype_colors) <- serotype_names
grid_colors <- c(serotype_colors, biofilm_colors)
# ======================================================== #

# 设置绘图参数
par(mar = c(1, 1, 2, 1), cex = 0.8)

# 绘制弦图
chordDiagram(
  x = as.matrix(adjacency_matrix),
  grid.col = grid_colors,          # 应用新的明快颜色方案
  transparency = 0.25,
  annotationTrack = "grid",
  preAllocateTracks = list(track.height = max(strwidth(unlist(dimnames(adjacency_matrix)))))
)

# 在轨道上添加类别标签
circos.track(
  track.index = 1,
  panel.fun = function(x, y) {
    circos.text(
      x = CELL_META$xcenter,
      y = CELL_META$ylim[1] + cm_h(2),
      labels = CELL_META$sector.index,
      facing = "clockwise",
      niceFacing = TRUE,
      adj = c(0, 0.5)
    )
  },
  bg.border = NA
)

# 添加一个居中的标题
title("不同血清型与生物膜能力的弦图关系 (明快版)")

# 完成绘图后，重置绘图参数
circos.clear()