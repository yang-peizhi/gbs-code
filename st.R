# =============================================================== #
#             弦图 + ST分型颜色 + 生物膜强度双图例完整代码
# =============================================================== #

# ------------------- ① 安装与加载包 ------------------- #
# 如未安装请先取消注释运行：
# install.packages(c("dplyr", "tidyr", "circlize", "RColorBrewer"))
# BiocManager::install("ComplexHeatmap")

library(dplyr)
library(tidyr)
library(circlize)
library(RColorBrewer)
library(ComplexHeatmap)
library(grid)

# ------------------- ② 输入数据 ------------------- #
data_string <- "
ST Weak Moderate Strong
529 1 NA NA
529 1 NA NA
10 NA NA 1
1 NA NA 1
1 1 NA NA
17 1 NA NA
19 1 NA NA
19 1 NA NA
19 1 NA NA
19 1 NA NA
10 NA NA 1
10 NA 1 NA
19 NA 1 NA
10 1 NA NA
890 1 NA NA
10 NA 1 NA
19 1 NA NA
19 1 NA NA
10 NA 1 NA
19 1 NA NA
498 1 NA NA
19 1 NA NA
890 NA 1 NA
1 NA NA 1
88 NA 1 NA
19 NA 1 NA
10 NA NA 1
10 NA NA 1
27 1 NA NA
10 NA NA 1
1 1 NA NA
19 1 NA NA
10 NA 1 NA
19 1 NA NA
88 NA NA 1
"

original_data <- read.table(text = data_string, header = TRUE,
                            col.names = c("ST", "Weak", "Moderate", "Strong"))

# ------------------- ③ 数据转换 ------------------- #
clean_data <- original_data %>%
  pivot_longer(cols = c("Weak", "Moderate", "Strong"),
               names_to = "biofilm",
               values_to = "value") %>%
  filter(!is.na(value)) %>%
  select(ST, biofilm) %>%
  mutate(ST = as.character(ST),
         biofilm = factor(biofilm, levels = c("Weak", "Moderate", "Strong")))

# ------------------- ④ 构建邻接矩阵 ------------------- #
adjacency_matrix <- clean_data %>%
  group_by(ST, biofilm) %>%
  summarise(count = n(), .groups = 'drop') %>%
  pivot_wider(names_from = "biofilm",
              values_from = "count",
              values_fill = 0) %>%
  as.data.frame()

rownames(adjacency_matrix) <- adjacency_matrix$ST
adjacency_matrix <- adjacency_matrix[, -1]

# ------------------- ⑤ 绘制弦图 ------------------- #
circos.clear()

# 设置颜色
st_names <- rownames(adjacency_matrix)
biofilm_names <- colnames(adjacency_matrix)

# ST分型颜色（自动生成区分度高的调色）
st_colors <- colorRampPalette(brewer.pal(9, "Set1"))(length(st_names))
names(st_colors) <- st_names

# 生物膜颜色（自定义）
biofilm_colors <- c("Weak" = "lightgreen", "Moderate" = "lightblue", "Strong" = "red")

# 整合颜色
grid_colors <- c(st_colors, biofilm_colors)

# 设置边距和字体
par(mar = c(1, 1, 2, 1), cex = 0.8)

# 绘制弦图
chordDiagram(
  x = as.matrix(adjacency_matrix),
  grid.col = grid_colors,
  transparency = 0.25,
  annotationTrack = "grid",
  preAllocateTracks = list(track.height = max(strwidth(unlist(dimnames(adjacency_matrix)))))
)

# 添加标签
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

# 添加标题
title("不同ST分型与生物膜能力的弦图关系", cex.main = 1.2, line = 0.5)

# ------------------- ⑥ 添加双图例 ------------------- #

# 生物膜能力图例
legend_biofilm <- Legend(
  labels = names(biofilm_colors),
  legend_gp = gpar(fill = biofilm_colors),
  title = "生物膜能力",
  title_gp = gpar(fontsize = 10, fontface = "bold"),
  grid_height = unit(5, "mm"),
  grid_width = unit(5, "mm")
)

# ST分型图例
legend_st <- Legend(
  labels = names(st_colors),
  legend_gp = gpar(fill = st_colors),
  title = "ST分型",
  title_gp = gpar(fontsize = 10, fontface = "bold"),
  ncol = 2,  # 分成两列，防止太长
  grid_height = unit(4, "mm"),
  grid_width = unit(4, "mm")
)

# 合并两个图例
combined_legend <- packLegend(legend_biofilm, legend_st, direction = "vertical")

# 在右上角绘制图例
draw(combined_legend, x = unit(0.82, "npc"), y = unit(0.8, "npc"), just = c("left", "top"))

# 清理画布
circos.clear()
