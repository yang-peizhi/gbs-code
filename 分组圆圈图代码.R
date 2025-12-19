library(ggplot2)
library(dplyr)
library(cowplot)
library(grid)

# ------------------------
# 可调参数（根据你的数据微调）
# ------------------------
csv_path <- "st_age_distribution_sorted.csv"  # 改为你的路径
empty_bar <- 2          # 每个 years 组之后插入多少个空白柱（组间间隔）
compress_power <- 0.5   # 绘图时对 numbers 的压缩变换（1=线性，0.5=sqrt，0.33=cuberoot）
outer_rad <- 3.0        # 压缩后绘图的最大高度（相当于外圈高度尺度）
inner_radius <- 1.0     # 中心空心半径（柱子从 inner_radius 开始向外延伸）
bar_width <- 0.9        # 每个柱子的角宽（1.0 相当于占满1个id单位）
label_offset_prop <- 0.08 # 标签距柱顶偏移（按 outer_rad 计算）
palette <- c("#87CEEB", "#DEB887", "#CD5C5C", "#8DA0CB", "#66C2A5", "#FC8D62")

# ------------------------
# 1. 读取数据并检查
# ------------------------
df <- read.csv(csv_path, stringsAsFactors = FALSE)
required_cols <- c("ST", "years", "numbers")
if (!all(required_cols %in% colnames(df))) {
  stop("CSV 必须包含列：ST, years, numbers （区分大小写）。")
}
df <- df %>%
  mutate(ST = as.character(ST),
         years = as.factor(years),
         numbers = as.numeric(numbers))

if (all(is.na(df$numbers)) || max(df$numbers, na.rm = TRUE) == 0) {
  stop("numbers 列全为空或全为0，无法绘图。")
}

# ------------------------
# 2. 每组后插入空白行以便分组可视化
# ------------------------
years_levels <- levels(df$years)
df_grouped <- lapply(years_levels, function(y) {
  subset <- df %>% filter(years == y) %>% arrange(ST)
  if (empty_bar > 0) {
    blank <- data.frame(ST = rep("", empty_bar),
                        years = rep(NA, empty_bar),
                        numbers = rep(0, empty_bar),
                        stringsAsFactors = FALSE)
    rbind(subset, blank)
  } else subset
}) %>% bind_rows()

# 重新编号位置 id（用于极坐标上的顺序）
df_grouped <- df_grouped %>% mutate(id = row_number())

# ------------------------
# 3. 压缩 transform（仅用于绘图高度，不改变显示标签）
# ------------------------
df_grouped$numbers[is.na(df_grouped$numbers)] <- 0
scaled_raw <- (df_grouped$numbers ^ compress_power)
if (max(scaled_raw, na.rm = TRUE) == 0) {
  scaled <- scaled_raw
} else {
  scaled <- scaled_raw / max(scaled_raw, na.rm = TRUE) * outer_rad
}
df_grouped$scaled <- scaled

# ------------------------
# 4. 为每个条形构建矩形 (xmin,xmax,ymin,ymax)
#    这样可以用 geom_rect + coord_polar 做成 ring segments
# ------------------------
df_rect <- df_grouped %>%
  mutate(xmin = id - bar_width/2,
         xmax = id + bar_width/2,
         ymin = inner_radius,
         ymax = inner_radius + scaled)

# ------------------------
# 5. 角度与标签对齐（用于文字旋转）
# ------------------------
n_bars <- nrow(df_rect)
df_rect <- df_rect %>%
  mutate(angle = 90 - 360 * (id - 0.5) / n_bars,
         hjust = ifelse(angle < -90, 1, 0),
         angle = ifelse(angle < -90, angle + 180, angle))

# ------------------------
# 6. 颜色（years）分配（NA -> 白）
# ------------------------
n_levels <- length(years_levels)
colors_use <- rep(palette, length.out = max(n_levels, 1))

# ------------------------
# 7. 绘图：geom_rect 构造带内半径的环形柱子
# ------------------------
label_offset_scaled <- outer_rad * label_offset_prop

p_outer <- ggplot() +
  # 关键修改：show.legend = TRUE
  geom_rect(data = df_rect,
            aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax, fill = years),
            color = "white", linewidth = 0.15, show.legend = TRUE) + # <--- 允许图例显示
  coord_polar(theta = "x", start = 0) +
  # 器官名称（只对真实行绘制）
  geom_text(data = df_rect %>% filter(!is.na(years) & ST != ""),
            aes(x = id, y = ymax + label_offset_scaled, label = ST, angle = angle, hjust = hjust),
            size = 2.8) +
  # 数值标签（位于每段的中点）
  geom_text(data = df_rect %>% filter(!is.na(years) & ST != ""),
            aes(x = id, y = (ymin + ymax)/2, label = numbers, angle = angle),
            size = 2.6) +
  scale_fill_manual(values = colors_use, na.value = "white", name = "年龄分组") + # <--- 可给图例命名
  ylim(0, inner_radius + outer_rad + label_offset_scaled*2) +
  theme_void() +
  # 关键修改：添加图例主题设置，覆盖 theme_void() 对图例的隐藏
  theme(
    plot.margin = margin(0,0,0,0, "cm"),
    legend.position = "right", # 可以是 "bottom", "top", 或 "left"
    legend.title = element_text(size = 10, face = "bold"),
    legend.text = element_text(size = 9),
    # 调整图例背景和边框，让它更清晰
    legend.background = element_rect(fill = "white", color = NA),
    legend.key = element_rect(fill = "white", color = NA)
  )

# 8. 输出并保存
print(p_outer)