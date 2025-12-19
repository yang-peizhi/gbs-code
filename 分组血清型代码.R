# ====================================================
# 外圈环状条形图（中间空心，按 years 分组，使用 Serotype）
# 输入CSV列名必须为：Serotype, years, numbers
# ====================================================
library(ggplot2)
library(dplyr)
library(cowplot)
library(grid)

# ------------------------
# 可调参数
# ------------------------
csv_path <- "D:\\gbs\\流行病学调查\\年龄和standser得关系\\serotype_age_distribution.csv"
empty_bar <- 2            # 每个 years 组之后插入多少个空白柱（组间间隔）
compress_power <- 0.5     # 压缩变换，控制柱子高低差异（0.5 = sqrt）
outer_rad <- 3.0          # 最大外圈高度
inner_radius <- 1       # 中心空心半径
bar_width <- 0.9          # 每个柱子的角宽
label_offset_prop <- 0.08 # 标签距柱顶偏移
palette <- c("#87CEEB", "#DEB887", "#CD5C5C", "#8DA0CB", "#66C2A5", "#FC8D62")

# ------------------------
# 1. 读取数据并检查
# ------------------------
df <- read.csv(csv_path, stringsAsFactors = FALSE)
required_cols <- c("Serotype", "years", "numbers")
if (!all(required_cols %in% colnames(df))) {
  stop("CSV 必须包含列：Serotype, years, numbers （区分大小写）。")
}
df <- df %>%
  mutate(Serotype = as.character(Serotype),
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
  subset <- df %>% filter(years == y) %>% arrange(Serotype)
  if (empty_bar > 0) {
    blank <- data.frame(Serotype = rep("", empty_bar),
                        years = rep(NA, empty_bar),
                        numbers = rep(0, empty_bar),
                        stringsAsFactors = FALSE)
    rbind(subset, blank)
  } else subset
}) %>% bind_rows()

# 重新编号位置 id
df_grouped <- df_grouped %>% mutate(id = row_number())

# ------------------------
# 3. 压缩 transform（仅用于绘图高度）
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
# 4. 构建矩形
# ------------------------
df_rect <- df_grouped %>%
  mutate(xmin = id - bar_width/2,
         xmax = id + bar_width/2,
         ymin = inner_radius,
         ymax = inner_radius + scaled)

# ------------------------
# 5. 角度与标签对齐
# ------------------------
n_bars <- nrow(df_rect)
df_rect <- df_rect %>%
  mutate(angle = 90 - 360 * (id - 0.5) / n_bars,
         hjust = ifelse(angle < -90, 1, 0),
         angle = ifelse(angle < -90, angle + 180, angle))

# ------------------------
# 6. 颜色（years）
# ------------------------
n_levels <- length(years_levels)
colors_use <- rep(palette, length.out = max(n_levels, 1))

# ------------------------
# 7. 绘图
# ------------------------
label_offset_scaled <- outer_rad * label_offset_prop

p_outer <- ggplot() +
  geom_rect(data = df_rect,
            aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax, fill = years),
            color = "white", linewidth = 0.15, show.legend = FALSE) +
  coord_polar(theta = "x", start = 0) +
  # Serotype 名称
  geom_text(data = df_rect %>% filter(!is.na(years) & Serotype != ""),
            aes(x = id, y = ymax + label_offset_scaled, label = Serotype, angle = angle, hjust = hjust),
            size = 2.8) +
  # 数值标签
  geom_text(data = df_rect %>% filter(!is.na(years) & Serotype != ""),
            aes(x = id, y = (ymin + ymax)/2, label = numbers, angle = angle),
            size = 2.6) +
  scale_fill_manual(values = colors_use, na.value = "white") +
  ylim(0, inner_radius + outer_rad + label_offset_scaled*2) +
  theme_void() +
  theme(plot.margin = margin(0,0,0,0, "cm"))

# 8. 输出并保存
print(p_outer)
ggsave("serotype_outer_circular_barplot.png", p_outer, width = 8, height = 8, dpi = 300)
