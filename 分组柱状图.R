# --- 第一步: 安装和加载R包 ---
# 如果您是第一次运行，请务必取消下面代码的注释并运行
# install.packages("dplyr")
# install.packages("tidyr")
# install.packages("ggplot2")
# install.packages("scales") # 用于格式化百分比标签

library(dplyr)
library(tidyr)
library(ggplot2)
library(scales)


# --- 第二步: 整合您的两份数据 ---

# 数据1: 加糖 (来自我们之前的对话)
data_with_sugar_string <- "
ST Weak Moderate Strong
529 1 NA NA; 529 1 NA NA; 10 NA NA 1; 1 NA NA 1; 1 1 NA NA; 17 1 NA NA; 19 1 NA NA; 19 1 NA NA; 19 1 NA NA; 19 1 NA NA; 10 NA NA 1; 10 NA 1 NA; 19 NA 1 NA; 10 1 NA NA; 890 1 NA NA; 10 NA 1 NA; 19 1 NA NA; 19 1 NA NA; 10 NA 1 NA; 19 1 NA NA; 498 1 NA NA; 19 1 NA NA; 890 NA 1 NA; 1 NA NA 1; 88 NA 1 NA; 19 NA 1 NA; 10 NA NA 1; 10 NA NA 1; 27 1 NA NA; 10 NA NA 1; 1 1 NA NA; 19 1 NA NA; 10 NA 1 NA; 19 1 NA NA; 88 NA NA 1
"
clean_sugar_string <- gsub(";", "\n", data_with_sugar_string)
df_with_sugar <- read.table(text = clean_sugar_string, header = TRUE, col.names = c("ST", "Weak", "Moderate", "Strong"))

# 数据2: 不加糖 (您新提供的数据)
data_without_sugar_string <- "
Weak Moderate Strong
1 NA NA
1 NA NA
1 NA NA
NA 1 NA
1 NA NA
1 NA NA
1 NA NA
1 NA NA
1 NA NA
1 NA NA
1 NA NA
1 NA NA
1 NA NA
1 NA NA
1 NA NA
1 NA NA
1 NA NA
1 NA NA
1 NA NA
1 NA NA
1 NA NA
1 NA NA
1 NA NA
NA 1 NA
NA 1 NA
NA NA 1
1 NA NA
1 NA NA
1 NA NA
1 NA NA
1 NA NA
1 NA NA
1 NA NA
1 NA NA
NA 1 NA
"
df_without_sugar <- read.table(text = data_without_sugar_string, header = TRUE)


# --- 第三步: 处理并合并数据 ---

# 创建一个函数来标准化处理数据
process_data <- function(df, condition_name) {
  df %>%
    pivot_longer(
      cols = c("Weak", "Moderate", "Strong"),
      names_to = "biofilm",
      values_to = "value"
    ) %>%
    filter(!is.na(value)) %>%
    select(biofilm) %>%
    mutate(condition = condition_name)
}

# 分别处理两个数据集
processed_with_sugar <- process_data(df_with_sugar, "加糖 (With Sugar)")
processed_without_sugar <- process_data(df_without_sugar, "不加糖 (Without Sugar)")

# 合并成一个数据框
combined_data <- bind_rows(processed_without_sugar, processed_with_sugar) %>%
  # 将biofilm和condition转换为有序因子，确保绘图顺序正确
  mutate(
    biofilm = factor(biofilm, levels = c("Strong", "Moderate", "Weak")),
    condition = factor(condition, levels = c("不加糖 (Without Sugar)", "加糖 (With Sugar)"))
  )


# --- 第四步: 绘制堆叠百分比条形图 ---

# 定义一套清晰的颜色
biofilm_colors <- c("Weak" = "#56B4E9", "Moderate" = "#009E73", "Strong" = "#E69F00")

ggplot(combined_data, aes(x = condition, fill = biofilm)) +
  # 核心函数: geom_bar(position = "fill") 会自动计算百分比并堆叠
  geom_bar(position = "fill", color = "black", width = 0.7) +
  
  # 在每个色块中间添加百分比标签
  geom_text(
    aes(label = after_stat(paste0(round(count / tapply(count, x, sum)[x] * 100, 1), "%"))),
    stat = "count",
    position = position_fill(vjust = 0.5),
    color = "white",
    fontface = "bold",
    size = 5
  ) +
  
  # 应用我们定义的颜色方案
  scale_fill_manual(
    name = "生物膜强度",
    values = biofilm_colors,
    guide = guide_legend(reverse = TRUE) # 让图例顺序与堆叠顺序一致
  ) +
  
  # 将Y轴格式化为百分比
  scale_y_continuous(labels = percent_format()) +
  
  # 添加标题和标签
  labs(
    title = "加糖对生物膜构成的影响",
    subtitle = "加糖后，弱膜比例急剧下降，中膜和强膜比例显著增高",
    x = "处理条件",
    y = "菌株构成百分比"
  ) +
  
  # 使用一个简洁、专业的主题
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold", size = 20),
    plot.subtitle = element_text(hjust = 0.5, size = 12),
    axis.text.x = element_text(face = "bold", size = 12),
    axis.title = element_text(face = "bold"),
    legend.title = element_text(face = "bold"),
    panel.grid.major.x = element_blank(), # 移除垂直网格线
    panel.grid.minor = element_blank()
  )