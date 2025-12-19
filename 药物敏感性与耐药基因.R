library(networkD3)

# 复制上面的 links 数据结构
links <- data.frame(
  source = c("Erythromycin_R", "Erythromycin_R", "Erythromycin_R", "Erythromycin_R", "Erythromycin_R",
             "Clindamycin_R", "Clindamycin_R", "Clindamycin_R", "Clindamycin_R", "Clindamycin_R",
             "Tetracycline_R", "Tetracycline_R", "Tetracycline_R",
             "Levofloxacin_R", "Levofloxacin_R"),
  target = c("ermB", "ermA", "mef(A)", "msr(D)", "mre(A)",
             "ermB", "ermA", "mef(A)", "msr(D)", "mre(A)",
             "tet(M)", "tet(O)", "Neg.",
             "gyrA mutation", "parC mutation"),
  value = c(8, 3, 7, 6, 25,
            17, 1, 2, 1, 18,
            15, 2, 4,
            23, 6),
  label = c("8 (32%)", "3 (12%)", "7 (28%)", "6 (24%)", "25 (100%)",
            "17 (94%)", "1 (6%)", "2 (11%)", "1 (6%)", "18 (100%)",
            "15 (75%)", "2 (10%)", "4 (20%)",
            "23 (96%)", "6 (25%)"),
  color = c("#FF6B6B", "#FF6B6B", "#FF6B6B", "#FF6B6B", "#FF6B6B",
            "#6BCB77", "#6BCB77", "#6BCB77", "#6BCB77", "#6BCB77",
            "#4D96FF", "#4D96FF", "#4D96FF",
            "#FFD93D", "#FFD93D")
)

nodes <- data.frame(name = unique(c(links$source, links$target)))
links$source <- match(links$source, nodes$name) - 1
links$target <- match(links$target, nodes$name) - 1

# 创建颜色 JS 字符串
color_JS <- paste0("d3.scaleOrdinal().range(['",
                   paste(unique(links$color), collapse = "','"), "'])")

# 绘图
sankeyNetwork(Links = links, Nodes = nodes,
              Source = "source", Target = "target",
              Value = "value", NodeID = "name",
              LinkGroup = "color",
              fontSize = 19, nodeWidth = 30,
              sinksRight = FALSE,
              colourScale = color_JS,
              height = 700,
              width = 1500)  # 增加宽度设置
