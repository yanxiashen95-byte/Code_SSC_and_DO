
#=================修改为小提琴图=========================
#=============================================================

library(ggplot2)
library(tidyr)
library(dplyr)

# ---- 读取数据 ----
file_path <- "_ALL_contrib_wide_for_plot_VIFlt5.csv"
df <- read.csv(file_path)

# ---- 转成长格式 ----
df_long <- df %>%
  pivot_longer(cols = everything(),
               names_to = "Variable",
               values_to = "Contribution")

# ---- 设置显示顺序 ----
df_long$Variable <- factor(df_long$Variable,
                           levels = c("SSC", "WT", "Q", "Solar"))

# ---- 自定义配色（与 a、c 图风格统一）----
my_colors <- c(
  "SSC"   = "#e5c494",  # 橙
  "WT"    = "#fc8d62",  # 蓝
  "Q"     = "#74add1",  # 绿
  "Solar" = "#ffd92f"   # 深蓝
)

# ---- 绘图 ----
p <- ggplot(df_long, aes(x = Variable, y = Contribution, fill = Variable)) +
  # 小提琴（平滑分布形状）
  geom_violin(trim = FALSE, alpha = 0.6, color = NA, adjust = 1.2) +
  # 中间叠加箱线图
  geom_boxplot(width = 0.15, fill = "white", color = "black", 
               outlier.shape = NA, linewidth = 0.6) +
  # 自定义颜色
  scale_fill_manual(values = my_colors) +
  # 坐标轴标签
  labs(x = NULL, y = "Contribution (%)") +
  # ---- Nature风格主题 ----
theme_classic(base_size = 14) +
  theme(
    legend.position = "none",
    # 👉 字体大小调整区
    axis.text.x = element_text(size = 20, color = "black", face = "bold"),
    axis.text.y = element_text(size = 20, color = "black"),
    axis.title.y = element_text(size = 20, face = "bold", margin = margin(r = 8)),
    # 坐标轴与边框
    axis.line = element_line(linewidth = 0.6, color = "black"),
    axis.ticks = element_line(color = "black", linewidth = 0.6),
    panel.border = element_rect(color = "black", fill = NA, linewidth = 0.8),
    plot.margin = margin(5, 10, 5, 10)
  ) +
  # 坐标轴范围
  scale_y_continuous(expand = expansion(mult = c(0, 0.05)))

# ---- 显示图像 ----
print(p)

# ---- 可选：保存高分辨率版本 ----
ggsave("contribution_violin_revised.png",
       p, width = 6, height = 4, dpi = 600)
