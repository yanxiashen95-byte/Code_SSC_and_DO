#===============各个洲de变化率========================
library(tidyverse)
library(ggplot2)

# 去除缺失值（如果有）
df <- read_csv("Q.csv", show_col_types = FALSE)

# 去除缺失值
df_clean <- df %>% filter(!is.na(Q_slope))

# 计算每个洲的中位数
median_df <- df_clean %>%
  group_by(Continent) %>%
  summarise(median_slope = median(Q_slope, na.rm = TRUE)) %>%
  mutate(
    color_group = ifelse(median_slope >= 0, "increase", "decrease")
  )

# 动态颜色映射
color_map <- c("increase" = "#fc8d59", "decrease" = "#4575b4")

# 合并颜色信息到原数据
df_plot <- df_clean %>%
  left_join(median_df %>% select(Continent, color_group), by = "Continent")

# 计算 whisker 的上下限（用于加横线帽）
limits <- df_plot %>%
  group_by(Continent) %>%
  summarise(
    Min = min(Q_slope[Q_slope >= quantile(Q_slope, 0.25) - 1.5 * IQR(Q_slope)], na.rm = TRUE),
    Max = max(Q_slope[Q_slope <= quantile(Q_slope, 0.75) + 1.5 * IQR(Q_slope)], na.rm = TRUE)
  )

# 绘图
p <- ggplot(df_plot, aes(x = Continent, y = Q_slope, fill = color_group)) +
  geom_boxplot(width = 0.7, outlier.shape = NA, coef = 1.5) +
  scale_fill_manual(values = color_map) +
  coord_cartesian(ylim = c(-1, 1)) +
  labs(
    x = "",
    y = bquote(bold("WT change rate (" * degree * C ~ "\u00D7" ~ 10^-3 ~ "/yr)")),
    title = ""
  ) +
  theme_minimal(base_size = 15) +
  theme(
    panel.grid = element_blank(),
    panel.border = element_rect(color = "black", fill = NA, size = 1.5),
    axis.text.x = element_text(size = 30, angle = 20, hjust = 0.8, face = "bold"),
    axis.text.y = element_text(size = 28, face = "bold"),
    axis.title = element_text(size = 28, face = "bold"),
    legend.position = "none"
  ) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray30", size = 0.6) +
  geom_segment(
    data = limits,
    aes(x = as.numeric(factor(Continent)) - 0.2,
        xend = as.numeric(factor(Continent)) + 0.2,
        y = Max, yend = Max),
    inherit.aes = FALSE, color = "black", size = 0.7
  ) +
  geom_segment(
    data = limits,
    aes(x = as.numeric(factor(Continent)) - 0.2,
        xend = as.numeric(factor(Continent)) + 0.2,
        y = Min, yend = Min),
    inherit.aes = FALSE, color = "black", size = 0.7
  )

print(p)


ggsave("WT_slope_boxplot.png",
       width = 11, height = 9, dpi = 600,
       bg = "white")

#=======================================================================
#=======================================================================
#================添加global，并改成盒图+密度图的形式====================
# === 1️⃣ 读取数据 ===
df <- read_csv("Q.csv", show_col_types = FALSE)

# === 去除缺失值并加入 Global ===
df_clean <- df %>%
  filter(!is.na(Q_slope)) %>%
  mutate(Continent = as.character(Continent))

df_global <- df_clean %>%
  mutate(Continent = "Global")

df_all <- bind_rows(df_clean, df_global)

# === 统一洲代码（缩写方便排版） ===
df_all <- df_all %>%
  mutate(
    Continent_short = recode(Continent,
                             "Africa" = "AF",
                             "Asia" = "AS",
                             "Europe" = "EU",
                             "North America" = "NA",
                             "Oceania" = "OC",
                             "South America" = "SA",
                             "Global" = "GL"),
    group_num = as.numeric(factor(Continent_short,
                                  levels = c("GL", "AF", "AS", "EU", "NA", "OC", "SA"))),
    box_x = group_num - 0.1,
    scatter_x = group_num + 0.1
  )

# === 2️⃣ 计算右半密度曲线 ===
density_data <- data.frame()

for (g in unique(df_all$Continent_short)) {
  group_values <- df_all$Q_slope[df_all$Continent_short == g]
  n <- length(group_values)
  
  # 避免分布太窄导致竖线
  if (sd(group_values) < 0.0001) {
    group_values <- group_values + rnorm(n, 0, 0.005)
  }
  
  # 仅对有效数据计算密度
  if (length(unique(na.omit(group_values))) > 1) {
    dens <- density(group_values, bw = 0.05, adjust = 1)
    
    base_x <- unique(df_all$scatter_x[df_all$Continent_short == g])
    scale_factor <- 0.5
    
    df_dens <- data.frame(
      Continent_short = g,
      x = base_x + dens$y / max(dens$y) * scale_factor,
      y = dens$x
    )
    
    # 闭合 polygon 以便填充
    df_dens <- rbind(df_dens,
                     data.frame(Continent_short = g, x = base_x, y = max(dens$x)),
                     data.frame(Continent_short = g, x = base_x, y = min(dens$x)))
    
    density_data <- rbind(density_data, df_dens)
  }
}

# === 3️⃣ 颜色：按中位数判断 ===
# 计算每个洲的中位数
median_df <- df_all %>%
  group_by(Continent_short) %>%
  summarise(median_slope = median(Q_slope, na.rm = TRUE))

# 根据中位数赋色：Global灰，正值橙，负值蓝
my_colors <- median_df %>%
  mutate(color = case_when(
    Continent_short == "GL" ~ "grey60",
    median_slope >= 0       ~ "#fc8d59",
    median_slope < 0        ~ "#4575b4",
    TRUE                    ~ "gray70"
  )) %>%
  select(Continent_short, color) %>%
  deframe()
# === 4️⃣ 绘图 ===
p <- ggplot() +
  # 半小提琴右侧密度
  geom_polygon(
    data = density_data,
    aes(x = x, y = y, fill = Continent_short),
    alpha = 0.3, color = NA
  ) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray30", size = 0.8) +
  # 箱线图
  geom_boxplot(
    data = df_all,
    aes(x = box_x, y = Q_slope, fill = Continent_short),
    width = 0.35, alpha = 0.8, outlier.shape = NA
  ) +
  scale_x_continuous(
    name = "",
    breaks = 1:7,
    labels = c("Global", "Africa", "Asia", "Europe", "North America", "Oceania", "South America")
  ) +
  scale_fill_manual(values = my_colors) +
  coord_cartesian(ylim = c(-1.5, 1.5)) +
  labs(y = "Q change rate (m³/s/yr)") +
  #labs( y = bquote(bold("WT change rate (" * degree * C ~ "\u00D7" ~ 10^-3 ~ "/yr)")))+
  theme_minimal(base_size = 15) +
  theme(
    legend.position = "none",
    panel.grid = element_blank(),
    panel.border = element_rect(color = "black", fill = NA, size = 1),
    axis.text.x = element_text(size = 33, angle = 15, hjust = 0.7, face = "bold"),
    axis.text.y = element_text(size = 33, face = "bold"),
    axis.title = element_text(size = 33, face = "bold")
  )

print(p)

ggsave("Q_slope_boxplot2.png", p,
       width = 12, height = 10, dpi = 600, bg = "white")
