library(ggplot2)
library(readr)
library(dplyr)
library(sf)

# 读取数据
main_df <- read_csv("decreased_SSC_increased_DO.csv")
rep_df <- read_csv("representive stations.csv")

# 转为 sf 对象
main_sf <- st_as_sf(main_df, coords = c("lon", "lat"), crs = 4326)
rep_sf <- st_as_sf(rep_df, coords = c("lon", "lat"), crs = 4326)

# 设置分类变量
main_sf$Class <- as.factor(main_sf$SSC_Class)

# 添加 shape 和 stroke color 编码
main_sf <- main_sf %>%
  mutate(
    shape_code = case_when(
      Class == "increasing" ~ 24,    # 上三角
      Class == "decreasing" ~ 25,    # 下三角
      Class == "no clear trend" ~ 21 # 圆形
    ),
    stroke_color = case_when(
      Class == "increasing" ~ "white",
      Class == "decreasing" ~ "white",
      Class == "no clear trend" ~ "gray90"
    )
  )

# 自定义颜色填充
fill_colors <- c("decreasing" = "#4575b4",
                 "increasing" = "#fc8d59",
                 "no clear trend" = "gray70")

# 读取底图
world <- st_read("D:/Python/R/0. paper_plog/SSC and DO/pattern/global pattern/世界地图.shp")

# 开始绘图
ggplot() +
  geom_sf(data = world, fill = "gray90", color = "gray80") +
  
  # 主数据图层：按 shape 和边框颜色分组
  geom_sf(data = main_sf, aes(shape = factor(shape_code),
                              fill = Class,
                              color = stroke_color),
          size = 3.5, stroke = 0.6, show.legend = "fill") +
  
  # 代表站点图层
  geom_sf(data = rep_sf, shape = 21, fill = "white", color = "black", size = 5, stroke = 1) +
  
  scale_fill_manual(values = fill_colors, name = "Pattern Class") +
  scale_shape_manual(values = c("21" = 21, "24" = 24, "25" = 25), guide = "none") +
  scale_color_identity() +
  
  coord_sf(xlim = c(-180, 185), ylim = c(-60, 90), expand = FALSE) +
  scale_y_continuous(breaks = seq(-60, 90, 30)) +
  scale_x_continuous(breaks = seq(-180, 180, 60)) +
  
  theme_minimal() +
  theme(
    panel.grid = element_blank(),
    legend.position = "right",
    axis.text = element_text(size = 12, color = "black"),
    axis.ticks = element_line(color = "black"),
    panel.border = element_rect(color = "black", fill = NA, size = 0.8),
    axis.title = element_blank(),
    panel.background = element_blank()
  )

ggsave("decreased_SSC_increased_DO.png",
               width = 16, height = 9, dpi = 600,
               bg = "white")

#===================各个洲的变化率==========================
library(tidyverse)
library(ggplot2)

# 读取数据（请根据你的路径修改）
df <- read_csv("sites_with_continent.csv")

# 去除缺失值（如果有）
my_colors <- c(
  "AF" = "#fc8d59",   # Africa
  "AS" = "#4575b4",   # Asia
  "EU" = "#4575b4",   # Europe
  "NA" = "#4575b4",   # North America
  "OC" = "gray90",    # Oceania
  "SA" = "gray90"     # South America
)

# 添加简称列
df_clean <- df %>%
  filter(!is.na(SSC_slope)) %>%
  mutate(Continent_short = recode(Continent,
                                  "Africa" = "AF",
                                  "Asia" = "AS",
                                  "Europe" = "EU",
                                  "North America" = "NA",
                                  "Oceania" = "OC",
                                  "South America" = "SA"
  ))

# 计算 whisker 的上下限
limits <- df_clean %>%
  group_by(Continent_short) %>%
  summarise(
    Min = min(SSC_slope[SSC_slope >= quantile(SSC_slope, 0.25) - 1.5 * IQR(SSC_slope)], na.rm = TRUE),
    Max = max(SSC_slope[SSC_slope <= quantile(SSC_slope, 0.75) + 1.5 * IQR(SSC_slope)], na.rm = TRUE)
  )

# 绘图
ggplot(df_clean, aes(x = Continent_short, y = SSC_slope, fill = Continent_short)) +
  geom_boxplot(width = 0.7, outlier.shape = NA, coef = 1.5) +
  scale_fill_manual(values = my_colors) +
  coord_cartesian(ylim = c(-1.5, 1.5)) +
  labs(x = "", y = "SSC change rate") +
  theme_minimal(base_size = 15) +
  theme(
    panel.grid = element_blank(),
    panel.border = element_rect(color = "black", fill = NA, size = 1),
    axis.text.x = element_text(size = 36, angle = 0, hjust = 0.5, face = "bold"),
    axis.text.y = element_text(size = 34, face = "bold"),
    axis.title = element_text(size = 34, face = "bold"),
    plot.title = element_text(size = 18, face = "bold"),
    legend.position = "none"
  ) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray30", size = 0.6) +
  geom_segment(data = limits,
               aes(x = as.numeric(factor(Continent_short)) - 0.2,
                   xend = as.numeric(factor(Continent_short)) + 0.2,
                   y = Max, yend = Max),
               inherit.aes = FALSE, color = "black", size = 0.7) +
  geom_segment(data = limits,
               aes(x = as.numeric(factor(Continent_short)) - 0.2,
                   xend = as.numeric(factor(Continent_short)) + 0.2,
                   y = Min, yend = Min),
               inherit.aes = FALSE, color = "black", size = 0.7)



ggsave("SSC_slope_boxplot.png",
       width = 14, height = 9, dpi = 600,
       bg = "white")

#===================代表性站点的SSC和DO==============================
df <- read_csv("密西西比河.csv")  # 把文件路径替换为你的CSV路径

model <- lm(DO ~ SSC, data = df)
 slope <- coef(model)[2]
 intercept <- coef(model)[1]
 # r2 <- summary(model)$r.squared
   # pval <- summary(model)$coefficients[2, 4]
   
   # 绘图
   library(ggplot2)
 
 ggplot(df, aes(x = SSC, y = DO)) +
   geom_point(size = 9, color = "#4575b4") +
   geom_smooth(method = "lm", se = TRUE, 
               color = "#fc8d59", fill = "#fc8d59", alpha = 0.2, size = 6) +
   labs(
     x = "SSC (mg/L)",
     y = "DO (mg/L)",
     title = "Parana River"
   ) +
   annotate("text",
            x = max(df$SSC) * 0.3,
            y = min(df$DO) + 3.5,
            label = paste0("y = ", round(intercept, 2), 
                           ifelse(slope >= 0, " + ", " - "), 
                           abs(round(slope, 4)), "x"),
            hjust = 0, size = 15) +
   scale_x_continuous(expand = expansion(mult = c(0.01, 0.01))) +
   scale_y_continuous(expand = expansion(mult = c(0.05, 0.05))) +
   theme_minimal(base_size = 14) +
   theme(
     panel.grid = element_blank(),
     panel.border = element_rect(color = "black", fill = NA, size=1),
     plot.title = element_text(face = "bold", size = 38, hjust = 0.5),
     axis.title.x = element_text(size = 34,face = "bold"),
     axis.title.y = element_text(size = 34,face = "bold"),
     axis.text = element_text(size = 34,face = "bold"),
     plot.margin = margin(1, 1.5, 1, 1, "cm")  # 添加边距：上、右、下、左
   )
 
 
 ggsave("parana.png",
        width = 10, height = 9, dpi = 600,
        bg = "white")
 
 #==============修改成log刻度========================================
 #===================代表性站点的SSC和DO==============================
 df <- read_csv("大洋洲.csv")  # 把文件路径替换为你的CSV路径
 
 model <- lm(DO ~ SSC, data = df)
 slope <- coef(model)[2]
 intercept <- coef(model)[1]
 # r2 <- summary(model)$r.squared
 # pval <- summary(model)$coefficients[2, 4]
 
 # 绘图
 library(ggplot2)
 
 # 1️⃣ 先去除 SSC <= 0 的情况（否则 log 无法计算）
 df <- df %>% filter(SSC > 0)
 
 # 2️⃣ 添加 log10(SSC)
 df <- df %>% mutate(logSSC = log10(SSC))
 
 # 3️⃣ 拟合线性模型 (DO ~ logSSC)
 lm_fit <- lm(DO ~ logSSC, data = df)
 intercept <- coef(lm_fit)[1]
 slope <- coef(lm_fit)[2]
 
 # 4️⃣ 绘图
 ggplot(df, aes(x = logSSC, y = DO)) +
   geom_point(size = 9, color = "#4575b4") +
   geom_smooth(method = "lm", se = TRUE,
               color = "#fc8d59", fill = "#fc8d59", alpha = 0.2, size = 6) +
   labs(
     x = bquote(bold(log[10]~"(SSC) (mg/L)")),
     y = "DO (mg/L)",
     title = "Waikato River"
   ) +
   annotate("text",
            x = min(df$logSSC) + 0.05,
            y = max(df$DO) - 0.5,
            hjust = 0, size = 12, fontface = "bold",
            label = paste0("y = ", round(intercept, 2),
                           ifelse(slope >= 0, " + ", " - "),
                           abs(round(slope, 2)), "·log(SSC)")) +
   scale_x_continuous(expand = expansion(mult = c(0.01, 0.01))) +
   scale_y_continuous(expand = expansion(mult = c(0.05, 0.05))) +
   theme_minimal(base_size = 14) +
   theme(
     panel.grid = element_blank(),
     panel.border = element_rect(color = "black", fill = NA, size = 1),
     plot.title = element_text(face = "bold", size = 38, hjust = 0.5),
     axis.title.x = element_text(size = 34, face = "bold"),
     axis.title.y = element_text(size = 34, face = "bold"),
     axis.text = element_text(size = 34, face = "bold"),
     plot.margin = margin(1, 1.5, 1, 1, "cm")
   )
 
 ggsave("大洋洲2.png",
        width = 10, height = 9, dpi = 600,
        bg = "white")
 
 #================代表性河流升高下降的比例=======================
 df <- read_csv("percent.csv")
 
 # 2. DO 保持正值，SSC 改为负值，方便上下对齐
 df <- df %>%
   mutate(
     Percentage = if_else(Indicator == "SSC", -Percentage, Percentage),
     Change = factor(Change, levels = c("Increase", "Decrease")),
     Group = factor(Group, levels = unique(Group))  # 保持河流顺序
   )
 
 # 3. 绘图：x 轴是河流，每个河流一个柱子
 ggplot(df, aes(x = Group, y = Percentage, fill = Change)) +
   geom_col(width = 0.8) +
   geom_hline(yintercept = 0, color = "black", linewidth = 0.8) +
   scale_fill_manual(values = c("Increase" = "#fdae61", "Decrease" = "#74add1")) +
   scale_y_continuous(
     labels = function(x) abs(x)  # 去负号
     #position = "right"            # 将坐标轴移动到右侧
   ) +
   labs(x = "", y = "Percentage (%)", fill = "Change") +
   theme_minimal(base_size = 16) +
   theme(
     axis.text.x = element_text(size = 34, face = "bold"),
     axis.text.y = element_text(size = 34, face = "bold"),
     axis.title.y.left = element_text(size = 34, face = "bold"),  # 设置右轴标题样式
     axis.title.x = element_text(size = 34, face = "bold"),
     legend.title = element_text(size = 14, face = "bold"),
     legend.text = element_text(size = 13),
     panel.grid = element_blank(),
     panel.border = element_rect(color = "black", fill = NA)
   )
 
 ggsave("DO_SSC_Percent_Change_by_River.png",
        width = 15, height = 9, dpi = 600,
        bg = "white")