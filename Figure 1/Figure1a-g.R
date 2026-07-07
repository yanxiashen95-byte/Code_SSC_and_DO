
library(ggplot2)
library(sf)
library(dplyr)
library(readr)
library(rnaturalearth)
library(rnaturalearthdata)

world <- st_read("D:/Python/R/0. paper_plog/SSC and DO/pattern/global pattern/世界地图.shp")

data <- read_csv("Solar.csv")

# ==== 2️⃣ 判定趋势类型 ====
data <- data %>%
  mutate(
    Class = case_when(
      slope > 0  ~ "increasing",
      slope < 0  ~ "decreasing",
      TRUE       ~ "no trend"
    )
  )

# ==== 3️⃣ 转换为 sf 对象 ====
points_sf <- st_as_sf(data, coords = c("lon", "lat"), crs = 4326)

# ==== 4️⃣ 设置形状与描边 ====
points_sf <- points_sf %>%
  mutate(
    shape_code = case_when(
      Class == "increasing" ~ 24,    # 上三角
      Class == "decreasing" ~ 25,    # 下三角
      Class == "no trend"   ~ 21     # 圆形
    ),
    stroke_color = case_when(
      Class == "increasing" ~ "white",
      Class == "decreasing" ~ "white",
      Class == "no trend"   ~ "gray70"
    )
  )

# ==== 5️⃣ 绘图 ====
p <- ggplot() +
  geom_sf(data = world, fill = "gray90", color = "gray70", linewidth = 0.3) +
  geom_sf(
    data = points_sf,
    aes(shape = factor(shape_code), fill = Class, color = stroke_color),
    size = 3, stroke = 0.5
  ) +
  scale_shape_manual(values = c("21" = 21, "24" = 24, "25" = 25), guide = "none") +
  scale_fill_manual(
    values = c(
      "increasing" = "#f46d43",   # 橙红：上升
      "decreasing" = "#4575b4",   # 蓝色：下降
      "no trend"   = "gray80"     # 灰色：无显著趋势
    ),
    name = "Trend"
  ) +
  scale_color_identity() +
  scale_y_continuous(breaks = seq(-60, 90, 30)) +
  scale_x_continuous(breaks = seq(-180, 180, 60)) +
  coord_sf(xlim = c(-180, 180), ylim = c(-60, 90), expand = FALSE) +
  theme_minimal() +
  theme(
    legend.position = "right",
    panel.grid = element_blank(),
    axis.text.y.left = element_text(size = 10, color = "black"),
    axis.text.x.bottom = element_text(size = 10, color = "black"),
    axis.ticks.y.left = element_line(color = "black"),
    axis.ticks.x.bottom = element_line(color = "black"),
    axis.title = element_blank(),
    panel.background = element_blank(),
    panel.border = element_rect(color = "black", fill = NA, size = 0.8)
  )

print(p)

ggsave("Solar.png", plot = p, width = 10, height = 6, dpi = 300, bg = "white")


#====================饼图==========
labels <- c("day<night", "day>night") 
values <- c(3.1, 96.7)

df <- data.frame(
  Category = factor(labels, levels = c("day<night", "day>night")),
  Value = values
)

# ==== 绘图 ====
ggplot(df, aes(x = "", y = Value, fill = Category)) +
  geom_bar(stat = "identity", width = 1, color = NA) +
  coord_polar(theta = "y") +
  theme_void() +
  geom_text(
    aes(label = paste0(Value, "%")),
    position = position_stack(vjust = 0.5),
    size = 16, fontface = "bold", color = "black"
  ) +
  scale_fill_manual(values = c(
    "day<night" = alpha("#4575b4", 0.8),
    "day>night" = alpha("#fc8d59", 0.8)
  )) +
  theme(
    legend.position = "none",
    plot.margin = margin(0, 0, 0, 0),
    panel.background = element_rect(fill = "white", color = NA)
  )

#====================随着纬度变化的百分比图=======================
#================================================================
#==============先计算===================
library(dplyr)
library(stringr)
library(readr)

# === 1️⃣ 读取数据 ===
df <- read_csv("Q.csv")   # ⚠️ 请替换为你的文件路径

# === 2️⃣ 纬度分组：每隔 5° 一组 ===
df <- df %>%
  mutate(lat_bin = cut(lat, breaks = seq(-60, 90, by = 5), include.lowest = TRUE))

# === 3️⃣ 判断趋势类型 ===
df <- df %>%
  mutate(trend_type = case_when(
    sen_slope > 0  ~ "Increasing",
    sen_slope < 0  ~ "Decreasing",
    TRUE       ~ "No change"
  ))

# === 4️⃣ 统计每个纬度带中升高 / 下降比例 ===
summary_df <- df %>%
  count(lat_bin, trend_type) %>%
  group_by(lat_bin) %>%
  mutate(percentage = round(n / sum(n) * 100, 2)) %>%
  ungroup() %>%
  select(lat_bin, trend_type, percentage)

# === 5️⃣ 提取纬度区间中点，便于后续绘图 ===
summary_df <- summary_df %>%
  mutate(lat_mid = as.numeric(str_extract(as.character(lat_bin), "-?\\d+")) + 2.5) %>%
  arrange(lat_mid)

# === 6️⃣ 保存结果 ===
write_csv(summary_df, "Q_trend_by_latitude.csv")

cat("✅ 已保存: Solar_trend_by_latitude.csv\n")

#======================然后再画图=====================================
library(ggplot2)
library(readr)
library(dplyr)
library(tidyr)

# === 1️⃣ 读取 CSV 文件 ===
df <- read_csv("WT_trend_summary.csv")  # ⚠️改成你的路径
names(df) <- c("lat", "increase", "decrease")

# === 2️⃣ 转成长格式 ===
df_long <- df %>%
  pivot_longer(cols = c(increase, decrease),
               names_to = "trend",
               values_to = "percentage")

# === 3️⃣ 绘图 ===
p <- ggplot(df_long, aes(x = lat, y = percentage, color = trend)) +
  geom_line(linewidth = 3) +
  #geom_point(size = 4) +
  
  # 配色
  scale_color_manual(
    values = c("increase" = "#f46d43", "decrease" = "#4575b4"),
    labels = c("Increase", "Decrease")
  ) +
  
  # 纬度刻度（注意：这里是x轴，翻转后会变成纵轴）
  scale_x_continuous(
    breaks = seq(-60, 90, 30),
    labels = c("60°S", "30°S", "0°", "30°N", "60°N", "90°N"),
    position = "top"  # ✅ 重点：把翻转后的比例轴挪到右边
  ) +
  
  # 比例（翻转后是横轴）
  scale_y_continuous(
    limits = c(0, 100),
    breaks = seq(0, 100, 25),
    labels = paste0(seq(0, 100, 25), "%")
   
  ) +
  
  labs(
    x = "Latitude (°)",
    y = "increase and decrease rates (%)"
  ) +
  
  theme_classic(base_size = 18) +
  theme(
    panel.border = element_rect(color = "black", fill = NA, linewidth = 1),
    panel.grid = element_blank(),
    axis.text = element_text(size = 24, color = "black"),
    axis.title = element_text(size = 24),
    legend.position = "none"
  )

# === 翻转坐标（竖向显示） ===
p + coord_flip()


ggsave("WT_trend_vertical.png",
       p + coord_flip(),
       width = 6, height = 8, dpi = 600)