rm(list = ls())
gc()

library(readr)
library(dplyr)
library(tidyr)
library(sf)
library(ggplot2)

# ============================================================
# 1. 路径设置
# ============================================================

csv_file  <- "D:/Python/R/0. paper_plog/SSC and DO/贡献率计算/GLM方法计算SSC对DO的影响/global/DO-SSC-Q-WT-Solar/contrib_results_8/_ALL_contrib_summary_VIFlt5.csv"
world_shp <- "D:/Python/R/0. paper_plog/hourly_and_data_DO/点和地图的叠加/世界地图.shp"

out_dir <- dirname(csv_file)

out_map <- file.path(out_dir, "dominant_driver_map_noBOD5_VIFlt5.png")
out_pie <- file.path(out_dir, "dominant_driver_pie_noBOD5_VIFlt5.png")

# ============================================================
# 2. 读取数据
# ============================================================

df <- read_csv(csv_file, show_col_types = FALSE)

names(df) <- trimws(names(df))

# 兼容 solar / Solar
df <- df %>%
  mutate(
    variable = ifelse(variable == "solar", "solar", variable)
  )

# 只保留四个变量，不包含 BOD5 和 Residuals
driver_levels <- c("SSC", "Q", "WT", "solar")

df_driver <- df %>%
  filter(variable %in% driver_levels) %>%
  mutate(
    contrib_pct_with_resid = as.numeric(contrib_pct_with_resid),
    lat = as.numeric(lat),
    lon = as.numeric(lon),
    lon = ifelse(lon > 180, lon - 360, lon)
  ) %>%
  filter(!is.na(contrib_pct_with_resid), !is.na(lat), !is.na(lon))

# ============================================================
# 3. 找每个站点的主导因子
# ============================================================

df_dominant <- df_driver %>%
  group_by(file, site_id, lat, lon) %>%
  slice_max(
    order_by = contrib_pct_with_resid,
    n = 1,
    with_ties = FALSE
  ) %>%
  ungroup() %>%
  rename(
    dominant_variable = variable,
    dominant_contribution = contrib_pct_with_resid
  ) %>%
  mutate(
    dominant_variable = factor(dominant_variable, levels = driver_levels)
  )

dominant_summary <- df_dominant %>%
  count(dominant_variable, name = "Num_sites") %>%
  mutate(
    Percent = round(Num_sites / sum(Num_sites) * 100, 1)
  ) %>%
  arrange(desc(Num_sites))

print(dominant_summary)

write_csv(
  df_dominant,
  file.path(out_dir, "_dominant_driver_by_site_noBOD5_VIFlt5.csv")
)

write_csv(
  dominant_summary,
  file.path(out_dir, "_dominant_driver_summary_noBOD5_VIFlt5.csv")
)

# ============================================================
# 4. 读取世界底图
# ============================================================

world <- sf::st_read(world_shp, quiet = TRUE)

if (is.na(st_crs(world))) {
  st_crs(world) <- 4326
} else if (st_crs(world)$epsg != 4326) {
  world <- st_transform(world, 4326)
}

# ============================================================
# 5. 颜色设置
# ============================================================

fill_cols <- c(
  "SSC"   = "#e5c494",
  "Q"     = "#74add1",
  "WT"    = "#fc8d62",
  "solar" = "#ffd92f"
)

# ============================================================
# 6. 空间分布图
# ============================================================

p_map <- ggplot() +
  geom_sf(data = world, fill = "grey90", color = "grey70", linewidth = 0.2) +
  geom_point(
    data = df_dominant,
    aes(x = lon, y = lat, fill = dominant_variable),
    shape = 21,
    size = 6,
    color = "white",
    stroke = 0.5
  ) +
  scale_fill_manual(values = fill_cols, name = "Dominant driver", drop = FALSE) +
  coord_sf(
    crs = st_crs(4326),
    xlim = c(-180, 180),
    ylim = c(-60, 90),
    expand = FALSE
  ) +
  scale_x_continuous(breaks = seq(-180, 180, 60)) +
  scale_y_continuous(breaks = seq(-60, 90, 30)) +
  theme_minimal(base_size = 14) +
  theme(
    panel.grid = element_blank(),
    axis.title = element_blank(),
    axis.text = element_text(size = 16, color = "black"),
    axis.ticks = element_line(color = "black"),
    panel.background = element_blank(),
    panel.border = element_rect(color = "black", fill = NA, linewidth = 0.8),
    legend.position = "right",
    legend.title = element_text(size = 14, face = "bold"),
    legend.text = element_text(size = 13),
    plot.title = element_text(size = 16, face = "bold", hjust = 0.5)
  ) +
  ggtitle("Dominant drivers of DO changes")

print(p_map)

ggsave(
  filename = out_map,
  plot = p_map,
  width = 12,
  height = 6,
  dpi = 600,
  bg = "white"
)

# ============================================================
# 7. 饼图
# ============================================================

p_pie <- ggplot(dominant_summary, aes(x = "", y = Num_sites, fill = dominant_variable)) +
  geom_col(color = "white", width = 1) +
  coord_polar(theta = "y") +
  scale_fill_manual(values = fill_cols, drop = FALSE) +
  theme_void(base_size = 14) +
  theme(
    legend.title = element_text(size = 14, face = "bold"),
    legend.text  = element_text(size = 16),
    plot.title = element_text(size = 16, face = "bold", hjust = 0.5)
  ) +
  ggtitle("Dominant drivers of DO changes") +
  geom_text(
    aes(label = paste0(Percent, "%")),
    position = position_stack(vjust = 0.5),
    size = 7,
    color = "black"
  )

print(p_pie)

ggsave(
  filename = out_pie,
  plot = p_pie,
  width = 5,
  height = 5,
  dpi = 600,
  bg = "white"
)