#==================== 根据经纬度划分洲 ==========================
#==================== 根据经纬度划分洲 ==========================
rm(list = ls())
gc()

library(readr)
library(dplyr)
library(sf)

# 如果没装过，先运行一次：
# install.packages(c("rnaturalearth", "rnaturalearthdata"))

library(rnaturalearth)
library(rnaturalearthdata)

# ===============================
# 1. 输入输出文件
# ===============================

in_file <- "_ALL_contrib_summary_VIFlt5.csv"
out_file <- sub("\\.csv$", "_with_continent.csv", in_file)

# ===============================
# 2. 读取数据
# ===============================

df <- read_csv(in_file, show_col_types = FALSE)
names(df) <- trimws(names(df))

# 经纬度列
lat_col <- "lat"
lon_col <- "lon"

if (!all(c(lat_col, lon_col) %in% names(df))) {
  stop("找不到 lat 或 lon 列，请检查列名。")
}

df2 <- df %>%
  mutate(
    .lat_tmp = as.numeric(.data[[lat_col]]),
    .lon_tmp = as.numeric(.data[[lon_col]]),
    .lon_tmp = ifelse(.lon_tmp > 180, .lon_tmp - 360, .lon_tmp)
  )

# ===============================
# 3. 读取世界国家边界，自带 continent 字段
# ===============================

world <- rnaturalearth::ne_countries(
  scale = "medium",
  returnclass = "sf"
) %>%
  select(continent, geometry) %>%
  st_make_valid() %>%
  st_transform(4326)

# 只对唯一经纬度匹配一次，避免重复计算
pts <- df2 %>%
  distinct(.lat_tmp, .lon_tmp) %>%
  filter(!is.na(.lat_tmp), !is.na(.lon_tmp))

pts_sf <- st_as_sf(
  pts,
  coords = c(".lon_tmp", ".lat_tmp"),
  crs = 4326,
  remove = FALSE
)

# ===============================
# 4. 判断每个点所在大洲
# 如果点刚好落在边界/河口附近导致无法落入多边形，就用最近国家补上
# ===============================

hit <- st_intersects(pts_sf, world)

pts$continent <- sapply(seq_along(hit), function(i) {
  if (length(hit[[i]]) > 0) {
    world$continent[hit[[i]][1]]
  } else {
    nearest_id <- st_nearest_feature(pts_sf[i, ], world)
    world$continent[nearest_id]
  }
})

# ===============================
# 5. 合并回原表，continent 放最后一列
# ===============================

df_out <- df2 %>%
  left_join(pts, by = c(".lat_tmp", ".lon_tmp")) %>%
  select(-.lat_tmp, -.lon_tmp)

write_csv(df_out, out_file)

cat("完成！已输出：", normalizePath(out_file), "\n")

#==================================================================
#==================================================================
#==================================================================

library(dplyr)
library(ggplot2)
library(forcats)

# dat: 包含列 contrib 和 continent
#（若已有 dat，可直接从 ggplot 这行往下运行）
setwd("D:/Python/R/0. paper_plog/SSC and DO/贡献率计算/GLM方法计算SSC对DO的影响/global/各个洲的SSC贡献率")

library(ggplot2)
library(dplyr)
library(forcats)

csv_path <- "_ALL_contrib_summary_VIFlt5_with_continent.csv"
dat <- read.csv(csv_path, check.names = FALSE)

# 把真正的贡献率列改名成 contrib，后面代码就统一了
dat <- dat %>%
  rename(contrib = contrib_pct_with_resid_B_SSC) %>%
  filter(!is.na(continent), !is.na(contrib))

dat$continent <- factor(
  dat$continent,
  levels = c("Asia", "Africa", "Europe", "North America", "South America", "Oceania")
)

continent_colors <- c(
  "Asia" = "#d1e5f0",
  "Europe" = "#d1e5f0",
  "Africa" = "#d1e5f0",
  "North America" = "#d1e5f0",
  "South America" = "#d1e5f0",
  "Oceania" = "#d1e5f0"
)

p <- ggplot(dat, aes(x = continent, y = contrib, fill = continent)) +
  geom_boxplot(
    notch = FALSE,
    width = 0.65,
    varwidth = FALSE,
    outlier.shape = 16,
    outlier.size  = 1.2,
    color = "grey25"
  ) +
  scale_fill_manual(values = continent_colors, guide = "none") +
  labs(x = "", y = "SSC contribution (%)") +
  theme_classic(base_size = 12) +
  theme(
    panel.border  = element_rect(color = "black", fill = NA, linewidth = 1),
    axis.text.x   = element_text(size = 24, angle = 12, hjust = 0.7, face = "bold"),
    axis.text.y   = element_text(size = 24),
    axis.title.x  = element_text(size = 24, face = "bold"),
    axis.title.y  = element_text(size = 24, face = "bold")
  )

print(p)

ggsave("SSC_contribution_by_continent.png", plot = p,
       width = 8, height = 6, dpi = 600, units = "in")