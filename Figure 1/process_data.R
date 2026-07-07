
#===================1\计算SSC和DO的变化率====================
library(readr)
library(lubridate)
library(dplyr)

library(readr)
library(lubridate)
library(dplyr)

folder_path <- "D:/Python/R/0. paper_plog/SSC and DO/pattern/DO/site/cleaned_DO"  # ⚠️ 替换为你的文件夹路径
files <- list.files(path = folder_path, pattern = "*.csv", full.names = TRUE)

# 初始化结果表
results <- data.frame(
  File = character(),
  Change_Rate_per_year = numeric(),
  P_value = numeric(),
  Trend_Type = character()
)

for (file in files) {
  data <- read_csv(file, show_col_types = FALSE)
  
  # 默认填充
  slope <- NA
  p_val <- NA
  trend_type <- "Insufficient Data"
  
  if (nrow(data) >= 3) {
    # 时间处理
    data$obs_date <- as_datetime(data$obs_date)
    data$year <- year(data$obs_date)
    
    # 统计年份数量和跨度
    n_years <- length(unique(data$year))
    year_span <- max(data$year) - min(data$year)
    
    if (n_years >= 3 && year_span >= 5) {
      # 连续时间回归（单位为年）
      data$time <- as.numeric(difftime(data$obs_date, min(data$obs_date), units = "days")) / 365.25
      
      model <- lm(obs_value ~ time, data = data)
      slope <- coef(model)["time"]
      p_val <- summary(model)$coefficients["time", "Pr(>|t|)"]
      
      # 判断趋势类型
      if (!is.na(p_val) && p_val < 0.05) {
        trend_type <- ifelse(slope > 0, "Significant Increase", "Significant Decrease")
      } else {
        trend_type <- "Not Significant"
      }
    } else {
      trend_type <- "Too Sparse"
    }
  }
  
  results <- rbind(results, data.frame(
    File = basename(file),
    Change_Rate_per_year = slope,
    P_value = p_val,
    Trend_Type = trend_type
  ))
}

# 保存结果
write_csv(results, "change_rate_results_with_trend_check.csv")
print(results)
# 输出结果
print(results)
#==========================4、从nc文件中根据经纬度提取BOD=======================
rm(list = ls())
gc()

library(terra)
library(readr)
library(dplyr)
library(lubridate)
library(tidyr)

# =========================================================
# 1. 路径设置
# =========================================================

rm(list = ls())
gc()

library(terra)
library(readr)
library(dplyr)
library(tidyr)
library(lubridate)

# =========================================================
# 1. 路径设置
# =========================================================

nc_path <- "organic_monthlyAvg_1980_2019.nc"

site_path <- "site_lat_lon_for_BOD_matching.csv"

out_dir <- "modelled_BOD_extracted"
out_site_dir <- file.path(out_dir, "yearly_by_site")

dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(out_site_dir, recursive = TRUE, showWarnings = FALSE)

# =========================================================
# 2. 读取站点
# =========================================================

sites <- read_csv(site_path, show_col_types = FALSE)
names(sites) <- trimws(names(sites))

if ("lat_A" %in% names(sites) && !("lat" %in% names(sites))) {
  sites <- sites %>% rename(lat = lat_A)
}
if ("lon_A" %in% names(sites) && !("lon" %in% names(sites))) {
  sites <- sites %>% rename(lon = lon_A)
}

sites <- sites %>%
  mutate(
    site_id = as.character(site_id),
    lat = as.numeric(lat),
    lon = as.numeric(lon),
    lon = ifelse(lon > 180, lon - 360, lon)
  ) %>%
  filter(!is.na(site_id), !is.na(lat), !is.na(lon)) %>%
  distinct(site_id, lat, lon, .keep_all = TRUE)

cat("站点数：", nrow(sites), "\n")

# =========================================================
# 3. 读取 NC
# =========================================================

print(sds(nc_path))

bod_r <- rast(nc_path)

print(bod_r)

# =========================================================
# 4. 处理时间
# =========================================================

tt <- time(bod_r)

if (is.null(tt) || all(is.na(tt))) {
  stop("这个 nc 没有被 terra 正确识别时间。需要先查看 nc 的 time 维度。")
}

dates <- as.Date(tt)

# 如果时间识别不对，可以改成手动指定：
# dates <- seq(as.Date("1980-01-01"), by = "month", length.out = nlyr(bod_r))

years <- year(dates)

# =========================================================
# 5. 按站点提取 BOD
# =========================================================

pts <- vect(
  sites,
  geom = c("lon", "lat"),
  crs = "EPSG:4326"
)

if (!same.crs(pts, bod_r)) {
  pts <- project(pts, crs(bod_r))
}

bod_ext <- terra::extract(bod_r, pts, method = "simple")

bod_mat <- bod_ext[, -1, drop = FALSE]
colnames(bod_mat) <- paste0("layer_", seq_len(ncol(bod_mat)))

bod_long <- bind_cols(
  sites %>% select(site_id, lat, lon),
  as.data.frame(bod_mat)
) %>%
  pivot_longer(
    cols = starts_with("layer_"),
    names_to = "layer",
    values_to = "BOD_model"
  ) %>%
  mutate(
    layer_id = as.integer(gsub("layer_", "", layer)),
    date = dates[layer_id],
    Year = years[layer_id],
    BOD_model = as.numeric(BOD_model)
  ) %>%
  select(site_id, lat, lon, date, Year, BOD_model) %>%
  filter(!is.na(BOD_model))

# =========================================================
# 6. 计算年度平均 BOD
# =========================================================

bod_yearly <- bod_long %>%
  group_by(site_id, lat, lon, Year) %>%
  summarise(
    BOD_model_mean = mean(BOD_model, na.rm = TRUE),
    BOD_model_n = sum(!is.na(BOD_model)),
    .groups = "drop"
  ) %>%
  arrange(site_id, Year)

# =========================================================
# 7. 输出：总表 + 每个站点一个 CSV
# =========================================================

write_csv(
  bod_yearly,
  file.path(out_dir, "modelled_BOD_yearly_mean_all_sites.csv")
)

clean_name <- function(x) {
  x <- as.character(x)
  x <- gsub("[\\\\/:*?\"<>|]", "_", x)
  x <- gsub("\\s+", "_", x)
  x
}

site_list <- split(bod_yearly, bod_yearly$site_id)

for (sid in names(site_list)) {
  one_site <- site_list[[sid]] %>%
    arrange(Year)
  
  out_fp <- file.path(
    out_site_dir,
    paste0(clean_name(sid), "_modelled_BOD_yearly.csv")
  )
  
  write_csv(one_site, out_fp)
}

cat("完成！\n")
cat("总表输出：", normalizePath(file.path(out_dir, "modelled_BOD_yearly_mean_all_sites.csv")), "\n")
cat("单站点 CSV 输出文件夹：", normalizePath(out_site_dir), "\n")
cat("成功输出站点数：", length(site_list), "\n")