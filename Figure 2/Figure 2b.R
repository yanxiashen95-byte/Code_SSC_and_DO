#===========================================================================
#============================SSC和DO的关系==================================
library(tidyverse)

setwd("D:/Python/R/0. paper_plog/SSC and DO/revised/Supplementary Figure 8")

format_p <- function(p) {
  if (p < 0.001) {
    return("p < 0.001")
  } else if (p < 0.01) {
    return("p < 0.01")
  } else if (p < 0.05) {
    return("p < 0.05")
  } else {
    return(paste0("p = ", sprintf("%.3f", p)))
  }
}

# === 读取所有 CSV ===
file_list <- list.files(
  path = "D:/Python/R/0. paper_plog/SSC and DO/revised/Supplementary Figure 8/SSC-Q-DO",
  pattern = "\\.csv$",
  full.names = TRUE
)

all_trends <- data.frame()

# === 逐站处理 ===
for (file in file_list) {
  
  data <- read_csv(file, show_col_types = FALSE)
  
  if (!all(c("SSC", "DO") %in% names(data))) next
  
  data <- data %>%
    mutate(
      SSC = as.numeric(SSC),
      DO  = as.numeric(DO)
    ) %>%
    drop_na(SSC, DO)
  
  if (nrow(data) < 3) next
  
  fit <- tryCatch(lm(DO ~ log(SSC), data = data), error = function(e) NULL)
  if (is.null(fit)) next
  
  trend_data <- data.frame(
    SSC = seq(min(data$SSC), max(data$SSC), length.out = 100)
  )
  trend_data$DO <- predict(fit, newdata = trend_data)
  trend_data$file <- basename(file)
  
  all_trends <- bind_rows(all_trends, trend_data)
}

cat("读取完成：", n_distinct(all_trends$file), "个站点\n")

# === 计算 r 和 p ===
cor_res <- cor.test(all_trends$DO, log(all_trends$SSC), method = "pearson")
overall_r <- cor_res$estimate
overall_p <- cor_res$p.value

cat("r =", overall_r, "\n")
cat("p =", overall_p, "\n")

# === 绘图 ===
ggplot(all_trends, aes(x = log10(SSC), y = DO, group = file)) +
  geom_line(color = "gray70", linewidth = 1.2, alpha = 0.6) +
  geom_smooth(aes(group = 1), method = "lm", se = FALSE,
              color = "red", linewidth = 3) +
  annotate(
    "text",
    x = max(log10(all_trends$SSC)) * 0.6,
    y = max(all_trends$DO) * 0.8,
    label = paste0(
      "r = ", sprintf("%.3f", overall_r),
      "\n", format_p(overall_p)
    ),
    color = "red",
    size = 10,
    fontface = "bold"
  ) +
  labs(
    title = "SSC-DO relationship in global rivers",
    x = expression(log[10](SSC)),
    y = "DO (mg/L)"
  ) +
  theme_minimal(base_size = 26) +
  theme(
    panel.grid = element_blank(),
    panel.border = element_rect(color = "black", fill = NA, linewidth = 1),
    axis.text = element_text(size = 26, color = "black", face="bold"),
    axis.title = element_text(size = 28, color = "black",face="bold"),
    plot.title = element_text(size = 30, hjust = 0.5, face = "bold")
  )

ggsave(
  filename = "global.png",  # 输出路径
  width = 10,      # 图宽（英寸）
  height = 8,      # 图高（英寸）
  dpi = 600,       # 分辨率，600更适合投稿
  units = "in"     # 单位：英寸
)


#===================================================================================
#===================================================================================
#============================Q和DO的关系==================================

file_list <- list.files(
  path = "D:/Python/R/0. paper_plog/SSC and DO/revised/Supplementary Figure 8/SSC-Q-DO", 
  pattern = "\\.csv$", 
  full.names = TRUE
)

# 初始化结果
all_trends <- data.frame()

# === 逐站处理 ===
for (file in file_list) {
  
  data <- read_csv(file, show_col_types = FALSE)
  
  # 检查是否包含 Q 和 DO
  if (!all(c("Q", "DO") %in% names(data))) next
  
  data <- data %>%
    mutate(
      Q  = as.numeric(Q),
      DO = as.numeric(DO)
    ) %>%
    drop_na(Q, DO)
  
  # 数据不足跳过
  if (nrow(data) < 3) next
  
  # 拟合 DO ~ log(Q)
  fit <- tryCatch(lm(DO ~ log(Q), data = data), error = function(e) NULL)
  if (is.null(fit)) next
  
  # 拟合线
  trend_data <- data.frame(
    Q = seq(min(data$Q), max(data$Q), length.out = 100)
  )
  trend_data$DO   = predict(fit, newdata = trend_data)
  trend_data$file = basename(file)
  
  all_trends <- bind_rows(all_trends, trend_data)
}

cat("读取完成：", n_distinct(all_trends$file), "个站点\n")

# === 计算 r 和 p ===
cor_res <- cor.test(all_trends$DO, log(all_trends$Q), method = "pearson")
overall_r <- cor_res$estimate
overall_p <- cor_res$p.value

cat("r =", overall_r, "\n")
cat("p =", overall_p, "\n")

# === p 格式化函数（如果你之前没定义） ===
format_p <- function(p){
  if (p < 0.001) return("p < 0.001")
  if (p < 0.01)  return("p < 0.01")
  if (p < 0.05)  return("p < 0.05")
  return(paste0("p = ", sprintf("%.3f", p)))
}

# === 绘图: Q–DO ===
ggplot(all_trends, aes(x = log10(Q), y = DO, group = file)) +
  geom_line(color = "gray70", linewidth = 1.2, alpha = 0.6) +
  geom_smooth(aes(group = 1), method = "lm", se = FALSE,
              color = "red", linewidth = 3) +
  annotate(
    "text",
    x = max(log10(all_trends$Q)) * 0.6,
    y = max(all_trends$DO) * 0.8,
    label = paste0(
      "r = ", sprintf("%.3f", overall_r),
      "\n", format_p(overall_p)
    ),
    color = "red",
    size = 10,
    fontface = "bold"
  ) +
  labs(
    title = "",
    x = expression(log[10](Q)),
    y = "DO (mg/L)"
  ) +
  theme_minimal(base_size = 26) +
  theme(
    panel.grid = element_blank(),
    panel.border = element_rect(color = "black", fill = NA, linewidth = 1),
    axis.text = element_text(size = 26, color = "black"),
    axis.title = element_text(size = 28, color = "black"),
    plot.title = element_text(size = 30, hjust = 0.5, face = "bold")
  )
# === 4️⃣ 导出图片 ===
ggsave(
  filename = "Global_DO_Q_relationship.png",
  plot = p,
  width = 10,
  height = 8,
  dpi = 600,
  units = "in"
)

#==========================================================================
#==============================WT and DO===================================
file_list <- list.files(
  path = "SSC-Q-DO", 
  pattern = "\\.csv$", 
  full.names = TRUE
)

# 初始化结果
all_trends <- data.frame()

# === 2️⃣ 逐站点拟合 DO ~ WT ===
for (file in file_list) {
  data <- read_csv(file, show_col_types = FALSE)
  
  # 检查必要列
  if (!all(c("WT", "DO") %in% names(data))) {
    cat("⚠️ 缺少列，跳过:", basename(file), "\n")
    next
  }
  
  # 清理数据
  data <- data %>%
    mutate(
      WT = as.numeric(WT),
      DO = as.numeric(DO)
    ) %>%
    drop_na(WT, DO)
  
  # 数据太少跳过
  if (nrow(data) < 3) {
    cat("⚠️ 数据不足，跳过:", basename(file), "\n")
    next
  }
  
  # 拟合 DO ~ WT
  fit <- tryCatch(lm(DO ~ WT, data = data), error = function(e) NULL)
  if (is.null(fit)) next
  
  # 生成拟合线数据
  trend_data <- data.frame(
    WT = seq(min(data$WT), max(data$WT), length.out = 100)
  )
  trend_data$DO <- predict(fit, newdata = trend_data)
  trend_data$file <- basename(file)
  
  all_trends <- bind_rows(all_trends, trend_data)
}

cat("✅ 成功生成", n_distinct(all_trends$file), "个站点的拟合线。\n")

# === 3️⃣ 计算总体 Pearson 相关系数 ===
overall_r <- cor(all_trends$DO, all_trends$WT, method = "pearson", use = "complete.obs")
cat("📊 Overall r =", round(overall_r, 3), "\n")

# === 4️⃣ 绘图 ===
p <- ggplot(all_trends, aes(x = WT, y = DO, group = file)) +
  geom_line(color = "gray70", linewidth = 1.2, alpha = 0.6) +         # 每个站点的灰线
  geom_smooth(aes(group = 1), method = "lm", se = FALSE,              # 总体趋势线
              color = "red", linewidth = 3) +
  annotate(
    "text",
    x = max(all_trends$WT) * 0.7,
    y = max(all_trends$DO) * 0.9,
    label = paste0("r = ", sprintf("%.3f", overall_r)),
    color = "red",
    size = 10,
    fontface = "bold"
  ) +
  labs(
    title = "Global Rivers",
    x = expression("WT (" * degree * "C)"),
    y = "DO (mg/L)"
  ) +
  theme_minimal(base_size = 26) +
  theme(
    panel.grid = element_blank(),
    panel.border = element_rect(color = "black", fill = NA, linewidth = 1),
    axis.text = element_text(size = 26, color = "black"),
    axis.title = element_text(size = 28, color = "black"),
    plot.title = element_text(size = 30, hjust = 0.5, face = "bold")
  ) +
  scale_x_continuous(
    #limits = c(0, 35),           # 限制范围 0–35°C
    breaks = seq(0, 35, 5),      # 每隔 5°C 一个刻度
    expand = c(0, 0)
  ) +
  scale_y_continuous(
    #limits = c(0, 14),           # 限制范围 0–14 mg/L
    breaks = seq(0, 14, 3),      # 每隔 2 mg/L 一个刻度
    expand = c(0, 0)
  )

print(p)

# === 4️⃣ 导出图片 ===
ggsave(
  filename = "Global_DO_WT_relationship.png",
  plot = p,
  width = 10,
  height = 8,
  dpi = 600,
  units = "in"
)

#==========================================================================
#==============================solar and DO===================================

file_list <- list.files(
  path = "SSC-Q-DO", 
  pattern = "\\.csv$", 
  full.names = TRUE
)

# 初始化结果
all_trends <- data.frame()

# === 1️⃣ 逐站点拟合 DO ~ solar ===
for (file in file_list) {
  data <- read_csv(file, show_col_types = FALSE)
  
  # 检查必要列
  if (!all(c("solar", "DO") %in% names(data))) {
    cat("⚠️ 缺少列，跳过:", basename(file), "\n")
    next
  }
  
  # 清理数据
  data <- data %>%
    mutate(
      solar = as.numeric(solar),
      DO = as.numeric(DO)
    ) %>%
    drop_na(solar, DO)
  
  # 数据太少跳过
  if (nrow(data) < 3) {
    cat("⚠️ 数据不足，跳过:", basename(file), "\n")
    next
  }
  
  # 拟合 DO ~ solar
  fit <- tryCatch(lm(DO ~ solar, data = data), error = function(e) NULL)
  if (is.null(fit)) next
  
  # 生成拟合线数据
  trend_data <- data.frame(
    solar = seq(min(data$solar), max(data$solar), length.out = 100)
  )
  trend_data$DO <- predict(fit, newdata = trend_data)
  trend_data$file <- basename(file)
  
  all_trends <- bind_rows(all_trends, trend_data)
}

cat("✅ 成功生成", n_distinct(all_trends$file), "个站点的拟合线。\n")

# === 2️⃣ 计算总体 Pearson 相关系数 ===
overall_r <- cor(all_trends$DO, all_trends$solar, method = "pearson", use = "complete.obs")
cat("📊 Overall r =", round(overall_r, 3), "\n")

# === 3️⃣ 绘图 ===
p <- ggplot(all_trends, aes(x = solar, y = DO, group = file)) +
  geom_line(color = "gray70", linewidth = 1.2, alpha = 0.6) +          # 每个站点的灰线
  geom_smooth(aes(group = 1), method = "lm", se = FALSE,               # 总体趋势线
              color = "red", linewidth = 3) +
  annotate(
    "text",
    x = max(all_trends$solar, na.rm = TRUE) * 0.7,
    y = max(all_trends$DO, na.rm = TRUE) * 0.9,
    label = paste0("r = ", sprintf("%.3f", overall_r)),
    color = "red",
    size = 10,
    fontface = "bold"
  ) +
  labs(
    title = "Global Rivers",
    x = expression("Solar radiation (W·m"^{-2}*")"),
    y = "DO (mg/L)"
  ) +
  theme_minimal(base_size = 26) +
  theme(
    panel.grid = element_blank(),
    panel.border = element_rect(color = "black", fill = NA, linewidth = 1),
    axis.text = element_text(size = 26, color = "black"),
    axis.title = element_text(size = 28, color = "black"),
    plot.title = element_text(size = 30, hjust = 0.5, face = "bold")
  ) +
  scale_x_continuous(
    expand = c(0, 0),
    breaks = pretty(all_trends$solar, n = 6)  # 自动生成适合的刻度
  ) +
  scale_y_continuous(
    expand = c(0, 0),
    breaks = seq(0, 14, 2)                   # 适合DO范围的刻度
  )

print(p)

# === 4️⃣ 导出图片 ===
ggsave(
  filename = "Global_DO_solar_relationship.png",
  plot = p,
  width = 10,
  height = 8,
  dpi = 600,
  units = "in"
)