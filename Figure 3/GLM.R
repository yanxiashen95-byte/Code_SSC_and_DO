#==================== 处理单个站点 ===============================
#==================== 处理单个站点 ===============================
rm(list = ls())
gc()

suppressPackageStartupMessages({
  library(dplyr)
})

# =========================================================
# 1. 参数设置
# =========================================================

in_file  <- "luoshan.csv"
out_file <- "luoshan-contrib.csv"

year_col <- "Year"
resp_col <- "DO"
vars <- c("SSC", "Q", "WT", "solar")

min_years <- 10

# =========================================================
# 2. 读取数据
# =========================================================

df <- read.csv(in_file, check.names = FALSE, stringsAsFactors = FALSE)

names(df) <- trimws(names(df))
names(df) <- gsub("\ufeff", "", names(df))

# 兼容 Solar / solar
if ("Solar" %in% names(df) && !("solar" %in% names(df))) {
  names(df)[names(df) == "Solar"] <- "solar"
}

need <- c(year_col, resp_col, vars)
miss <- setdiff(need, names(df))

if (length(miss) > 0) {
  stop("缺少列：", paste(miss, collapse = ", "))
}

df <- df[, need]

df <- df %>%
  mutate(across(everything(), ~ as.numeric(as.character(.x)))) %>%
  na.omit()

if (nrow(df) < min_years) {
  stop("年份太少：", nrow(df), "，建议至少 >= ", min_years, " 年。")
}

# =========================================================
# 3. Pearson 相关
# =========================================================

cor_list <- lapply(vars, function(var) {
  ct <- tryCatch(
    cor.test(df[[resp_col]], df[[var]], method = "pearson"),
    error = function(e) NULL
  )
  
  if (is.null(ct)) {
    return(data.frame(variable = var, r = NA_real_, r_p = NA_real_))
  }
  
  data.frame(
    variable = var,
    r = unname(ct$estimate),
    r_p = ct$p.value
  )
})

cor_res <- do.call(rbind, cor_list)

# =========================================================
# 4. 多元线性模型 + 贡献率
# =========================================================

fit <- lm(DO ~ SSC + Q + WT + solar, data = df)

aov_tab <- anova(fit)

pred_rows <- match(vars, rownames(aov_tab))

glm_res <- data.frame(
  variable = rownames(aov_tab)[pred_rows],
  MeanSq = aov_tab$`Mean Sq`[pred_rows],
  f_p = aov_tab$`Pr(>F)`[pred_rows]
)

resid_ms <- aov_tab$`Mean Sq`[nrow(aov_tab)]

total_ms_pred <- sum(glm_res$MeanSq, na.rm = TRUE)
total_ms_all  <- total_ms_pred + resid_ms

glm_res$contrib_pct_pred <- if (
  is.finite(total_ms_pred) && total_ms_pred > 0
) {
  100 * glm_res$MeanSq / total_ms_pred
} else {
  NA_real_
}

glm_res$contrib_pct_with_resid <- if (
  is.finite(total_ms_all) && total_ms_all > 0
) {
  100 * glm_res$MeanSq / total_ms_all
} else {
  NA_real_
}

resid_row <- data.frame(
  variable = "Residuals",
  MeanSq = resid_ms,
  f_p = NA_real_,
  contrib_pct_pred = NA_real_,
  contrib_pct_with_resid = if (
    is.finite(total_ms_all) && total_ms_all > 0
  ) {
    100 * resid_ms / total_ms_all
  } else {
    NA_real_
  }
)

glm_res_full <- rbind(glm_res, resid_row)

# =========================================================
# 5. 合并输出
# =========================================================

result <- merge(cor_res, glm_res_full, by = "variable", all.y = TRUE)

result$variable <- factor(
  result$variable,
  levels = c("SSC", "Q", "WT", "solar", "Residuals")
)

result <- result[order(result$variable), ]
result$variable <- as.character(result$variable)

result$n_years <- nrow(df)

result$sum_pred_pct <- sum(
  result$contrib_pct_pred[result$variable != "Residuals"],
  na.rm = TRUE
)

result$sum_with_resid <- sum(
  result$contrib_pct_with_resid,
  na.rm = TRUE
)

print(result)

write.csv(result, out_file, row.names = FALSE)

cat("完成！结果保存为：", normalizePath(out_file), "\n")


#==================== 处理多个站点 ===============================
#==================== 处理多个站点 ===============================
rm(list = ls())
gc()

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
})

# =========================================================
# 1. 路径与参数
# =========================================================

dir_path <- "D:/Python/R/0. paper_plog/SSC and DO/贡献率计算/GLM方法计算SSC对DO的影响/global/DO-SSC-Q-WT-Solar"

output_dir <- file.path(dir_path, "contrib_results_VIFlt5")
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

year_col <- "Year"
resp_col <- "DO"
vars <- c("SSC", "Q", "WT", "solar")

min_years <- 8
vif_cut <- 5

# =========================================================
# 2. 工具函数
# =========================================================

calc_vif <- function(df, vars) {
  
  out <- lapply(vars, function(v) {
    
    others <- setdiff(vars, v)
    
    if (length(unique(df[[v]][!is.na(df[[v]])])) < 2) {
      return(data.frame(variable = v, VIF = NA_real_))
    }
    
    fml <- as.formula(paste(v, "~", paste(others, collapse = " + ")))
    
    fit_vif <- tryCatch(
      lm(fml, data = df),
      error = function(e) NULL
    )
    
    if (is.null(fit_vif)) {
      return(data.frame(variable = v, VIF = NA_real_))
    }
    
    r2 <- tryCatch(summary(fit_vif)$r.squared, error = function(e) NA_real_)
    
    vif <- ifelse(
      is.na(r2),
      NA_real_,
      ifelse(r2 >= 1, Inf, 1 / (1 - r2))
    )
    
    data.frame(variable = v, VIF = vif)
  })
  
  do.call(rbind, out)
}

safe_max <- function(x) {
  if (all(is.na(x))) return(NA_real_)
  max(x, na.rm = TRUE)
}

safe_mean <- function(x) {
  if (all(is.na(x))) return(NA_real_)
  mean(x, na.rm = TRUE)
}

# =========================================================
# 3. 单文件处理函数
# =========================================================

process_one_file <- function(fp) {
  
  message("处理：", basename(fp))
  
  df_raw <- tryCatch(
    read.csv(fp, check.names = FALSE, stringsAsFactors = FALSE),
    error = function(e) NULL
  )
  
  if (is.null(df_raw)) {
    return(list(result = NULL, vif = NULL, skip = data.frame(
      file = basename(fp),
      site_id = NA_character_,
      lat = NA_real_,
      lon = NA_real_,
      n_years = NA_integer_,
      reason = "read_failed"
    )))
  }
  
  names(df_raw) <- trimws(names(df_raw))
  names(df_raw) <- gsub("\ufeff", "", names(df_raw))
  
  # 兼容 Solar / solar
  if ("Solar" %in% names(df_raw) && !("solar" %in% names(df_raw))) {
    names(df_raw)[names(df_raw) == "Solar"] <- "solar"
  }
  
  need <- c(year_col, resp_col, vars)
  miss <- setdiff(need, names(df_raw))
  
  site_id <- if ("site_id" %in% names(df_raw)) {
    as.character(na.omit(unique(df_raw$site_id))[1])
  } else {
    tools::file_path_sans_ext(basename(fp))
  }
  
  lat <- if ("lat" %in% names(df_raw)) {
    as.numeric(na.omit(unique(df_raw$lat))[1])
  } else {
    NA_real_
  }
  
  lon <- if ("lon" %in% names(df_raw)) {
    as.numeric(na.omit(unique(df_raw$lon))[1])
  } else {
    NA_real_
  }
  
  if (length(miss) > 0) {
    return(list(result = NULL, vif = NULL, skip = data.frame(
      file = basename(fp),
      site_id = site_id,
      lat = lat,
      lon = lon,
      n_years = NA_integer_,
      reason = paste0("missing_cols: ", paste(miss, collapse = ","))
    )))
  }
  
  df <- df_raw[, need]
  
  df <- df %>%
    mutate(across(everything(), ~ as.numeric(as.character(.x)))) %>%
    na.omit()
  
  n_years <- nrow(df)
  
  if (n_years < min_years) {
    return(list(result = NULL, vif = NULL, skip = data.frame(
      file = basename(fp),
      site_id = site_id,
      lat = lat,
      lon = lon,
      n_years = n_years,
      reason = paste0("n_years_less_than_", min_years)
    )))
  }
  
  # 检查变量是否有变化
  n_unique <- sapply(df[, c(resp_col, vars)], function(x) {
    length(unique(x[!is.na(x)]))
  })
  
  if (any(n_unique < 2)) {
    return(list(result = NULL, vif = NULL, skip = data.frame(
      file = basename(fp),
      site_id = site_id,
      lat = lat,
      lon = lon,
      n_years = n_years,
      reason = paste0("constant_variable: ", paste(names(n_unique)[n_unique < 2], collapse = ","))
    )))
  }
  
  # =====================================================
  # VIF 筛选
  # =====================================================
  
  vif_res <- calc_vif(df, vars)
  
  max_vif <- safe_max(vif_res$VIF)
  mean_vif <- safe_mean(vif_res$VIF)
  
  vif_site <- data.frame(
    file = basename(fp),
    site_id = site_id,
    lat = lat,
    lon = lon,
    n_years = n_years,
    max_VIF = max_vif,
    mean_VIF = mean_vif,
    any_VIF_ge_3 = any(vif_res$VIF >= 3, na.rm = TRUE),
    any_VIF_ge_5 = any(vif_res$VIF >= 5, na.rm = TRUE)
  )
  
  if (is.na(max_vif) || max_vif >= vif_cut) {
    return(list(result = NULL, vif = vif_site, skip = data.frame(
      file = basename(fp),
      site_id = site_id,
      lat = lat,
      lon = lon,
      n_years = n_years,
      reason = paste0("max_VIF_ge_", vif_cut),
      max_VIF = max_vif
    )))
  }
  
  # =====================================================
  # Pearson 相关
  # =====================================================
  
  cor_list <- lapply(vars, function(var) {
    ct <- tryCatch(
      cor.test(df[[resp_col]], df[[var]], method = "pearson"),
      error = function(e) NULL
    )
    
    if (is.null(ct)) {
      return(data.frame(variable = var, r = NA_real_, r_p = NA_real_))
    }
    
    data.frame(
      variable = var,
      r = unname(ct$estimate),
      r_p = ct$p.value
    )
  })
  
  cor_res <- do.call(rbind, cor_list)
  
  # =====================================================
  # 多元线性模型 + 贡献率
  # =====================================================
  
  fit <- lm(DO ~ SSC + Q + WT + solar, data = df)
  aov_tab <- anova(fit)
  
  pred_rows <- match(vars, rownames(aov_tab))
  
  glm_res <- data.frame(
    variable = rownames(aov_tab)[pred_rows],
    MeanSq = aov_tab$`Mean Sq`[pred_rows],
    f_p = aov_tab$`Pr(>F)`[pred_rows]
  )
  
  resid_ms <- aov_tab$`Mean Sq`[nrow(aov_tab)]
  
  total_ms_pred <- sum(glm_res$MeanSq, na.rm = TRUE)
  total_ms_all  <- total_ms_pred + resid_ms
  
  glm_res$contrib_pct_pred <- if (
    is.finite(total_ms_pred) && total_ms_pred > 0
  ) {
    100 * glm_res$MeanSq / total_ms_pred
  } else {
    NA_real_
  }
  
  glm_res$contrib_pct_with_resid <- if (
    is.finite(total_ms_all) && total_ms_all > 0
  ) {
    100 * glm_res$MeanSq / total_ms_all
  } else {
    NA_real_
  }
  
  resid_row <- data.frame(
    variable = "Residuals",
    MeanSq = resid_ms,
    f_p = NA_real_,
    contrib_pct_pred = NA_real_,
    contrib_pct_with_resid = if (
      is.finite(total_ms_all) && total_ms_all > 0
    ) {
      100 * resid_ms / total_ms_all
    } else {
      NA_real_
    }
  )
  
  glm_res_full <- rbind(glm_res, resid_row)
  
  result <- merge(cor_res, glm_res_full, by = "variable", all.y = TRUE)
  
  result <- merge(
    result,
    vif_res,
    by = "variable",
    all.x = TRUE
  )
  
  result$variable <- factor(
    result$variable,
    levels = c("SSC", "Q", "WT", "solar", "Residuals")
  )
  
  result <- result[order(result$variable), ]
  result$variable <- as.character(result$variable)
  
  result$file <- basename(fp)
  result$site_id <- site_id
  result$lat <- lat
  result$lon <- lon
  result$n_years <- n_years
  result$max_VIF <- max_vif
  result$mean_VIF <- mean_vif
  
  result$sum_pred_pct <- sum(
    result$contrib_pct_pred[result$variable != "Residuals"],
    na.rm = TRUE
  )
  
  result$sum_with_resid <- sum(
    result$contrib_pct_with_resid,
    na.rm = TRUE
  )
  
  result <- result %>%
    select(
      file, site_id, lat, lon, n_years,
      variable, r, r_p,
      VIF, max_VIF, mean_VIF,
      MeanSq, f_p,
      contrib_pct_pred, contrib_pct_with_resid,
      sum_pred_pct, sum_with_resid
    )
  
  out_fp <- file.path(
    output_dir,
    paste0(tools::file_path_sans_ext(basename(fp)), "_contrib_VIFlt5.csv")
  )
  
  write.csv(result, out_fp, row.names = FALSE)
  
  message("  写出：", basename(out_fp))
  
  list(result = result, vif = vif_site, skip = NULL)
}

# =========================================================
# 4. 批量运行
# =========================================================

files <- list.files(
  dir_path,
  pattern = "\\.csv$",
  full.names = TRUE,
  ignore.case = TRUE
)

files <- files[
  !grepl("contrib|summary|VIF|GLM|dominant", basename(files), ignore.case = TRUE)
]

cat("共找到 CSV 文件：", length(files), "\n")

res_list <- lapply(files, process_one_file)

result_list <- lapply(res_list, `[[`, "result")
result_list <- result_list[!sapply(result_list, is.null)]

vif_list <- lapply(res_list, `[[`, "vif")
vif_list <- vif_list[!sapply(vif_list, is.null)]

skip_list <- lapply(res_list, `[[`, "skip")
skip_list <- skip_list[!sapply(skip_list, is.null)]

# =========================================================
# 5. 汇总输出
# =========================================================

if (length(result_list) > 0) {
  
  all_df <- do.call(rbind, result_list)
  
  write.csv(
    all_df,
    file.path(output_dir, "_ALL_contrib_summary_VIFlt5.csv"),
    row.names = FALSE
  )
  
  contrib_wide <- all_df %>%
    filter(variable != "Residuals") %>%
    select(file, site_id, variable, contrib_pct_with_resid) %>%
    pivot_wider(
      names_from = variable,
      values_from = contrib_pct_with_resid
    )
  
  write.csv(
    contrib_wide,
    file.path(output_dir, "_ALL_contrib_wide_for_plot_VIFlt5.csv"),
    row.names = FALSE
  )
}

if (length(vif_list) > 0) {
  vif_df <- do.call(rbind, vif_list)
  write.csv(
    vif_df,
    file.path(output_dir, "_ALL_VIF_summary.csv"),
    row.names = FALSE
  )
}

if (length(skip_list) > 0) {
  skip_df <- bind_rows(skip_list)
  write.csv(
    skip_df,
    file.path(output_dir, "_skipped_sites_summary.csv"),
    row.names = FALSE
  )
}

cat("\n完成！\n")
cat("通过 VIF 筛选并成功处理站点数：", length(result_list), "\n")
cat("VIF/其他原因跳过站点数：", length(skip_list), "\n")
cat("结果文件夹：", normalizePath(output_dir), "\n")