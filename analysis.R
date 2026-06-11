#!/usr/bin/env Rscript
# ============================================================================
# 2024 国内电商用户行为分析 — 全流程脚本
# ============================================================================
# 运行: Rscript analysis.R
# 输出: output/figures/ (10 张图) + output/tables/ (6 份表)
# ============================================================================

cat("\n===== 2024 国内电商用户行为分析 =====\n")
start_time <- Sys.time()

proj_root <- getwd()
fig_dir   <- file.path(proj_root, "output", "figures")
tbl_dir   <- file.path(proj_root, "output", "tables")
dir.create(fig_dir, showWarnings = FALSE, recursive = TRUE)
dir.create(tbl_dir, showWarnings = FALSE, recursive = TRUE)

# ── 1. 加载包 ──────────────────────────────────────────────────────────────────
cat("\n[1/6] 加载包...\n")
suppressPackageStartupMessages({
  library(tidyverse); library(ggplot2); library(dplyr); library(tidyr)
  library(stringr); library(cowplot); library(gridExtra)
  library(knitr); library(kableExtra); library(scales); library(MASS)
})
lapply(list.files("src/R", full.names = TRUE, pattern = "\\.R$"), source)
use_ecom_theme(12)
cat("   完成\n")

# ── 2. 加载数据 ────────────────────────────────────────────────────────────────
cat("\n[2/6] 加载数据...\n")
df <- load_ecom_data("data/raw/ecommerce_2024_raw.csv")
cat(sprintf("   交易: %d | 用户: %d | 平台: %d | 品类: %d | 城市: %d\n",
    nrow(df), n_distinct(df$UserID), n_distinct(df$Platform),
    n_distinct(df$Category), n_distinct(df$City)))

# ── 3. 数据概览 ────────────────────────────────────────────────────────────────
cat("\n[3/6] 数据概览...\n")
write.csv(build_summary(df), file.path(tbl_dir, "00_summary.csv"), row.names = FALSE)
cat("   → 00_summary.csv\n")

# ── 4. 用户画像 ────────────────────────────────────────────────────────────────
cat("\n[4/6] 用户画像分析...\n")
p <- plot_gender_dist(df)
save_ecom_fig(p, "01_gender_dist.png", 8, 5); cat("   → 01_gender_dist.png\n")
p <- plot_age_dist(df)
save_ecom_fig(p, "02_age_dist.png", 10, 5); cat("   → 02_age_dist.png\n")
p <- plot_top_cities(df)
save_ecom_fig(p, "03_top_cities.png", 10, 6); cat("   → 03_top_cities.png\n")
p <- plot_category_gender(df)
save_ecom_fig(p, "04_category_gender.png", 9, 5.5); cat("   → 04_category_gender.png\n")

# ── 5. 平台 + 品类分析 ─────────────────────────────────────────────────────────
cat("\n[5/6] 平台与品类分析...\n")
p <- plot_platform_compare(df)
save_ecom_fig(p, "05_platform_compare.png", 11, 10); cat("   → 05_platform_compare.png\n")
p <- plot_platform_category(df)
save_ecom_fig(p, "06_platform_category.png", 11, 5.5); cat("   → 06_platform_category.png\n")
p <- plot_category_revenue(df)
save_ecom_fig(p, "07_category_revenue.png", 10, 5.5); cat("   → 07_category_revenue.png\n")
p <- plot_category_price(df)
save_ecom_fig(p, "08_category_price.png", 11, 5.5); cat("   → 08_category_price.png\n")

# ── 6. 统计建模 ────────────────────────────────────────────────────────────────
cat("\n[6/6] 统计建模...\n")

model_data <- df %>%
  mutate(
    IsHighSpend = ifelse(TotalAmount > median(TotalAmount), 1, 0),
    Gender_M    = ifelse(Gender == "男", 1, 0),
    IsWeekend   = ifelse(DayOfWeek %in% c("Saturday", "Sunday"), 1, 0),
    平台_京东   = ifelse(Platform == "京东", 1, 0),
    平台_天猫   = ifelse(Platform == "天猫", 1, 0),
    品类_电子   = ifelse(Category == "电子产品", 1, 0),
    品类_美妆   = ifelse(Category == "美妆", 1, 0)
  )

baseline <- glm(IsHighSpend ~ Gender_M + Age + Hour + IsWeekend + Quantity +
                平台_京东 + 平台_天猫 + 品类_电子 + 品类_美妆,
                data = model_data, family = binomial(link = "logit"))
optimal <- MASS::stepAIC(baseline, direction = "both", trace = FALSE)

coef_df <- tibble(
  Variable = names(coef(optimal)),
  OR = exp(coef(optimal)),
  CI_Lo = exp(confint.default(optimal)[,1]),
  CI_Hi = exp(confint.default(optimal)[,2]),
  P = summary(optimal)$coefficients[,4]
) %>% filter(Variable != "(Intercept)") %>%
  mutate(Sig = case_when(P<0.001~"***", P<0.01~"**", P<0.05~"*", TRUE~""))

write.csv(coef_df, file.path(tbl_dir, "09_model_coefficients.csv"), row.names = FALSE)
cat("   → 09_model_coefficients.csv\n")
cat(sprintf("   准确率: %.1f%% | AIC: %.1f\n",
     round(mean((predict(optimal, type="response")>0.5) == model_data$IsHighSpend)*100, 1),
     AIC(optimal)))

# 预测概率密度图
model_data$Prob <- predict(optimal, type = "response")
p <- ggplot(model_data, aes(x = Prob, fill = factor(IsHighSpend))) +
  geom_density(alpha = 0.65, adjust = 1.2) +
  scale_fill_manual(values = c("0" = "#DCD3FF", "1" = "#FF6A00"),
                    labels = c("低消费", "高消费")) +
  geom_vline(xintercept = 0.5, linetype = "dashed", color = "grey50", linewidth = 1.3) +
  labs(title = "高消费预测概率分布", x = "P(高消费)", y = "密度", fill = "实际类型")
save_ecom_fig(p, "10_model_performance.png", 10, 5); cat("   → 10_model_performance.png\n")

# 导出汇总表
write.csv(build_platform_summary(df), file.path(tbl_dir, "11_platform_summary.csv"), row.names = FALSE)
write.csv(build_category_summary(df), file.path(tbl_dir, "12_category_summary.csv"), row.names = FALSE)
cat("   → 11_platform_summary.csv\n")
cat("   → 12_category_summary.csv\n")

# ── 完成 ───────────────────────────────────────────────────────────────────────
elapsed <- difftime(Sys.time(), start_time, units = "secs")
cat(sprintf("\n===== 分析完成 (%.1f 秒) =====\n", as.numeric(elapsed)))
cat(sprintf("图表: %s\n", fig_dir))
cat(sprintf("表格: %s\n", tbl_dir))
