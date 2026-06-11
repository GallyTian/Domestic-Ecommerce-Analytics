#' Platform & Category Comparative Analysis
#'
#' Functions for platform benchmarking, category breakdown,
#' and multi-dimensional cross-tabulations.

# ── Platform ───────────────────────────────────────────────────────────────────

#' Platform comparison: transactions, revenue, avg order value
#' @param df Data from load_ecom_data()
#' @return ggplot object (3-panel)
#' @export
plot_platform_compare <- function(df) {
  p1 <- df %>%
    count(Platform) %>%
    ggplot(aes(x = Platform, y = n, fill = Platform)) +
    geom_bar(stat = "identity", alpha = 0.88, width = 0.65) +
    geom_text(aes(label = n), vjust = -0.5, size = 3.8, fontface = "bold") +
    scale_fill_manual(values = pal_ecom) +
    labs(title = "各平台交易量", x = "", y = "订单数") +
    theme(legend.position = "none", axis.text.x = element_text(angle = 30, hjust = 1))

  p2 <- df %>%
    group_by(Platform) %>%
    summarise(Revenue = sum(TotalAmount) / 10000, .groups = "drop") %>%
    ggplot(aes(x = Platform, y = Revenue, fill = Platform)) +
    geom_bar(stat = "identity", alpha = 0.88, width = 0.65) +
    geom_text(aes(label = paste0(round(Revenue, 1), "万")),
              vjust = -0.5, size = 3.8, fontface = "bold") +
    scale_fill_manual(values = pal_ecom) +
    labs(title = "各平台交易额 (万元)", x = "", y = "交易额 (万元)") +
    theme(legend.position = "none", axis.text.x = element_text(angle = 30, hjust = 1))

  p3 <- df %>%
    group_by(Platform) %>%
    summarise(AOV = mean(TotalAmount), .groups = "drop") %>%
    ggplot(aes(x = Platform, y = AOV, fill = Platform)) +
    geom_bar(stat = "identity", alpha = 0.88, width = 0.65) +
    geom_text(aes(label = paste0("¥", round(AOV, 0))),
              vjust = -0.5, size = 3.5, fontface = "bold") +
    scale_fill_manual(values = pal_ecom) +
    labs(title = "各平台客单价 (元)", x = "", y = "客单价 (元)") +
    theme(legend.position = "none", axis.text.x = element_text(angle = 30, hjust = 1))

  cowplot::plot_grid(p1, p2, p3, ncol = 1)
}

# ── Category ───────────────────────────────────────────────────────────────────

#' Category revenue ranking
#' @param df Data from load_ecom_data()
#' @return ggplot object
#' @export
plot_category_revenue <- function(df) {
  df %>%
    group_by(Category) %>%
    summarise(
      Revenue = sum(TotalAmount) / 10000,
      Orders  = n(),
      .groups = "drop"
    ) %>%
    ggplot(aes(x = reorder(Category, Revenue), y = Revenue)) +
    geom_bar(stat = "identity", fill = pal_ecom[1], alpha = 0.88, width = 0.68) +
    geom_text(aes(label = paste0(round(Revenue, 1), "万 (", Orders, "单)")),
              hjust = -0.04, size = 3.8, color = "#2c3e50") +
    coord_flip() +
    labs(title = "品类交易额排名", x = "", y = "交易额 (万元)") +
    scale_y_continuous(expand = expansion(mult = c(0, 0.15)))
}

# ── Platform × Category ────────────────────────────────────────────────────────

#' Platform × Category heatmap (revenue share per platform)
#' @param df Data from load_ecom_data()
#' @return ggplot object
#' @export
plot_platform_category <- function(df) {
  df %>%
    group_by(Platform, Category) %>%
    summarise(Revenue = sum(TotalAmount), .groups = "drop") %>%
    group_by(Platform) %>%
    mutate(Pct = Revenue / sum(Revenue) * 100) %>%
    ungroup() %>%
    ggplot(aes(x = Platform, y = Category, fill = Pct)) +
    geom_tile(color = "white", linewidth = 1.1) +
    geom_text(aes(label = paste0(round(Pct, 1), "%")), size = 3.3) +
    scale_fill_gradient(low = "#fff5f0", high = pal_ecom[1]) +
    labs(title = "平台 × 品类收入占比", x = "", y = "", fill = "占比 %") +
    theme(axis.text.x = element_text(angle = 30, hjust = 1))
}

# ── Average Price by Category ──────────────────────────────────────────────────

#' Category price range (boxplot)
#' @param df Data from load_ecom_data()
#' @return ggplot object
#' @export
plot_category_price <- function(df) {
  ggplot(df, aes(x = Category, y = UnitPrice, fill = Category)) +
    geom_boxplot(alpha = 0.75, outlier.color = pal_ecom[6], outlier.size = 1.5) +
    scale_fill_manual(values = pal_ecom) +
    scale_y_log10(labels = scales::comma) +
    labs(title = "品类单价分布 (对数刻度)", x = "", y = "单价 (元, log10)") +
    theme(legend.position = "none",
          axis.text.x = element_text(angle = 30, hjust = 1))
}
