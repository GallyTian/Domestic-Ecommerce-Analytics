#' Demographic Analysis — User Profiling
#'
#' Functions for analysing gender, age, city distributions and
#' their cross-tabulations with platform and category.

# ── Gender ─────────────────────────────────────────────────────────────────────

#' Gender distribution bar chart
#' @param df Data from load_ecom_data()
#' @return ggplot object
#' @export
plot_gender_dist <- function(df) {
  df %>%
    count(Gender) %>%
    mutate(Pct = n / sum(n) * 100) %>%
    ggplot(aes(x = Gender, y = n, fill = Gender)) +
    geom_bar(stat = "identity", alpha = 0.88, width = 0.55) +
    geom_text(aes(label = paste0(n, " (", round(Pct, 1), "%)")),
              vjust = -0.5, size = 4.5, fontface = "bold") +
    scale_fill_manual(values = c("#4169E1", "#FF69B4")) +
    labs(title = "性别分布", x = "", y = "订单数") +
    theme(legend.position = "none")
}

# ── Age ────────────────────────────────────────────────────────────────────────

#' Age distribution histogram
#' @param df Data from load_ecom_data()
#' @return ggplot object
#' @export
plot_age_dist <- function(df) {
  ggplot(df, aes(x = Age)) +
    geom_histogram(binwidth = 5, fill = pal_ecom[1], alpha = 0.80,
                   color = "white", linewidth = 0.2) +
    geom_vline(xintercept = median(df$Age), color = pal_ecom[2],
               linetype = "dashed", linewidth = 1.2) +
    annotate("text", x = median(df$Age) + 5, y = 10,
             label = paste0("中位数 = ", median(df$Age), "岁"),
             color = pal_ecom[2], size = 4, fontface = "bold") +
    labs(title = "年龄分布", x = "年龄", y = "人数")
}

# ── City ───────────────────────────────────────────────────────────────────────

#' Top N cities by transaction volume
#' @param df Data from load_ecom_data()
#' @param n Number of cities to show (default: 12)
#' @return ggplot object
#' @export
plot_top_cities <- function(df, n = 12) {
  df %>%
    count(City, sort = TRUE) %>%
    head(n) %>%
    ggplot(aes(x = reorder(City, n), y = n)) +
    geom_bar(stat = "identity", fill = pal_ecom[1], alpha = 0.88, width = 0.72) +
    geom_text(aes(label = n), hjust = -0.2, size = 4, fontface = "bold") +
    coord_flip() +
    labs(title = paste0("Top ", n, " 城市交易量"), x = "", y = "订单数") +
    scale_y_continuous(expand = expansion(mult = c(0, 0.12)))
}

# ── Cross-tab: Category × Gender ──────────────────────────────────────────────

#' Heatmap: product category preference by gender
#' @param df Data from load_ecom_data()
#' @return ggplot object
#' @export
plot_category_gender <- function(df) {
  df %>%
    count(Category, Gender) %>%
    group_by(Gender) %>%
    mutate(Pct = n / sum(n) * 100) %>%
    ungroup() %>%
    ggplot(aes(x = Gender, y = Category, fill = Pct)) +
    geom_tile(color = "white", linewidth = 1.2) +
    geom_text(aes(label = paste0(round(Pct, 1), "%")), size = 3.6) +
    scale_fill_gradient(low = "#f0f4ff", high = pal_ecom[1]) +
    labs(title = "品类 × 性别偏好", x = "", y = "", fill = "占比 %") +
    theme(legend.position = "right")
}

# ── Cross-tab: Platform × City ─────────────────────────────────────────────────

#' Heatmap: platform presence by city
#' @param df Data from load_ecom_data()
#' @param top_n Top N cities to include (default: 8)
#' @return ggplot object
#' @export
plot_platform_city <- function(df, top_n = 8) {
  top_cities <- df %>% count(City, sort = TRUE) %>% head(top_n) %>% pull(City)
  df %>%
    filter(City %in% top_cities) %>%
    count(Platform, City) %>%
    ggplot(aes(x = City, y = Platform, fill = n)) +
    geom_tile(color = "white", linewidth = 1) +
    geom_text(aes(label = n), size = 3.4) +
    scale_fill_gradient(low = "#fff5f0", high = pal_ecom[2]) +
    labs(title = "平台 × 城市热力图", x = "", y = "", fill = "订单数")
}
