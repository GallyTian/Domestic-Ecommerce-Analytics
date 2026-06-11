#' Utility Functions — Domestic E-commerce Analytics
#'
#' Formatters, aggregators, and helpers for the analysis pipeline.

# ── Formatting ──────────────────────────────────────────────────────────────────

#' Format currency in RMB
#' @param x Numeric value
#' @param digits Decimal places (default: 2)
#' @return Character with ¥ symbol
#' @export
fmt_rmb <- function(x, digits = 2) {
  paste0("¥", format(round(x, digits), big.mark = ","))
}

#' Format percentage
#' @param x Numeric proportion (e.g., 0.857 → "85.7%")
#' @param digits Decimal places
#' @return Character
#' @export
fmt_pct <- function(x, digits = 1) {
  paste0(round(x * 100, digits), "%")
}

# ── Summary Tables ─────────────────────────────────────────────────────────────

#' Build data overview summary
#' @param df Data from load_ecom_data()
#' @return A tibble of key metrics
#' @export
build_summary <- function(df) {
  tibble::tibble(
    Metric = c("总交易数", "独立用户数", "复购用户数", "平台数",
               "品类数", "城市数", "总交易额", "平均客单价",
               "中位客单价", "最高单价商品", "时间范围"),
    Value  = c(
      as.character(nrow(df)),
      as.character(dplyr::n_distinct(df$UserID)),
      paste0(dplyr::n_distinct(df$UserID[duplicated(df$UserID)]),
             " (", round(dplyr::n_distinct(df$UserID[duplicated(df$UserID)]) /
             dplyr::n_distinct(df$UserID) * 100, 1), "%)"),
      as.character(dplyr::n_distinct(df$Platform)),
      as.character(dplyr::n_distinct(df$Category)),
      as.character(dplyr::n_distinct(df$City)),
      fmt_rmb(sum(df$TotalAmount), 0),
      fmt_rmb(mean(df$TotalAmount), 2),
      fmt_rmb(median(df$TotalAmount), 2),
      paste0(df$ProductName[which.max(df$UnitPrice)], " (",
             fmt_rmb(max(df$UnitPrice), 2), ")"),
      paste(format(min(df$Date), "%Y-%m-%d"), "~",
            format(max(df$Date), "%Y-%m-%d"))
    )
  )
}

#' Platform summary table
#' @param df Data from load_ecom_data()
#' @return A tibble
#' @export
build_platform_summary <- function(df) {
  df %>%
    dplyr::group_by(Platform) %>%
    dplyr::summarise(
      交易量   = dplyr::n(),
      交易额   = sum(TotalAmount),
      客单价   = mean(TotalAmount),
      用户数   = dplyr::n_distinct(UserID),
      覆盖城市 = dplyr::n_distinct(City),
      .groups  = "drop"
    ) %>%
    dplyr::arrange(dplyr::desc(交易额))
}

#' Category summary table
#' @param df Data from load_ecom_data()
#' @return A tibble
#' @export
build_category_summary <- function(df) {
  df %>%
    dplyr::group_by(Category) %>%
    dplyr::summarise(
      交易量   = dplyr::n(),
      交易额   = sum(TotalAmount),
      客单价   = mean(TotalAmount),
      平均单价 = mean(UnitPrice),
      主要性别 = names(sort(table(Gender), decreasing = TRUE))[1],
      平均年龄 = round(mean(Age), 1),
      .groups  = "drop"
    ) %>%
    dplyr::arrange(dplyr::desc(交易额))
}

# ── Temporal ────────────────────────────────────────────────────────────────────

#' Monthly revenue trend
#' @param df Data from load_ecom_data()
#' @return ggplot object
#' @export
plot_monthly_trend <- function(df) {
  df %>%
    dplyr::group_by(YearMonth) %>%
    dplyr::summarise(
      Revenue = sum(TotalAmount) / 10000,
      Orders  = dplyr::n(),
      .groups = "drop"
    ) %>%
    ggplot2::ggplot(ggplot2::aes(x = YearMonth, y = Revenue, group = 1)) +
    ggplot2::geom_area(fill = pal_ecom[1], alpha = 0.10) +
    ggplot2::geom_line(color = pal_ecom[2], linewidth = 1.5) +
    ggplot2::geom_point(color = pal_ecom[1], size = 4, shape = 21,
                        fill = "white", stroke = 1.5) +
    ggplot2::labs(title = "月度交易额趋势", x = "月份", y = "交易额 (万元)") +
    ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1))
}
