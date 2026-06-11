#' Load and Preprocess 2024 Domestic E-commerce Dataset
#'
#' Reads the raw CSV, handles UTF-8 BOM encoding, and derives
#' additional time-based and demographic features.
#'
#' @param path Path to the raw CSV file
#' @return A tibble with cleaned and derived columns
#' @export
load_ecom_data <- function(path = "data/raw/ecommerce_2024_raw.csv") {

  # Read with UTF-8-BOM handling
  df <- read.csv(path, stringsAsFactors = FALSE, fileEncoding = "UTF-8-BOM")

  # Rename columns to English-safe names (keep originals as labels)
  colnames(df) <- c(
    "Platform", "UserID", "UserName", "Gender", "Age",
    "City", "ProductID", "ProductName", "Category",
    "UnitPrice", "PurchaseTime", "Quantity", "TotalAmount"
  )

  # Parse datetime
  df$PurchaseTime <- as.POSIXct(df$PurchaseTime, format = "%Y-%m-%d %H:%M:%S")
  df$Date         <- as.Date(df$PurchaseTime)
  df$YearMonth    <- format(df$Date, "%Y-%m")
  df$Month        <- factor(as.integer(format(df$Date, "%m")),
                            levels = 1:12, labels = month.abb)
  df$DayOfWeek    <- factor(weekdays(df$Date),
    levels = c("Monday","Tuesday","Wednesday","Thursday","Friday","Saturday","Sunday"))
  df$Hour         <- as.integer(format(df$PurchaseTime, "%H"))

  # Age segments
  df$AgeGroup <- cut(df$Age,
    breaks = c(0, 25, 35, 45, 55, 100),
    labels = c("18-25", "26-35", "36-45", "46-55", "56-65")
  )

  # Spending tier (by median)
  df$SpendTier <- ifelse(df$TotalAmount > median(df$TotalAmount), "High", "Low")
  df$SpendTier <- factor(df$SpendTier, levels = c("Low", "High"))

  # Time of day segment
  df$TimeSegment <- cut(df$Hour,
    breaks = c(-1, 6, 12, 18, 24),
    labels = c("凌晨(0-6)", "上午(6-12)", "下午(12-18)", "晚上(18-24)")
  )

  # Platform as factor (ordered by transaction count)
  platform_order <- names(sort(table(df$Platform), decreasing = TRUE))
  df$Platform <- factor(df$Platform, levels = platform_order)

  # Category as factor (ordered by transaction count)
  cat_order <- names(sort(table(df$Category), decreasing = TRUE))
  df$Category <- factor(df$Category, levels = cat_order)

  df
}
