#' Validate sales data
#'
#' @param data raw sales data list
#'
#' @return list of validation results
#' @export
validate_sales_ts <- function(data) {

  df <- data$train

  df$date <- as.Date(df$date)

  list(
    na_count = sum(is.na(df)),
    duplicates = sum(duplicated(df)),
    negative_sales = sum(df$sales < 0, na.rm = TRUE),
    missing_dates = sum(is.na(df$date))
  )
}

