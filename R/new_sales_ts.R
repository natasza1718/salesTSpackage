#' Clean sales time series data
#'
#' @param data raw sales data list
#'
#' @return cleaned data frame
#' @export
clean_sales_ts <- function(data) {

  df <- data$train
  df$date <- as.Date(df$date)

  df$sales[is.na(df$sales)] <- 0
  df$onpromotion[is.na(df$onpromotion)] <- 0

  df <- df |>
    dplyr::group_by(store_nbr, family, date) |>
    dplyr::summarise(
      sales = sum(sales),
      onpromotion = sum(onpromotion),
      .groups = "drop"
    ) |>
    dplyr::arrange(store_nbr, family, date)

  df
}
