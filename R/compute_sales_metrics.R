#' Compute sales metrics
#'
#' @param clean_data cleaned sales dataset
#'
#' @return list of metrics
#' @export
compute_sales_metrics <- function(clean_data) {

  df <- clean_data

  df <- df |> dplyr::arrange(date)

  total_sales <- sum(df$sales, na.rm = TRUE)
  avg_sales <- mean(df$sales, na.rm = TRUE)
  sd_sales <- stats::sd(df$sales, na.rm = TRUE)

  first_week <- mean(utils::head(df$sales, 7), na.rm = TRUE)
  last_week <- mean(utils::tail(df$sales, 7), na.rm = TRUE)

  trend <- last_week - first_week

  list(
    total_sales = total_sales,
    avg_sales = avg_sales,
    sd_sales = sd_sales,
    trend = trend
  )
}
