#' Create Prognosis
#'
#' Prognoza sprzedaży na kolejne dni
#'
#' @param clean_data dane po czyszczeniu
#' @param horizon liczba dni prognozy
#' @return wykres i tabela prognozy
#' @export

create_prognosis <- function(clean_data, horizon = 30) {

  ts_data <- sales_ts_logic(clean_data)

  sales_ts <- ts(ts_data$total_sales,
                 frequency = 7)

  model <- stats::HoltWinters(sales_ts)

  forecast_values <- predict(model, n.ahead = horizon)

  future_dates <- seq(max(ts_data$date) + 1,
                      by = "day",
                      length.out = horizon)

  result <- data.frame(
    date = future_dates,
    forecast = as.numeric(forecast_values)
  )

  p <- ggplot2::ggplot(result,
                       ggplot2::aes(x = date,
                                    y = forecast)) +
    ggplot2::geom_line(size = 1) +
    ggplot2::labs(
      title = "Sales Forecast",
      x = "Date",
      y = "Forecasted Sales"
    ) +
    ggplot2::theme_minimal()

  list(
    forecast_table = result,
    forecast_plot = p
  )
}
