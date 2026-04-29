#' Sales Time Series Logic
#'
#' Przygotowuje dane czasowe do analizy trendu
#'
#' @param clean_data dane po czyszczeniu
#' @return tabela dzienna sprzedaży
#' @export

sales_ts_logic <- function(clean_data) {

  clean_data |>
    dplyr::group_by(date) |>
    dplyr::summarise(
      total_sales = sum(sales, na.rm = TRUE),
      avg_sales = mean(sales, na.rm = TRUE),
      promotions = sum(onpromotion, na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::arrange(date)
}
