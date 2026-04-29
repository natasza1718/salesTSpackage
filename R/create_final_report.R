#' Create Final Report
#'
#' Raport końcowy: trendy + prognoza + porównania
#'
#' @param clean_data dane po czyszczeniu
#' @return lista wyników
#' @export

create_final_report <- function(clean_data) {

  trend <- sales_ts_logic(clean_data)

  forecast <- create_prognosis(clean_data)

  compare <- compare_stores_categories(clean_data)

  best_store <- clean_data |>
    dplyr::group_by(store_nbr) |>
    dplyr::summarise(
      total_sales = sum(sales, na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::arrange(dplyr::desc(total_sales)) |>
    dplyr::slice(1)

  best_category <- clean_data |>
    dplyr::group_by(family) |>
    dplyr::summarise(
      total_sales = sum(sales, na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::arrange(dplyr::desc(total_sales)) |>
    dplyr::slice(1)

  list(
    trend_data = trend,
    forecast = forecast,
    comparison = compare,
    best_store = best_store,
    best_category = best_category
  )
}
