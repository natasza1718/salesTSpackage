#' Create Full Business Report
#'
#' Kompleksowy raport:
#' - podsumowanie managerskie
#' - trendy sprzedaży
#' - prognoza
#' - porównanie sklepów i kategorii
#'
#' @param clean_data dane po czyszczeniu
#' @param save_path ścieżka zapisu pliku raportu
#'
#' @return lista wyników raportu
#' @export

create_final_report <- function(clean_data,
                               save_path = "business_report.rds") {


  management_summary <- list(

    best_day = clean_data |>
      dplyr::group_by(date) |>
      dplyr::summarise(
        total_sales = sum(sales, na.rm = TRUE),
        .groups = "drop"
      ) |>
      dplyr::arrange(dplyr::desc(total_sales)) |>
      dplyr::slice(1),

    worst_day = clean_data |>
      dplyr::group_by(date) |>
      dplyr::summarise(
        total_sales = sum(sales, na.rm = TRUE),
        .groups = "drop"
      ) |>
      dplyr::arrange(total_sales) |>
      dplyr::slice(1),

    avg_sales = mean(clean_data$sales, na.rm = TRUE)

  )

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

  final_report <- list(

    management_summary = management_summary,

    trend_data = trend,

    forecast = forecast,

    comparison = compare,

    best_store = best_store,

    best_category = best_category

  )

  saveRDS(final_report, file = save_path)

  message("Raport zapisano do pliku: ", save_path)

  return(final_report)
}
