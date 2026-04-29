#' Management summary
#'
#' @param clean_data dane po czyszczeniu
#' @return lista
#' @export

create_management_summary <- function(clean_data) {

  best_day <- clean_data |>
    dplyr::group_by(date) |>
    dplyr::summarise(total_sales = sum(sales, na.rm = TRUE), .groups = "drop") |>
    dplyr::arrange(dplyr::desc(total_sales)) |>
    dplyr::slice(1)

  worst_day <- clean_data |>
    dplyr::group_by(date) |>
    dplyr::summarise(total_sales = sum(sales, na.rm = TRUE), .groups = "drop") |>
    dplyr::arrange(total_sales) |>
    dplyr::slice(1)

  avg_sales <- mean(clean_data$sales, na.rm = TRUE)

  list(
    best_day = best_day,
    worst_day = worst_day,
    avg_sales = avg_sales
  )
}


