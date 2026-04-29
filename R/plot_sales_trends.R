#' Plot sales trends
#'
#' Tworzy wykres trendu sprzedazy w czasie
#'
#' @param clean_data Oczyszczone dane sprzedazowe
#' @return Wykres ggplot
#' @export

plot_sales_trends <- function(clean_data) {

  agg_data <- clean_data |>
    dplyr::group_by(date) |>
    dplyr::summarise(
      sales = sum(sales, na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::arrange(date)

  ggplot2::ggplot(agg_data, ggplot2::aes(x = date, y = sales)) +
    ggplot2::geom_line(color = "steelblue") +
    ggplot2::geom_smooth(method = "lm", se = FALSE, color = "red") +
    ggplot2::labs(
      title = "Trend sprzedazy (zagregowany)",
      x = "Data",
      y = "Laczna sprzedaz"
    ) +
    ggplot2::theme_minimal()
}

