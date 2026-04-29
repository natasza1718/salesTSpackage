#' Compare Stores and Categories
#'
#' Porównanie sklepów i kategorii produktów
#'
#' @param clean_data dane po czyszczeniu
#' @return lista wykresów
#' @export

compare_stores_categories <- function(clean_data) {

  store_summary <- clean_data |>
    dplyr::group_by(store_nbr) |>
    dplyr::summarise(
      total_sales = sum(sales, na.rm = TRUE),
      .groups = "drop"
    )

  cat_summary <- clean_data |>
    dplyr::group_by(family) |>
    dplyr::summarise(
      total_sales = sum(sales, na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::arrange(dplyr::desc(total_sales)) |>
    dplyr::slice(1:10)

  p1 <- ggplot2::ggplot(store_summary,
                        ggplot2::aes(
                          x = factor(store_nbr),
                          y = total_sales
                        )) +
    ggplot2::geom_col() +
    ggplot2::labs(
      title = "Stores Comparison",
      x = "Store",
      y = "Sales"
    ) +
    ggplot2::theme_minimal()

  p2 <- ggplot2::ggplot(cat_summary,
                        ggplot2::aes(
                          x = reorder(family, total_sales),
                          y = total_sales
                        )) +
    ggplot2::geom_col() +
    ggplot2::coord_flip() +
    ggplot2::labs(
      title = "Top Categories",
      x = "Category",
      y = "Sales"
    ) +
    ggplot2::theme_minimal()

  list(
    stores_plot = p1,
    category_plot = p2
  )
}
