#' Load sales data
#'
#' @param train_path path to train dataset
#' @param stores_path path to stores dataset
#' @param holidays_path path to holidays dataset
#'
#' @return list with datasets
#' @export
load_sales_data <- function(train_path = "inst/extdata/train.csv",
                            stores_path = "inst/extdata/stores.csv",
                            holidays_path = "inst/extdata/holidays_events.csv") {

  train <- readr::read_csv(train_path, show_col_types = FALSE)
  stores <- readr::read_csv(stores_path, show_col_types = FALSE)
  holidays <- readr::read_csv(holidays_path, show_col_types = FALSE)

  list(
    train = train,
    stores = stores,
    holidays = holidays
  )
}
