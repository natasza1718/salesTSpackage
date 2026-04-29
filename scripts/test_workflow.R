library(devtools)

load_all()

data <- load_sales_data()

validation <- validate_sales_ts(data)
print(validation)

clean <- clean_sales_ts(data)

metrics <- compute_sales_metrics(clean)
print(metrics)
