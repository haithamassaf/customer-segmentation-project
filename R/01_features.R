library(tidyverse)
library(completejourney)

dir.create("data", showWarnings = FALSE)
dir.create("figures", showWarnings = FALSE)
dir.create("output", showWarnings = FALSE)

holdout_start <- as.POSIXct("2017-10-01", tz = "America/New_York")

fresh_departments <- c("PRODUCE", "MEAT", "MEAT-PCKGD", "DELI", "SEAFOOD", "SEAFOOD-PCKGD", "PASTRY", "SALAD BAR")
drug_gm_departments <- c("DRUG GM", "COSMETICS", "NUTRITION")

line_items <- transactions_sample |>
  left_join(products, by = "product_id") |>
  mutate(period = if_else(transaction_timestamp < holdout_start, "feature", "holdout"))

feature_items <- filter(line_items, period == "feature")

holdout_households <- line_items |>
  filter(period == "holdout") |>
  distinct(household_id) |>
  pull(household_id)

basket_features <- feature_items |>
  group_by(household_id, basket_id) |>
  summarise(basket_time = min(transaction_timestamp), basket_sales = sum(sales_value), .groups = "drop") |>
  group_by(household_id) |>
  summarise(
    recency = as.numeric(difftime(holdout_start, max(basket_time), units = "days")),
    tenure = as.numeric(difftime(holdout_start, min(basket_time), units = "days")),
    frequency = n(),
    avg_basket = mean(basket_sales),
    .groups = "drop"
  )

item_features <- feature_items |>
  group_by(household_id) |>
  summarise(
    monetary = sum(sales_value),
    product_diversity = n_distinct(product_id),
    category_count = n_distinct(product_category, na.rm = TRUE),
    discount_rate = sum(retail_disc + coupon_disc + coupon_match_disc) /
      sum(sales_value + retail_disc + coupon_disc + coupon_match_disc),
    coupon_share = mean(coupon_disc > 0),
    private_share = sum(sales_value[brand %in% "Private"]) / sum(sales_value),
    grocery_share = sum(sales_value[department %in% "GROCERY"]) / sum(sales_value),
    fresh_share = sum(sales_value[department %in% fresh_departments]) / sum(sales_value),
    drug_gm_share = sum(sales_value[department %in% drug_gm_departments]) / sum(sales_value),
    fuel_share = sum(sales_value[department %in% "FUEL"]) / sum(sales_value),
    .groups = "drop"
  ) |>
  mutate(across(c(discount_rate, ends_with("_share")), \(x) replace_na(x, 0)))

household_demographics <- demographics |>
  transmute(
    household_id,
    family_size = as.numeric(str_extract(as.character(household_size), "\\d")),
    income,
    age
  )

customers <- basket_features |>
  inner_join(item_features, by = "household_id") |>
  left_join(household_demographics, by = "household_id") |>
  mutate(
    has_demographics = as.integer(!is.na(family_size)),
    family_size_model = if_else(is.na(family_size), median(family_size, na.rm = TRUE), family_size),
    retained = as.integer(household_id %in% holdout_households)
  )

feature_period_summary <- tibble(
  line_items = nrow(feature_items),
  baskets = n_distinct(feature_items$basket_id),
  households = nrow(customers),
  households_with_demographics = sum(customers$has_demographics),
  retained = sum(customers$retained),
  retention_rate = mean(customers$retained),
  holdout_only_households = length(setdiff(holdout_households, customers$household_id))
)

saveRDS(customers, "data/customers.rds")
