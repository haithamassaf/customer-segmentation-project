library(tidyverse)

customer_predictions <- readRDS("data/customer_predictions.rds")
segmented <- readRDS("data/segmented_customers.rds")

segment_evidence <- customer_predictions |>
  mutate(segment = factor(segment, levels = levels(segmented$segment))) |>
  group_by(segment) |>
  summarise(
    customers = n(),
    predicted_return = mean(p_return),
    actual_return = mean(retained),
    mean_monetary = mean(monetary),
    total_monetary = sum(monetary),
    spend_at_risk = sum((1 - p_return) * monetary),
    persuadable = sum(p_return >= 0.4 & p_return < 0.85),
    .groups = "drop"
  ) |>
  mutate(
    spend_share = total_monetary / sum(total_monetary),
    risk_share = spend_at_risk / sum(spend_at_risk),
    persuadable_share = persuadable / sum(persuadable)
  )

allocation_plan <- tibble(
  segment = levels(segmented$segment),
  tier = c("Protect", "Grow", "Grow", "Win back", "Low touch"),
  marketing_action = c(
    "Loyalty recognition, early access, personalized offers on usual items; no blanket discounts",
    "Fuel-reward points redeemable only in fresh and grocery departments",
    "Cross-category coupons and a multi-trip 'shop more, save more' challenge",
    "General-merchandise reminders paired with a fresh-department coupon",
    "Automated email/app reminders and the digital weekly circular"
  ),
  allocation = c(300000, 100000, 450000, 100000, 50000),
  justification = c(
    "Holds most of the spend; protect it, but they return anyway, so spend on recognition, not discounts",
    "High spend per customer already; room to move fuel trips into grocery and fresh baskets",
    "Largest group with real but modest spend and decent return; most room for incremental growth",
    "One of the two lowest return rates; two departments they already use give a relevant reason to come back",
    "Very low spend and return; inexpensive automated contact only"
  )
) |>
  mutate(segment = factor(segment, levels = levels(segmented$segment)))

allocation_table <- segment_evidence |>
  left_join(allocation_plan, by = "segment") |>
  mutate(
    budget_share = allocation / sum(allocation),
    per_customer = allocation / customers
  )

allocation_check <- sum(allocation_table$allocation)
