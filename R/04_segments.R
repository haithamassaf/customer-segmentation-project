library(tidyverse)

customers <- readRDS("data/customers.rds")
pca_scores <- readRDS("data/pca_scores.rds")

chosen_k <- 5

kmeans_fits <- readRDS("output/kmeans_fits.rds")

chosen_fit <- kmeans_fits[[as.character(chosen_k)]]

cluster_order <- customers |>
  mutate(kmeans_cluster = chosen_fit$cluster) |>
  group_by(kmeans_cluster) |>
  summarise(mean_monetary = mean(monetary)) |>
  arrange(desc(mean_monetary)) |>
  mutate(cluster = row_number())

segment_names <- tibble(
  cluster = 1:5,
  segment = c(
    "Loyal core shoppers",
    "Fuel and store-brand stock-up shoppers",
    "Steady mid-value regulars",
    "Fading general merchandise and fresh drop-ins",
    "Fading grocery-only light shoppers"
  )
)

segmented <- customers |>
  mutate(kmeans_cluster = chosen_fit$cluster) |>
  left_join(select(cluster_order, kmeans_cluster, cluster), by = "kmeans_cluster") |>
  left_join(segment_names, by = "cluster") |>
  left_join(pca_scores, by = "household_id") |>
  mutate(segment = factor(segment, levels = segment_names$segment))

saveRDS(segmented, "data/segmented_customers.rds")

segment_profile <- segmented |>
  group_by(cluster, segment) |>
  summarise(
    customers = n(),
    median_recency = median(recency),
    median_frequency = median(frequency),
    median_monetary = median(monetary),
    mean_monetary = mean(monetary),
    total_monetary = sum(monetary),
    median_avg_basket = median(avg_basket),
    median_products = median(product_diversity),
    median_categories = median(category_count),
    median_tenure = median(tenure),
    discount_rate = mean(discount_rate),
    coupon_share = mean(coupon_share),
    private_share = mean(private_share),
    grocery_share = mean(grocery_share),
    fresh_share = mean(fresh_share),
    drug_gm_share = mean(drug_gm_share),
    fuel_share = mean(fuel_share),
    mean_family_size = mean(family_size, na.rm = TRUE),
    across(starts_with("PC"), mean),
    return_rate = mean(retained),
    .groups = "drop"
  ) |>
  mutate(
    share = customers / sum(customers),
    spend_share = total_monetary / sum(total_monetary)
  )

p <- split(segment_profile, segment_profile$cluster)

segment_story <- tibble(
  cluster = 1:5,
  pca_description = c(
    sprintf("Highest PC1 (%.2f): frequent, recent, broad shoppers", p[[1]]$PC1),
    sprintf("High PC1 (%.2f), very low PC2 (%.2f), very high PC3 (%.2f): large fuel and private-label baskets", p[[2]]$PC1, p[[2]]$PC2, p[[2]]$PC3),
    sprintf("PC1 near zero (%.2f): average engagement, ordinary grocery mix", p[[3]]$PC1),
    sprintf("Low PC1 (%.2f), low PC2 (%.2f) and PC3 (%.2f): few trips, drug/general merchandise and fresh instead of grocery", p[[4]]$PC1, p[[4]]$PC2, p[[4]]$PC3),
    sprintf("Lowest PC1 (%.2f), high PC2 (%.2f): few trips, small discounted grocery baskets", p[[5]]$PC1, p[[5]]$PC2)
  ),
  evidence = c(
    sprintf("%.0f%% of customers but %.0f%% of spend; median %.0f trips, $%.0f, %.0f products, last trip %.0f days before Oct 1", 100 * p[[1]]$share, 100 * p[[1]]$spend_share, p[[1]]$median_frequency, p[[1]]$median_monetary, p[[1]]$median_products, p[[1]]$median_recency),
    sprintf("Fuel is %.0f%% and store brands %.0f%% of spend; largest median basket ($%.2f); median $%.0f spend", 100 * p[[2]]$fuel_share, 100 * p[[2]]$private_share, p[[2]]$median_avg_basket, p[[2]]$median_monetary),
    sprintf("Median %.0f trips and $%.0f; last trip %.0f days before Oct 1; return rate %.0f%%", p[[3]]$median_frequency, p[[3]]$median_monetary, p[[3]]$median_recency, 100 * p[[3]]$return_rate),
    sprintf("Drug/general merchandise is %.0f%% and fresh %.0f%% of spend; median %.0f trips, $%.0f; last trip %.0f days before Oct 1", 100 * p[[4]]$drug_gm_share, 100 * p[[4]]$fresh_share, p[[4]]$median_frequency, p[[4]]$median_monetary, p[[4]]$median_recency),
    sprintf("Grocery is %.0f%% of spend; median %.0f trips, $%.0f, basket $%.2f; last trip %.0f days before Oct 1", 100 * p[[5]]$grocery_share, p[[5]]$median_frequency, p[[5]]$median_monetary, p[[5]]$median_avg_basket, p[[5]]$median_recency)
  ),
  needs = c(
    "Their main store for everyday food; they value convenience and consistency",
    "Quick, large trips tied to filling up; price-aware and loyal to store brands",
    "Shop here regularly but buy only part of their groceries here",
    "Come in for a few non-grocery or fresh items, then leave",
    "Small top-up trips for shelf-stable groceries, often on sale"
  ),
  marketing_action = c(
    "Protect: loyalty recognition, personalized offers on items they already buy, no blanket discounts",
    "Cross-sell: fuel-reward points redeemable in fresh and grocery departments",
    "Grow: targeted cross-category coupons and a 'shop more, save more' trip challenge",
    "Reactivate cheaply: a general-merchandise reminder paired with a fresh-department coupon",
    "Low-touch: automated email/app reminders and the weekly circular only"
  )
)

segment_table <- segment_profile |>
  left_join(segment_story, by = "cluster")

segment_colors <- c("#1b9e77", "#d95f02", "#7570b3", "#e7298a", "#66a61e")
names(segment_colors) <- segment_names$segment

segment_pca_plot <- ggplot(segmented, aes(PC1, PC2, color = segment)) +
  geom_point(alpha = 0.5, size = 1) +
  scale_color_manual(values = segment_colors) +
  labs(title = "Customers on the first two principal components", color = NULL,
       x = "PC1: overall engagement", y = "PC2: discounted grocery (+) vs. fuel/general merchandise (-)") +
  theme_minimal() +
  theme(legend.position = "bottom") +
  guides(color = guide_legend(nrow = 3, override.aes = list(size = 3, alpha = 1)))

segment_return_plot <- ggplot(segment_profile, aes(return_rate, fct_rev(segment), fill = segment)) +
  geom_col(show.legend = FALSE) +
  geom_text(aes(label = scales::percent(return_rate, accuracy = 1)), hjust = 1.2, color = "white") +
  scale_fill_manual(values = segment_colors) +
  scale_x_continuous(labels = scales::percent, limits = c(0, 1)) +
  labs(x = "Returned Oct 1 - Dec 31", y = NULL, title = "Actual return rate by segment") +
  theme_minimal()

ggsave("figures/segments_pca.png", segment_pca_plot, width = 8, height = 6, dpi = 150)
ggsave("figures/segment_return.png", segment_return_plot, width = 8, height = 4, dpi = 150)
