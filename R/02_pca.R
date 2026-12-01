library(tidyverse)

customers <- readRDS("data/customers.rds")

log_variables <- c("recency", "frequency", "monetary", "avg_basket", "product_diversity", "category_count")

pca_variables <- c(log_variables, "tenure", "discount_rate", "coupon_share", "private_share",
                   "grocery_share", "fresh_share", "drug_gm_share", "fuel_share")

pca_input <- customers |>
  mutate(across(all_of(log_variables), log1p)) |>
  select(all_of(pca_variables))

pca_fit <- prcomp(pca_input, center = TRUE, scale. = TRUE)

for (j in seq_len(ncol(pca_fit$rotation))) {
  if (pca_fit$rotation[which.max(abs(pca_fit$rotation[, j])), j] < 0) {
    pca_fit$rotation[, j] <- -pca_fit$rotation[, j]
    pca_fit$x[, j] <- -pca_fit$x[, j]
  }
}

pca_variance <- tibble(
  component = colnames(pca_fit$x),
  eigenvalue = pca_fit$sdev^2,
  proportion = eigenvalue / sum(eigenvalue),
  cumulative = cumsum(proportion)
) |>
  mutate(component = factor(component, levels = component))

n_components <- sum(pca_variance$eigenvalue > 1)

pca_loadings <- as_tibble(pca_fit$rotation[, 1:n_components], rownames = "variable")

pca_scores <- as_tibble(pca_fit$x[, 1:n_components]) |>
  mutate(household_id = customers$household_id, .before = 1)

saveRDS(pca_scores, "data/pca_scores.rds")

scree_plot <- ggplot(pca_variance, aes(component, proportion)) +
  geom_col(aes(fill = eigenvalue > 1)) +
  geom_line(aes(y = cumulative, group = 1)) +
  geom_point(aes(y = cumulative)) +
  scale_y_continuous(labels = scales::percent) +
  scale_fill_manual(values = c(`TRUE` = "steelblue", `FALSE` = "grey70"), labels = c(`TRUE` = "Eigenvalue > 1", `FALSE` = "Eigenvalue <= 1")) +
  labs(x = NULL, y = "Share of variance", fill = NULL,
       title = "Variance explained by each principal component",
       subtitle = "Bars: each component. Line: cumulative.") +
  theme_minimal() +
  theme(legend.position = "bottom")

loading_plot <- pca_loadings |>
  pivot_longer(-variable, names_to = "component", values_to = "loading") |>
  mutate(variable = factor(variable, levels = rev(pca_variables))) |>
  ggplot(aes(loading, variable, fill = loading > 0)) +
  geom_col(show.legend = FALSE) +
  facet_wrap(~component, nrow = 1) +
  scale_fill_manual(values = c(`TRUE` = "steelblue", `FALSE` = "firebrick")) +
  labs(x = "Loading", y = NULL, title = "PCA loadings for the retained components") +
  theme_minimal()

ggsave("figures/pca_scree.png", scree_plot, width = 8, height = 5, dpi = 150)
ggsave("figures/pca_loadings.png", loading_plot, width = 11, height = 5, dpi = 150)
