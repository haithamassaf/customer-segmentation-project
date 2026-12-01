library(tidyverse)
library(cluster)

pca_scores <- readRDS("data/pca_scores.rds")

cluster_input <- as.matrix(select(pca_scores, starts_with("PC")))
cluster_distances <- dist(cluster_input)

adjusted_rand <- function(a, b) {
  tab <- table(a, b)
  pair_count <- function(x) sum(choose(x, 2))
  index <- pair_count(tab)
  expected <- pair_count(rowSums(tab)) * pair_count(colSums(tab)) / choose(sum(tab), 2)
  maximum <- (pair_count(rowSums(tab)) + pair_count(colSums(tab))) / 2
  (index - expected) / (maximum - expected)
}

k_values <- 2:6
stability_starts <- 25

kmeans_fits <- map(k_values, \(k) {
  set.seed(167)
  kmeans(cluster_input, centers = k, nstart = 50, iter.max = 100)
})
names(kmeans_fits) <- k_values

saveRDS(kmeans_fits, "output/kmeans_fits.rds")

k_diagnostics <- map2_dfr(k_values, kmeans_fits, \(k, fit) {
  single_start_ari <- map_dbl(seq_len(stability_starts), \(s) {
    set.seed(1000 + s)
    adjusted_rand(fit$cluster, kmeans(cluster_input, centers = k, nstart = 1, iter.max = 100)$cluster)
  })
  tibble(
    k = k,
    total_within_ss = fit$tot.withinss,
    between_share = fit$betweenss / fit$totss,
    avg_silhouette = mean(silhouette(fit$cluster, cluster_distances)[, "sil_width"]),
    smallest_cluster = min(fit$size),
    smallest_share = min(fit$size) / sum(fit$size),
    mean_ari = mean(single_start_ari),
    min_ari = min(single_start_ari)
  )
})

elbow_plot <- ggplot(k_diagnostics, aes(k, total_within_ss)) +
  geom_line() +
  geom_point(size = 2) +
  labs(x = "Number of clusters (k)", y = "Total within-cluster sum of squares", title = "Elbow plot") +
  theme_minimal()

silhouette_plot <- ggplot(k_diagnostics, aes(k, avg_silhouette)) +
  geom_line() +
  geom_point(size = 2) +
  labs(x = "Number of clusters (k)", y = "Average silhouette width", title = "Silhouette") +
  theme_minimal()

stability_plot <- ggplot(k_diagnostics, aes(k, mean_ari)) +
  geom_line() +
  geom_point(size = 2) +
  geom_point(aes(y = min_ari), shape = 1, size = 2) +
  labs(x = "Number of clusters (k)", y = "Adjusted Rand index vs. final fit",
       title = "Stability across single random starts", subtitle = "Filled: mean of 25 starts. Open: worst start.") +
  theme_minimal()

ggsave("figures/kmeans_elbow.png", elbow_plot, width = 6, height = 4, dpi = 150)
ggsave("figures/kmeans_silhouette.png", silhouette_plot, width = 6, height = 4, dpi = 150)
ggsave("figures/kmeans_stability.png", stability_plot, width = 6, height = 4, dpi = 150)
