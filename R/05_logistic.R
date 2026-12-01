library(tidyverse)
library(pROC)
library(car)

segmented <- readRDS("data/segmented_customers.rds")

model_data <- segmented |>
  mutate(
    log_recency = log1p(recency),
    log_frequency = log1p(frequency),
    log_monetary = log1p(monetary),
    log_avg_basket = log1p(avg_basket),
    log_products = log1p(product_diversity),
    log_categories = log1p(category_count),
    segment = relevel(segment, ref = "Steady mid-value regulars")
  )

set.seed(167)
train <- model_data |>
  group_by(retained) |>
  slice_sample(prop = 0.7) |>
  ungroup()
test <- anti_join(model_data, train, by = "household_id")

behavior_terms <- c("log_recency", "log_frequency", "log_monetary", "log_avg_basket", "log_products",
                    "log_categories", "tenure", "discount_rate", "coupon_share", "private_share",
                    "grocery_share", "fresh_share", "drug_gm_share", "fuel_share",
                    "family_size_model", "has_demographics")
pc_terms <- c("PC1", "PC2", "PC3", "PC4", "PC5")

rfm_terms <- c("log_recency", "log_frequency", "log_monetary")

model_formulas <- list(
  "RFM" = reformulate(rfm_terms, "retained"),
  "All behavior features" = reformulate(behavior_terms, "retained"),
  "RFM + PCA scores" = reformulate(c(rfm_terms, pc_terms), "retained"),
  "RFM + segment" = reformulate(c(rfm_terms, "segment"), "retained"),
  "PCA scores only" = reformulate(pc_terms, "retained"),
  "All behavior features + PCA scores" = reformulate(c(behavior_terms, pc_terms), "retained")
)

model_fits <- map(model_formulas, \(f) glm(f, data = train, family = binomial))

model_comparison <- imap_dfr(model_fits, \(fit, name) {
  p <- predict(fit, newdata = test, type = "response")
  tibble(
    model = name,
    parameters = sum(!is.na(coef(fit))),
    aliased = sum(is.na(coef(fit))),
    train_aic = AIC(fit),
    test_auc = as.numeric(auc(roc(test$retained, p, quiet = TRUE))),
    test_brier = mean((p - test$retained)^2),
    test_log_loss = -mean(test$retained * log(p) + (1 - test$retained) * log(1 - p))
  )
})

final_model <- model_fits[["RFM"]]

pca_lrt <- anova(final_model, model_fits[["RFM + PCA scores"]], test = "LRT")
segment_lrt <- anova(final_model, model_fits[["RFM + segment"]], test = "LRT")

tidy_vif <- function(fit) {
  v <- vif(fit)
  if (is.matrix(v)) v <- v[, "GVIF^(1/(2*Df))"]^2
  enframe(v, name = "term", value = "vif") |>
    mutate(vif = as.numeric(vif)) |>
    arrange(desc(vif))
}

rfm_vif <- tidy_vif(final_model)
behavior_vif <- tidy_vif(model_fits[["All behavior features"]])
rfm_pca_vif <- tidy_vif(model_fits[["RFM + PCA scores"]])
rfm_segment_vif <- tidy_vif(model_fits[["RFM + segment"]])
pca_only_vif <- tidy_vif(model_fits[["PCA scores only"]])

aliased_terms <- names(which(is.na(coef(model_fits[["All behavior features + PCA scores"]]))))

coefficient_table <- broom::tidy(final_model, conf.int = TRUE, exponentiate = TRUE) |>
  filter(term != "(Intercept)")

test <- test |>
  mutate(p_return = predict(final_model, newdata = test, type = "response"))
train <- train |>
  mutate(p_return = predict(final_model, newdata = train, type = "response"))

test_roc <- roc(test$retained, test$p_return, quiet = TRUE)
test_auc <- as.numeric(auc(test_roc))
test_auc_ci <- as.numeric(ci.auc(test_roc))

train_roc <- roc(train$retained, train$p_return, quiet = TRUE)
youden_cutoff <- as.numeric(coords(train_roc, "best", best.method = "youden", ret = "threshold", transpose = FALSE)$threshold[1])

classify <- function(observed, probability, cutoff) {
  predicted <- as.integer(probability >= cutoff)
  tp <- sum(predicted == 1 & observed == 1)
  tn <- sum(predicted == 0 & observed == 0)
  fp <- sum(predicted == 1 & observed == 0)
  fn <- sum(predicted == 0 & observed == 1)
  tibble(
    cutoff = cutoff,
    accuracy = (tp + tn) / length(observed),
    sensitivity = tp / (tp + fn),
    specificity = tn / (tn + fp),
    precision = tp / (tp + fp),
    npv = tn / (tn + fn),
    flagged_at_risk = mean(predicted == 0),
    tp = tp, tn = tn, fp = fp, fn = fn
  )
}

cutoff_table <- map_dfr(c(0.5, 0.7, 0.8, youden_cutoff, 0.9), \(c) classify(test$retained, test$p_return, c)) |>
  arrange(cutoff)

metrics_05 <- classify(test$retained, test$p_return, 0.5)
metrics_youden <- classify(test$retained, test$p_return, youden_cutoff)

confusion_matrix <- function(m) {
  tibble(
    ` ` = c("Predicted: return", "Predicted: no return"),
    `Actual: returned` = c(m$tp, m$fn),
    `Actual: did not return` = c(m$fp, m$tn)
  )
}

calibration <- test |>
  mutate(bin = ntile(p_return, 10)) |>
  group_by(bin) |>
  summarise(customers = n(), mean_predicted = mean(p_return), observed = mean(retained),
            se = sqrt(observed * (1 - observed) / customers), .groups = "drop")

segment_performance <- test |>
  group_by(segment) |>
  group_modify(\(d, key) {
    m <- classify(d$retained, d$p_return, youden_cutoff)
    tibble(
      customers = nrow(d),
      non_returners = sum(d$retained == 0),
      observed_return = mean(d$retained),
      mean_predicted = mean(d$p_return),
      auc = if (sum(d$retained == 0) >= 5) as.numeric(auc(roc(d$retained, d$p_return, quiet = TRUE))) else NA_real_,
      sensitivity = m$sensitivity,
      specificity = m$specificity
    )
  }) |>
  ungroup() |>
  mutate(segment = factor(segment, levels = levels(segmented$segment))) |>
  arrange(segment)

roc_plot <- ggroc(test_roc, color = "steelblue", linewidth = 1) +
  geom_abline(slope = 1, intercept = 1, linetype = "dashed", color = "grey50") +
  labs(title = sprintf("ROC curve on held-out customers (AUC = %.3f)", test_auc),
       x = "Specificity", y = "Sensitivity") +
  theme_minimal()

calibration_plot <- ggplot(calibration, aes(mean_predicted, observed)) +
  geom_abline(linetype = "dashed", color = "grey50") +
  geom_errorbar(aes(ymin = pmax(observed - 2 * se, 0), ymax = pmin(observed + 2 * se, 1)), width = 0.01, color = "grey40") +
  geom_point(size = 2.5, color = "steelblue") +
  coord_equal(xlim = c(0.3, 1), ylim = c(0.3, 1)) +
  scale_x_continuous(labels = scales::percent) +
  scale_y_continuous(labels = scales::percent) +
  labs(title = "Calibration on held-out customers", subtitle = "Ten equal-size groups by predicted probability; bars are about +/- 2 SE",
       x = "Mean predicted return probability", y = "Observed return rate") +
  theme_minimal()

probability_plot <- ggplot(test, aes(p_return, fill = factor(retained, labels = c("Did not return", "Returned")))) +
  geom_histogram(binwidth = 0.025, boundary = 0, position = "identity", alpha = 0.6) +
  geom_vline(xintercept = c(0.5, youden_cutoff), linetype = c("dotted", "dashed")) +
  labs(title = "Predicted probabilities on held-out customers",
       subtitle = sprintf("Dotted: 0.5 cutoff. Dashed: Youden cutoff from training data (%.2f).", youden_cutoff),
       x = "Predicted return probability", y = "Customers", fill = NULL) +
  theme_minimal() +
  theme(legend.position = "bottom")

ggsave("figures/roc.png", roc_plot, width = 6, height = 5, dpi = 150)
ggsave("figures/calibration.png", calibration_plot, width = 6, height = 6, dpi = 150)
ggsave("figures/predicted_probabilities.png", probability_plot, width = 8, height = 5, dpi = 150)

all_predictions <- model_data |>
  mutate(p_return = predict(final_model, newdata = model_data, type = "response"),
         sample = if_else(household_id %in% test$household_id, "test", "train"))

saveRDS(all_predictions, "data/customer_predictions.rds")
