library(completejourney)
library(tidyverse)

# Load the full purchase history
transactions <- get_transactions() |>
  mutate(purchase_date = as.Date(transaction_timestamp))

# Set the January–December window using the first transaction year
date_range <- range(transactions$purchase_date, na.rm = TRUE)
print(date_range)

analysis_year <- format(date_range[1], "%Y")
year_start <- as.Date(paste0(analysis_year, "-01-01"))
feature_end <- as.Date(paste0(analysis_year, "-09-30"))
year_end <- as.Date(paste0(analysis_year, "-12-31"))

# Identify households that purchased in October–December
returning_households <- transactions |>
  filter(purchase_date > feature_end, purchase_date <= year_end) |>
  distinct(household_id) |>
  mutate(retained = 1L)

# Build one row per household that purchased in January–September
households <- transactions |>
  filter(between(purchase_date, year_start, feature_end)) |>
  left_join(
    products |> select(product_id, department),
    by = "product_id", relationship = "many-to-one"
  ) |>
  group_by(household_id) |>
  summarise(
    recency = as.integer(feature_end - max(purchase_date)),
    frequency = n_distinct(basket_id),
    monetary = sum(sales_value),
    product_diversity = n_distinct(product_id),
    department_count = n_distinct(department, na.rm = TRUE),
    .groups = "drop"
  ) |>
  mutate(avg_basket = monetary / frequency) |>
  left_join(returning_households, by = "household_id") |>
  mutate(retained = replace_na(retained, 0L)) |>
  left_join(demographics, by = "household_id", relationship = "one-to-one")

# Check the household table before modeling
stopifnot(nrow(households) == n_distinct(households$household_id))
print(dim(households))
print(count(households, retained))

# PCA on household purchase behavior
pca_data <- households |>
  select(recency, frequency, monetary, avg_basket,
         product_diversity, department_count)

stopifnot(all(is.finite(as.matrix(pca_data))))

pca_fit <- prcomp(pca_data, center = TRUE, scale. = TRUE)

# Explained variance and loadings
print(round(summary(pca_fit)$importance, 3))
print(round(pca_fit$rotation, 3))

# Use enough PCs to explain at least 80% of the variance
variance_share <- pca_fit$sdev^2 / sum(pca_fit$sdev^2)
num_pcs <- which(cumsum(variance_share) >= 0.80)[1]
pca_scores <- pca_fit$x[, seq_len(num_pcs), drop = FALSE]

cat("\nNumber of PCs used for clustering:", num_pcs, "\n")

# Compare k = 2 through 6 on the same PCA scores
set.seed(167)
k_values <- 2:6
score_distances <- dist(pca_scores)

cluster_fits <- lapply(k_values, function(k) {
  kmeans(
    pca_scores, centers = k, nstart = 30,
    iter.max = 200, algorithm = "Lloyd"
  )
})

cluster_diagnostics <- tibble(
  k = k_values,
  within_ss = sapply(cluster_fits, function(fit) fit$tot.withinss),
  silhouette = sapply(cluster_fits, function(fit) {
    mean(cluster::silhouette(fit$cluster, score_distances)[, "sil_width"])
  }),
  smallest_cluster = sapply(cluster_fits, function(fit) min(fit$size))
)

print(cluster_diagnostics)

# Check whether the three-cluster solution recurs with another seed
fit_three <- cluster_fits[[which(k_values == 3)]]

set.seed(168)
fit_repeat <- kmeans(
  pca_scores, centers = 3, nstart = 30,
  iter.max = 200, algorithm = "Lloyd"
)

print(table(original = fit_three$cluster, repeat_fit = fit_repeat$cluster))

# Describe clusters using the original household measures
segmented_households <- households |>
  mutate(
    cluster = factor(fit_three$cluster),
    PC1 = pca_scores[, 1],
    PC2 = pca_scores[, 2],
    PC3 = pca_scores[, 3]
  )

segment_profile <- segmented_households |>
  group_by(cluster) |>
  summarise(
    customers = n(),
    pct_customers = 100 * n() / nrow(households),
    recency_days = median(recency),
    shopping_trips = median(frequency),
    sales_dollars = median(monetary),
    basket_dollars = median(avg_basket),
    departments = median(department_count),
    return_pct = 100 * mean(retained),
    mean_PC1 = mean(PC1),
    mean_PC2 = mean(PC2),
    mean_PC3 = mean(PC3),
    .groups = "drop"
  )

print(segment_profile, width = Inf)

# Split households into training and test sets within each outcome
set.seed(169)
train_households <- households |>
  group_by(retained) |>
  slice_sample(prop = 0.75) |>
  ungroup()

test_households <- households |>
  anti_join(train_households |> select(household_id), by = "household_id")

# Fit the baseline using January–September features
baseline_model <- glm(
  retained ~ recency + frequency + monetary + avg_basket +
    product_diversity + department_count,
  data = train_households,
  family = binomial()
)

# Predict October–December return for held-out households
test_results <- test_households |>
  mutate(
    return_prob = predict(baseline_model, newdata = test_households,
                          type = "response"),
    predicted_return = as.integer(return_prob >= 0.50)
  )

print(count(train_households, retained))
print(count(test_households, retained))
print(with(test_results, table(actual = retained, predicted = predicted_return)))

# Fit PCA on training households and apply it to both sets
feature_names <- names(pca_data)

model_pca <- prcomp(
  train_households |> select(all_of(feature_names)),
  center = TRUE, scale. = TRUE
)

model_variance <- model_pca$sdev^2 / sum(model_pca$sdev^2)
model_num_pcs <- which(cumsum(model_variance) >= 0.80)[1]
pc_names <- paste0("PC", seq_len(model_num_pcs))

train_pc <- as_tibble(model_pca$x[, pc_names, drop = FALSE])
test_pc <- predict(
  model_pca,
  newdata = test_households |> select(all_of(feature_names))
) |>
  as_tibble() |>
  select(all_of(pc_names))

# Fit and score the PCA-based logistic model
pca_model <- glm(
  retained ~ .,
  data = bind_cols(select(train_households, retained), train_pc),
  family = binomial()
)

test_results$pca_prob <- predict(
  pca_model, newdata = test_pc, type = "response"
)

# Compare both models on the same test households
model_comparison <- test_results |>
  select(retained, return_prob, pca_prob) |>
  pivot_longer(-retained, names_to = "model", values_to = "probability")

model_metrics <- model_comparison |>
  group_by(model) |>
  summarise(
    accuracy = mean((probability >= 0.50) == retained),
    sensitivity = mean(probability[retained == 1] >= 0.50),
    specificity = mean(probability[retained == 0] < 0.50),
    precision = mean(retained[probability >= 0.50] == 1),
    n_return = sum(retained == 1),
    n_no_return = sum(retained == 0),
    roc_auc = (sum(rank(probability)[retained == 1]) -
                 n_return * (n_return + 1) / 2) / (n_return * n_no_return),
    brier_score = mean((probability - retained)^2),
    .groups = "drop"
  ) |>
  select(-n_return, -n_no_return)

print(model_metrics, width = Inf)

# Compare average predicted and observed return rates
calibration <- model_comparison |>
  group_by(model) |>
  mutate(probability_group = ntile(probability, 5)) |>
  group_by(model, probability_group) |>
  summarise(
    households = n(),
    predicted_rate = mean(probability),
    observed_rate = mean(retained),
    .groups = "drop"
  )

print(calibration, n = Inf)

print(
  ggplot(calibration, aes(predicted_rate, observed_rate, color = model)) +
    geom_abline(slope = 1, intercept = 0, linetype = "dashed") +
    geom_point(size = 3) +
    coord_equal() +
    labs(x = "Mean predicted return rate", y = "Observed return rate",
         color = "Model") +
    theme_minimal()
)

# Evaluate PCA model probabilities by segment on test households
segment_model_check <- test_results |>
  left_join(
    segmented_households |> select(household_id, cluster),
    by = "household_id"
  ) |>
  group_by(cluster) |>
  summarise(
    test_households = n(),
    actual_nonreturners = sum(retained == 0),
    nonreturners_detected = sum(retained == 0 & pca_prob < 0.50),
    predicted_return_pct = 100 * mean(pca_prob),
    observed_return_pct = 100 * mean(retained),
    brier_score = mean((pca_prob - retained)^2),
    .groups = "drop"
  )

print(segment_model_check, width = Inf)

# Score the full customer list for the marketing budget table
all_model_pcs <- predict(
  model_pca,
  newdata = households |> select(all_of(feature_names))
) |>
  as_tibble() |>
  select(all_of(pc_names))

segment_budget_inputs <- segmented_households |>
  mutate(return_prob_for_budget = predict(
    pca_model, newdata = all_model_pcs, type = "response"
  )) |>
  group_by(cluster) |>
  summarise(
    households = n(),
    predicted_return_pct = 100 * mean(return_prob_for_budget),
    median_sales = median(monetary),
    .groups = "drop"
  )

print(segment_budget_inputs, width = Inf)

# Compare predictor overlap in the baseline and PCA models
predictor_vif <- function(data) {
  tibble(
    predictor = names(data),
    vif = vapply(names(data), function(variable) {
      other_variables <- setdiff(names(data), variable)
      fit <- lm(reformulate(other_variables, response = variable), data = data)
      1 / (1 - summary(fit)$r.squared)
    }, numeric(1))
  )
}

print(predictor_vif(train_households |> select(all_of(feature_names))))
print(predictor_vif(train_pc))