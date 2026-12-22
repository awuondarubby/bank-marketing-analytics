# ============================================================
# DSCI 726 - Operational Analytics
# Predictive Analysis: Bank Marketing Campaign
# Awuonda Rubby
# ============================================================


# ------------------------------------------------------------
# 1. Setup and Data Import
# ------------------------------------------------------------

# Clear the current R environment.
rm(list = ls())

# Set the RStudio working directory to the folder containing the bank CSV.
# All scripts use this same folder for inputs and outputs.
project_dir <- getwd()
data_file <- file.path(project_dir, "bank-additional-full.csv")
if (!file.exists(data_file)) {
  stop("bank-additional-full.csv is missing. Set the working directory to the project folder.")
}

# Final, shared input file for the prescriptive analysis.
output_file <- file.path(project_dir, "predictive_output_for_prescriptive_analysis.csv")

# Load packages used in the predictive analysis.
library(car)
library(pROC)
library(randomForest)
library(ggplot2)

# Define settings used throughout the analysis.
random_seed        <- 726
train_proportion   <- 0.70
number_of_folds    <- 10
rf_trees           <- 500
rf_mtry_candidates <- 2:7
capacity_levels    <- c(0.05, 0.10, 0.20, 0.30)

# Define predictors excluded for redundancy or multicollinearity.
excluded_predictors <- c("loan", "emp.var.rate", "nr.employed")


# ------------------------------------------------------------
# 2. Helper Functions
# ------------------------------------------------------------

# Remove the named columns from a data frame.
drop_columns <- function(data, columns) {
  data[, !names(data) %in% columns]
}

# Select a stratified random sample of rows from each outcome class.
stratified_sample_rows <- function(outcome, proportion) {
  
  sampled <- lapply(c("yes", "no"), function(class) {
    class_rows <- which(outcome == class)
    sample(class_rows, size = floor(proportion * length(class_rows)))
  })
  
  unlist(sampled)
}

# Assign rows to folds with both outcome classes spread across folds.
assign_stratified_folds <- function(outcome, k) {
  
  fold_id <- integer(length(outcome))
  
  for (class in c("yes", "no")) {
    class_rows <- which(outcome == class)
    fold_id[class_rows] <- sample(
      rep(seq_len(k), length.out = length(class_rows))
    )
  }
  
  fold_id
}

# Generate cross-validated predicted probabilities for a logistic model.
cross_validated_probabilities <- function(formula, data, fold_id) {
  
  probabilities <- rep(NA_real_, nrow(data))
  
  for (fold in sort(unique(fold_id))) {
    in_fold <- fold_id == fold
    
    model <- glm(
      formula,
      data = data[!in_fold, ],
      family = binomial
    )
    
    probabilities[in_fold] <- predict(
      model,
      newdata = data[in_fold, ],
      type = "response"
    )
  }
  
  probabilities
}

# Create an ROC curve for a binary outcome and predicted probabilities.
create_roc_curve <- function(actual, probability) {
  
  roc(
    response = actual,
    predictor = probability,
    levels = c("no", "yes"),
    direction = "<",
    quiet = TRUE
  )
}

# Calculate the AUC for a binary outcome and predicted probabilities.
auc_value <- function(actual, probability) {
  as.numeric(auc(create_roc_curve(actual, probability)))
}

# Select the threshold that maximizes Youden's J on an ROC curve.
select_youden_threshold <- function(roc_curve) {
  
  coords(
    roc_curve,
    x = "best",
    best.method = "youden",
    ret = c("threshold", "sensitivity", "specificity"),
    transpose = FALSE
  )
}

# Calculate the Brier score for predicted probabilities.
brier_score <- function(actual, probability) {
  mean((probability - as.numeric(actual == "yes"))^2)
}

# Count true and false positives and negatives at a threshold.
confusion_counts <- function(actual, probability, threshold) {
  
  predicted_yes <- probability >= threshold
  actual_yes <- actual == "yes"
  
  list(
    tp = sum(predicted_yes & actual_yes),
    fp = sum(predicted_yes & !actual_yes),
    tn = sum(!predicted_yes & !actual_yes),
    fn = sum(!predicted_yes & actual_yes)
  )
}

# Calculate classification metrics at a threshold.
classification_metrics <- function(actual, probability, threshold) {
  
  counts <- confusion_counts(actual, probability, threshold)
  
  with(counts, data.frame(
    Threshold = threshold,
    Accuracy = (tp + tn) / (tp + fp + tn + fn),
    Sensitivity = tp / (tp + fn),
    Specificity = tn / (tn + fp),
    Precision = tp / (tp + fp),
    F1 = 2 * tp / (2 * tp + fp + fn)
  ))
}

# Summarize Cook's distance and leverage diagnostics for a fitted model.
influence_summary <- function(model, data) {
  
  cooks_values <- cooks.distance(model)
  leverage_values <- hatvalues(model)
  
  cooks_cutoff <- 4 / nrow(data)
  leverage_cutoff <- 2 * length(coef(model)) / nrow(data)
  
  data.frame(
    Cooks_Cutoff = cooks_cutoff,
    Cooks_Flagged = sum(cooks_values > cooks_cutoff),
    Max_Cooks = max(cooks_values),
    Leverage_Cutoff = leverage_cutoff,
    Leverage_Flagged = sum(leverage_values > leverage_cutoff),
    Max_Leverage = max(leverage_values)
  )
}

# Select the highest-probability customers a campaign can contact.
select_top_customers <- function(probability, capacity) {
  
  number_contacted <- ceiling(length(probability) * capacity)
  
  order(probability, decreasing = TRUE)[seq_len(number_contacted)]
}

# Evaluate targeting when only a share of customers can be contacted.
calculate_targeting <- function(actual, probability, capacity) {
  
  selected <- select_top_customers(probability, capacity)
  actual_numeric <- as.numeric(actual == "yes")
  
  targeting_rate <- mean(actual_numeric[selected])
  baseline_rate <- mean(actual_numeric)
  
  data.frame(
    Capacity = capacity,
    Customers_Contacted = length(selected),
    Subscribers_Found = sum(actual_numeric[selected]),
    Targeting_Rate = targeting_rate,
    Baseline_Rate = baseline_rate,
    Lift = targeting_rate / baseline_rate
  )
}

# Create targeting results across multiple campaign capacities.
create_targeting_table <- function(actual, probability, capacities) {
  
  rows <- lapply(capacities, function(capacity) {
    calculate_targeting(actual, probability, capacity)
  })
  
  do.call(rbind, rows)
}

# Calculate the out-of-bag AUC of a random forest for one mtry value.
oob_auc_for_mtry <- function(mtry, data) {
  
  set.seed(random_seed)
  
  forest <- randomForest(
    y ~ .,
    data = data,
    ntree = rf_trees,
    mtry = mtry
  )
  
  auc_value(data$y, forest$votes[, "yes"])
}

# Assign each predicted probability to an equal-sized group.
assign_probability_groups <- function(probability, groups = 10) {
  
  cut_points <- quantile(
    probability,
    probs = seq(0, 1, length.out = groups + 1)
  )
  
  cut(
    probability,
    breaks = cut_points,
    include.lowest = TRUE,
    labels = FALSE
  )
}

# Compare predicted probabilities with observed rates by decile.
create_calibration_table <- function(actual, probability, groups = 10) {
  
  calibration <- data.frame(
    Actual = as.numeric(actual == "yes"),
    Predicted = probability,
    Group = assign_probability_groups(probability, groups)
  )
  
  summary_table <- aggregate(
    cbind(Predicted, Actual) ~ Group,
    data = calibration,
    FUN = mean
  )
  
  names(summary_table) <- c(
    "Probability_Group",
    "Average_Predicted_Probability",
    "Actual_Subscription_Rate"
  )
  
  summary_table
}

# Plot lift over random targeting at each campaign capacity.
plot_targeting_lift <- function(targeting_table) {
  
  targeting_table$Capacity_Percent <- targeting_table$Capacity * 100
  
  ggplot(
    targeting_table,
    aes(x = Capacity_Percent, y = Lift)
  ) +
    geom_line(linewidth = 1) +
    geom_point(size = 3) +
    geom_hline(yintercept = 1, linetype = "dashed") +
    scale_x_continuous(breaks = targeting_table$Capacity_Percent) +
    labs(
      title = "Targeting Lift by Campaign Capacity",
      subtitle = "Final Logistic Regression Model on Held-Out Test Data",
      x = "Campaign Capacity (%)",
      y = "Lift over Random Targeting"
    ) +
    theme_minimal()
}

# Plot held-out ROC curves for the two final models.
plot_roc_comparison <- function(logistic_roc, forest_roc) {
  
  ggroc(
    list(
      "Logistic Regression" = logistic_roc,
      "Random Forest" = forest_roc
    ),
    legacy.axes = TRUE
  ) +
    geom_abline(intercept = 0, slope = 1, linetype = "dashed") +
    labs(
      title = "ROC Curve Comparison",
      subtitle = "Held-Out Test Data",
      x = "False Positive Rate",
      y = "True Positive Rate"
    ) +
    scale_color_discrete(name = "Model") +
    theme_minimal()
}

# Plot predicted probabilities against observed subscription rates.
plot_calibration <- function(calibration_table) {
  
  ggplot(
    calibration_table,
    aes(
      x = Average_Predicted_Probability,
      y = Actual_Subscription_Rate
    )
  ) +
    geom_point(size = 3) +
    geom_line() +
    geom_abline(intercept = 0, slope = 1, linetype = "dashed") +
    labs(
      title = "Logistic Regression Probability Calibration",
      subtitle = "Held-Out Test Data",
      x = "Average Predicted Probability",
      y = "Actual Subscription Rate"
    ) +
    theme_minimal()
}


# ------------------------------------------------------------
# 3. Import the Data and Define the Outcome
# ------------------------------------------------------------

# Import the original bank marketing dataset.
bank <- read.csv(
  data_file,
  header = TRUE,
  sep = ";",
  stringsAsFactors = FALSE
)

# Verify the imported dataset.
dim(bank)
str(bank)

# Examine the subscription outcome.
table(bank$y)
round(prop.table(table(bank$y)) * 100, 2)

# Convert the response variable to a factor.
# "no" is the reference category and "yes" is the outcome of interest.
bank$y <- factor(bank$y, levels = c("no", "yes"))


# ------------------------------------------------------------
# 4. Data Quality Checks
# ------------------------------------------------------------

# Count exact duplicate rows.
sum(duplicated(bank))

# Count zero-duration calls and examine their outcomes.
sum(bank$duration == 0)
table(bank$y[bank$duration == 0])

# Examine the default variable because the "yes" category is sparse.
table(bank$default, bank$y)

# Examine previous-contact information.
summary(bank$pdays)
table(bank$pdays == 999)
table(bank$poutcome)

# Compare subscription rates by contact method.
round(prop.table(table(bank$contact, bank$y), margin = 1) * 100, 2)

# Compare subscription rates by previous campaign outcome.
round(prop.table(table(bank$poutcome, bank$y), margin = 1) * 100, 2)


# ------------------------------------------------------------
# 5. Prepare the Modeling Data and Split It
# ------------------------------------------------------------

# Remove variables that are not appropriate for the
# pre-contact targeting model.
#
# duration is excluded because it is known only after the call.
# campaign is excluded because it counts contacts in the current campaign.
# pdays is excluded because 999 is a placeholder; previous and poutcome
# represent previous contact more clearly.
# default is excluded because only three observations are "yes".
predictive_bank <- drop_columns(
  bank,
  c("duration", "campaign", "pdays", "default")
)

# Convert remaining character predictors to factors.
character_variables <- names(predictive_bank)[
  sapply(predictive_bank, is.character)
]

predictive_bank[character_variables] <- lapply(
  predictive_bank[character_variables],
  factor
)

str(predictive_bank)

# Create a stratified 70/30 training and test split.
# Stratification preserves the subscription rate in both datasets.
set.seed(random_seed)

train_rows <- stratified_sample_rows(predictive_bank$y, train_proportion)

train_data <- predictive_bank[train_rows, ]
test_data <- predictive_bank[-train_rows, ]

# Verify dimensions and class distributions.
dim(train_data)
dim(test_data)

round(prop.table(table(train_data$y)) * 100, 2)
round(prop.table(table(test_data$y)) * 100, 2)


# ------------------------------------------------------------
# 6. Examine Predictor Relationships and Redundancy
# ------------------------------------------------------------

# Calculate pairwise correlations among numeric predictors.
numeric_correlations <- cor(
  train_data[sapply(train_data, is.numeric)],
  use = "complete.obs",
  method = "pearson"
)

round(numeric_correlations, 3)

# Identify predictor pairs with absolute correlations above 0.80.
high_pairs <- which(
  abs(numeric_correlations) > 0.80 & upper.tri(numeric_correlations),
  arr.ind = TRUE
)

data.frame(
  Variable_1 = rownames(numeric_correlations)[high_pairs[, 1]],
  Variable_2 = colnames(numeric_correlations)[high_pairs[, 2]],
  Correlation = round(numeric_correlations[high_pairs], 3)
)

# Examine potential redundancy between housing and loan.
table(train_data$housing, train_data$loan)


# ------------------------------------------------------------
# 7. Logistic Regression: Multicollinearity
# ------------------------------------------------------------

# Fit an initial model using all available predictors.
logistic_initial <- glm(y ~ ., data = train_data, family = binomial)
summary(logistic_initial)

# Remove loan because its "unknown" category duplicates housing,
# then calculate generalized variance inflation factors.
logistic_vif_model <- glm(y ~ . - loan, data = train_data, family = binomial)
vif(logistic_vif_model)

# Remove emp.var.rate and nr.employed, which are strongly correlated
# with euribor3m.
reduced_formula <- as.formula(
  paste("y ~ . -", paste(excluded_predictors, collapse = " - "))
)

logistic_reduced <- glm(reduced_formula, data = train_data, family = binomial)
summary(logistic_reduced)

# Recalculate GVIF after removing the correlated predictors.
vif(logistic_reduced)

# Summarize influence and leverage for the reduced model.
influence_summary(logistic_reduced, train_data)


# ------------------------------------------------------------
# 8. Logistic Regression: Predictor Selection
# ------------------------------------------------------------

# Evaluate each predictor with likelihood-ratio tests.
drop1(logistic_reduced, test = "Chisq")

# Remove predictors with limited incremental contribution.
logistic_selected <- update(
  logistic_reduced,
  . ~ . - age - marital - education - housing - previous
)

summary(logistic_selected)

# Compare the selected model with the reduced model.
anova(logistic_selected, logistic_reduced, test = "Chisq")
AIC(logistic_reduced, logistic_selected)


# ------------------------------------------------------------
# 9. Logistic Regression: Interaction Terms
# ------------------------------------------------------------

# Test whether the effect of contact method differs by month.
logistic_contact_month <- update(logistic_selected, . ~ . + contact:month)

anova(logistic_selected, logistic_contact_month, test = "Chisq")
AIC(logistic_selected, logistic_contact_month)

# Test whether the effect of previous outcome varies with euribor3m.
# The AIC gain is too small to justify two more parameters, so this
# interaction is not retained.
logistic_poutcome_euribor <- update(
  logistic_selected,
  . ~ . + poutcome:euribor3m
)

anova(logistic_selected, logistic_poutcome_euribor, test = "Chisq")
AIC(logistic_selected, logistic_poutcome_euribor)


# ------------------------------------------------------------
# 10. Logistic Regression: Cross-Validation and Threshold
# ------------------------------------------------------------

# Create stratified fold assignments for 10-fold cross-validation.
set.seed(random_seed)

fold_id <- assign_stratified_folds(train_data$y, number_of_folds)

table(fold_id, train_data$y)

# Generate out-of-fold probabilities for each logistic model.
cv_prob_reduced <- cross_validated_probabilities(
  reduced_formula, train_data, fold_id
)

cv_prob_selected <- cross_validated_probabilities(
  formula(logistic_selected), train_data, fold_id
)

cv_prob_interaction <- cross_validated_probabilities(
  formula(logistic_contact_month), train_data, fold_id
)

# Compare fixed-formula cross-validated AUC. These values do not validate
# the original predictor and interaction selection process. Section 18
# evaluates an explicitly defined selection procedure inside each fold.
cv_auc_comparison <- data.frame(
  Model = c(
    "Reduced Logistic",
    "Selected Logistic",
    "Selected + Contact x Month"
  ),
  CV_AUC = c(
    auc_value(train_data$y, cv_prob_reduced),
    auc_value(train_data$y, cv_prob_selected),
    auc_value(train_data$y, cv_prob_interaction)
  )
)

cv_auc_comparison

# Select the classification threshold using out-of-fold predictions only.
roc_interaction_cv <- create_roc_curve(train_data$y, cv_prob_interaction)

threshold_results <- select_youden_threshold(roc_interaction_cv)
threshold_results

selected_threshold <- threshold_results$threshold[1]


# ------------------------------------------------------------
# 11. Random Forest: Tuning and Final Model
# ------------------------------------------------------------

# Create the random forest datasets without the excluded predictors.
model_train <- drop_columns(train_data, excluded_predictors)
model_test <- drop_columns(test_data, excluded_predictors)

# Test candidate mtry values using out-of-bag AUC.
rf_tuning_results <- data.frame(
  mtry = rf_mtry_candidates,
  OOB_AUC = sapply(rf_mtry_candidates, oob_auc_for_mtry, data = model_train)
)

rf_tuning_results

# Select the mtry value with the highest out-of-bag AUC.
best_mtry <- rf_tuning_results$mtry[which.max(rf_tuning_results$OOB_AUC)]
best_mtry

# Fit the final random forest using the selected mtry.
set.seed(random_seed)

random_forest_final <- randomForest(
  y ~ .,
  data = model_train,
  ntree = rf_trees,
  mtry = best_mtry,
  importance = TRUE
)

random_forest_final

# Calculate the out-of-bag ROC curve and AUC.
rf_oob_roc <- create_roc_curve(
  model_train$y,
  random_forest_final$votes[, "yes"]
)

rf_oob_auc <- auc(rf_oob_roc)
rf_oob_auc

# Examine predictor importance.
importance(random_forest_final)

# Select the classification threshold using out-of-bag predictions.
rf_threshold_results <- select_youden_threshold(rf_oob_roc)
rf_threshold_results

rf_selected_threshold <- rf_threshold_results$threshold[1]


# ------------------------------------------------------------
# 12. Evaluate Models on the Held-Out Test Set
# ------------------------------------------------------------

# Generate predicted probabilities for both models.
logistic_test_probabilities <- predict(
  logistic_contact_month,
  newdata = test_data,
  type = "response"
)

rf_test_probabilities <- predict(
  random_forest_final,
  newdata = model_test,
  type = "prob"
)[, "yes"]

# Calculate ROC curves and AUC values.
logistic_test_roc <- create_roc_curve(test_data$y, logistic_test_probabilities)
rf_test_roc <- create_roc_curve(model_test$y, rf_test_probabilities)

auc(logistic_test_roc)
auc(rf_test_roc)

# Evaluate both models at the default 0.50 threshold.
classification_metrics(test_data$y, logistic_test_probabilities, 0.50)
classification_metrics(model_test$y, rf_test_probabilities, 0.50)

# Evaluate both models at their selected thresholds.
logistic_metrics_selected <- classification_metrics(
  test_data$y, logistic_test_probabilities, selected_threshold
)

rf_metrics_selected <- classification_metrics(
  model_test$y, rf_test_probabilities, rf_selected_threshold
)

logistic_metrics_selected
rf_metrics_selected

# Calculate Brier scores.
logistic_brier <- brier_score(test_data$y, logistic_test_probabilities)
rf_brier <- brier_score(model_test$y, rf_test_probabilities)

# Summarize the final model comparison.
model_comparison <- data.frame(
  Model = c("Logistic Regression", "Random Forest"),
  Validation_AUC = c(auc(roc_interaction_cv), rf_oob_auc),
  Test_AUC = c(auc(logistic_test_roc), auc(rf_test_roc)),
  Test_Brier = c(logistic_brier, rf_brier),
  Selected_Threshold = c(selected_threshold, rf_selected_threshold),
  rbind(logistic_metrics_selected[, -1], rf_metrics_selected[, -1])
)

model_comparison[, -1] <- round(model_comparison[, -1], 4)
model_comparison

# This is the model retained in the submitted analysis. Section 18
# evaluates a fold-wise selection procedure and a candidate final model.
# Compare those results before deciding whether to change models.


# ------------------------------------------------------------
# 13. Predictive Visualizations
# ------------------------------------------------------------

# Compare held-out ROC curves for both models.
print(plot_roc_comparison(logistic_test_roc, rf_test_roc))

# Plot targeting lift across campaign capacities.
logistic_targeting <- create_targeting_table(
  test_data$y, logistic_test_probabilities, capacity_levels
)

logistic_targeting
print(plot_targeting_lift(logistic_targeting))

# Plot logistic regression probability calibration.
calibration_summary <- create_calibration_table(
  test_data$y, logistic_test_probabilities
)

calibration_summary
print(plot_calibration(calibration_summary))


# ------------------------------------------------------------
# 14. Final Model Validation
# ------------------------------------------------------------

# Compare training, cross-validated, and held-out test AUC
# to assess potential overfitting.
final_training_probabilities <- predict(
  logistic_contact_month,
  newdata = train_data,
  type = "response"
)

auc(create_roc_curve(train_data$y, final_training_probabilities))
auc(roc_interaction_cv)
auc(logistic_test_roc)

# Summarize influence and leverage for the final logistic model.
influence_summary(logistic_contact_month, train_data)


# ------------------------------------------------------------
# 15. Create Predictive Output for Prescriptive Analysis
# ------------------------------------------------------------

# Preserve the original dataset row number as a record identifier.
# The source dataset does not contain a unique customer ID.
predictive_output <- data.frame(
  Record_ID = as.integer(rownames(test_data)),
  Actual_Outcome = test_data$y,
  Predicted_Probability = logistic_test_probabilities,
  Contact_Method = test_data$contact
)

# Rank customers from highest to lowest predicted probability.
predictive_output <- predictive_output[
  order(predictive_output$Predicted_Probability, decreasing = TRUE),
]

predictive_output$Probability_Rank <- seq_len(nrow(predictive_output))

head(predictive_output, 10)

# Validate the predictive output.
nrow(predictive_output)
range(predictive_output$Predicted_Probability)
range(predictive_output$Probability_Rank)

# Stop if the output is unsuitable for the prescriptive analysis.
stopifnot(
  nrow(predictive_output) == nrow(test_data),
  !anyNA(predictive_output$Predicted_Probability),
  !anyDuplicated(predictive_output$Record_ID),
  all(predictive_output$Predicted_Probability >= 0),
  all(predictive_output$Predicted_Probability <= 1),
  identical(
    predictive_output$Probability_Rank,
    seq_len(nrow(predictive_output))
  )
)

# The final export occurs after the fold-wise selection check in Section 19.
# Keep this original prediction table available for that comparison.


# ------------------------------------------------------------
# 16. Temporal Sensitivity Analysis
# ------------------------------------------------------------

# Examine whether the highest-ranked customers are concentrated
# near the end of the original dataset.
top_5_percent <- predictive_output[
  select_top_customers(predictive_output$Predicted_Probability, 0.05),
]

top_after_39000 <- sum(top_5_percent$Record_ID > 39000)

top_after_39000
100 * top_after_39000 / nrow(top_5_percent)

# Fit a sensitivity model that excludes calendar and
# economic-context predictors.
non_temporal_formula <- y ~ job + contact + poutcome

cv_prob_non_temporal <- cross_validated_probabilities(
  non_temporal_formula, train_data, fold_id
)

auc_value(train_data$y, cv_prob_non_temporal)

# Evaluate the sensitivity model on the held-out test set.
non_temporal_model <- glm(
  non_temporal_formula,
  data = train_data,
  family = binomial
)

non_temporal_test_probabilities <- predict(
  non_temporal_model,
  newdata = test_data,
  type = "response"
)

auc_value(test_data$y, non_temporal_test_probabilities)

# Compare targeting lift with the final logistic model.
non_temporal_targeting <- create_targeting_table(
  test_data$y, non_temporal_test_probabilities, capacity_levels
)

data.frame(
  Capacity = capacity_levels,
  Final_Model_Lift = logistic_targeting$Lift,
  Non_Temporal_Model_Lift = non_temporal_targeting$Lift
)


# ------------------------------------------------------------
# 17. Save Figures
# ------------------------------------------------------------

# Save the three report figures to the project directory.
ggsave(
  file.path(project_dir, "revised_run_roc_comparison.png"),
  plot_roc_comparison(logistic_test_roc, rf_test_roc),
  width = 7, height = 5, dpi = 300
)

ggsave(
  file.path(project_dir, "revised_run_targeting_lift.png"),
  plot_targeting_lift(logistic_targeting),
  width = 7, height = 5, dpi = 300
)

ggsave(
  file.path(project_dir, "revised_run_calibration.png"),
  plot_calibration(calibration_summary),
  width = 7, height = 5, dpi = 300
)


# ------------------------------------------------------------
# 18. Fold-wise Predictor Selection and Interaction Testing
# ------------------------------------------------------------

# Fixed exclusions are the original analysis decisions; they are not
# reselected inside folds. Main effects are selected by backward likelihood
# ratio tests (remove the largest p-value above 0.05, one term at a time).
# Both original interaction candidates are tested separately against the
# selected main-effects model. Keep the one with the lowest AIC only when
# p < 0.05 and AIC improves by at least 2. This is an explicit new rule;
# it is not an exact reconstruction of the original judgment-based selection.

select_pipeline <- function(d) {
  omit <- c("y", "loan", "emp.var.rate", "nr.employed")
  terms_left <- setdiff(names(d), omit)
  model <- glm(reformulate(terms_left, response = "y"),
               data = d, family = binomial)
  if (!model$converged || anyNA(coef(model)))
    stop("Initial model did not converge or has aliased coefficients.")
  removed <- character(0)
  repeat {
    tests <- drop1(model, test = "Chisq")
    p <- tests[-1, "Pr(>Chi)"]
    names(p) <- rownames(tests)[-1]
    if (anyNA(p)) stop("A main-effect likelihood-ratio test has no p-value.")
    if (!length(p) || max(p) <= 0.05) break
    worst <- names(p)[which.max(p)]
    removed <- c(removed, worst)
    terms_left <- setdiff(terms_left, worst)
    model <- glm(reformulate(terms_left, response = "y"),
                 data = d, family = binomial)
    if (!model$converged || anyNA(coef(model)))
      stop("Selected main-effects model did not converge or is aliased.")
  }
  base <- model
  candidates <- list(c("contact", "month"), c("poutcome", "euribor3m"))
  details <- data.frame(interaction = character(), p_value = numeric(),
                        aic_improvement = numeric(), eligible = logical())
  fitted <- list()
  for (pair in candidates) {
    label <- paste(pair, collapse = ":")
    if (!all(pair %in% terms_left)) {
      details <- rbind(details, data.frame(interaction = label, p_value = NA,
                                           aic_improvement = NA, eligible = FALSE))
      next
    }
    candidate <- glm(reformulate(c(terms_left, label), response = "y"),
                     data = d, family = binomial)
    if (!candidate$converged || anyNA(coef(candidate)))
      stop(paste("Interaction model did not converge or is aliased:", label))
    lr <- anova(base, candidate, test = "Chisq")
    p_value <- lr$`Pr(>Chi)`[2]
    gain <- AIC(base) - AIC(candidate)
    if (is.na(p_value)) stop(paste("No interaction test p-value:", label))
    eligible <- p_value < 0.05 && gain >= 2
    details <- rbind(details, data.frame(interaction = label, p_value = p_value,
                                         aic_improvement = gain, eligible = eligible))
    fitted[[label]] <- candidate
  }
  accepted <- details[details$eligible, , drop = FALSE]
  chosen <- "none"
  if (nrow(accepted)) {
    chosen <- accepted$interaction[which.max(accepted$aic_improvement)]
    model <- fitted[[chosen]]
  }
  list(model = model, main_effects = terms_left, removed = removed,
       interaction = chosen, tests = details)
}

# One out-of-fold probability per training observation.
cv_pipeline_prob <- rep(NA_real_, nrow(train_data))
fold_results <- vector("list", length(unique(fold_id)))
for (f in sort(unique(fold_id))) {
  cat("Running fold", f, "of", length(unique(fold_id)), "\n")
  fit <- select_pipeline(train_data[fold_id != f, , drop = FALSE])
  cv_pipeline_prob[fold_id == f] <- predict(
    fit$model, newdata = train_data[fold_id == f, , drop = FALSE],
    type = "response")
  fold_results[[f]] <- fit
  cat("Main effects:", paste(fit$main_effects, collapse = ", "), "\n")
  cat("Interaction:", fit$interaction, "\n")
  print(fit$tests)
}
stopifnot(all(is.finite(cv_pipeline_prob)))

cat("\n--- Cross-validation: original fixed formula vs new selection procedure ---\n")
print(data.frame(
  Method = c("Original fixed contact-by-month formula",
             "New fold-wise selection procedure"),
  CV_AUC = c(auc_value(train_data$y, cv_prob_interaction),
             auc_value(train_data$y, cv_pipeline_prob)),
  CV_Brier = c(brier_score(train_data$y, cv_prob_interaction),
               brier_score(train_data$y, cv_pipeline_prob))))
cat("\nInteraction selection frequency across folds:\n")
print(table(vapply(fold_results, function(x) x$interaction, character(1))))
cat("\nMain-effect selection frequency across folds:\n")
print(sort(table(unlist(lapply(fold_results, function(x) x$main_effects))),
           decreasing = TRUE))

# Apply the identical rule once to the entire training set for a candidate
# final model. The test set is not involved in selection.
full_fit <- select_pipeline(train_data)
cat("\n--- Candidate final model ---\n")
print(formula(full_fit$model))
cat("Removed:", paste(full_fit$removed, collapse = ", "), "\n")
print(full_fit$tests)

# Choose a threshold from the new procedure's out-of-fold probabilities.
# Its apparent threshold performance on these same probabilities is optimistic.
threshold_table <- select_youden_threshold(create_roc_curve(train_data$y, cv_pipeline_prob))
new_threshold <- threshold_table$threshold[1]
new_test_prob <- predict(full_fit$model, newdata = test_data, type = "response")
old_test_prob <- predict(logistic_contact_month, newdata = test_data, type = "response")
stopifnot(all(is.finite(new_test_prob)), all(is.finite(old_test_prob)))
cat("\n--- Test-set comparison (interpret as exploratory after prior test use) ---\n")
print(data.frame(Model = c("Submitted logistic", "New selection procedure"),
                 AUC = c(auc_value(test_data$y, old_test_prob),
                         auc_value(test_data$y, new_test_prob)),
                 Brier = c(brier_score(test_data$y, old_test_prob),
                           brier_score(test_data$y, new_test_prob))))
cat("New threshold and classification measures:\n")
print(classification_metrics(test_data$y, new_test_prob, new_threshold))
cat("\nTargeting performance of new model:\n")
print(create_targeting_table(test_data$y, new_test_prob, capacity_levels))
cat("\nChanges in predicted probabilities:\n")
print(summary(new_test_prob - old_test_prob))
cat("Correlation between original and new probabilities:",
    cor(old_test_prob, new_test_prob), "\n")
cat("Top 10% overlap:\n")
n <- ceiling(nrow(test_data) * 0.10)
old_top <- order(old_test_prob, decreasing = TRUE)[seq_len(n)]
new_top <- order(new_test_prob, decreasing = TRUE)[seq_len(n)]
print(data.frame(contacts = n, common = length(intersect(old_top, new_top)),
                 proportion_common = length(intersect(old_top, new_top)) / n,
                 old_expected = sum(old_test_prob[old_top]),
                 new_expected = sum(new_test_prob[new_top])))



# ------------------------------------------------------------
# 19. Save Revised Validation Results for Final Report Review
# ------------------------------------------------------------

# Save a concise validation audit and the single final prescriptive input.
validation_review <- data.frame(
  Procedure = c("Original fixed formula", "Fold-wise selection"),
  CV_AUC = c(auc_value(train_data$y, cv_prob_interaction),
             auc_value(train_data$y, cv_pipeline_prob)),
  CV_Brier = c(brier_score(train_data$y, cv_prob_interaction),
               brier_score(train_data$y, cv_pipeline_prob)),
  Test_AUC = c(auc_value(test_data$y, old_test_prob),
               auc_value(test_data$y, new_test_prob)),
  Test_Brier = c(brier_score(test_data$y, old_test_prob),
                 brier_score(test_data$y, new_test_prob))
)

interaction_frequency <- as.data.frame(
  table(vapply(fold_results, function(x) x$interaction, character(1)))
)
names(interaction_frequency) <- c("Interaction", "Folds_Selected")

new_targeting_review <- create_targeting_table(
  test_data$y, new_test_prob, capacity_levels
)

# Confirm the newly selected model reproduces the submitted specification.
# Do not silently export probabilities if fold-wise selection changes the model.
stopifnot(
  identical(sort(names(coef(full_fit$model))),
            sort(names(coef(logistic_contact_month)))),
  isTRUE(all.equal(as.numeric(new_test_prob),
                   as.numeric(logistic_test_probabilities),
                   tolerance = 1e-12))
)

# Use an unambiguous, stable record-order tie break in the export.
predictive_output <- predictive_output[
  order(-predictive_output$Predicted_Probability,
        predictive_output$Record_ID),
]
predictive_output$Probability_Rank <- seq_len(nrow(predictive_output))

# Write the file the prescriptive script expects only after all checks pass.
write.csv(predictive_output, output_file, row.names = FALSE)

write.csv(validation_review,
          file.path(project_dir, "final_predictive_validation_comparison.csv"),
          row.names = FALSE)
write.csv(interaction_frequency,
          file.path(project_dir, "final_predictive_interaction_frequency.csv"),
          row.names = FALSE)
write.csv(new_targeting_review,
          file.path(project_dir, "final_predictive_new_targeting.csv"),
          row.names = FALSE)

cat("\n========== FINAL PREDICTIVE REVIEW ==========\n")
print(validation_review, row.names = FALSE)
cat("\nInteraction frequencies:\n")
print(interaction_frequency, row.names = FALSE)
cat("\nNew model formula:\n")
print(formula(full_fit$model))
cat("\nNew model targeting results:\n")
print(new_targeting_review, row.names = FALSE)
cat("\nFiles saved in:", project_dir, "\n")
cat("Final prescriptive input written:", output_file, "\n")
cat("IMPORTANT: Historical test-set reuse means the new test comparison is exploratory.\n")
