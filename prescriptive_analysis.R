# ============================================================
# DSCI 726 - Operational Analytics
# Prescriptive Analysis: Bank Marketing Campaign
# Awuonda Rubby
# ============================================================


# ------------------------------------------------------------
# 1. Setup
# ------------------------------------------------------------

# Load packages used in the prescriptive analysis.
library(lpSolve)
library(ggplot2)

# Locate the predictions exported by the predictive script.
predictions_file <- file.path(
  getwd(),
  "predictive_output_for_prescriptive_analysis.csv"
)

if (!file.exists(predictions_file)) {
  cat("Select the predictive output CSV with predicted probabilities.\n")
  predictions_file <- file.choose()
}

# Save all outputs next to the predictions file.
project_dir <- dirname(predictions_file)

# Define settings used throughout the analysis.
random_seed          <- 726
base_capacity        <- 0.10
capacity_levels      <- round(seq(0.05, 0.50, by = 0.05), 2)
memo_capacity_levels <- c(0.05, 0.10, 0.20, 0.30)
cellular_limit_sweep <- round(seq(0.50, 1.00, by = 0.05), 2)
error_levels         <- c(0.10, 0.25, 0.50)
error_trials         <- 200


# ------------------------------------------------------------
# 2. Helper Functions
# ------------------------------------------------------------

# Convert a capacity share to a whole number of contacts.
capacity_count <- function(share, n) {
  ceiling(share * n)
}

# Solve the binary integer program for one scenario.
solve_contact_plan <- function(data, capacity, cellular_limit = NULL) {
  
  constraint_matrix <- matrix(1, nrow = 1, ncol = nrow(data))
  constraint_rhs <- capacity
  
  if (!is.null(cellular_limit)) {
    is_cellular <- as.numeric(data$Contact_Method == "cellular")
    constraint_matrix <- rbind(constraint_matrix, is_cellular)
    constraint_rhs <- c(constraint_rhs, cellular_limit)
  }
  
  start_time <- Sys.time()
  
  fit <- lp(
    direction = "max",
    objective.in = data$Predicted_Probability,
    const.mat = constraint_matrix,
    const.dir = rep("<=", length(constraint_rhs)),
    const.rhs = constraint_rhs,
    all.bin = TRUE
  )
  
  stopifnot(fit$status == 0)
  
  list(
    selected = fit$solution > 0.5,
    objective = fit$objval,
    seconds = as.numeric(difftime(Sys.time(), start_time, units = "secs"))
  )
}

# Select customers by rank under the same limits.
select_by_rank <- function(data, capacity, cellular_limit = NULL) {
  
  ranked <- order(-data$Predicted_Probability, data$Record_ID)
  is_cellular <- data$Contact_Method[ranked] == "cellular"
  
  eligible <- rep(TRUE, length(ranked))
  if (!is.null(cellular_limit)) {
    eligible <- !is_cellular | cumsum(is_cellular) <= cellular_limit
  }
  
  selected <- logical(nrow(data))
  selected[head(ranked[eligible], capacity)] <- TRUE
  selected
}

# Summarize one solved scenario in a single row.
summarize_plan <- function(data, plan, capacity, cellular_limit, label) {
  
  chosen <- data[plan$selected, ]
  
  data.frame(
    Scenario = label,
    Capacity_Share = capacity / nrow(data),
    Capacity = capacity,
    Cellular_Limit = ifelse(is.null(cellular_limit), NA, cellular_limit),
    Contacts = nrow(chosen),
    Cellular_Contacts = sum(chosen$Contact_Method == "cellular"),
    Telephone_Contacts = sum(chosen$Contact_Method == "telephone"),
    Expected_Subscriptions = plan$objective,
    Actual_Subscriptions = sum(chosen$Subscribed),
    Random_Expected = capacity * mean(data$Predicted_Probability),
    Random_Actual = capacity * mean(data$Subscribed),
    Solve_Seconds = plan$seconds
  )
}

# Solve one scenario and summarize it.
solve_and_summarize <- function(data, capacity, cellular_limit, label) {
  
  plan <- solve_contact_plan(data, capacity, cellular_limit)
  summarize_plan(data, plan, capacity, cellular_limit, label)
}

# Solve the two scenarios at one capacity share.
solve_capacity_scenarios <- function(data, share, cellular_share) {
  
  capacity <- capacity_count(share, nrow(data))
  cellular_limit <- floor(cellular_share * capacity)
  
  rbind(
    solve_and_summarize(data, capacity, NULL, "Capacity only"),
    solve_and_summarize(data, capacity, cellular_limit, "With cellular limit")
  )
}

# Calculate the expected subscriptions gained per added contact.
marginal_value <- function(results) {
  
  data.frame(
    Scenario = results$Scenario[-1],
    Capacity_Share = results$Capacity_Share[-1],
    Marginal_Per_Contact = diff(results$Expected_Subscriptions) / diff(results$Capacity)
  )
}

# Simulate multiplicative errors in the predicted probabilities.
simulate_probability_error <- function(data, base_selected, error_sd, trials) {
  
  probability <- data$Predicted_Probability
  base_rows <- which(base_selected)
  base_value <- sum(probability[base_rows])
  
  trial_results <- sapply(seq_len(trials), function(trial) {
    noisy <- probability * exp(rnorm(length(probability), 0, error_sd))
    chosen <- order(-noisy)[seq_along(base_rows)]
    c(
      overlap = mean(chosen %in% base_rows),
      loss = base_value - sum(probability[chosen])
    )
  })
  
  data.frame(
    Error_SD = error_sd,
    Mean_Overlap = mean(trial_results["overlap", ]),
    Minimum_Overlap = min(trial_results["overlap", ]),
    Mean_Loss = mean(trial_results["loss", ]),
    Mean_Loss_Percent = 100 * mean(trial_results["loss", ]) / base_value
  )
}

# Define the shared chart theme.
report_theme <- function() {
  theme_minimal(base_size = 12) + theme(legend.position = "bottom")
}

# Label a share axis as percentages.
percent_labels <- function(x) {
  paste0(100 * x, "%")
}

# Save one report figure to the project directory.
save_figure <- function(file_name, plot) {
  ggsave(
    file.path(project_dir, file_name), plot,
    width = 7, height = 4.5, dpi = 300, bg = "white"
  )
}


# ------------------------------------------------------------
# 3. Import and Verify the Predictions
# ------------------------------------------------------------

predictions <- read.csv(predictions_file, stringsAsFactors = FALSE)

# Verify the imported predictions.
dim(predictions)
head(predictions)

# Convert the outcome to 1 for yes and 0 for no.
predictions$Subscribed <- as.integer(predictions$Actual_Outcome == "yes")

# Stop if the file cannot support the optimization.
stopifnot(
  all(c("Record_ID", "Actual_Outcome", "Predicted_Probability",
        "Contact_Method") %in% names(predictions)),
  !anyNA(predictions$Predicted_Probability),
  !anyDuplicated(predictions$Record_ID),
  all(predictions$Predicted_Probability > 0),
  all(predictions$Predicted_Probability <= 1),
  all(predictions$Contact_Method %in% c("cellular", "telephone"))
)

n_customers <- nrow(predictions)
mean_probability <- mean(predictions$Predicted_Probability)

# Summarize the probabilities and the channel mix.
summary(predictions$Predicted_Probability)
channel_mix <- prop.table(table(predictions$Contact_Method))
channel_mix

# Set a hypothetical scenario limit at the historical cellular share.
# The share does not measure the bank's actual channel capacity.
cellular_share <- as.numeric(channel_mix["cellular"])
cellular_share


# ------------------------------------------------------------
# 4. Solve the Base Case
# ------------------------------------------------------------

# Decision variable: x_i = 1 if customer i is contacted, 0 otherwise.
# Objective: maximize the sum of p_i * x_i.
# Constraint: the sum of x_i is at most the contact capacity.

base_count <- capacity_count(base_capacity, n_customers)
base_count

base_plan <- solve_contact_plan(predictions, base_count)
base_summary <- summarize_plan(predictions, base_plan, base_count, NULL, "Capacity only")
base_summary

# Verify the solver against the ranking method.
rank_selected <- select_by_rank(predictions, base_count)
all.equal(base_plan$objective, sum(predictions$Predicted_Probability[rank_selected]))
identical(base_plan$selected, rank_selected)

# Verify binary decisions and compliance with capacity.
stopifnot(
  all(base_plan$selected %in% c(TRUE, FALSE)),
  sum(base_plan$selected) == base_count
)

# Find the next customer the plan would add.
next_in_rank <- order(-predictions$Predicted_Probability, predictions$Record_ID)[base_count + 1]
predictions$Predicted_Probability[next_in_rank]


# ------------------------------------------------------------
# 5. Check the Constraints
# ------------------------------------------------------------

# Count the base-case contacts by channel.
table(predictions$Contact_Method[base_plan$selected])

# Set the scenario cellular limit at the base capacity.
base_cellular_limit <- floor(cellular_share * base_count)
base_cellular_limit

# Check whether the capacity-only plan exceeds the cellular limit.
sum(predictions$Contact_Method[base_plan$selected] == "cellular") > base_cellular_limit

# A telephone limit equal to capacity cannot bind, so it is redundant.
# Every probability is positive, so capacity binds and equality adds nothing.


# ------------------------------------------------------------
# 6. Scenario: Cellular Limit at Base Capacity
# ------------------------------------------------------------

limit_summary <- solve_and_summarize(
  predictions, base_count, base_cellular_limit, "With cellular limit"
)
limit_summary

# Verify the scenario against the ranking method.
limit_rank <- select_by_rank(predictions, base_count, base_cellular_limit)
all.equal(limit_summary$Expected_Subscriptions,
          sum(predictions$Predicted_Probability[limit_rank]))

# Calculate the cost of the cellular limit.
base_summary$Expected_Subscriptions - limit_summary$Expected_Subscriptions
base_summary$Actual_Subscriptions - limit_summary$Actual_Subscriptions

# Calculate the value of one more cellular slot under the limit.
more_cellular <- solve_contact_plan(predictions, base_count, base_cellular_limit + 1)
more_cellular$objective - limit_summary$Expected_Subscriptions

# Calculate the value of one more contact under the limit.
more_capacity <- solve_contact_plan(predictions, base_count + 1, base_cellular_limit)
more_capacity$objective - limit_summary$Expected_Subscriptions


# ------------------------------------------------------------
# 7. Sensitivity to Contact Capacity
# ------------------------------------------------------------

capacity_results <- do.call(
  rbind,
  lapply(capacity_levels, solve_capacity_scenarios,
         data = predictions, cellular_share = cellular_share)
)

capacity_results$Expected_Lift <- capacity_results$Expected_Subscriptions /
  capacity_results$Random_Expected
capacity_results$Actual_Lift <- capacity_results$Actual_Subscriptions /
  capacity_results$Random_Actual

# Verify every scenario against the ranking method.
for (i in seq_len(nrow(capacity_results))) {
  row <- capacity_results[i, ]
  limit <- if (is.na(row$Cellular_Limit)) NULL else row$Cellular_Limit
  stopifnot(isTRUE(all.equal(
    row$Expected_Subscriptions,
    sum(predictions$Predicted_Probability[
      select_by_rank(predictions, row$Capacity, limit)
    ])
  )))
}

# Report the four capacity levels used in the predictive memo.
memo_counts <- capacity_count(memo_capacity_levels, n_customers)
memo_table <- capacity_results[
  capacity_results$Capacity %in% memo_counts,
  c("Scenario", "Capacity", "Cellular_Contacts", "Telephone_Contacts",
    "Expected_Subscriptions", "Actual_Subscriptions",
    "Random_Expected", "Random_Actual", "Expected_Lift", "Actual_Lift")
]
memo_table

# Calculate the marginal subscriptions per added contact.
marginal_results <- do.call(
  rbind,
  lapply(split(capacity_results, capacity_results$Scenario), marginal_value)
)
rownames(marginal_results) <- NULL
marginal_results

# Calculate the expected cost of the cellular limit at each capacity.
only_rows <- capacity_results[capacity_results$Scenario == "Capacity only", ]
limit_rows <- capacity_results[capacity_results$Scenario == "With cellular limit", ]
data.frame(
  Capacity_Share = only_rows$Capacity_Share,
  Expected_Cost = only_rows$Expected_Subscriptions - limit_rows$Expected_Subscriptions,
  Actual_Cost = only_rows$Actual_Subscriptions - limit_rows$Actual_Subscriptions
)


# ------------------------------------------------------------
# 8. Sensitivity to the Cellular Limit
# ------------------------------------------------------------

# Vary the cellular limit as a share of the base capacity.
channel_results <- do.call(rbind, lapply(cellular_limit_sweep, function(share) {
  result <- solve_and_summarize(
    predictions, base_count, floor(share * base_count), "Cellular limit sweep"
  )
  result$Cellular_Limit_Share <- share
  result
}))

channel_results[, c("Cellular_Limit_Share", "Cellular_Limit", "Cellular_Contacts",
                    "Telephone_Contacts", "Expected_Subscriptions",
                    "Actual_Subscriptions")]

# Find the smallest limit that matches the capacity-only plan.
base_cellular_contacts <- sum(predictions$Contact_Method[base_plan$selected] == "cellular")
base_cellular_contacts
100 * base_cellular_contacts / base_count


# ------------------------------------------------------------
# 9. Sensitivity to Errors in the Probabilities
# ------------------------------------------------------------

# Multiply each probability by a lognormal multiplier and reselect the list.
# Draw the log of each multiplier from a normal with mean 0 and sd = Error_SD.
# Measure each new list against the original probabilities.
set.seed(random_seed)

error_results <- do.call(
  rbind,
  lapply(error_levels, simulate_probability_error,
         data = predictions, base_selected = base_plan$selected,
         trials = error_trials)
)

error_results


# ------------------------------------------------------------
# 10. Benchmark Against Random Selection
# ------------------------------------------------------------

# Calculate random selection as capacity times the average rate.
# The expected value uses the mean predicted probability.
# The actual value uses the held-out subscription rate.
# Neither value comes from an observed random campaign.
benchmark <- data.frame(
  Method = c("Random selection", "Model-based selection"),
  Expected_Subscriptions = c(base_summary$Random_Expected,
                             base_summary$Expected_Subscriptions),
  Actual_Subscriptions = c(base_summary$Random_Actual,
                           base_summary$Actual_Subscriptions)
)

benchmark$Expected_Lift <- benchmark$Expected_Subscriptions /
  benchmark$Expected_Subscriptions[1]
benchmark$Actual_Lift <- benchmark$Actual_Subscriptions /
  benchmark$Actual_Subscriptions[1]
benchmark

# Count the base-case customers from records after row 39,000.
sum(predictions$Record_ID[base_plan$selected] > 39000)
mean(predictions$Record_ID[base_plan$selected] > 39000)


# ------------------------------------------------------------
# 11. Prescriptive Visualizations
# ------------------------------------------------------------

plot_colors <- c(
  "Capacity only" = "#1F5FA8",
  "With cellular limit" = "#C4661F",
  "Random selection" = "#6B6B6B"
)

# Plot expected subscriptions against contact capacity.
random_line <- data.frame(
  Capacity_Share = only_rows$Capacity_Share,
  Expected_Subscriptions = only_rows$Random_Expected,
  Scenario = "Random selection"
)

plot_capacity <- ggplot(
  rbind(
    capacity_results[, c("Capacity_Share", "Expected_Subscriptions", "Scenario")],
    random_line
  ),
  aes(Capacity_Share, Expected_Subscriptions, color = Scenario, linetype = Scenario)
) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  scale_color_manual(values = plot_colors) +
  scale_linetype_manual(values = c("Capacity only" = "solid",
                                   "With cellular limit" = "dashed",
                                   "Random selection" = "dotted")) +
  scale_x_continuous(labels = percent_labels) +
  labs(
    title = "Expected Subscriptions by Contact Capacity",
    x = "Contact capacity (share of customers)",
    y = "Expected subscriptions",
    color = NULL, linetype = NULL
  ) +
  report_theme()

print(plot_capacity)

# Plot the marginal subscriptions per added contact.
plot_marginal <- ggplot(
  marginal_results,
  aes(Capacity_Share, Marginal_Per_Contact, color = Scenario, linetype = Scenario)
) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  geom_hline(yintercept = mean_probability, color = plot_colors["Random selection"],
             linetype = "dotted") +
  scale_color_manual(values = plot_colors) +
  scale_linetype_manual(values = c("Capacity only" = "solid",
                                   "With cellular limit" = "dashed")) +
  scale_x_continuous(labels = percent_labels) +
  labs(
    title = "Marginal Value of an Added Contact",
    subtitle = paste0("Dotted line shows the random-selection value per contact.\n",
                      "The hypothetical cellular limit grows with capacity."),
    x = "Contact capacity (share of customers)",
    y = "Expected subscriptions per added contact",
    color = NULL, linetype = NULL
  ) +
  report_theme()

print(plot_marginal)

# Plot the channel mix against the cellular limit.
channel_long <- data.frame(
  Cellular_Limit_Share = rep(channel_results$Cellular_Limit_Share, 2),
  Contacts = c(channel_results$Cellular_Contacts, channel_results$Telephone_Contacts),
  Channel = rep(c("Cellular", "Telephone"), each = nrow(channel_results))
)

plot_channel <- ggplot(channel_long, aes(Cellular_Limit_Share, Contacts, fill = Channel)) +
  geom_col(width = 0.04) +
  scale_fill_manual(values = c("Cellular" = "#1F5FA8", "Telephone" = "#C4661F")) +
  scale_x_continuous(labels = percent_labels) +
  labs(
    title = "Channel Mix by Cellular Limit",
    subtitle = paste0("Contact capacity fixed at ", 100 * base_capacity, "% of customers"),
    x = "Cellular limit (share of capacity)",
    y = "Customers contacted",
    fill = NULL
  ) +
  report_theme()

print(plot_channel)

# Plot expected subscriptions against the cellular limit.
plot_channel_value <- ggplot(
  channel_results,
  aes(Cellular_Limit_Share, Expected_Subscriptions)
) +
  geom_line(linewidth = 1, color = plot_colors["Capacity only"]) +
  geom_point(size = 2, color = plot_colors["Capacity only"]) +
  geom_hline(yintercept = base_summary$Expected_Subscriptions,
             linetype = "dotted", color = plot_colors["Random selection"]) +
  scale_x_continuous(labels = percent_labels) +
  labs(
    title = "Expected Subscriptions by Cellular Limit",
    subtitle = "Dotted line shows the capacity-only plan",
    x = "Cellular limit (share of capacity)",
    y = "Expected subscriptions"
  ) +
  report_theme()

print(plot_channel_value)

# Plot the share of the base list kept under probability errors.
plot_error <- ggplot(error_results, aes(factor(Error_SD), 100 * Mean_Overlap)) +
  geom_col(fill = plot_colors["Capacity only"], width = 0.5) +
  geom_text(aes(label = paste0(round(100 * Mean_Overlap, 1), "%")), vjust = -0.5) +
  scale_y_continuous(limits = c(0, 100)) +
  labs(
    title = "Base Contact List Retained Under Probability Errors",
    subtitle = paste0("Mean of ", error_trials, " trials at ", 100 * base_capacity,
                      "% capacity. The noise is assumed, not measured."),
    x = "Noise level (standard deviation of the log of each multiplier)",
    y = "Customers kept from the base list (%)"
  ) +
  report_theme()

print(plot_error)


# ------------------------------------------------------------
# 12. Save Tables and Figures
# ------------------------------------------------------------

# Save the result tables.
write.csv(capacity_results, file.path(project_dir, "prescriptive_capacity_results.csv"),
          row.names = FALSE)
write.csv(channel_results, file.path(project_dir, "prescriptive_channel_results.csv"),
          row.names = FALSE)
write.csv(error_results, file.path(project_dir, "prescriptive_error_results.csv"),
          row.names = FALSE)
write.csv(marginal_results, file.path(project_dir, "prescriptive_marginal_results.csv"),
          row.names = FALSE)

# Save the base-case contact list.
write.csv(predictions[base_plan$selected, ],
          file.path(project_dir, "prescriptive_base_contact_list.csv"),
          row.names = FALSE)

# Save the five report figures.
save_figure("fig_expected_by_capacity.png", plot_capacity)
save_figure("fig_marginal_value.png", plot_marginal)
save_figure("fig_channel_mix.png", plot_channel)
save_figure("fig_expected_by_cellular_limit.png", plot_channel_value)
save_figure("fig_probability_error.png", plot_error)


# ------------------------------------------------------------
# 13. Scenario: Hypothetical Contact-Time Budget
# ------------------------------------------------------------

# Reuse the predictions already imported above.
pred <- predictions
set.seed(random_seed)

cat('Select the original bank-additional-full.csv dataset, not the prediction file.\n')
bank <- read.csv(file.choose(), sep = ';', stringsAsFactors = FALSE)
required <- c('Record_ID', 'Actual_Outcome', 'Predicted_Probability', 'Contact_Method')
stopifnot(all(required %in% names(pred)), 'poutcome' %in% names(bank),
          !anyNA(pred$Record_ID), !anyDuplicated(pred$Record_ID),
          all(pred$Record_ID == as.integer(pred$Record_ID)),
          all(pred$Record_ID >= 1 & pred$Record_ID <= nrow(bank)),
          all(pred$Actual_Outcome == bank$y[pred$Record_ID]),
          all(pred$Contact_Method == bank$contact[pred$Record_ID]),
          all(is.finite(pred$Predicted_Probability)),
          all(pred$Predicted_Probability >= 0 & pred$Predicted_Probability <= 1))

# Illustrative preparation-plus-contact time, known before making this call:
# nonexistent 2 minutes, failure 3 minutes, success 4 minutes.
# Rationale: handling prior outcomes could require different preparation;
# actual times are unavailable and these values are NOT measured or verified.
prior <- bank$poutcome[pred$Record_ID]
stopifnot(all(prior %in% c('nonexistent', 'failure', 'success')))
time <- unname(c(nonexistent = 2, failure = 3, success = 4)[prior])
p <- pred$Predicted_Probability
y <- as.integer(pred$Actual_Outcome == 'yes')
n <- nrow(pred)
capacity <- capacity_count(base_capacity, n)

# 85% of the original top-probability plan's assumed time makes the
# scenario restrictive. This budget is hypothetical, not a bank estimate.
top <- order(-p, pred$Record_ID)[seq_len(capacity)]
baseline_time <- sum(time[top])
time_budget <- floor(0.85 * baseline_time)

fit <- lp(direction = 'max', objective.in = p,
          const.mat = rbind(rep(1, n), time),
          const.dir = c('<=', '<='),
          const.rhs = c(capacity, time_budget), all.bin = TRUE)
if (fit$status != 0) stop(paste('Solver did not report an optimal solution. Status:', fit$status))
chosen <- which(fit$solution > 0.5)
stopifnot(length(chosen) <= capacity, sum(time[chosen]) <= time_budget)

# Random feasible benchmark: sample a random order, accept affordable
# customers until capacity is reached or all remaining customers are examined.
# It is a particular random policy, not a uniform draw of all feasible plans.
random_plan <- function() {
  permutation <- sample.int(n)
  selected <- integer(capacity)
  used <- 0L
  count <- 0L
  for (i in permutation) {
    if (count == capacity) break
    if (used + time[i] <= time_budget) {
      count <- count + 1L
      selected[count] <- i
      used <- used + time[i]
    }
  }
  selected[seq_len(count)]
}
random_results <- replicate(200, {
  ids <- random_plan()
  c(Contacts = length(ids), Time = sum(time[ids]),
    Expected = sum(p[ids]), Actual = sum(y[ids]))
})
comparison <- data.frame(
  Scenario = c('Capacity only', 'Capacity + assumed time budget',
               'Random feasible policy (mean of 200)'),
  Contacts = c(length(top), length(chosen), mean(random_results['Contacts', ])),
  Assumed_Minutes = c(sum(time[top]), sum(time[chosen]), mean(random_results['Time', ])),
  Expected_Subscriptions = c(sum(p[top]), sum(p[chosen]), mean(random_results['Expected', ])),
  Historical_Subscriptions = c(sum(y[top]), sum(y[chosen]), mean(random_results['Actual', ]))
)
cat('\nAssumed minutes by previous outcome:\n')
print(table(Prior_Outcome = prior, Assumed_Minutes = time))
cat('\nCapacity:', capacity, '| Time budget:', time_budget,
    'minutes | Capacity-only time:', baseline_time, 'minutes\n')
print(comparison, row.names = FALSE)
cat('\nExpected subscriptions forgone compared with capacity only:',
    sum(p[top]) - sum(p[chosen]), '\n')
cat('Contacts shared with capacity-only plan:', length(intersect(top, chosen)), '\n')
cat('Optimized expected subscriptions divided by random mean:',
    sum(p[chosen]) / mean(random_results['Expected', ]), '\n')
cat('\nHistorical outcomes are descriptive, not causal effects.\n')
cat('Share the complete results and any warnings before reporting findings.\n')

# Save the new scenario results and contact list.
write.csv(comparison, file.path(project_dir, "prescriptive_time_budget_comparison.csv"),
          row.names = FALSE)
write.csv(pred[chosen, ], file.path(project_dir, "prescriptive_time_budget_contact_list.csv"),
          row.names = FALSE)

# Visualize expected subscriptions under each scenario.
# The capacity-only plan does not need to satisfy the time budget.
plot_data <- comparison
plot_data$Label <- factor(
  c("Capacity only", "Capacity + time limit", "Random (200 trials)"),
  levels = c("Random (200 trials)", "Capacity + time limit", "Capacity only")
)
plot_time_budget <- ggplot(plot_data, aes(x = Label, y = Expected_Subscriptions)) +
  geom_col(fill = "#1F5FA8", width = 0.65) +
  geom_text(aes(label = sprintf("%.1f", Expected_Subscriptions)), hjust = -0.2) +
  coord_flip(clip = "off") +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(title = "Expected Subscriptions by Scenario",
       subtitle = "Time-limited and random plans share both limits",
       caption = "The capacity-only plan exceeds the assumed time limit.",
       x = NULL, y = "Expected subscriptions") +
  report_theme() +
  theme(plot.title = element_text(size = 14),
        plot.subtitle = element_text(size = 10),
        plot.caption = element_text(size = 9))
print(plot_time_budget)
ggsave(file.path(project_dir, "fig_time_budget_comparison.png"),
       plot_time_budget, width = 8.5, height = 4.5, dpi = 300, bg = "white")

