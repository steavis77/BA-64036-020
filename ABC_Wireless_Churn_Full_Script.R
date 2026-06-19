################################################################################
# ABC Wireless Churn Prediction - Group Project First Pass
# Author: Steve Lambert / Group Project Team
# Purpose:
#   1. Load and explore ABC Wireless churn data
#   2. Clean and transform predictor variables
#   3. Build and compare logistic regression and CART decision tree models
#   4. Select a champion model
#   5. Score Customers_To_Predict.RData and create Churn_Prob
#   6. Save report-ready tables, plots, models, and the required Group_X.RData file
#
# How to use:
#   - Put this script in the same folder as:
#       Churn_Train.csv or Churn_Training.csv
#       Customers_To_Predict.RData
#   - Update group_number below before final submission.
#   - Run this whole script from RStudio.
################################################################################

# ============================== USER SETTINGS ==================================

group_number <- "X"  # Replace X with your assigned group number, e.g., "7".
set.seed(2026)

training_file_candidates <- c("Churn_Train.csv", "Churn_Training.csv")
customer_file <- "Customers_To_Predict.RData"
output_dir <- "outputs"
plot_dir <- file.path(output_dir, "plots")
table_dir <- file.path(output_dir, "tables")
model_dir <- file.path(output_dir, "models")

# ============================== SETUP ==========================================

required_packages <- c("rpart")
optional_packages <- c("rpart.plot")

install_if_missing <- function(package_name) {
  if (!requireNamespace(package_name, quietly = TRUE)) {
    install.packages(package_name)
  }
}

for (package_name in required_packages) {
  install_if_missing(package_name)
}

# rpart.plot makes prettier tree visuals, but the script works without it.
if (!requireNamespace("rpart.plot", quietly = TRUE)) {
  message("Optional package 'rpart.plot' is not installed. Base R tree plots will be used.")
}

library(rpart)

if (!dir.exists(output_dir)) dir.create(output_dir)
if (!dir.exists(plot_dir)) dir.create(plot_dir, recursive = TRUE)
if (!dir.exists(table_dir)) dir.create(table_dir, recursive = TRUE)
if (!dir.exists(model_dir)) dir.create(model_dir, recursive = TRUE)

# ============================== HELPER FUNCTIONS ===============================

find_existing_file <- function(candidates) {
  existing_files <- candidates[file.exists(candidates)]
  if (length(existing_files) == 0) {
    stop("None of the expected input files were found: ", paste(candidates, collapse = ", "))
  }
  return(existing_files[1])
}

mode_value <- function(x) {
  x <- x[!is.na(x)]
  if (length(x) == 0) return(NA)
  return(names(sort(table(x), decreasing = TRUE))[1])
}

safe_divide <- function(numerator, denominator) {
  result <- numerator / denominator
  result[is.infinite(result)] <- NA
  return(result)
}

calculate_auc <- function(actual, predicted_probability) {
  actual_numeric <- ifelse(actual == "yes", 1, 0)
  complete_index <- complete.cases(actual_numeric, predicted_probability)
  actual_numeric <- actual_numeric[complete_index]
  predicted_probability <- predicted_probability[complete_index]

  positive_scores <- predicted_probability[actual_numeric == 1]
  negative_scores <- predicted_probability[actual_numeric == 0]

  if (length(positive_scores) == 0 || length(negative_scores) == 0) {
    return(NA_real_)
  }

  all_scores <- c(positive_scores, negative_scores)
  score_ranks <- rank(all_scores, ties.method = "average")
  positive_ranks <- score_ranks[seq_along(positive_scores)]

  auc <- (sum(positive_ranks) - length(positive_scores) * (length(positive_scores) + 1) / 2) /
    (length(positive_scores) * length(negative_scores))

  return(as.numeric(auc))
}

calculate_classification_metrics <- function(actual, predicted_probability, threshold = 0.50) {
  actual <- factor(actual, levels = c("no", "yes"))
  predicted_class <- factor(ifelse(predicted_probability >= threshold, "yes", "no"),
                            levels = c("no", "yes"))

  confusion_table <- table(Predicted = predicted_class, Actual = actual)

  true_positive <- confusion_table["yes", "yes"]
  true_negative <- confusion_table["no", "no"]
  false_positive <- confusion_table["yes", "no"]
  false_negative <- confusion_table["no", "yes"]

  accuracy <- (true_positive + true_negative) / sum(confusion_table)
  sensitivity <- true_positive / (true_positive + false_negative)
  specificity <- true_negative / (true_negative + false_positive)
  precision <- true_positive / (true_positive + false_positive)
  f1_score <- 2 * precision * sensitivity / (precision + sensitivity)
  auc <- calculate_auc(actual, predicted_probability)

  return(data.frame(
    threshold = threshold,
    accuracy = round(as.numeric(accuracy), 4),
    sensitivity_recall = round(as.numeric(sensitivity), 4),
    specificity = round(as.numeric(specificity), 4),
    precision = round(as.numeric(precision), 4),
    f1_score = round(as.numeric(f1_score), 4),
    auc = round(as.numeric(auc), 4),
    true_positive = as.numeric(true_positive),
    true_negative = as.numeric(true_negative),
    false_positive = as.numeric(false_positive),
    false_negative = as.numeric(false_negative)
  ))
}

calculate_roc_curve <- function(actual, predicted_probability) {
  thresholds <- sort(unique(c(0, predicted_probability, 1)), decreasing = TRUE)
  roc_data <- data.frame()

  for (threshold_value in thresholds) {
    metrics <- calculate_classification_metrics(actual, predicted_probability, threshold_value)
    roc_data <- rbind(roc_data, data.frame(
      threshold = threshold_value,
      tpr = metrics$sensitivity_recall,
      fpr = 1 - metrics$specificity
    ))
  }

  return(roc_data)
}

plot_roc_curve <- function(actual, predicted_probability, output_file, chart_title) {
  roc_data <- calculate_roc_curve(actual, predicted_probability)
  auc_value <- calculate_auc(actual, predicted_probability)

  png(output_file, width = 900, height = 700)
  plot(
    roc_data$fpr,
    roc_data$tpr,
    type = "l",
    lwd = 2,
    xlab = "False Positive Rate",
    ylab = "True Positive Rate / Recall",
    main = paste0(chart_title, " (AUC = ", round(auc_value, 3), ")"),
    xlim = c(0, 1),
    ylim = c(0, 1)
  )
  abline(0, 1, lty = 2)
  grid()
  dev.off()
}

create_churn_rate_table <- function(data, group_variable) {
  if (!group_variable %in% names(data)) {
    stop("Group variable not found: ", group_variable)
  }

  churn_flag <- ifelse(data$churn == "yes", 1, 0)
  grouped_data <- data.frame(group = data[[group_variable]], churn_flag = churn_flag)

  count_table <- aggregate(churn_flag ~ group, data = grouped_data, FUN = length)
  churn_table <- aggregate(churn_flag ~ group, data = grouped_data, FUN = sum)
  rate_table <- aggregate(churn_flag ~ group, data = grouped_data, FUN = mean)

  result <- data.frame(
    group = count_table$group,
    total_customers = count_table$churn_flag,
    churned_customers = churn_table$churn_flag,
    churn_rate = round(rate_table$churn_flag, 4)
  )

  result <- result[order(-result$churn_rate), ]
  names(result)[1] <- group_variable
  return(result)
}

# ============================== DATA CLEANING ==================================

clean_raw_churn_data <- function(raw_data, include_target = TRUE) {
  data <- raw_data

  # Normalize column names defensively.
  names(data) <- tolower(trimws(names(data)))

  # Treat categorical fields consistently.
  categorical_columns <- intersect(c("state", "area_code", "international_plan", "voice_mail_plan"), names(data))
  for (column_name in categorical_columns) {
    data[[column_name]] <- tolower(trimws(as.character(data[[column_name]])))
    data[[column_name]][data[[column_name]] == ""] <- NA
  }

  if (include_target && "churn" %in% names(data)) {
    data$churn <- tolower(trimws(as.character(data$churn)))
    data$churn <- factor(data$churn, levels = c("no", "yes"))
  }

  # Convert any numeric-looking columns that arrived as character back to numeric.
  known_numeric_columns <- c(
    "account_length", "number_vmail_messages", "total_day_minutes", "total_day_calls",
    "total_day_charge", "total_eve_minutes", "total_eve_calls", "total_eve_charge",
    "total_night_minutes", "total_night_calls", "total_night_charge", "total_intl_minutes",
    "total_intl_calls", "total_intl_charge", "number_customer_service_calls"
  )

  for (column_name in intersect(known_numeric_columns, names(data))) {
    data[[column_name]] <- suppressWarnings(as.numeric(data[[column_name]]))
  }

  # Flag missing numeric fields before imputation so reviewers can see data quality issues.
  for (column_name in intersect(known_numeric_columns, names(data))) {
    data[[paste0(column_name, "_missing_flag")]] <- ifelse(is.na(data[[column_name]]), 1, 0)
  }

  # Values that are physically impossible should be treated as missing, then imputed later.
  nonnegative_columns <- intersect(known_numeric_columns, names(data))
  for (column_name in nonnegative_columns) {
    data[[column_name]][!is.na(data[[column_name]]) & data[[column_name]] < 0] <- NA
  }

  # Some records contain day/evening minute values that are not consistent with charge.
  # Because charge is mechanically derived from minutes in this dataset, we correct minutes
  # when the implied minutes from charge differ sharply from recorded minutes.
  rate_lookup <- list(
    total_day_minutes = list(charge = "total_day_charge", rate = 0.17),
    total_eve_minutes = list(charge = "total_eve_charge", rate = 0.085),
    total_night_minutes = list(charge = "total_night_charge", rate = 0.045),
    total_intl_minutes = list(charge = "total_intl_charge", rate = 0.27)
  )

  for (minute_column in names(rate_lookup)) {
    charge_column <- rate_lookup[[minute_column]]$charge
    rate <- rate_lookup[[minute_column]]$rate

    if (minute_column %in% names(data) && charge_column %in% names(data)) {
      implied_minutes <- data[[charge_column]] / rate
      should_correct <- !is.na(data[[minute_column]]) & !is.na(implied_minutes) &
        abs(data[[minute_column]] - implied_minutes) > 2

      data[[paste0(minute_column, "_was_corrected")]] <- ifelse(should_correct, 1, 0)
      data[[minute_column]][should_correct] <- implied_minutes[should_correct]
    }
  }

  # Feature engineering. These features are straightforward and interpretable for a report.
  charge_columns <- intersect(c("total_day_charge", "total_eve_charge", "total_night_charge", "total_intl_charge"), names(data))
  minute_columns <- intersect(c("total_day_minutes", "total_eve_minutes", "total_night_minutes", "total_intl_minutes"), names(data))
  call_columns <- intersect(c("total_day_calls", "total_eve_calls", "total_night_calls", "total_intl_calls"), names(data))

  if (length(charge_columns) > 0) {
    data$total_charge <- rowSums(data[, charge_columns, drop = FALSE], na.rm = FALSE)
  }

  if (length(minute_columns) > 0) {
    data$total_minutes <- rowSums(data[, minute_columns, drop = FALSE], na.rm = FALSE)
  }

  if (length(call_columns) > 0) {
    data$total_calls <- rowSums(data[, call_columns, drop = FALSE], na.rm = FALSE)
  }

  if (all(c("total_day_charge", "total_eve_charge") %in% names(data))) {
    data$day_to_evening_charge_ratio <- safe_divide(data$total_day_charge, data$total_eve_charge)
  }

  if ("number_customer_service_calls" %in% names(data)) {
    data$high_service_calls <- ifelse(data$number_customer_service_calls >= 4, 1, 0)
  }

  if (all(c("voice_mail_plan", "number_vmail_messages") %in% names(data))) {
    data$has_voice_mail_messages <- ifelse(data$number_vmail_messages > 0, 1, 0)
  }

  return(data)
}

build_preprocessing_reference <- function(training_data) {
  reference <- list()

  # Collapse sparse states into Other. State has many levels and can overfit.
  if ("state" %in% names(training_data)) {
    state_counts <- table(training_data$state)
    reference$state_levels_keep <- names(state_counts[state_counts >= 40])
  } else {
    reference$state_levels_keep <- character(0)
  }

  categorical_columns <- names(training_data)[sapply(training_data, function(x) is.character(x) || is.factor(x))]
  categorical_columns <- setdiff(categorical_columns, "churn")
  reference$categorical_columns <- categorical_columns

  reference$factor_levels <- list()
  reference$factor_modes <- list()

  for (column_name in categorical_columns) {
    values <- as.character(training_data[[column_name]])
    values[is.na(values) | values == ""] <- "missing_unknown"

    if (column_name == "state") {
      values[!values %in% reference$state_levels_keep] <- "other"
    }

    reference$factor_modes[[column_name]] <- mode_value(values)
    reference$factor_levels[[column_name]] <- sort(unique(values))
  }

  numeric_columns <- names(training_data)[sapply(training_data, is.numeric)]
  reference$numeric_columns <- numeric_columns
  reference$numeric_medians <- sapply(training_data[, numeric_columns, drop = FALSE], function(x) median(x, na.rm = TRUE))

  # If an entire column were missing, median would be NA. Replace with 0 as a final fallback.
  reference$numeric_medians[is.na(reference$numeric_medians)] <- 0

  return(reference)
}

apply_preprocessing <- function(data, reference, include_target = TRUE) {
  processed_data <- data

  # Make sure all expected numeric columns exist.
  for (column_name in reference$numeric_columns) {
    if (!column_name %in% names(processed_data)) {
      processed_data[[column_name]] <- NA_real_
    }
  }

  # Impute numeric variables with training medians.
  for (column_name in reference$numeric_columns) {
    processed_data[[column_name]] <- suppressWarnings(as.numeric(processed_data[[column_name]]))
    missing_index <- is.na(processed_data[[column_name]])
    if (any(missing_index)) {
      processed_data[[column_name]][missing_index] <- reference$numeric_medians[[column_name]]
    }
  }

  # Make sure all expected categorical columns exist and align factor levels.
  for (column_name in reference$categorical_columns) {
    if (!column_name %in% names(processed_data)) {
      processed_data[[column_name]] <- reference$factor_modes[[column_name]]
    }

    values <- as.character(processed_data[[column_name]])
    values[is.na(values) | values == ""] <- reference$factor_modes[[column_name]]

    if (column_name == "state") {
      values[!values %in% reference$state_levels_keep] <- "other"
    }

    unknown_index <- !values %in% reference$factor_levels[[column_name]]
    if (any(unknown_index)) {
      # Use the modal training value for any unexpected category in score data.
      values[unknown_index] <- reference$factor_modes[[column_name]]
    }

    processed_data[[column_name]] <- factor(values, levels = reference$factor_levels[[column_name]])
  }

  if (include_target && "churn" %in% names(processed_data)) {
    processed_data$churn <- factor(as.character(processed_data$churn), levels = c("no", "yes"))
  }

  return(processed_data)
}

get_probability_from_model <- function(model_object, new_data, model_type) {
  if (model_type == "Logistic Regression") {
    return(as.numeric(predict(model_object, newdata = new_data, type = "response")))
  }

  if (model_type == "CART Decision Tree") {
    probability_matrix <- predict(model_object, newdata = new_data, type = "prob")
    return(as.numeric(probability_matrix[, "yes"]))
  }

  stop("Unknown model type: ", model_type)
}

plot_churn_rate_bar <- function(churn_table, group_column, output_file, chart_title) {
  png(output_file, width = 900, height = 650)
  ordered_table <- churn_table[order(churn_table[[group_column]]), ]
  barplot(
    height = ordered_table$churn_rate,
    names.arg = ordered_table[[group_column]],
    las = 2,
    ylim = c(0, max(ordered_table$churn_rate, na.rm = TRUE) * 1.25),
    main = chart_title,
    ylab = "Churn Rate"
  )
  grid(nx = NA, ny = NULL)
  dev.off()
}

# ============================== LOAD TRAINING DATA =============================

training_file <- find_existing_file(training_file_candidates)
cat("Loading training data from:", training_file, "\n")

churn_raw <- read.csv(training_file, stringsAsFactors = FALSE)
cat("Training data dimensions:", nrow(churn_raw), "rows x", ncol(churn_raw), "columns\n")

# Save raw-data summary for the report team.
raw_missing_percent <- data.frame(
  variable = names(churn_raw),
  missing_percent = round(colMeans(is.na(churn_raw)) * 100, 2)
)
write.csv(raw_missing_percent, file.path(table_dir, "raw_missing_percent_by_variable.csv"), row.names = FALSE)

# ============================== CLEAN AND EXPLORE ==============================

churn_clean <- clean_raw_churn_data(churn_raw, include_target = TRUE)

# Overall churn summary.
overall_churn_summary <- data.frame(
  total_customers = nrow(churn_clean),
  churn_no = sum(churn_clean$churn == "no", na.rm = TRUE),
  churn_yes = sum(churn_clean$churn == "yes", na.rm = TRUE),
  churn_rate = round(mean(churn_clean$churn == "yes", na.rm = TRUE), 4)
)
write.csv(overall_churn_summary, file.path(table_dir, "overall_churn_summary.csv"), row.names = FALSE)

# Data quality corrections summary.
correction_columns <- grep("_was_corrected$", names(churn_clean), value = TRUE)
correction_summary <- data.frame(
  variable = correction_columns,
  records_corrected = sapply(churn_clean[, correction_columns, drop = FALSE], sum, na.rm = TRUE)
)
write.csv(correction_summary, file.path(table_dir, "data_quality_corrections.csv"), row.names = FALSE)

# EDA churn-rate tables.
eda_tables <- list()
eda_group_variables <- intersect(c("international_plan", "voice_mail_plan", "area_code", "number_customer_service_calls", "high_service_calls"), names(churn_clean))

for (group_variable in eda_group_variables) {
  table_name <- paste0("churn_rate_by_", group_variable, ".csv")
  churn_rate_table <- create_churn_rate_table(churn_clean, group_variable)
  write.csv(churn_rate_table, file.path(table_dir, table_name), row.names = FALSE)
  eda_tables[[group_variable]] <- churn_rate_table
}

if ("international_plan" %in% names(eda_tables)) {
  plot_churn_rate_bar(
    eda_tables[["international_plan"]],
    "international_plan",
    file.path(plot_dir, "churn_rate_by_international_plan.png"),
    "Churn Rate by International Plan"
  )
}

if ("number_customer_service_calls" %in% names(eda_tables)) {
  plot_churn_rate_bar(
    eda_tables[["number_customer_service_calls"]],
    "number_customer_service_calls",
    file.path(plot_dir, "churn_rate_by_customer_service_calls.png"),
    "Churn Rate by Customer Service Calls"
  )
}

# ============================== TRAIN / VALIDATION SPLIT =======================

# Stratified split without caret. Keeps churn yes/no proportions close in train and validation.
set.seed(2026)
yes_index <- which(churn_clean$churn == "yes")
no_index <- which(churn_clean$churn == "no")
train_yes_index <- sample(yes_index, size = floor(0.75 * length(yes_index)))
train_no_index <- sample(no_index, size = floor(0.75 * length(no_index)))
training_index <- sort(c(train_yes_index, train_no_index))
validation_index <- setdiff(seq_len(nrow(churn_clean)), training_index)

training_clean <- churn_clean[training_index, ]
validation_clean <- churn_clean[validation_index, ]

preprocessing_reference <- build_preprocessing_reference(training_clean)
training_model_data <- apply_preprocessing(training_clean, preprocessing_reference, include_target = TRUE)
validation_model_data <- apply_preprocessing(validation_clean, preprocessing_reference, include_target = TRUE)

# Model predictors. State is intentionally excluded to avoid a high-cardinality variable that can overfit.
excluded_columns <- c("churn", "state")
excluded_patterns <- "_was_corrected$|_missing_flag$"
model_predictors <- setdiff(names(training_model_data), excluded_columns)
model_predictors <- model_predictors[!grepl(excluded_patterns, model_predictors)]

# Keep predictors that exist in both train and validation.
model_predictors <- intersect(model_predictors, names(validation_model_data))
model_formula <- as.formula(paste("churn ~", paste(model_predictors, collapse = " + ")))

cat("Model formula:\n")
print(model_formula)

# ============================== MODEL 1: LOGISTIC REGRESSION ===================

# Logistic regression is interpretable and covered in the course.
# The target factor is ordered c("no", "yes"), so type = "response" returns P(churn = yes).
logistic_model <- glm(
  formula = model_formula,
  data = training_model_data,
  family = binomial
)

logistic_validation_probability <- get_probability_from_model(
  logistic_model,
  validation_model_data,
  "Logistic Regression"
)

logistic_metrics <- calculate_classification_metrics(
  validation_model_data$churn,
  logistic_validation_probability,
  threshold = 0.50
)
logistic_metrics$model <- "Logistic Regression"

# ============================== MODEL 2: CART DECISION TREE =====================

# CART is interpretable and usually performs well for churn because it captures thresholds.
unpruned_tree <- rpart(
  formula = model_formula,
  data = training_model_data,
  method = "class",
  parms = list(split = "gini"),
  control = rpart.control(
    cp = 0.001,
    minsplit = 40,
    minbucket = 20,
    maxdepth = 6,
    xval = 10
  )
)

# Prune with the one-standard-error rule. This favors a simpler tree that should generalize better.
complexity_table <- unpruned_tree$cptable
minimum_xerror_index <- which.min(complexity_table[, "xerror"])
xerror_threshold <- complexity_table[minimum_xerror_index, "xerror"] + complexity_table[minimum_xerror_index, "xstd"]
eligible_rows <- complexity_table[complexity_table[, "xerror"] <= xerror_threshold, , drop = FALSE]
selected_cp <- eligible_rows[1, "CP"]

cart_model <- prune(unpruned_tree, cp = selected_cp)

cart_validation_probability <- get_probability_from_model(
  cart_model,
  validation_model_data,
  "CART Decision Tree"
)

cart_metrics <- calculate_classification_metrics(
  validation_model_data$churn,
  cart_validation_probability,
  threshold = 0.50
)
cart_metrics$model <- "CART Decision Tree"
cart_metrics$selected_cp <- round(selected_cp, 6)

# ============================== MODEL COMPARISON ===============================

validation_metrics <- rbind(
  logistic_metrics[, c("model", "threshold", "accuracy", "sensitivity_recall", "specificity", "precision", "f1_score", "auc", "true_positive", "true_negative", "false_positive", "false_negative")],
  cart_metrics[, c("model", "threshold", "accuracy", "sensitivity_recall", "specificity", "precision", "f1_score", "auc", "true_positive", "true_negative", "false_positive", "false_negative")]
)

validation_metrics <- validation_metrics[order(-validation_metrics$auc, -validation_metrics$f1_score), ]
write.csv(validation_metrics, file.path(table_dir, "validation_model_comparison.csv"), row.names = FALSE)

champion_model_name <- validation_metrics$model[1]
cat("Champion model selected by validation AUC:", champion_model_name, "\n")

# Plot ROC curves for report/presentation.
plot_roc_curve(
  validation_model_data$churn,
  logistic_validation_probability,
  file.path(plot_dir, "roc_logistic_validation.png"),
  "Validation ROC - Logistic Regression"
)
plot_roc_curve(
  validation_model_data$churn,
  cart_validation_probability,
  file.path(plot_dir, "roc_cart_validation.png"),
  "Validation ROC - CART Decision Tree"
)

# Save tree plot.
png(file.path(plot_dir, "cart_tree_plot.png"), width = 1100, height = 800)
if (requireNamespace("rpart.plot", quietly = TRUE)) {
  rpart.plot::rpart.plot(cart_model, type = 2, extra = 104, fallen.leaves = TRUE, main = "CART Churn Model")
} else {
  plot(cart_model, uniform = TRUE, branch = 0.5, margin = 0.1)
  text(cart_model, use.n = TRUE, cex = 0.75)
  title("CART Churn Model")
}
dev.off()

# Variable importance from CART.
cart_variable_importance <- data.frame(
  variable = names(cart_model$variable.importance),
  importance = as.numeric(cart_model$variable.importance)
)
cart_variable_importance <- cart_variable_importance[order(-cart_variable_importance$importance), ]
write.csv(cart_variable_importance, file.path(table_dir, "cart_variable_importance.csv"), row.names = FALSE)

# Capture model summaries for the report team.
capture.output(summary(logistic_model), file = file.path(output_dir, "logistic_model_summary.txt"))
capture.output(printcp(unpruned_tree), file = file.path(output_dir, "cart_complexity_table.txt"))
capture.output(cart_model, file = file.path(output_dir, "cart_model_printout.txt"))

# ============================== FINAL MODEL ON ALL TRAINING DATA ===============

# Refit preprocessing on all available training data before scoring the provided customers.
full_preprocessing_reference <- build_preprocessing_reference(churn_clean)
full_training_model_data <- apply_preprocessing(churn_clean, full_preprocessing_reference, include_target = TRUE)
full_model_predictors <- setdiff(names(full_training_model_data), excluded_columns)
full_model_predictors <- full_model_predictors[!grepl(excluded_patterns, full_model_predictors)]
full_model_formula <- as.formula(paste("churn ~", paste(full_model_predictors, collapse = " + ")))

final_logistic_model <- glm(
  formula = full_model_formula,
  data = full_training_model_data,
  family = binomial
)

full_unpruned_tree <- rpart(
  formula = full_model_formula,
  data = full_training_model_data,
  method = "class",
  parms = list(split = "gini"),
  control = rpart.control(
    cp = 0.001,
    minsplit = 40,
    minbucket = 20,
    maxdepth = 6,
    xval = 10
  )
)

full_complexity_table <- full_unpruned_tree$cptable
full_minimum_xerror_index <- which.min(full_complexity_table[, "xerror"])
full_xerror_threshold <- full_complexity_table[full_minimum_xerror_index, "xerror"] + full_complexity_table[full_minimum_xerror_index, "xstd"]
full_eligible_rows <- full_complexity_table[full_complexity_table[, "xerror"] <= full_xerror_threshold, , drop = FALSE]
full_selected_cp <- full_eligible_rows[1, "CP"]
final_cart_model <- prune(full_unpruned_tree, cp = full_selected_cp)

if (champion_model_name == "CART Decision Tree") {
  final_model <- final_cart_model
  final_model_type <- "CART Decision Tree"
} else {
  final_model <- final_logistic_model
  final_model_type <- "Logistic Regression"
}

saveRDS(final_logistic_model, file.path(model_dir, "final_logistic_model.rds"))
saveRDS(final_cart_model, file.path(model_dir, "final_cart_model.rds"))
saveRDS(full_preprocessing_reference, file.path(model_dir, "preprocessing_reference.rds"))

# ============================== SCORE CUSTOMERS TO PREDICT =====================

if (file.exists(customer_file)) {
  load_environment <- new.env()
  loaded_names <- load(customer_file, envir = load_environment)
  data_frame_names <- loaded_names[sapply(loaded_names, function(object_name) {
    is.data.frame(load_environment[[object_name]])
  })]

  if (length(data_frame_names) == 0) {
    stop("No dataframe was found in ", customer_file)
  }

  Customers_To_Predict <- load_environment[[data_frame_names[1]]]
  cat("Loaded customers-to-predict dataframe:", data_frame_names[1], "\n")
  cat("Customers to predict dimensions:", nrow(Customers_To_Predict), "rows x", ncol(Customers_To_Predict), "columns\n")

  customers_clean <- clean_raw_churn_data(Customers_To_Predict, include_target = FALSE)
  customers_model_data <- apply_preprocessing(customers_clean, full_preprocessing_reference, include_target = FALSE)

  Churn_Prob <- get_probability_from_model(final_model, customers_model_data, final_model_type)
  Churn_Prob <- pmin(pmax(Churn_Prob, 0), 1)

  prediction_output <- data.frame(
    customer_row = seq_along(Churn_Prob),
    Churn_Prob = Churn_Prob
  )

  write.csv(prediction_output, file.path(output_dir, "Churn_Predictions.csv"), row.names = FALSE)

  # Save required workspace file. The assignment asks for a variable named Churn_Prob.
  final_workspace_file <- file.path(output_dir, paste0("Group_", group_number, ".RData"))
  save(
    Churn_Prob,
    Customers_To_Predict,
    final_model,
    final_model_type,
    champion_model_name,
    final_logistic_model,
    final_cart_model,
    full_preprocessing_reference,
    validation_metrics,
    file = final_workspace_file
  )

  cat("Saved prediction CSV:", file.path(output_dir, "Churn_Predictions.csv"), "\n")
  cat("Saved required RData workspace:", final_workspace_file, "\n")
} else {
  warning("Customers_To_Predict.RData was not found. Model training completed, but final scoring was skipped.")
}

# ============================== FINAL RUN SUMMARY ==============================

run_summary <- data.frame(
  item = c(
    "training_file",
    "training_rows",
    "training_columns",
    "overall_churn_rate",
    "champion_model",
    "selected_cart_cp_validation",
    "selected_cart_cp_full"
  ),
  value = c(
    training_file,
    nrow(churn_raw),
    ncol(churn_raw),
    overall_churn_summary$churn_rate,
    champion_model_name,
    round(selected_cp, 6),
    round(full_selected_cp, 6)
  )
)
write.csv(run_summary, file.path(output_dir, "run_summary.csv"), row.names = FALSE)

capture.output(sessionInfo(), file = file.path(output_dir, "session_info.txt"))

cat("\nDONE. Review the outputs folder for report tables, plots, models, and prediction files.\n")
cat("Champion model:", champion_model_name, "\n")
print(validation_metrics)
