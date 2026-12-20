# Capstone: four logistic regression models (2 x 2 design)
# Input: movies_boxoffice_enriched.csv in the working directory.
# Run from top to bottom. Outputs: capstone_four_models/.
# Retains exploratory random-history models with potential outcome leakage.
# Test comparisons are descriptive; do not tune models on these test results.
# Install once if needed: install.packages("tidymodels")
library(tidymodels)
library(dplyr)
library(ggplot2)
library(gt)
library(broom)
library(tidyr)

movies <- read.csv("movies_boxoffice_enriched.csv") %>%
  mutate(
    Budget = Production.Budget * (321.943 / cpi_u_annual_avg),
    Gross = Worldwide.Gross * (321.943 / cpi_u_annual_avg),
    Profit = Gross - Budget,
    Binary_Profit = if_else(Profit > 0, 1, 0),
    Release_Date = as.Date(Release.Date, format = "%b %d %Y")
  )

# Function to calculate historical binary success
make_binary <- function(data, name, minimum) {
  
  data %>%
    group_by(.data[[name]]) %>%
    group_modify(~ {
      
      dates <- .x$Release_Date
      profits <- .x$Binary_Profit
      
      binary <- sapply(seq_along(dates), function(i) {
        
        if (is.na(dates[i])) return(NA_character_)

        # Only use earlier movies with known profit
        previous <- profits[
          !is.na(dates) &
            !is.na(profits) &
            dates < dates[i]
        ]
        
        # Not enough previous movies
        if (length(previous) < minimum)
          return(NA_character_)
        
        # Calculate binary value
        if (mean(previous) >= 0.50) "1" else "0"
      })
      
      .x$New_Binary <- binary
      .x
    }) %>%
    ungroup() %>%
    mutate(
      New_Binary = if_else(
        is.na(.data[[name]]) |
          trimws(.data[[name]]) == "",
        "",
        New_Binary
      )
    )
}

# Remove old binary columns if they exist
movies <- movies %>%
  select(-any_of(c("Director_Binary",
                   "Distributor_Binary")))

# Distributor: 5 previous movies
movies <- make_binary(movies, "Distributor", 5) %>%
  rename(Distributor_Binary = New_Binary)

# Director: 3 previous movies
movies <- make_binary(movies, "Director", 3) %>%
  rename(Director_Binary = New_Binary)

movies_with_dates <- movies %>%
  rename(Director_History = Director_Binary,
         Distributor_History = Distributor_Binary)

model_data <- movies_with_dates %>%
  select(
    Release_Date,
    Binary_Profit,
    Budget,
    MPAA.Rating,
    Source,
    Major.Genre,
    Creative.Type,
    Director_History,
    Distributor_History
  ) %>%
  filter(
    !is.na(Release_Date),
    !is.na(Binary_Profit)
  ) %>%
  mutate(
    Binary_Profit = factor(
      as.character(Binary_Profit),
      levels = c("0", "1"),
      labels = c("Loss", "Profit")
    ),
    
    across(
      c(MPAA.Rating, Source,
        Major.Genre, Creative.Type),
      ~ {
        x <- trimws(as.character(.x))
        x[is.na(x) | x == ""] <- "Unknown"
        factor(x)
      }
    ),
    
    across(
      c(Director_History, Distributor_History),
      ~ {
        x <- trimws(as.character(.x))
        x[is.na(x)] <- "New"
        x[x == ""] <- "Unknown"
        factor(x)
      }
    )
  )

# Verify the response variable
table(model_data$Binary_Profit)

# Verify history categories
table(model_data$Director_History)
table(model_data$Distributor_History)



model_data <- model_data %>%
  mutate(
    Director_0 = as.integer(Director_History == "0"),
    Director_1 = as.integer(Director_History == "1"),
    Director_Unknown =
      as.integer(Director_History == "Unknown"),
    
    Distributor_0 =
      as.integer(Distributor_History == "0"),
    Distributor_1 =
      as.integer(Distributor_History == "1"),
    Distributor_Unknown =
      as.integer(Distributor_History == "Unknown")
  )

# Explicit treatment coding: one shared baseline per categorical predictor.
movie_categories <- c("MPAA.Rating", "Source", "Major.Genre", "Creative.Type")
history_categories <- c("Director_History", "Distributor_History")

most_common <- function(x) {
  counts <- table(as.character(x), useNA = "no")
  if (!length(counts)) stop("Cannot select a reference from an empty variable")
  names(counts)[which.max(counts)]
}

# Fold references are learned from that fold's training rows. Final models
# use shared references selected below from the intersection of training sets.
base_predictors <- c(movie_categories, "Budget_Millions")
all_predictors_list <- c(base_predictors, history_categories)

make_workflow <- function(train, references = NULL, predictors = all_predictors_list) {
  categorical <- intersect(predictors, c(movie_categories, history_categories))
  # Preserve the original rare-level pooling for movie characteristics only.
  # History levels were not pooled in the original indicator model.
  rec <- recipe(reformulate(predictors, response = "Binary_Profit"), data = train) %>%
    step_unknown(all_nominal_predictors()) %>%
    step_novel(all_nominal_predictors())
  pooled <- intersect(predictors, movie_categories)
  if (length(pooled)) rec <- rec %>%
    step_other(all_of(pooled), threshold = 0.01, other = "Other")
  if ("Budget_Millions" %in% predictors) rec <- rec %>% step_impute_median(Budget_Millions)

  # Confirm each requested baseline survives preprocessing on these rows.
  # Do not silently substitute a different reference in a final model.
  preprocessed <- juice(prep(rec, training = train))
  if (is.null(references)) {
    references <- vapply(preprocessed[categorical], most_common, character(1))
  }
  for (variable in categorical) {
    ref <- unname(references[[variable]])
    if (!ref %in% as.character(preprocessed[[variable]])) {
      stop(paste("Reference absent after preprocessing:", variable, ref))
    }
    rec <- rec %>% step_relevel(!!rlang::sym(variable), ref_level = ref)
  }
  rec <- rec %>%
    step_dummy(all_nominal_predictors(), one_hot = FALSE) %>%
    step_zv(all_predictors()) %>%
    step_lincomb(all_numeric_predictors())

  workflow() %>%
    add_recipe(rec) %>%
    add_model(logistic_reg() %>% set_engine("glm") %>% set_mode("classification"))
}

score_threshold <- function(predictions, t) {
  predicted <- predictions$.pred_Profit >= t
  actual <- predictions$Binary_Profit == "Profit"
  TP <- sum(predicted & actual)
  FP <- sum(predicted & !actual)
  FN <- sum(!predicted & actual)
  TN <- sum(!predicted & !actual)
  tibble(Threshold = t,
         Precision = if (TP + FP > 0) TP / (TP + FP) else NA_real_,
         Recall = if (TP + FN > 0) TP / (TP + FN) else NA_real_,
         F1 = if (2*TP + FP + FN > 0) 2*TP / (2*TP + FP + FN) else NA_real_,
         Accuracy = (TP + TN) / (TP + TN + FP + FN))
}

run_model <- function(train, test, folds, label, predictors = all_predictors_list, show = TRUE) {
  wf <- make_workflow(train, references = common_references, predictors = predictors)
  cv_predictions <- purrr::map_dfr(folds, function(fold) {
    fold_wf <- make_workflow(fold$train, predictors = predictors)
    fold_model <- fit(fold_wf, data = fold$train)
    predict(fold_model, new_data = fold$valid, type = "prob") %>%
      bind_cols(select(fold$valid, Binary_Profit))
  })
  stopifnot(!anyNA(cv_predictions$.pred_Profit))
  # Every distinct probability is a candidate decision boundary.
  thresholds <- sort(unique(c(0, cv_predictions$.pred_Profit, 1)))
  threshold_results <- purrr::map_dfr(thresholds, ~score_threshold(cv_predictions, .x))
  eligible <- threshold_results %>%
    filter(Recall >= 0.50, !is.na(Precision)) %>%
    arrange(desc(Precision), desc(Recall), Threshold)
  if (nrow(eligible) == 0) stop("No threshold met minimum recall")
  best_threshold <- eligible$Threshold[1]
  final_model <- fit(wf, data = train)
  test_predictions <- predict(final_model, new_data = test, type = "prob") %>%
    bind_cols(select(test, Binary_Profit)) %>%
    mutate(Predicted_Class = factor(if_else(.pred_Profit >= best_threshold,
                                            "Profit", "Loss"),
                                    levels = c("Loss", "Profit")))
  stopifnot(!anyNA(test_predictions$.pred_Profit))
  comparison <- bind_rows(
    mutate(eligible[1, ], Dataset = "Cross-validation"),
    mutate(score_threshold(test_predictions, best_threshold), Dataset = "Test")
  ) %>% mutate(Method = label, .before = 1)
  confusion <- conf_mat(test_predictions, truth = Binary_Profit, estimate = Predicted_Class)
  auc <- roc_auc(test_predictions, Binary_Profit, .pred_Profit, event_level = "second")
  if (show) { print(comparison); print(confusion); print(auc) }
  plot <- ggplot(threshold_results, aes(Threshold)) +
    geom_line(aes(y = Precision, color = "Precision"), na.rm = TRUE) +
    geom_line(aes(y = Recall, color = "Recall"), na.rm = TRUE) +
    geom_hline(yintercept = 0.5, linetype = "dashed") +
    geom_vline(xintercept = best_threshold, linetype = "dotted") +
    labs(title = label, y = "Performance", color = "Metric") + theme_minimal()
  if (show) print(plot)
  list(references = common_references[intersect(predictors, names(common_references))],
       predictors = predictors, confusion = confusion, roc_auc = auc$.estimate,
       final_model = final_model, best_threshold = best_threshold,
       cv_predictions = cv_predictions, test_predictions = test_predictions,
       threshold_results = threshold_results, comparison = comparison, plot = plot,
       coefficients = broom::tidy(extract_fit_parsnip(final_model)$fit) %>%
         mutate(Odds_Ratio = exp(estimate)))
}

# 1. Chronological 70/30 split and expanding-window CV
model_data <- model_data %>%
  mutate(Budget_Millions = Budget / 1e6) %>%
  arrange(Release_Date)
cutoff_date <- model_data$Release_Date[ceiling(0.70 * nrow(model_data))]
chrono_train <- filter(model_data, Release_Date < cutoff_date) %>%
  mutate(CV_Group = ntile(dense_rank(Release_Date), 6)) %>%
  group_by(Release_Date) %>%
  mutate(CV_Group = min(CV_Group)) %>%
  ungroup()
chrono_test <- filter(model_data, Release_Date >= cutoff_date)
chrono_folds <- lapply(1:5, function(i) {
  list(train = filter(chrono_train, CV_Group <= i),
       valid = filter(chrono_train, CV_Group == i + 1))
})


stopifnot(all(vapply(chrono_folds, function(f)
  nrow(f$train) > 0 && nrow(f$valid) > 0 &&
    max(f$train$Release_Date) < min(f$valid$Release_Date), logical(1))))

# 2. Random stratified 70/30 split and 5-fold CV
set.seed(42)
random_split <- initial_split(model_data, prop = 0.70, strata = Binary_Profit)
train <- training(random_split)
test <- testing(random_split)
set.seed(42)
cv_folds <- vfold_cv(train, v = 5, strata = Binary_Profit)
random_folds <- lapply(cv_folds$splits, function(s) {
  list(train = analysis(s), valid = assessment(s))
})
# Shared reference selection: only movies in BOTH final training sets.
# No held-out test observations from either partition enter this decision.
reference_training <- train %>% filter(Release_Date < cutoff_date)
common_references <- vapply(
  reference_training[c(movie_categories, history_categories)],
  most_common, character(1)
)
print(common_references)

# Four primary models: budget included in every model.
# Random history is exploratory: histories computed before splitting may contain
# outcomes from held-out rows. Chronological history assumes earlier outcomes
# are available by prediction time; release date alone cannot verify that.
chronological_results <- run_model(chrono_train, chrono_test, chrono_folds,
  "Chronological - History + Budget")
chronological_budget_results <- run_model(chrono_train, chrono_test, chrono_folds,
  "Chronological - No History + Budget", predictors = base_predictors)
random_results <- run_model(train, test, random_folds, "Random - History + Budget")
budget_results <- run_model(train, test, random_folds, "Random - No History + Budget",
  predictors = base_predictors)
# No History models retain all four movie characteristics and budget.
all_results <- setNames(list(chronological_results, chronological_budget_results,
  random_results, budget_results), c("Chronological - History + Budget",
  "Chronological - No History + Budget", "Random - History + Budget", "Random - No History + Budget"))
model_order <- names(all_results)
performance_comparison <- purrr::imap_dfr(all_results, function(r, label)
  mutate(r$comparison, Model = label, .before = 1))
budget_performance_comparison <- performance_comparison
print(performance_comparison, width = Inf)
# Keep original-style object names for the random model.
final_model <- random_results$final_model
best_threshold <- random_results$best_threshold
cv_predictions <- random_results$cv_predictions
test_predictions <- random_results$test_predictions
threshold_results <- random_results$threshold_results
model_coefficients <- random_results$coefficients
print(model_coefficients)

# Keep exports from this analysis separate from earlier three-model runs.
output_dir <- "capstone_four_models"
dir.create(output_dir, showWarnings = FALSE)
out <- function(name) file.path(output_dir, name)
model_files <- c("chronological_history", "chronological_no_history", "random_history", "random_no_history")

# Significant predictors and odds ratios
# Function to extract significant predictors
get_significant <- function(results) {
  
  results$coefficients %>%
    filter(
      term != "(Intercept)",
      !is.na(p.value),
      p.value < 0.10
    ) %>%
    mutate(
      Odds_Ratio = exp(estimate),
      Direction = case_when(
        Odds_Ratio > 1 ~ "Higher Odds",
        Odds_Ratio < 1 ~ "Lower Odds",
        TRUE ~ "No Effect"
      )
    ) %>%
    select(
      Predictor = term,
      Coefficient = estimate,
      Odds_Ratio,
      P_Value = p.value,
      Direction
    ) %>%
    arrange(P_Value)
}
# Function to create formatted table
make_significant_table <- function(data, split_type) {
  
  data %>%
    gt() %>%
    tab_header(
      title = split_type,
      subtitle = "Significant Predictors of Movie Profitability (p < 0.10)"
    ) %>%
    fmt_number(
      columns = c(Coefficient, Odds_Ratio),
      decimals = 3
    ) %>%
    fmt_number(
      columns = P_Value,
      decimals = 4
    ) %>%
    tab_style(cell_fill(color = "#D1FAE5"), cells_body(columns = Odds_Ratio, rows = Odds_Ratio > 1)) %>%
    tab_style(cell_fill(color = "#FEE2E2"), cells_body(columns = Odds_Ratio, rows = Odds_Ratio < 1)) %>%
    cols_label(
      Odds_Ratio = "Odds Ratio",
      P_Value = "P-Value"
    ) %>%
    tab_options(
      table.font.size = px(14),
      heading.title.font.size = px(22),
      column_labels.font.weight = "bold"
    )
}

significant_tables <- purrr::imap(all_results, function(r, label)
  make_significant_table(get_significant(r), label) %>%
    tab_source_note("Budget odds ratio is per $1 million of inflation-adjusted production budget."))
chrono_table <- significant_tables[[1]]
random_table <- significant_tables[[3]]
budget_table <- significant_tables[[4]]
chrono_significant <- get_significant(chronological_results)
random_significant <- get_significant(random_results)
budget_significant <- get_significant(budget_results)
all_coefficients <- purrr::imap_dfr(all_results, function(r, label)
  mutate(r$coefficients, Split = label)) %>% filter(term != "(Intercept)")
selected_terms <- all_coefficients %>% filter(!is.na(p.value), p.value < .10) %>% pull(term) %>% unique()
all_plot_data <- all_coefficients %>%
  filter(term %in% selected_terms, is.finite(estimate), is.finite(std.error)) %>%
  mutate(Odds_Ratio = exp(estimate), Lower_CI = exp(estimate - qnorm(.95)*std.error),
         Upper_CI = exp(estimate + qnorm(.95)*std.error), Significant = p.value < .10,
         Split = factor(Split, levels = model_order)) %>%
  filter(is.finite(Odds_Ratio), is.finite(Lower_CI), is.finite(Upper_CI), Lower_CI > 0)
significance_comparison <- all_coefficients %>% filter(term %in% selected_terms) %>%
  select(Predictor = term, Model = Split, Odds_Ratio, P_Value = p.value)
comparison_table <- significance_comparison %>% gt(groupname_col = "Model") %>%
  tab_header(title = "Significant Predictor Comparison", subtitle = "Terms significant in at least one model; all available estimates shown") %>%
  fmt_number(columns = Odds_Ratio, decimals = 3) %>% fmt_number(columns = P_Value, decimals = 5) %>%
  tab_style(cell_fill(color = "#D1FAE5"), cells_body(columns = Odds_Ratio, rows = Odds_Ratio > 1 & P_Value < .10)) %>%
  tab_style(cell_fill(color = "#FEE2E2"), cells_body(columns = Odds_Ratio, rows = Odds_Ratio < 1 & P_Value < .10))
print(comparison_table)
make_forest <- function(data, heading) {
  ggplot(data, aes(x = Odds_Ratio, y = term, color = Split, shape = Significant, group = Split)) +
    geom_vline(xintercept = 1, linetype = "dashed") +
    geom_errorbar(aes(xmin = Lower_CI, xmax = Upper_CI), orientation = "y", width = .2,
                  position = position_dodge(width = .7)) +
    geom_point(position = position_dodge(width = .7), size = 2.5) +
    scale_x_log10() + theme_minimal() + theme(legend.position = "bottom") +
    labs(title = heading, subtitle = "90% Wald confidence intervals", x = "Odds Ratio (Log Scale)", y = NULL)
}
all_predictor_plot <- make_forest(all_plot_data, "Predictors Across All Four Models")
significant_plot <- make_forest(filter(all_plot_data, Significant), "Significant Predictors of Movie Profitability")
print(all_predictor_plot)
print(significant_plot)
individual_plots <- setNames(lapply(model_order, function(label)
  make_forest(filter(all_plot_data, Split == label, Significant), label)), model_order)
budget_plot <- individual_plots[[4]]
for (i in seq_along(all_results)) {
  print(significant_tables[[i]])
  print(individual_plots[[i]])
  gtsave(significant_tables[[i]], out(paste0(model_files[i], "_significant_predictors.html")))
  ggsave(out(paste0(model_files[i], "_significant_predictors.png")), individual_plots[[i]], width = 10, height = 7, dpi = 300)
  ggsave(out(paste0(model_files[i], "_threshold.png")), all_results[[i]]$plot, width = 9, height = 6, dpi = 300)
}
gtsave(comparison_table, out("significant_predictor_comparison.html"))
ggsave(out("all_four_predictors.png"), all_predictor_plot, width = 12, height = max(7, .35 * length(selected_terms) + 2), dpi = 300)
ggsave(out("significant_predictors.png"), significant_plot, width = 12, height = max(7, .35 * length(selected_terms) + 2), dpi = 300)
write.csv(performance_comparison, out("all_four_model_performance.csv"), row.names = FALSE)
write.csv(all_coefficients, out("all_coefficients.csv"), row.names = FALSE)

# Threshold plots

all_thresholds <- purrr::imap_dfr(all_results, function(r, label)
  mutate(r$threshold_results, Model = factor(label, levels = model_order)))
optimal_thresholds <- tibble(Model = factor(model_order, levels = model_order),
  Threshold = vapply(all_results, function(r) r$best_threshold, numeric(1)))
# Create combined threshold graphic
threshold_plot <- ggplot(all_thresholds, aes(x = Threshold)) +
  
  geom_line(aes(y = Precision, color = "Precision"),
            linewidth = 1, na.rm = TRUE) +
  
  geom_line(aes(y = Recall, color = "Recall"),
            linewidth = 1, na.rm = TRUE) +
  
  geom_hline(yintercept = 0.50,
             linetype = "dashed", color = "gray50") +
  
  geom_vline(data = optimal_thresholds,
             aes(xintercept = Threshold),
             linetype = "dotted", linewidth = 1) +
  
  geom_text(
    data = optimal_thresholds,
    aes(x = Threshold, y = 0.10,
        label = paste0("Threshold: ", round(Threshold, 3))),
    inherit.aes = FALSE,
    angle = 90,
    hjust = 0,
    vjust = -0.5,
    size = 3.5
  ) +
  
  facet_wrap(~ Model, ncol = 2) +
  
  scale_color_manual(values = c(
    "Precision" = "steelblue",
    "Recall" = "firebrick"
  )) +
  
  scale_y_continuous(
    limits = c(0, 1),
    labels = scales::percent
  ) +
  
  labs(
    title = "Classification Threshold Optimization",
    subtitle = "Maximizing precision while maintaining at least 50% CV recall",
    x = "Classification Threshold",
    y = "Performance",
    color = NULL
  ) +
  
  theme_minimal(base_size = 13) +
  
  theme(
    legend.position = "bottom",
    plot.title = element_text(face = "bold"),
    strip.text = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  )

print(threshold_plot)

# Test performance

# Shared performance calculations for primary and ablation models.
safe_div <- function(a, b) ifelse(b == 0, NA_real_, a / b)
get_specificity <- function(results, model_name) {
  p <- results$test_predictions
  TP <- sum(p$Predicted_Class == "Profit" & p$Binary_Profit == "Profit")
  FP <- sum(p$Predicted_Class == "Profit" & p$Binary_Profit == "Loss")
  TN <- sum(p$Predicted_Class == "Loss" & p$Binary_Profit == "Loss")
  FN <- sum(p$Predicted_Class == "Loss" & p$Binary_Profit == "Profit")
  tibble(Model = model_name, Threshold = results$best_threshold, TP, FP, TN, FN,
    Precision = safe_div(TP, TP + FP), Recall = safe_div(TP, TP + FN),
    Specificity = safe_div(TN, TN + FP), NPV = safe_div(TN, TN + FN),
    False_Positive_Rate = safe_div(FP, FP + TN),
    Balanced_Accuracy = (Recall + Specificity)/2,
    Accuracy = safe_div(TP + TN, TP + FP + TN + FN),
    F1 = safe_div(2*TP, 2*TP + FP + FN), ROC_AUC = results$roc_auc,
    Baseline_Profit = safe_div(TP + FN, TP + FP + TN + FN),
    Baseline_Loss = 1 - Baseline_Profit,
    Precision_Improvement = Precision - Baseline_Profit,
    NPV_Improvement = NPV - Baseline_Loss,
    Precision_Lift = safe_div(Precision, Baseline_Profit),
    NPV_Lift = safe_div(NPV, Baseline_Loss),
    Loss_Reduction = 1 - safe_div(1 - Precision, Baseline_Loss))
}
specificity_comparison <- purrr::imap_dfr(all_results, get_specificity)
lift_comparison <- specificity_comparison
test_comparison <- specificity_comparison %>% select(Model, Threshold, Precision, Recall, F1, Accuracy, Specificity, NPV, Balanced_Accuracy, ROC_AUC)
print(test_comparison, width = Inf)
test_comparison_table <- test_comparison %>%
  gt() %>%
  
  tab_header(
    title = "Movie Profitability Model Comparison",
    subtitle = "Held-Out Test Performance at CV-Optimized Thresholds"
  ) %>%
  
  fmt_number(
    columns = Threshold,
    decimals = 3
  ) %>%
  
  fmt_percent(
    columns = c(Precision, Recall, F1, Accuracy, Specificity, NPV, Balanced_Accuracy),
    decimals = 2
  ) %>%
  fmt_number(columns = ROC_AUC, decimals = 3) %>%
  
  data_color(
    columns = c(Precision, Recall, F1, Accuracy, Specificity, NPV, Balanced_Accuracy, ROC_AUC),
    method = "numeric",
    palette = c("#FEE2E2", "#FFFFFF", "#D1FAE5")
  ) %>%
  
  cols_label(
    Threshold = "Optimal Threshold",
    Precision = "Test Precision",
    Recall = "Test Recall",
    F1 = "F1 Score"
  ) %>%
  
  tab_options(
    table.font.size = px(14),
    heading.title.font.size = px(22),
    column_labels.font.weight = "bold"
  ) %>%
  
  tab_source_note(
    "Thresholds selected through CV with a minimum recall of 50%."
  )

print(test_comparison_table)

cv_test_comparison <- performance_comparison %>%
  select(Model, Dataset, Threshold, Precision, Recall) %>%
  pivot_wider(names_from = Dataset, values_from = c(Precision, Recall))
cv_test_table <- cv_test_comparison %>% gt() %>%
  tab_header(title = "Cross-Validation vs. Testing Performance") %>%
  fmt_number(columns = Threshold, decimals = 3) %>%
  fmt_percent(columns = starts_with(c("Precision", "Recall")), decimals = 2)
print(cv_test_table)
lift_table <- lift_comparison %>% select(Model, Baseline_Profit, Baseline_Loss, Precision, NPV, Precision_Improvement, NPV_Improvement, Precision_Lift, NPV_Lift, Loss_Reduction) %>%
  gt() %>% tab_header(title = "Predictive Lift and Relative Loss Frequency Reduction") %>%
  fmt_percent(columns = -c(Model, Precision_Lift, NPV_Lift), decimals = 2) %>%
  fmt_number(columns = c(Precision_Lift, NPV_Lift), decimals = 3)
print(lift_table)
classification_table <- specificity_comparison %>%
  select(Model, Threshold, Precision, Recall, Specificity, NPV, False_Positive_Rate, Balanced_Accuracy) %>%
  gt() %>% tab_header(title = "Model Classification Performance", subtitle = "Held-out testing data") %>%
  fmt_number(columns = Threshold, decimals = 3) %>%
  fmt_percent(columns = -c(Model, Threshold), decimals = 2)
print(classification_table)
gtsave(classification_table, out("classification_performance.html"))
if (interactive()) { View(specificity_comparison); View(lift_comparison) }
ggsave(out("all_four_thresholds.png"), threshold_plot, width = 13, height = 9, dpi = 300)
gtsave(test_comparison_table, out("test_model_comparison.html"))
gtsave(cv_test_table, out("cv_test_comparison.html"))
gtsave(lift_table, out("predictive_lift.html"))
write.csv(test_comparison, out("test_model_comparison.csv"), row.names = FALSE)
write.csv(lift_comparison, out("all_test_metrics.csv"), row.names = FALSE)

# Reference categories and creative-type exploration
summary(as.factor(model_data$Creative.Type))
# Reference categories explicitly selected and used in each final model.
get_reference_categories <- function(results, model_name, training_data) {
  rec <- recipe(reformulate(results$predictors, response = "Binary_Profit"), data = training_data) %>%
    step_unknown(all_nominal_predictors()) %>% step_novel(all_nominal_predictors()) %>%
    step_other(all_of(movie_categories), threshold = .01, other = "Other")
  training_data <- juice(prep(rec, training = training_data))
  bind_rows(lapply(names(results$references), function(variable) {
    reference <- unname(results$references[[variable]])
    rows <- as.character(training_data[[variable]]) == reference
    tibble(Model = model_name, Predictor = variable, Reference = reference,
           Most_Common_In_Model_Training = most_common(training_data[[variable]]),
           Movies = sum(rows, na.rm = TRUE),
           Profit_Rate = if (any(rows, na.rm = TRUE))
             mean(training_data$Binary_Profit[which(rows)] == "Profit") else NA_real_)
  }))
}

reference_categories <- purrr::imap_dfr(all_results, function(r, label)
  get_reference_categories(r, label, if (startsWith(label, "Chronological")) chrono_train else train))
print(reference_categories, n = Inf)
reference_table <- reference_categories %>%
  gt(groupname_col = "Model") %>%
  tab_header(title = "Reference Category Analysis",
             subtitle = "Shared training-selected baselines; counts and rates within each training set") %>%
  fmt_percent(columns = Profit_Rate, decimals = 1)
print(reference_table)
gtsave(reference_table, out("reference_categories.html"))
write.csv(reference_categories, out("reference_categories.csv"), row.names = FALSE)

# Additional removed/aliased columns are not automatically reference levels.
for (result in all_results) {
  rec <- extract_recipe(result$final_model, estimated = TRUE)
  for (i in which(vapply(rec$steps, inherits, logical(1), "step_zv") |
                  vapply(rec$steps, inherits, logical(1), "step_lincomb"))) {
    print(tidy(rec, number = i))
  }
  print(alias(extract_fit_parsnip(result$final_model)$fit))
}

model_data %>%
  group_by(Creative.Type) %>%
  summarise(
    Movies = n(),
    Profitable = sum(Binary_Profit == "Profit"),
    Profit_Rate = mean(Binary_Profit == "Profit")
  ) %>%
  arrange(desc(Profit_Rate))



all_coefficients %>%
  filter(
    grepl("Creative.Type", term, fixed = TRUE),
    p.value < 0.10
  ) %>%
  select(Split, term, Odds_Ratio, p.value)


# Ablation analysis

# Predictor removal analysis: same random history + budget baseline as Model 3.
# Budget is removed only for its explicit ablation; Creative Type Only is the
# original standalone diagnostic, not one of the four primary models.
# Ablation analysis - Random WITHOUT History

ablation_predictors <- base_predictors

run_ablation_model <- function(predictors, label) {
  run_model(
    train, test, random_folds,
    label,
    predictors = predictors,
    show = FALSE
  )
}

ablation_results <- list()

# Random WITHOUT History + Budget baseline
ablation_results[["Full Model"]] <- budget_results

# Remove each of the five predictors individually
for (variable in ablation_predictors) {
  
  model_name <- paste("Without", variable)
  
  remaining_predictors <- setdiff(
    ablation_predictors,
    variable
  )
  
  cat("\nRunning:", model_name, "\n")
  
  ablation_results[[model_name]] <- run_ablation_model(
    remaining_predictors,
    model_name
  )
}

# Creative Type standalone model
ablation_results[["Creative Type Only"]] <-
  run_ablation_model(
    "Creative.Type",
    "Creative Type Only"
  )

print(names(ablation_results))
ablation_comparison <- purrr::imap_dfr(ablation_results, get_specificity)
baseline <- ablation_comparison %>%
  filter(Model == "Full Model")

ablation_comparison <- ablation_comparison %>%
  mutate(
    Precision_Change = Precision - baseline$Precision,
    
    Recall_Change = Recall - baseline$Recall,
    
    Specificity_Change =
      Specificity - baseline$Specificity,
    
    NPV_Change = NPV - baseline$NPV,
    
    AUC_Change = ROC_AUC - baseline$ROC_AUC
  )

if (interactive()) View(ablation_comparison)


ablation_table <- ablation_comparison %>%
  select(
    Model,
    Precision,
    Recall,
    Specificity,
    NPV,
    ROC_AUC,
    Precision_Change,
    Recall_Change,
    AUC_Change
  ) %>%
  gt() %>%
  tab_header(
    title = "Predictor Ablation Study",
    subtitle = "Held-out performance relative to the full model"
  ) %>%
  fmt_percent(
    columns = c(
      Precision, Recall, Specificity, NPV
    ),
    decimals = 1
  ) %>%
  fmt_number(
    columns = ROC_AUC,
    decimals = 3
  ) %>%
  fmt(
    columns = c(Precision_Change, Recall_Change),
    fns = function(x) {
      sprintf("%+.2f pp", 100 * x)
    }
  ) %>%
  fmt_number(
    columns = AUC_Change,
    decimals = 3
  ) %>%
  tab_style(cell_fill(color = "#FEE2E2"), cells_body(columns = Precision_Change, rows = Precision_Change < 0)) %>%
  tab_style(cell_fill(color = "#D1FAE5"), cells_body(columns = Precision_Change, rows = Precision_Change > 0)) %>%
  tab_style(cell_fill(color = "#FEE2E2"), cells_body(columns = Recall_Change, rows = Recall_Change < 0)) %>%
  tab_style(cell_fill(color = "#D1FAE5"), cells_body(columns = Recall_Change, rows = Recall_Change > 0)) %>%
  tab_style(cell_fill(color = "#FEE2E2"), cells_body(columns = AUC_Change, rows = AUC_Change < 0)) %>%
  tab_style(cell_fill(color = "#D1FAE5"), cells_body(columns = AUC_Change, rows = AUC_Change > 0)) %>%
  tab_style(
    style = cell_text(weight = "bold"),
    locations = cells_body(
      rows = Model == "Full Model"
    )
  ) %>%
  tab_spanner(
    label = "Change From Baseline",
    columns = c(
      Precision_Change,
      Recall_Change,
      AUC_Change
    )
  ) %>%
  tab_source_note(
    "Identical data partitions and CV folds; thresholds optimized separately."
  )

print(ablation_table)


ablation_importance <- ablation_comparison %>%
  filter(grepl("^Without ", Model)) %>%
  mutate(
    Predictor = sub("^Without ", "", Model),
    Precision_Contribution = -Precision_Change,
    AUC_Contribution = -AUC_Change
  )




precision_importance_plot <- ggplot(
  ablation_importance,
  aes(
    x = reorder(Predictor, Precision_Contribution),
    y = Precision_Contribution,
    fill = Precision_Contribution > 0
  )
) +
  geom_col(width = 0.65) +
  geom_hline(yintercept = 0) +
  geom_text(
    aes(label = sprintf(
      "%+.1f pp",
      Precision_Contribution * 100
    )),
    hjust = ifelse(
      ablation_importance$Precision_Contribution > 0,
      -0.1, 1.1
    )
  ) +
  coord_flip() +
  scale_y_continuous(
    labels = scales::percent,
    expand = expansion(mult = c(0.25, 0.25))
  ) +
  scale_fill_manual(
    values = c("firebrick", "steelblue")
  ) +
  labs(
    title = "Predictor Importance: Precision",
    subtitle = "Precision lost when each predictor is removed",
    x = NULL,
    y = "Contribution to Test Precision"
  ) +
  theme_minimal(base_size = 13) +
  theme(legend.position = "none")

print(precision_importance_plot)


auc_importance_plot <- ggplot(
  ablation_importance,
  aes(
    x = reorder(Predictor, AUC_Contribution),
    y = AUC_Contribution,
    fill = AUC_Contribution > 0
  )
) +
  geom_col(width = 0.65) +
  geom_hline(yintercept = 0) +
  coord_flip() +
  scale_fill_manual(
    values = c("firebrick", "steelblue")
  ) +
  labs(
    title = "Predictor Importance: ROC AUC",
    subtitle = "Discrimination performance lost when a predictor is removed",
    x = NULL,
    y = "Contribution to ROC AUC"
  ) +
  theme_minimal(base_size = 13) +
  theme(legend.position = "none")

print(auc_importance_plot)




full_glm <- extract_fit_parsnip(
  budget_results$final_model
)$fit

variable_significance <- purrr::map_dfr(
  ablation_predictors,
  function(variable) {
    
    reduced_glm <- extract_fit_parsnip(
      ablation_results[[
        paste("Without", variable)
      ]]$final_model
    )$fit
    
    stopifnot(
      nobs(full_glm) == nobs(reduced_glm)
    )
    
    X_full <- model.matrix(full_glm)
    X_reduced <- model.matrix(reduced_glm)
    nested <- qr(cbind(X_full, X_reduced))$rank == qr(X_full)$rank &&
      identical(as.vector(model.response(model.frame(full_glm))),
                as.vector(model.response(model.frame(reduced_glm))))
    if (!nested) warning(paste("Non-nested design for", variable, "- LRT omitted"))
    full_ll <- logLik(full_glm)
    reduced_ll <- logLik(reduced_glm)
    
    LRT <- 2 * (
      as.numeric(full_ll) -
        as.numeric(reduced_ll)
    )
    
    DF <- attr(full_ll, "df") -
      attr(reduced_ll, "df")
    
    tibble(
      Predictor = variable,
      LRT = LRT,
      DF = DF,
      P_Value = if (
        nested && DF > 0 && LRT >= -1e-6 && full_glm$converged && reduced_glm$converged
      ) {
        pchisq(
          max(0, LRT),
          df = DF,
          lower.tail = FALSE
        )
      } else {
        NA_real_
      }
    )
  }
) %>%
  mutate(
    Adjusted_P_Value = p.adjust(
      P_Value,
      method = "holm"
    )
  ) %>%
  arrange(P_Value)

if (interactive()) View(variable_significance)



final_predictor_analysis <- variable_significance %>%
  left_join(
    ablation_importance %>%
      select(
        Predictor,
        Precision_Contribution,
        AUC_Contribution,
        Recall_Change
      ),
    by = "Predictor"
  ) %>%
  arrange(desc(AUC_Contribution))

predictor_analysis_table <- final_predictor_analysis %>%
  gt() %>%
  tab_header(
    title = "Statistical and Predictive Importance",
    subtitle = "Likelihood ratio testing and out-of-sample ablation"
  ) %>%
  fmt_number(
    columns = LRT,
    decimals = 2
  ) %>%
  fmt_number(
    columns = c(P_Value, Adjusted_P_Value),
    decimals = 5
  ) %>%
  fmt_number(
    columns = AUC_Contribution,
    decimals = 4
  ) %>%
  fmt(
    columns = c(
      Precision_Contribution,
      Recall_Change
    ),
    fns = function(x) {
      sprintf("%+.2f pp", 100 * x)
    }
  ) %>%
  tab_style(
    style = cell_fill(color = "#D1FAE5"),
    locations = cells_body(
      columns = Adjusted_P_Value,
      rows = Adjusted_P_Value < 0.10
    )
  )

print(predictor_analysis_table)

gtsave(
  ablation_table,
  out("ablation_comparison.html")
)

gtsave(
  predictor_analysis_table,
  out("predictor_importance.html")
)

ggsave(
  out("precision_importance.png"),
  precision_importance_plot,
  width = 10,
  height = 6,
  dpi = 300
)

ggsave(
  out("auc_importance.png"),
  auc_importance_plot,
  width = 10,
  height = 6,
  dpi = 300
)

write.csv(
  final_predictor_analysis,
  out("predictor_importance.csv"),
  row.names = FALSE
)

write.csv(
  ablation_comparison,
  out("ablation_comparison.csv"),
  row.names = FALSE
)






lift_comparison <- lift_comparison %>%
  mutate(
    Total_Movies = TP + FP + TN + FN,
    Movies_Selected = TP + FP,
    Movies_Rejected = TN + FN,
    Selection_Rate = Movies_Selected / Total_Movies
  )

View(lift_comparison)




lift_comparison %>%
  select(
    Model,
    Total_Movies,
    Movies_Selected,
    Selection_Rate,
    Precision,
    Recall,
    Precision_Lift,
    Loss_Reduction
  ) %>%
  gt() %>%
  tab_header(
    title = "Practical Model Performance",
    subtitle = "Selection rate and improvement over random selection"
  ) %>%
  fmt_percent(
    columns = c(
      Selection_Rate,
      Precision,
      Recall,
      Loss_Reduction
    ),
    decimals = 2
  ) %>%
  fmt_number(
    columns = Precision_Lift,
    decimals = 3
  )



lift_comparison <- lift_comparison %>%
  mutate(
    Expected_Random_Losses = Movies_Selected * Baseline_Loss,
    Model_Losses = FP,
    Losses_Avoided = Expected_Random_Losses - Model_Losses,
    Population_Impact = Losses_Avoided / Total_Movies
  )

View(lift_comparison)






# Extra exports for the presentation
write.csv(all_thresholds, out("all_threshold_curves.csv"), row.names = FALSE)
write.csv(lift_comparison, out("lift_population_impact.csv"), row.names = FALSE)
write.csv(reference_categories, out("reference_categories.csv"), row.names = FALSE)
write.csv(table(model_data$Binary_Profit) %>% as.data.frame(), out("class_balance.csv"), row.names = FALSE)
write.csv(data.frame(n_total = nrow(model_data), n_train = nrow(train), n_test = nrow(test),
                     date_min = min(model_data$Release_Date), date_max = max(model_data$Release_Date)),
          out("dataset_summary.csv"), row.names = FALSE)

movies %>%
  filter(Profit > 0) %>%
  summarise(
    Profitable_Movies = n(),
    Average_Profit_Millions = mean(Profit, na.rm = TRUE) / 1e6,
    Median_Profit_Millions = median(Profit, na.rm = TRUE) / 1e6,
    SD_Profit_Millions = sd(Profit, na.rm = TRUE) / 1e6
  )



library(dplyr)
library(tidymodels)

# 1. Reconstruct the original movie row ordering
financial_data <- movies %>%
  filter(
    !is.na(Release_Date),
    !is.na(Binary_Profit)
  ) %>%
  arrange(Release_Date) %>%
  mutate(
    Binary_Profit = factor(
      Binary_Profit,
      levels = c(0, 1),
      labels = c("Loss", "Profit")
    )
  )

# 2. Verify alignment with original modeling data
stopifnot(
  nrow(financial_data) == nrow(model_data),
  identical(financial_data$Release_Date,
            model_data$Release_Date),
  isTRUE(all.equal(financial_data$Budget,
                   model_data$Budget)),
  identical(
    as.character(financial_data$Binary_Profit),
    as.character(model_data$Binary_Profit)
  )
)

# 3. Recover original test row indices
test_indices <- as.integer(
  random_split,
  data = "assessment"
)

test_financial <- financial_data[test_indices, ]

# 4. Verify alignment with test data
stopifnot(
  nrow(test_financial) == nrow(test),
  identical(test_financial$Release_Date,
            test$Release_Date),
  isTRUE(all.equal(test_financial$Budget,
                   test$Budget)),
  identical(
    as.character(test_financial$Binary_Profit),
    as.character(test$Binary_Profit)
  ),
  !anyNA(test_financial$Profit)
)

# 5. Generate predictions in verified test order
predictions <- predict(
  budget_results$final_model,
  new_data = test,
  type = "prob"
)

test_financial$Predicted_Class <- ifelse(
  predictions$.pred_Profit >= budget_results$best_threshold,
  "Profit",
  "Loss"
)

# 6. Select movies predicted to be profitable
selected_movies <- test_financial %>%
  filter(Predicted_Class == "Profit")

total_movies <- nrow(test_financial)
movies_selected <- nrow(selected_movies)

selection_rate <- movies_selected / total_movies

# 7. Calculate economic outcomes
mean_random <- mean(test_financial$Profit)
mean_model <- mean(selected_movies$Profit)

total_model_profit <- sum(selected_movies$Profit)

expected_random_profit <- movies_selected * mean_random

additional_profit <- total_model_profit -
  expected_random_profit

# 8. Calculate population impact
baseline_profit <- mean(
  test_financial$Binary_Profit == "Profit"
)

precision <- mean(
  selected_movies$Binary_Profit == "Profit"
)

population_impact <- selection_rate *
  (precision - baseline_profit)

# 9. Create final table
economic_comparison <- tibble(
  Metric = c(
    "Total Movies",
    "Movies Selected",
    "Selection Rate (%)",
    "Baseline Profitability (%)",
    "Model Precision (%)",
    "Population Impact (%)",
    "Random Average Profit ($M)",
    "Model Average Profit ($M)",
    "Random Median Profit ($M)",
    "Model Median Profit ($M)",
    "Additional Profit Per Selection ($M)",
    "Expected Random Total Profit ($M)",
    "Model Total Profit ($M)",
    "Total Additional Profit ($M)",
    "Additional Profit Per 100 Pitches ($M)"
  ),
  Value = c(
    total_movies,
    movies_selected,
    selection_rate * 100,
    baseline_profit * 100,
    precision * 100,
    population_impact * 100,
    mean_random / 1e6,
    mean_model / 1e6,
    median(test_financial$Profit) / 1e6,
    median(selected_movies$Profit) / 1e6,
    (mean_model - mean_random) / 1e6,
    expected_random_profit / 1e6,
    total_model_profit / 1e6,
    additional_profit / 1e6,
    additional_profit / total_movies * 100 / 1e6
  )
) %>%
  mutate(Value = round(Value, 2))

print(economic_comparison, n = Inf, width = Inf)

View(economic_comparison)





economic_impact <- test_financial %>%
  summarise(
    Average_Profit_M = mean(Profit[Profit > 0]) / 1e6,
    
    Average_Loss_M = mean(-Profit[Profit <= 0]) / 1e6,
    
    Extra_Profitable_Movies = population_impact * 100,
    
    Additional_Profit_M =
      Extra_Profitable_Movies * Average_Profit_M,
    
    Avoided_Losses_M =
      Extra_Profitable_Movies * Average_Loss_M,
    
    Total_Economic_Benefit_M =
      Additional_Profit_M + Avoided_Losses_M
  )

View(economic_impact)











economic_impact_median <- test_financial %>%
  summarise(
    Median_Profit_M = median(Profit[Profit > 0]) / 1e6,
    
    Median_Loss_M = median(-Profit[Profit <= 0]) / 1e6,
    
    Extra_Profitable_Movies = population_impact * 100,
    
    Additional_Profit_M =
      Extra_Profitable_Movies * Median_Profit_M,
    
    Avoided_Losses_M =
      Extra_Profitable_Movies * Median_Loss_M,
    
    Total_Economic_Benefit_M =
      Additional_Profit_M + Avoided_Losses_M
  )

View(economic_impact_median)
