# COM-B heterogeneous prediction and configurational screening
# Outputs: data_proc/result_comb/

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(purrr)
  library(readxl)
  library(ggplot2)
  library(glmnet)
  library(ranger)
  library(broom)
})

set.seed(20261222)
out_dir <- file.path("data_proc", "result_comb")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

years <- 2019:2023
mapping <- read_excel("data_raw/colname_mapping.xlsx")

construct_items <- list(
  capability = c("scal_know_sort", "know_process", "self_efficacy", "info_access"),
  physical_opportunity = c("if_sign_sort", "if_bin_clean", "if_bin_close",
                           "category_trouble", "time_cost_troub"),
  social_opportunity = c("if_neighbor_ws", "if_family_ws", "regulate_commu_rule"),
  # `irrelev` is excluded because its direction in the mapping conflicts with
  # its negatively worded text; it should be audited against the codebook.
  intrinsic_motivation = c("threat", "if_no_ws_guilty"),
  policy_responsiveness = c("regulate_law", "regulate_fine", "green_acc_income",
                            "if_green_prize", "if_reward_better")
)
score_vars <- names(construct_items)
demographic_vars <- c("gender", "age", "education", "income", "family_size",
                      "elder_num", "child_num", "hukou")
needed <- unique(c(unlist(construct_items), demographic_vars, "seper_recyc"))

rename_vector <- function(year) {
  col_year <- paste0("col_", year)
  z <- mapping %>%
    filter(!is.na(.data[[col_year]])) %>%
    transmute(old = .data[[col_year]], new = unified_name_en)
  setNames(z$old, z$new)
}

to_numeric <- function(x) {
  z <- trimws(tolower(as.character(x)))
  out <- suppressWarnings(as.numeric(z))
  letter_value <- match(substr(z, 1, 1), letters[1:5])
  out[is.na(out) & !is.na(letter_value)] <- letter_value[is.na(out) & !is.na(letter_value)]
  out[out %in% c(-3, -2)] <- NA_real_
  out
}

read_year <- function(year) {
  read_excel(file.path("data_raw", paste0("SHWS", year, ".xlsx"))) %>%
    rename(any_of(rename_vector(year))) %>%
    select(any_of(needed)) %>%
    mutate(across(everything(), to_numeric), year = year)
}

dat <- map_dfr(years, read_year)

reverse_vars <- mapping %>%
  filter(var_scale5_rev == 1, unified_name_en %in% names(dat)) %>%
  pull(unified_name_en)
dat <- dat %>% mutate(across(all_of(reverse_vars), ~ 6 - .x))

# Scores require at least half of their component items.
row_score <- function(data, vars) {
  x <- as.matrix(data[, vars, drop = FALSE])
  n_ok <- rowSums(!is.na(x))
  ans <- rowMeans(x, na.rm = TRUE)
  ans[n_ok < ceiling(length(vars) / 2)] <- NA_real_
  ans
}

for (nm in names(construct_items)) dat[[nm]] <- row_score(dat, construct_items[[nm]])

dat <- dat %>%
  mutate(
    outcome_ordinal = seper_recyc,
    outcome_high = as.integer(seper_recyc >= 4),
    year = factor(year),
    gender_group = case_when(gender == 1 ~ "male", gender == 2 ~ "female", TRUE ~ "missing"),
    age_group = case_when(age <= 25 ~ "<=25", age <= 40 ~ "26-40",
                          age <= 60 ~ "41-60", age <= 100 ~ ">60", TRUE ~ "missing"),
    income_group = case_when(income <= 2 ~ "low", income <= 4 ~ "middle",
                             income >= 5 ~ "high", TRUE ~ "missing"),
    elder_group = case_when(elder_num > 0 ~ "with_elder", elder_num == 0 ~ "no_elder",
                            TRUE ~ "missing"),
    child_group = case_when(child_num > 0 ~ "with_child", child_num == 0 ~ "no_child",
                            TRUE ~ "missing"),
    family_group = case_when(family_size <= 1 ~ "one", family_size <= 3 ~ "two_three",
                             family_size >= 4 ~ "four_plus", TRUE ~ "missing")
  ) %>%
  filter(!is.na(outcome_high))

sample_summary <- dat %>%
  group_by(year) %>%
  summarise(n = n(), high_sorting_n = sum(outcome_high),
            high_sorting_rate = mean(outcome_high), mean_ordinal = mean(outcome_ordinal),
            .groups = "drop")
write.csv(sample_summary, file.path(out_dir, "sample_outcome_by_year.csv"), row.names = FALSE)

predictor_vars <- c(score_vars, "gender", "age", "education", "income", "family_size",
                    "elder_num", "child_num", "hukou")

impute_from_train <- function(train, test, vars) {
  for (v in vars) {
    med <- median(train[[v]], na.rm = TRUE)
    if (!is.finite(med)) med <- 0
    train[[v]][is.na(train[[v]])] <- med
    test[[v]][is.na(test[[v]])] <- med
  }
  list(train = train, test = test)
}

auc_rank <- function(y, p) {
  ok <- is.finite(p) & !is.na(y)
  y <- y[ok]; p <- p[ok]
  n1 <- sum(y == 1); n0 <- sum(y == 0)
  if (n1 == 0 || n0 == 0) return(NA_real_)
  (sum(rank(p, ties.method = "average")[y == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}

calibration <- function(y, p) {
  p <- pmin(pmax(p, 1e-6), 1 - 1e-6)
  lp <- qlogis(p)
  fit <- tryCatch(glm(y ~ lp, family = binomial()), error = function(e) NULL)
  if (is.null(fit)) return(c(intercept = NA_real_, slope = NA_real_))
  setNames(coef(fit), c("intercept", "slope"))
}

metric_row <- function(y, p, model, held_out_year) {
  cal <- calibration(y, p)
  tibble(model = model, held_out_year = held_out_year, n = length(y),
         prevalence = mean(y), auc = auc_rank(y, p),
         brier = mean((y - p)^2), accuracy = mean((p >= .5) == y),
         calibration_intercept = cal[[1]], calibration_slope = cal[[2]])
}

all_predictions <- list()
all_performance <- list()
all_coef <- list()
all_importance <- list()

for (held in years) {
  train <- dat %>% filter(as.integer(as.character(year)) != held)
  test <- dat %>% filter(as.integer(as.character(year)) == held)
  imp <- impute_from_train(train, test, predictor_vars)
  train <- imp$train; test <- imp$test

  x_train <- model.matrix(~ . - 1, train[, predictor_vars, drop = FALSE])
  x_test <- model.matrix(~ . - 1, test[, predictor_vars, drop = FALSE])
  y_train <- train$outcome_high
  y_test <- test$outcome_high

  cvfit <- cv.glmnet(x_train, y_train, family = "binomial", alpha = .5,
                     type.measure = "deviance", nfolds = 10)
  p_en <- as.numeric(predict(cvfit, newx = x_test, s = "lambda.1se", type = "response"))
  cf <- as.matrix(coef(cvfit, s = "lambda.1se"))
  all_coef[[as.character(held)]] <- tibble(term = rownames(cf), coefficient = cf[, 1],
                                           held_out_year = held)

  rf_train <- train %>% select(outcome_high, all_of(predictor_vars)) %>%
    mutate(outcome_high = factor(outcome_high, levels = c(0, 1), labels = c("no", "yes")))
  rf_test <- test %>% select(all_of(predictor_vars))
  rf <- ranger(outcome_high ~ ., data = rf_train, probability = TRUE,
               num.trees = 1000, importance = "permutation", seed = 20261222 + held)
  p_rf <- predict(rf, data = rf_test)$predictions[, "yes"]
  all_importance[[as.character(held)]] <- tibble(
    variable = names(rf$variable.importance), importance = unname(rf$variable.importance),
    held_out_year = held
  )

  all_performance[[paste0(held, "_en")]] <- metric_row(y_test, p_en, "elastic_net", held)
  all_performance[[paste0(held, "_rf")]] <- metric_row(y_test, p_rf, "random_forest", held)
  all_predictions[[as.character(held)]] <- test %>%
    transmute(row_id = row_number(), year, outcome_high, outcome_ordinal,
              gender_group, age_group, income_group, elder_group, child_group, family_group,
              pred_elastic_net = p_en, pred_random_forest = p_rf)
}

performance <- bind_rows(all_performance)
predictions <- bind_rows(all_predictions)
coef_table <- bind_rows(all_coef)
importance <- bind_rows(all_importance)
write.csv(performance, file.path(out_dir, "loyo_model_performance.csv"), row.names = FALSE)
write.csv(predictions, file.path(out_dir, "out_of_year_predictions.csv"), row.names = FALSE)
write.csv(coef_table, file.path(out_dir, "elastic_net_coefficients.csv"), row.names = FALSE)
write.csv(importance, file.path(out_dir, "random_forest_importance.csv"), row.names = FALSE)

subgroup_metrics <- function(data, group_var, pred_var, model_name) {
  data %>%
    group_by(group = .data[[group_var]]) %>%
    summarise(n = n(), prevalence = mean(outcome_high),
              auc = auc_rank(outcome_high, .data[[pred_var]]),
              brier = mean((outcome_high - .data[[pred_var]])^2),
              accuracy = mean((.data[[pred_var]] >= .5) == outcome_high), .groups = "drop") %>%
    mutate(group_variable = group_var, model = model_name, .before = 1)
}

group_vars <- c("gender_group", "age_group", "income_group", "elder_group",
                "child_group", "family_group")
subgroup <- map_dfr(group_vars, function(g) {
  bind_rows(subgroup_metrics(predictions, g, "pred_elastic_net", "elastic_net"),
            subgroup_metrics(predictions, g, "pred_random_forest", "random_forest"))
})
write.csv(subgroup, file.path(out_dir, "subgroup_performance.csv"), row.names = FALSE)

# Association heterogeneity: common slopes versus all COM-B scores varying by year.
model_dat <- dat %>% select(outcome_high, year, all_of(score_vars), gender, age, education,
                            income, family_size, elder_num, child_num, hukou)
model_dat <- impute_from_train(model_dat, model_dat, setdiff(names(model_dat), c("outcome_high", "year")))$train
base_formula <- as.formula(paste("outcome_high ~ year +", paste(c(score_vars, "gender", "age",
  "education", "income", "family_size", "elder_num", "child_num", "hukou"), collapse = " + ")))
vary_formula <- as.formula(paste("outcome_high ~ year * (", paste(score_vars, collapse = " + "),
                                 ") + gender + age + education + income + family_size + elder_num + child_num + hukou"))
fit_base <- glm(base_formula, data = model_dat, family = binomial())
fit_vary <- glm(vary_formula, data = model_dat, family = binomial())
interaction_test <- broom::tidy(anova(fit_base, fit_vary, test = "LRT"))
write.csv(interaction_test, file.path(out_dir, "year_interaction_test.csv"), row.names = FALSE)
write.csv(broom::tidy(fit_vary, conf.int = TRUE),
          file.path(out_dir, "year_varying_coefficients.csv"), row.names = FALSE)

# Pre-specified demographic heterogeneity tests (association, not causation).
hetero_formula <- update(
  base_formula,
  . ~ . + capability:education + physical_opportunity:age +
    physical_opportunity:gender + physical_opportunity:family_size +
    social_opportunity:child_num + policy_responsiveness:income
)
fit_hetero <- glm(hetero_formula, data = model_dat, family = binomial())
hetero_test <- broom::tidy(anova(fit_base, fit_hetero, test = "LRT"))
write.csv(hetero_test, file.path(out_dir, "demographic_interaction_test.csv"), row.names = FALSE)
write.csv(broom::tidy(fit_hetero, conf.int = TRUE),
          file.path(out_dir, "demographic_interaction_coefficients.csv"), row.names = FALSE)

# Fuzzy-condition configurational screening. The result uses the same direct
# calibration as prediction, so consistency is a membership-weighted event rate.
fuzzy <- dat %>%
  mutate(across(all_of(score_vars), ~ pmin(pmax((.x - 1) / 4, 0), 1), .names = "f_{.col}"),
         f_outcome = outcome_high)
fuzzy_vars <- paste0("f_", score_vars)

configuration_table <- function(d, scope) {
  patterns <- expand.grid(rep(list(c(0, 1)), length(fuzzy_vars)))
  names(patterns) <- score_vars
  map_dfr(seq_len(nrow(patterns)), function(i) {
    memberships <- map2(fuzzy_vars, as.numeric(patterns[i, ]),
                        ~ if (.y == 1) d[[.x]] else 1 - d[[.x]])
    config_membership <- do.call(pmin, c(memberships, list(na.rm = TRUE)))
    denom <- sum(config_membership, na.rm = TRUE)
    numerator <- sum(pmin(config_membership, d$f_outcome), na.rm = TRUE)
    base_rate <- mean(d$f_outcome, na.rm = TRUE)
    tibble(
      scope = scope,
      configuration = paste0(ifelse(as.numeric(patterns[i, ]) == 1, "", "~"),
                             c("CAP", "PHY", "SOC", "MOT", "POL"), collapse = "*"),
      effective_n = sum(config_membership >= .5, na.rm = TRUE),
      consistency = ifelse(denom > 0, numerator / denom, NA_real_),
      base_rate = base_rate,
      consistency_lift = ifelse(base_rate > 0, (numerator / denom) / base_rate, NA_real_),
      coverage = numerator / sum(d$f_outcome, na.rm = TRUE)
    )
  })
}

configurations <- bind_rows(
  configuration_table(fuzzy, "pooled"),
  map_dfr(years, ~ configuration_table(filter(fuzzy, as.integer(as.character(year)) == .x), as.character(.x)))
) %>% arrange(scope, desc(consistency), desc(coverage))
write.csv(configurations, file.path(out_dir, "configuration_truth_table.csv"), row.names = FALSE)

p_perf <- ggplot(performance, aes(factor(held_out_year), auc, color = model, group = model)) +
  geom_hline(yintercept = .5, linetype = 2, color = "grey60") + geom_point(size = 2) +
  geom_line() + coord_cartesian(ylim = c(.45, 1)) + theme_minimal(base_size = 11) +
  labs(x = "Held-out year", y = "AUC", color = NULL,
       title = "Leave-one-year-out predictive discrimination")
ggsave(file.path(out_dir, "loyo_auc.pdf"), p_perf, width = 7, height = 4.5)

imp_plot <- importance %>% group_by(variable) %>%
  summarise(mean_importance = mean(importance), .groups = "drop") %>%
  arrange(mean_importance) %>% mutate(variable = factor(variable, levels = variable)) %>%
  ggplot(aes(mean_importance, variable)) + geom_col(fill = "#2878B5") +
  theme_minimal(base_size = 11) + labs(x = "Mean permutation importance", y = NULL,
                                      title = "Random-forest predictor importance")
ggsave(file.path(out_dir, "random_forest_importance.pdf"), imp_plot, width = 7, height = 5)

top_config <- configurations %>% filter(effective_n >= 20) %>% group_by(scope) %>%
  slice_max(consistency, n = 3, with_ties = FALSE) %>% ungroup()
summary_lines <- c(
  "# COM-B异质性预测与配置分析：自动摘要", "",
  "## 年度结果分布", "", paste(capture.output(print(sample_summary)), collapse = "\n"), "",
  "## 留一年预测性能", "", paste(capture.output(print(performance)), collapse = "\n"), "",
  "## 年份交互检验", "", paste(capture.output(print(interaction_test)), collapse = "\n"), "",
  "## 预设人群交互的联合检验", "", paste(capture.output(print(hetero_test)), collapse = "\n"), "",
  "## 各范围一致性最高的配置（有效案例数至少20）", "",
  paste(capture.output(print(top_config)), collapse = "\n"), "",
  "注意：这是预测和配置充分性筛选，不支持因果解释；政策响应题项不是实际政策暴露。"
)
writeLines(summary_lines, file.path(out_dir, "analysis_summary.md"))

cat("Analysis complete. Outputs written to", out_dir, "\n")
