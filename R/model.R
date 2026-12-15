# =====================================================================
# Nimbus Logistics - Group VII
# MACHINE LEARNING: Model A (pre-hire) and Model B (day-7 early warning)
# Algorithm: Logistic Regression (glm, binomial) - one classification model per decision point
# Validation: time-based split. Train = joined Apr-2024..Mar-2025, Test = Apr-2025..Mar-2026
# =====================================================================

suppressPackageStartupMessages({ library(pROC) })

TARGET <- "left_within_45d"

# Columns that must NEVER be predictors (known only after the outcome / too late)
LEAKAGE <- data.frame(
  column = c("days_worked_first_45d", "settlement_done", "exit_day", "exit_type",
             "exit_reason", "left_within_90d", "early_exit_cost_inr",
             "training_completion_pct_wk2", "first_2wk_overtime_hours", "gender", "age"),
  why = c(rep("Known only AFTER the outcome (leakage)", 7),
          rep("Known only after day 14 - half of leavers have already left", 2),
          rep("Protected characteristic - excluded for fairness; used only to audit the model", 2)))

FEAT_NUM_A <- c("prior_warehouse_exp_months", "jobs_last_12m", "last_job_tenure_months", "is_fresher",
                "commute_km", "long_commute", "company_transport_available", "housing_provided",
                "is_migrant", "local_language_match", "offered_wage_inr_pm", "wage_vs_market",
                "wage_vs_expected", "interview_rounds", "interview_score", "physical_fitness_pass",
                "background_check_days", "realistic_job_preview_given", "joining_bonus_inr",
                "time_to_hire_days", "offer_to_join_days", "peak_season_hire",
                "onboarding_batch_size", "supervisor_tenure_months", "shift_mismatch")
FEAT_CAT_A <- c("channel", "site_type", "job_role", "hire_type", "shift_assigned", "education")

FEAT_NUM_B <- c(FEAT_NUM_A, "orientation_done_day1", "buddy_assigned_day1", "ppe_issued_day1",
                "safety_induction_before_floor", "bank_payroll_ready_by_day7",
                "supervisor_1on1_week1", "wk1_delays", "wk1_delay_days", "responded_d7",
                "d7_satisfaction", "d7_supervisor", "d7_workload", "d7_safe", "d7_intent", "d7_recommend")
FEAT_CAT_B <- FEAT_CAT_A

FEATURE_LABELS <- c(
  job_role = "Job role", shift_assigned = "Shift assigned", housing_provided = "Housing provided", shift_mismatch = "Shift differs from preference",
  education = "Education", last_job_tenure_months = "Last job tenure (months)", site_type = "Site type", hire_type = "Hire type",
  wk1_delay_days = "Days of week-1 delays", ppe_issued_day1 = "PPE issued on day 1", d7_satisfaction = "Day-7 satisfaction",
  wage_vs_market = "Offered wage minus local market wage", wage_vs_expected = "Offered minus expected wage",
  commute_km = "Commute (km)", long_commute = "Commute > 15 km", peak_season_hire = "Joined in peak season (Sep-Nov)",
  offer_to_join_days = "Days from offer to joining", realistic_job_preview_given = "Realistic job preview given",
  responded_d7 = "Responded to day-7 pulse", d7_intent = "Day-7 intent to stay (1-5)",
  buddy_assigned_day1 = "Buddy assigned on day 1", orientation_done_day1 = "Orientation on day 1",
  bank_payroll_ready_by_day7 = "Bank / payroll ready by day 7", supervisor_1on1_week1 = "Supervisor 1:1 in week 1",
  safety_induction_before_floor = "Safety induction before floor", local_language_match = "Speaks local language",
  is_migrant = "Migrant worker", company_transport_available = "Company transport", channel = "Sourcing channel",
  supervisor_tenure_months = "Supervisor tenure (months)", wk1_delays = "Delayed week-1 checkpoints",
  interview_score = "Interview score", onboarding_batch_size = "Onboarding batch size")
nice <- function(x) ifelse(x %in% names(FEATURE_LABELS), FEATURE_LABELS[x], x)

# ---------------- Preparation (imputation learnt on TRAIN only) -------
fit_prep <- function(train, num, cat) {
  list(num = num, cat = cat,
       med = sapply(train[num], function(v) median(v, na.rm = TRUE)),
       mode = sapply(train[cat], function(v) names(sort(table(v), decreasing = TRUE))[1]),
       levels = lapply(train[cat], function(v) sort(unique(na.omit(v)))))
}
apply_prep <- function(df, prep) {
  out <- data.frame(row.names = seq_len(nrow(df)))
  for (c in prep$num) { v <- as.numeric(df[[c]]); v[is.na(v)] <- prep$med[[c]]; out[[c]] <- v }
  for (c in prep$cat) {
    v <- as.character(df[[c]]); v[is.na(v) | !v %in% prep$levels[[c]]] <- prep$mode[[c]]
    out[[c]] <- factor(v, levels = prep$levels[[c]])
  }
  out
}

# ---------------- Fit the logistic regression ------------------------
fit_models <- function(Xtr, ytr) {
  dtr <- cbind(Xtr, .y = factor(ytr, levels = c(0, 1)))
  logit <- suppressWarnings(glm(.y ~ ., data = dtr, family = binomial()))
  list(logit = logit)
}

predict_prob <- function(models, X) {
  list("Logistic Regression" = as.numeric(predict(models$logit, X, type = "response")))
}

run_model <- function(h, num, cat, name) {
  tr <- h$period == "Train (FY24-25)"
  prep <- fit_prep(h[tr, ], num, cat)
  X <- apply_prep(h, prep)
  y <- h[[TARGET]]
  models <- fit_models(X[tr, ], y[tr])
  p_test <- predict_prob(models, X[!tr, ])
  p_all <- predict_prob(models, X)
  rocs <- lapply(p_test, function(p) suppressMessages(roc(y[!tr], p, quiet = TRUE)))
  perf <- data.frame(Model = names(rocs),
                     `Test AUC` = round(sapply(rocs, function(r) as.numeric(auc(r))), 3),
                     check.names = FALSE)
  # Odds ratios (logistic)
  co <- summary(models$logit)$coefficients
  odds <- data.frame(term = rownames(co), odds_ratio = round(exp(co[, 1]), 3),
                     p_value = signif(co[, 4], 3), row.names = NULL) %>%
          filter(term != "(Intercept)") %>% arrange(p_value)
  # Driver strength: |z| of each coefficient (largest |z| per variable, so a category counts once)
  zt <- data.frame(term = rownames(co), z = abs(co[, 3]), row.names = NULL) %>% filter(term != "(Intercept)")
  zt$feature <- vapply(zt$term, function(t) { hit <- c(num, cat)[startsWith(t, c(num, cat))]; if (length(hit)) hit[which.max(nchar(hit))] else t }, "")
  imp_df <- zt %>% group_by(feature) %>% summarise(importance = max(z), .groups = "drop") %>% arrange(desc(importance))
  list(name = name, prep = prep, models = models, X = X, y = y, train = tr,
       p_test = p_test, p_all = p_all, rocs = rocs, perf = perf, odds = odds,
       importance = as.data.frame(imp_df),
       ids = h$hire_id)
}

# Confusion matrix & metrics at a threshold
metrics_at <- function(y, p, thr) {
  pred <- as.integer(p >= thr)
  TP <- sum(pred == 1 & y == 1); FP <- sum(pred == 1 & y == 0)
  FN <- sum(pred == 0 & y == 1); TN <- sum(pred == 0 & y == 0)
  list(TP = TP, FP = FP, FN = FN, TN = TN,
       accuracy = (TP + TN) / length(y), recall = TP / max(TP + FN, 1),
       precision = TP / max(TP + FP, 1), flagged = mean(pred),
       f1 = 2 * TP / max(2 * TP + FP + FN, 1))
}

# Business cost of using the model at each threshold
cost_curve <- function(y, p, exit_cost, int_cost, success) {
  thr <- seq(0.05, 0.95, by = 0.01)
  do.call(rbind, lapply(thr, function(t) {
    m <- metrics_at(y, p, t)
    saved <- m$TP * success * exit_cost
    spend <- (m$TP + m$FP) * int_cost
    data.frame(threshold = t, recall = m$recall, precision = m$precision,
               flagged = m$TP + m$FP, saved = saved, spend = spend, net = saved - spend)
  }))
}

train_everything <- function(h) {
  A <- run_model(h, FEAT_NUM_A, FEAT_CAT_A, "Model A - Pre-hire screen")
  # Model B: only people still employed on day 7 (otherwise "no pulse" just means "already gone")
  hb <- h %>% filter(is.na(exit_day) | exit_day > 7)
  B <- run_model(hb, FEAT_NUM_B, FEAT_CAT_B, "Model B - Day-7 early warning")
  list(A = A, B = B, hB = hb)
}
