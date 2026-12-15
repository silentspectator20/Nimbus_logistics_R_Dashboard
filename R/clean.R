# =====================================================================
# Nimbus Logistics - Group VII
# DATA CLEANING + FEATURE ENGINEERING
# Every cleaning step is recorded in `clean_log` so the dashboard can
# show exactly what was changed and why (needed for the faculty review).
# =====================================================================

suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(stringr)
})

clean_log <- data.frame(table = character(), column = character(),
                        issue = character(), rows_affected = integer(),
                        action = character(), stringsAsFactors = FALSE)
log_step <- function(tbl, col, issue, n, action) {
  clean_log <<- rbind(clean_log, data.frame(table = tbl, column = col,
                      issue = issue, rows_affected = as.integer(n),
                      action = action, stringsAsFactors = FALSE))
}
norm <- function(x) str_squish(str_to_lower(as.character(x)))

# ---------- Helper mappers -------------------------------------------
map_yes_no <- function(x) {
  v <- norm(x)
  out <- rep(NA_integer_, length(v))
  out[v %in% c("1", "1.0", "y", "yes", "true")]  <- 1L
  out[v %in% c("0", "0.0", "n", "no", "false")]  <- 0L
  out
}

parse_money <- function(x) {
  v <- norm(x)
  v <- str_replace_all(v, "₹|rs\\.?|inr|,|\\s", "")
  k <- str_detect(v, "k$")
  num <- suppressWarnings(as.numeric(str_remove(v, "k$")))
  num[k & !is.na(num)] <- num[k & !is.na(num)] * 1000
  num
}

map_rules <- function(x, rules, default = NA_character_) {
  v <- norm(x); out <- rep(default, length(v))
  done <- rep(FALSE, length(v))
  for (pat in names(rules)) {
    hit <- !done & !is.na(v) & str_detect(v, pat)
    out[hit] <- rules[[pat]]; done <- done | hit
  }
  out
}

channel_rules <- list(
  "referral" = "Referral", "campus|iti" = "Campus / ITI",
  "contractor|labour" = "Contractor", "agency" = "Staffing Agency",
  "walk" = "Walk-in", "portal|naukri" = "Job Portal",
  "gig" = "Gig Platform", "social|facebook|instagram" = "Social Media")

shift_rules <- list(
  "06-feb|^day|morning" = "Day",
  "02-oct|evening|afternoon" = "Evening",
  "10-jun|night" = "Night")

set_invalid_na <- function(df, col, lo, hi, tbl = "hires") {
  bad <- !is.na(df[[col]]) & (df[[col]] < lo | df[[col]] > hi)
  if (sum(bad) > 0) {
    log_step(tbl, col, sprintf("Impossible values outside %s-%s (e.g. %s)", lo, hi,
             paste(head(unique(df[[col]][bad]), 3), collapse = ", ")),
             sum(bad), "Set to NA, then imputed with training median")
    df[[col]][bad] <- NA
  }
  df
}

# =====================================================================
clean_all <- function(data_dir = "data") {
  clean_log <<- clean_log[0, ]

  # ------------------------- HIRES ------------------------------------
  h <- read.csv(file.path(data_dir, "hires.csv"), stringsAsFactors = FALSE,
                na.strings = c("", "NA"), check.names = FALSE)
  raw_n <- nrow(h)
  dup <- duplicated(h)
  log_step("hires", "(all)", "Exact duplicate rows", sum(dup), "Removed")
  h <- h[!dup, ]
  dup_id <- duplicated(h$hire_id)
  if (sum(dup_id) > 0) {
    log_step("hires", "hire_id", "Repeated hire_id", sum(dup_id), "Kept first record")
    h <- h[!dup_id, ]
  }

  # Dates (DD-MM-YYYY)
  for (d in c("application_date", "offer_date", "joining_date"))
    h[[d]] <- as.Date(h[[d]], format = "%d-%m-%Y")

  # Site / city: trim, drop suburb in brackets, fix case
  old <- h$site_city
  h$city <- str_to_title(str_squish(str_remove(old, "\\s*\\(.*\\)")))
  h$city[h$city == "Delhi Ncr"] <- "Delhi NCR"
  log_step("hires", "site_city", sprintf("%d spellings of 12 cities (case, spaces, suburb)",
           length(unique(old))), sum(old != h$city), "Trimmed, removed suburb, Title Case")

  # Job role
  old <- h$job_role
  h$job_role <- map_rules(old, list(
    "cold" = "Cold Chain Handler", "forklift|mhe" = "Forklift / MHE Operator",
    "inventory|data entry" = "Inventory / Data Associate",
    "dispatch|outbound" = "Dispatch / Outbound", "load" = "Loader / Unloader",
    "pick" = "Picker / Packer", "sort" = "Sorter"))
  log_step("hires", "job_role", sprintf("%d variants of 7 roles", length(unique(old))),
           sum(norm(old) != norm(h$job_role)), "Mapped to 7 standard roles")

  old <- h$hire_type
  h$hire_type <- map_rules(old, list("perm|regular" = "Permanent",
                 "seasonal|temp" = "Seasonal", "contract|third" = "Contract"))
  log_step("hires", "hire_type", "Perm / Regular / Temp / Third-party etc.",
           sum(norm(old) != norm(h$hire_type)), "Mapped to Permanent / Contract / Seasonal")

  for (s in c("shift_assigned", "shift_preferred")) {
    old <- h[[s]]; xl <- sum(old %in% c("06-Feb", "02-Oct", "10-Jun"))
    h[[s]] <- map_rules(old, shift_rules)
    log_step("hires", s, "Excel converted shift times to dates (06-Feb = 6-2, 02-Oct = 2-10, 10-Jun = 10-6) + label variants",
             xl, "Mapped to Day / Evening / Night")
  }

  old <- h$source_channel
  h$channel <- map_rules(old, channel_rules)
  log_step("hires", "source_channel", sprintf("%d variants of 8 channels", length(unique(old))),
           sum(norm(old) != norm(h$channel)), "Mapped to 8 standard channels")

  old <- h$agency_name
  h$agency_name <- map_rules(old, list("apex" = "Apex Manpower", "blue" = "BlueLine Staffing",
                  "prime" = "Prime Labour Co", "swift" = "SwiftHire", "uni" = "UniForce Services"),
                  default = "None")
  log_step("hires", "agency_name", "Name variants; blank = not an agency hire",
           sum(is.na(old)), "Standardised to 5 agencies; blank -> 'None' (not missing data)")

  old <- h$gender
  h$gender <- map_rules(old, list("^f" = "Female", "^m" = "Male"), default = "Unknown")
  log_step("hires", "gender", "M / MALE / f / unknown / blank", sum(is.na(old) | norm(old) == "unknown"),
           "Mapped; blank -> Unknown. NOT used as a predictor (fairness)")

  old <- h$education
  h$education <- map_rules(old, list("below|<10|8th" = "Below 10th",
                 "10th|12th|hsc" = "10th-12th", "iti|diploma" = "ITI / Diploma",
                 "grad|^ug$" = "Graduate"))
  log_step("hires", "education", "HSC / 12th / UG / 8th pass / unknown etc.",
           sum(is.na(h$education)), "Mapped to 4 levels; unknown -> training mode")

  h$exit_type <- map_rules(h$exit_type, list("abscond" = "Absconded",
                 "no-show" = "No-show", "resign" = "Resigned", "terminat" = "Terminated"))
  h$exit_reason <- map_rules(h$exit_reason, list(
    "pay|salary" = "Pay / payment delay", "supervisor|boss" = "Supervisor behaviour",
    "physical|heavy|workload" = "Physical workload", "shift" = "Shift timings",
    "not as|mismatch" = "Job not as described", "commute|transport|travel" = "Commute / transport",
    "housing" = "Housing / relocation", "better|other job" = "Better offer",
    "family|personal" = "Personal / family", "safety" = "Safety concerns"))
  log_step("hires", "exit_type / exit_reason", "Many spellings (Abscond / Absconded, Salary delay / Pay issue...)",
           sum(!is.na(h$exit_reason)), "Standardised. Used for DIAGNOSIS only (leakage)")

  yn_cols <- c("is_migrant", "local_language_match", "company_transport_available",
               "housing_provided", "physical_fitness_pass", "realistic_job_preview_given",
               "orientation_done_day1", "buddy_assigned_day1", "ppe_issued_day1",
               "supervisor_1on1_week1", "safety_induction_before_floor", "bank_payroll_ready_by_day7")
  n_txt <- 0
  for (c in yn_cols) { n_txt <- n_txt + sum(!norm(h[[c]]) %in% c("0", "1", "0.0", "1.0", NA)); h[[c]] <- map_yes_no(h[[c]]) }
  log_step("hires", "12 yes/no columns", "Mixed 1/0, Y/N, Yes/No, yes/no", n_txt, "Converted to 1 / 0")

  for (w in c("expected_wage_inr_pm", "offered_wage_inr_pm")) {
    old <- h[[w]]; txt <- sum(str_detect(as.character(old), "[^0-9.]"), na.rm = TRUE)
    h[[w]] <- parse_money(old)
    log_step("hires", w, "Stored as text: ₹18,900 / Rs. 19,300 / 16.4k / INR 15,300", txt,
             "Removed symbols, commas; k x 1000; converted to number")
  }

  h <- set_invalid_na(h, "age", 18, 60)
  h <- set_invalid_na(h, "commute_km", 0, 100)
  h <- set_invalid_na(h, "prior_warehouse_exp_months", 0, 300)
  h <- set_invalid_na(h, "interview_score", 0, 10)
  h <- set_invalid_na(h, "time_to_hire_days", 0, 180)
  h <- set_invalid_na(h, "onboarding_batch_size", 1, 100)

  # Meaningful missing values
  h$is_fresher <- as.integer(is.na(h$last_job_tenure_months))
  log_step("hires", "last_job_tenure_months", "Blank = fresher (per dictionary)",
           sum(h$is_fresher), "Filled with 0 + new flag is_fresher")
  h$last_job_tenure_months[is.na(h$last_job_tenure_months)] <- 0
  log_step("hires", "joining_bonus_inr", "Blank bonus", sum(is.na(h$joining_bonus_inr)), "Filled with 0 (no bonus)")
  h$joining_bonus_inr[is.na(h$joining_bonus_inr)] <- 0
  NULL

  # ---- Feature engineering ----
  h <- h %>% mutate(
    wage_vs_market   = offered_wage_inr_pm - local_market_wage_inr_pm,
    wage_vs_expected = offered_wage_inr_pm - expected_wage_inr_pm,
    shift_mismatch   = as.integer(shift_assigned != shift_preferred),
    long_commute     = as.integer(commute_km > 15),
    join_month       = as.Date(format(joining_date, "%Y-%m-01")),
    period           = ifelse(joining_date < as.Date("2025-04-01"), "Train (FY24-25)", "Test (FY25-26)"),
    site             = paste0(site_id, " - ", city))
  log_step("hires", "(new features)", "Engineered: wage_vs_market, wage_vs_expected, shift_mismatch, long_commute, is_fresher",
           nrow(h), "Created from cleaned columns")

  # --------------------- ONBOARDING EVENTS ---------------------------
  o <- read.csv(file.path(data_dir, "onboarding_events.csv"), stringsAsFactors = FALSE, na.strings = c("", "NA"))
  old_ev <- length(unique(o$event)); old_st <- length(unique(o$status))
  o$event <- map_rules(o$event, list(
    "joining" = "Joining formalities", "orientation|site tour" = "Orientation & site tour",
    "buddy" = "Buddy assignment", "safety" = "Safety induction", "ppe" = "PPE & uniform issue",
    "bank|payroll" = "Bank & payroll setup", "1:1|1-1|supervisor" = "Supervisor 1:1",
    "floor" = "Floor training sign-off", "day-30" = "Day-30 check-in"))
  o$status <- map_rules(o$status, list("exit|n/a" = "Not applicable",
              "late|delayed" = "Delayed", "on time|done|completed" = "On time"))
  log_step("onboarding_events", "event", sprintf("%d spellings of 9 checkpoints", old_ev), nrow(o), "Mapped to 9 events")
  log_step("onboarding_events", "status", sprintf("%d status labels (+%d blank)", old_st, sum(is.na(o$status))), nrow(o),
           "On time / Delayed / Not applicable; blank left as unknown (not counted as delay)")
  own <- sum(is.na(o$owner) | o$owner == "unknown")
  owner_map <- o %>% filter(!is.na(owner), owner != "unknown") %>% count(event, owner) %>%
    group_by(event) %>% slice_max(n, n = 1, with_ties = FALSE) %>% select(event, owner_fix = owner)
  o <- o %>% left_join(owner_map, by = "event") %>%
    mutate(owner = ifelse(is.na(owner) | owner == "unknown", owner_fix, owner)) %>% select(-owner_fix)
  log_step("onboarding_events", "owner", "Blank / unknown owner", own, "Filled from the event's usual owner")
  o <- o %>% filter(hire_id %in% h$hire_id)

  wk1 <- o %>% filter(scheduled_day <= 7) %>% group_by(hire_id) %>%
    summarise(wk1_delays = sum(status == "Delayed", na.rm = TRUE),
              wk1_delay_days = sum(pmax(actual_day - scheduled_day, 0)[status == "Delayed"], na.rm = TRUE),
              .groups = "drop")
  h <- h %>% left_join(wk1, by = "hire_id") %>%
    mutate(wk1_delays = coalesce(wk1_delays, 0L), wk1_delay_days = coalesce(wk1_delay_days, 0))

  # ------------------------ PULSE CHECKS -----------------------------
  p <- read.csv(file.path(data_dir, "pulse_checks.csv"), stringsAsFactors = FALSE, na.strings = c("", "NA"))
  n_day <- sum(str_detect(p$pulse_day, "Day"), na.rm = TRUE)
  p$pulse_day <- as.integer(str_extract(p$pulse_day, "\\d+"))
  d <- duplicated(p[, c("hire_id", "pulse_day")])
  log_step("pulse_checks", "pulse_day", "'7' vs 'Day 7'", n_day, "Extracted number")
  log_step("pulse_checks", "(hire_id, pulse_day)", "Duplicate responses", sum(d), "Kept first")
  p <- p[!d, ]
  rcols <- c("overall_satisfaction", "supervisor_support", "workload_fair", "felt_safe", "intent_to_stay")
  nb <- 0
  for (c in rcols) { bad <- !is.na(p[[c]]) & (p[[c]] < 1 | p[[c]] > 5); nb <- nb + sum(bad); p[[c]][bad] <- NA }
  log_step("pulse_checks", "1-5 ratings", "Values 0 / 99 outside 1-5 scale", nb, "Set to NA")
  bad <- !is.na(p$would_recommend_0_10) & (p$would_recommend_0_10 < 0 | p$would_recommend_0_10 > 10)
  log_step("pulse_checks", "would_recommend_0_10", "Values -1 / 100 outside 0-10", sum(bad), "Set to NA")
  p$would_recommend_0_10[bad] <- NA
  p <- p %>% filter(hire_id %in% h$hire_id)

  d7 <- p %>% filter(pulse_day == 7) %>%
    transmute(hire_id, responded_d7 = 1L, d7_satisfaction = overall_satisfaction,
              d7_supervisor = supervisor_support, d7_workload = workload_fair,
              d7_safe = felt_safe, d7_intent = intent_to_stay, d7_recommend = would_recommend_0_10)
  h <- h %>% left_join(d7, by = "hire_id") %>% mutate(responded_d7 = coalesce(responded_d7, 0L))
  log_step("pulse_checks", "responded_d7", "~40% did not respond (informative per dictionary)",
           sum(h$responded_d7 == 0), "Kept as a feature: responded_d7 = 0/1")

  # Comment themes (simple text mining)
  themes <- list("Pay / bank / advance" = "pay|salary|bank|advance|wage|money",
                 "Supervisor" = "supervisor|boss|shout|manager",
                 "Workload / physical" = "heavy|workload|tired|physical|target|load",
                 "Shift / hours" = "shift|night|hours|overtime",
                 "Buddy / training" = "buddy|train|learn|help",
                 "Safety / PPE" = "safety|ppe|shoes|gloves|injur",
                 "Commute / transport" = "bus|transport|travel|commute|far",
                 "Housing / food" = "room|hostel|housing|food|canteen",
                 "Positive" = "good|happy|nice|friendly|great|ok")
  p$comment_l <- str_to_lower(p$free_text_comment)
  for (t in names(themes)) p[[t]] <- as.integer(str_detect(coalesce(p$comment_l, ""), themes[[t]]))

  # ------------------------ SOURCING COSTS ---------------------------
  s <- read.csv(file.path(data_dir, "sourcing_costs.csv"), stringsAsFactors = FALSE, na.strings = c("", "NA"))
  m <- s$month
  dt <- as.Date(ifelse(str_detect(m, "^\\d{2}/\\d{4}$"), paste0("01/", m),
               ifelse(str_detect(m, "^\\d{4}-\\d{2}$"), NA, NA)), format = "%d/%m/%Y")
  dt2 <- as.Date(paste0(m, "-01"), format = "%Y-%m-%d")
  dt3 <- as.Date(paste0("01-", m), format = "%d-%b-%y")
  s$month <- as.Date(ifelse(!is.na(dt), dt, ifelse(!is.na(dt2), dt2, dt3)), origin = "1970-01-01")
  log_step("sourcing_costs", "month", "3 formats: 04/2024, 2024-05, Sep-24", length(m), "Parsed to first day of month")
  s$channel <- map_rules(s$channel, channel_rules)
  s$spend_inr <- parse_money(s$spend_inr)
  log_step("sourcing_costs", "spend_inr", "Text with ₹ and commas", sum(str_detect(m, ".")), "Converted to number")
  for (c in c("applicants", "hires")) {
    bad <- !is.na(s[[c]]) & (s[[c]] < 0 | s[[c]] >= 999)
    log_step("sourcing_costs", c, "Negative or placeholder values (-50, 99999, 999)", sum(bad), "Set to NA")
    s[[c]][bad] <- NA
  }
  d <- duplicated(s[, c("month", "channel")])
  log_step("sourcing_costs", "(month, channel)", "Duplicate monthly records", sum(d), "Kept first")
  s <- s[!d, ]

  list(hires = h, onboarding = o, pulse = p, sourcing = s, log = clean_log, raw_n = raw_n)
}
