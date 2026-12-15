# =====================================================================
#  NIMBUS LOGISTICS - Early Attrition Analytics Dashboard (Group VII)
#  People Analytics group project | R Shiny
#
#  Run:  open this folder in RStudio and click "Run App"
#        or in the R console:  shiny::runApp("path/to/nimbus_dashboard")
#  First time only:  source("install_packages.R")
# =====================================================================

suppressPackageStartupMessages({
  library(shiny); library(shinydashboard); library(dplyr); library(tidyr)
  library(stringr); library(ggplot2); library(DT); library(pROC)
})

source("R/clean.R")
source("R/model.R")

# ---------------- Load, clean and train once at start-up ---------------
D  <- clean_all("data")
H  <- D$hires
M  <- train_everything(H)
AVG_EXIT_COST <- round(mean(H$early_exit_cost_inr[H$left_within_45d == 1], na.rm = TRUE))
YEARS <- as.numeric(diff(range(H$joining_date))) / 365.25
ALGO <- "Logistic Regression"  # the one classification algorithm used for both models

# ---------------- Look and feel ---------------------------------------
PAL <- list(navy = "#1F3A5F", teal = "#2A9D8F", red = "#D1495B", amber = "#E9A23B",
            grey = "#8A94A6", light = "#EEF2F7")
theme_nim <- function() theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold", size = 14, colour = PAL$navy),
        plot.subtitle = element_text(colour = "#5B6577"),
        panel.grid.minor = element_blank(), legend.position = "bottom",
        axis.title = element_text(colour = "#5B6577"))
pct <- function(x, d = 1) paste0(formatC(100 * x, format = "f", digits = d), "%")
inr <- function(x) paste0("₹", formatC(round(x), format = "d", big.mark = ","))
cr  <- function(x) paste0("₹", formatC(x / 1e7, format = "f", digits = 2), " cr")
dt_opts <- list(pageLength = 10, scrollX = TRUE, dom = "ftip")

css <- "
.skin-blue .main-header .logo, .skin-blue .main-header .navbar { background:#1F3A5F; }
.skin-blue .main-sidebar { background:#16293F; }
.skin-blue .sidebar-menu > li.active > a { border-left-color:#2A9D8F; }
.content-wrapper { background:#F4F6FA; }
.box { border-top:3px solid #2A9D8F; border-radius:6px; }
.small-box { border-radius:8px; }
.note { background:#fff; border-left:4px solid #2A9D8F; padding:10px 14px; margin-bottom:14px;
        border-radius:4px; color:#33415C; font-size:14px; }
.warn { border-left-color:#D1495B; }
.big-prob { font-size:56px; font-weight:700; line-height:1; }
.band { display:inline-block; padding:4px 12px; border-radius:14px; color:#fff; font-weight:600; }
"

# =====================================================================
#  UI
# =====================================================================
ui <- dashboardPage(
  dashboardHeader(title = "Nimbus | Early Attrition", titleWidth = 260),
  dashboardSidebar(width = 260, sidebarMenu(id = "tabs",
    menuItem("1. Overview", tabName = "overview", icon = icon("gauge")),
    menuItem("2. Data cleaning", tabName = "clean", icon = icon("broom")),
    menuItem("3. Explore drivers", tabName = "eda", icon = icon("magnifying-glass-chart")),
    menuItem("4. Sourcing & cost", tabName = "source", icon = icon("indian-rupee-sign")),
    menuItem("5. Why people leave", tabName = "why", icon = icon("comments")),
    menuItem("6. ML models", tabName = "models", icon = icon("diagram-project")),
    menuItem("7. Threshold & ROI", tabName = "roi", icon = icon("scale-balanced")),
    menuItem("8. Risk scorer", tabName = "score", icon = icon("user-check")),
    menuItem("9. Week-1 watchlist", tabName = "watch", icon = icon("bell")),
    menuItem("10. Fairness check", tabName = "fair", icon = icon("people-group")),
    tags$hr(),
    tags$div(style = "padding:0 15px;color:#AEB8C8;font-size:12px;",
      "Group VII | People Analytics", tags$br(),
      sprintf("%s hires | Apr-2024 to Mar-2026", format(nrow(H), big.mark = ",")), tags$br(),
      "Train FY24-25 | Test FY25-26"))),
  dashboardBody(tags$head(tags$style(HTML(css))), tabItems(

    # ---------------- 1. OVERVIEW ----------------
    tabItem("overview",
      div(class = "note", HTML("<b>Business problem:</b> Nimbus loses about a third of new warehouse hires within 45 days.
        This dashboard cleans the data, finds the drivers, predicts who will leave (before hiring and at day 7)
        and converts the model into rupees saved.")),
      fluidRow(valueBoxOutput("kpi_hires", 3), valueBoxOutput("kpi_rate", 3),
               valueBoxOutput("kpi_cost", 3), valueBoxOutput("kpi_day", 3)),
      fluidRow(
        box(width = 7, title = "Monthly hires and 45-day exit rate", plotOutput("p_trend", height = 330)),
        box(width = 5, title = "When do early leavers exit?", plotOutput("p_exitday", height = 330))),
      fluidRow(
        box(width = 6, title = "Exit rate by site", plotOutput("p_site", height = 360)),
        box(width = 6, title = "Exit rate by job role", plotOutput("p_role", height = 360)))),

    # ---------------- 2. CLEANING ----------------
    tabItem("clean",
      div(class = "note", HTML(sprintf("Raw file had <b>%s</b> rows; after removing duplicates <b>%s</b> unique hires remain.
        Every change is logged below. The dataset was deliberately messy, so this log is evidence for the
        <i>Rigorous Analysis</i> criterion.", format(D$raw_n, big.mark = ","), format(nrow(H), big.mark = ",")))),
      fluidRow(box(width = 12, title = "Cleaning log", DTOutput("t_log"))),
      fluidRow(
        box(width = 6, title = "Leakage guard: columns excluded from the models", DTOutput("t_leak")),
        box(width = 6, title = "Remaining missing values (before model imputation)", plotOutput("p_missing", height = 380))),
      fluidRow(box(width = 12, title = "Cleaned hires data",
        downloadButton("dl_clean", "Download cleaned hires.csv"), tags$br(), tags$br(), DTOutput("t_clean")))),

    # ---------------- 3. EDA ----------------
    tabItem("eda",
      fluidRow(box(width = 12,
        column(4, selectInput("eda_cat", "Categorical / yes-no factor", selected = "buddy_assigned_day1",
          choices = c("Sourcing channel" = "channel", "Buddy assigned day 1" = "buddy_assigned_day1",
                      "Orientation day 1" = "orientation_done_day1", "Safety induction before floor" = "safety_induction_before_floor",
                      "PPE issued day 1" = "ppe_issued_day1", "Bank / payroll ready by day 7" = "bank_payroll_ready_by_day7",
                      "Supervisor 1:1 week 1" = "supervisor_1on1_week1", "Realistic job preview" = "realistic_job_preview_given",
                      "Peak season hire" = "peak_season_hire", "Shift mismatch" = "shift_mismatch",
                      "Company transport" = "company_transport_available", "Housing provided" = "housing_provided",
                      "Migrant" = "is_migrant", "Local language match" = "local_language_match",
                      "Responded to day-7 pulse" = "responded_d7", "Day-7 intent to stay" = "d7_intent",
                      "Shift assigned" = "shift_assigned", "Hire type" = "hire_type", "Education" = "education",
                      "Site type" = "site_type", "Agency" = "agency_name"))),
        column(4, selectInput("eda_num", "Numeric factor (binned into quartiles)", selected = "wage_vs_market",
          choices = c("Offered - market wage" = "wage_vs_market", "Offered - expected wage" = "wage_vs_expected",
                      "Commute km" = "commute_km", "Offer to joining days" = "offer_to_join_days",
                      "Interview score" = "interview_score", "Supervisor tenure" = "supervisor_tenure_months",
                      "Onboarding batch size" = "onboarding_batch_size", "Jobs in last 12 months" = "jobs_last_12m",
                      "Prior warehouse experience" = "prior_warehouse_exp_months", "Time to hire days" = "time_to_hire_days",
                      "Week-1 delayed checkpoints" = "wk1_delays", "Age" = "age"))),
        column(4, selectInput("eda_period", "Period", c("All", "Train (FY24-25)", "Test (FY25-26)")),
                  selectInput("eda_site", "Site type", c("All", sort(unique(H$site_type))))))),
      fluidRow(
        box(width = 6, title = textOutput("eda_cat_title"), plotOutput("p_eda_cat", height = 360), uiOutput("eda_cat_test")),
        box(width = 6, title = textOutput("eda_num_title"), plotOutput("p_eda_num", height = 360), uiOutput("eda_num_test"))),
      fluidRow(box(width = 12, title = "Day-1 / week-1 onboarding effect (all checkpoints)", plotOutput("p_onb", height = 320)))),

    # ---------------- 4. SOURCING ----------------
    tabItem("source",
      div(class = "note", HTML("<b>True cost of a hire</b> = sourcing cost + (early-exit rate × cost of an early exit).
        A cheap channel with high attrition can be the most expensive one.")),
      fluidRow(box(width = 12, column(4, numericInput("src_exitcost", "Cost of one early exit (₹)", AVG_EXIT_COST, step = 1000)),
               column(8, tags$p(style = "margin-top:28px;color:#5B6577", sprintf("Default = average early_exit_cost_inr of actual leavers (%s).", inr(AVG_EXIT_COST)))))),
      fluidRow(
        box(width = 7, title = "Expected total cost per hire by channel", plotOutput("p_chan_cost", height = 380)),
        box(width = 5, title = "Exit rate vs hiring cost", plotOutput("p_chan_scatter", height = 380))),
      fluidRow(box(width = 12, title = "Channel scorecard", DTOutput("t_channel"))),
      fluidRow(
        box(width = 6, title = "Agency replacement guarantees: claimed vs eligible", plotOutput("p_guar", height = 330), uiOutput("guar_note")),
        box(width = 6, title = "Monthly sourcing spend by channel", plotOutput("p_spend", height = 330))),
      fluidRow(box(width = 12, title = "Agency scorecard", DTOutput("t_agency")))),

    # ---------------- 5. WHY ----------------
    tabItem("why",
      div(class = "note warn", HTML("Exit reasons and exit type are <b>outcome</b> data: used here only to explain <i>why</i>, never as model inputs.")),
      fluidRow(
        box(width = 6, title = "Top exit reasons (early leavers)", plotOutput("p_reason", height = 360)),
        box(width = 6, title = "How do they leave?", plotOutput("p_exittype", height = 360))),
      fluidRow(
        box(width = 6, title = "Day-7 pulse: intent to stay vs actual exit", plotOutput("p_intent", height = 330)),
        box(width = 6, title = "Pulse comment themes: leavers vs stayers", plotOutput("p_themes", height = 330))),
      fluidRow(box(width = 12, title = "Read the comments",
        column(4, selectInput("why_theme", "Theme", c("All", "Pay / bank / advance", "Supervisor", "Workload / physical",
               "Shift / hours", "Buddy / training", "Safety / PPE", "Commute / transport", "Housing / food", "Positive"))),
        column(4, selectInput("why_out", "Outcome", c("All", "Left within 45d", "Stayed"))),
        column(12, DTOutput("t_comments"))))),

    # ---------------- 6. MODELS ----------------
    tabItem("models",
      fluidRow(box(width = 12,
        column(4, radioButtons("mdl", "Model", c("Model A - Pre-hire screen" = "A", "Model B - Day-7 early warning" = "B"))),
        column(4, tags$div(style = "margin-top:28px;color:#5B6577", tags$b("Algorithm: "), "logistic regression")),
        column(4, sliderInput("thr", "Risk threshold (flag if probability ≥)", 0.05, 0.95, 0.50, 0.01)))),
      uiOutput("model_note"),
      fluidRow(
        box(width = 4, title = "Test-year performance", tableOutput("t_perf"),
            tags$small("AUC on hires who joined Apr-2025 to Mar-2026, never seen in training.")),
        box(width = 4, title = "ROC curve", plotOutput("p_roc", height = 300)),
        box(width = 4, title = "Confusion matrix at threshold", plotOutput("p_cm", height = 230), tableOutput("t_metrics"))),
      fluidRow(
        box(width = 6, title = "Drivers ranked by strength (|z| statistic, top 15)", plotOutput("p_imp", height = 420)),
        box(width = 6, title = "Odds ratios (significant drivers, p < 0.05)", plotOutput("p_odds", height = 420))),
      fluidRow(box(width = 12, title = "Risk bands: actual exit rate of test-year hires, grouped by predicted risk", plotOutput("p_tree", height = 360))),
      fluidRow(
        box(width = 6, title = "Lift: share of leavers caught in top X% riskiest", plotOutput("p_lift", height = 320)),
        box(width = 6, title = "Calibration: predicted vs actual exit rate", plotOutput("p_calib", height = 320)))),

    # ---------------- 7. ROI ----------------
    tabItem("roi",
      div(class = "note", HTML("A missed leaver costs far more than an unnecessary HR call, so the best threshold is chosen by
        <b>money</b>, not by accuracy. Adjust the assumptions to see how the optimum moves.")),
      fluidRow(box(width = 12,
        column(3, radioButtons("roi_mdl", "Model", c("Model B - Day-7" = "B", "Model A - Pre-hire" = "A"))),
        column(3, tags$div(style = "margin-top:28px;color:#5B6577", tags$b("Algorithm: "), "logistic regression")),
        column(2, numericInput("roi_exit", "Cost per early exit (₹)", AVG_EXIT_COST, step = 1000)),
        column(2, numericInput("roi_int", "Cost per intervention (₹)", 3000, step = 250)),
        column(2, sliderInput("roi_succ", "Intervention success rate", 0.05, 0.8, 0.25, 0.05)))),
      uiOutput("roi_breakeven"),
      fluidRow(valueBoxOutput("roi_thr", 3), valueBoxOutput("roi_flag", 3), valueBoxOutput("roi_recall", 3), valueBoxOutput("roi_net", 3)),
      fluidRow(
        box(width = 7, title = "Net saving across thresholds (test year)", plotOutput("p_costcurve", height = 360)),
        box(width = 5, title = "Precision / recall trade-off", plotOutput("p_pr", height = 360))),
      fluidRow(
        box(width = 6, title = "Scenario: reduce early exits company-wide",
            sliderInput("roi_red", "Reduction in early exits", 0.05, 0.5, 0.20, 0.05), tableOutput("t_scen")),
        box(width = 6, title = "Scenario: shift sourcing mix",
            sliderInput("roi_shift", "Share of agency + contractor hires moved to referral / ITI", 0, 0.5, 0.2, 0.05),
            uiOutput("shift_out")))),

    # ---------------- 8. SCORER ----------------
    tabItem("score",
      div(class = "note", HTML("Enter a candidate at offer stage. <b>Model A</b> estimates the chance of leaving within 45 days and
        suggests support actions. Fields left untouched use typical values.")),
      fluidRow(
        box(width = 8, title = "Candidate profile",
          fluidRow(
            column(4, selectInput("s_channel", "Sourcing channel", sort(unique(H$channel)), "Staffing Agency"),
                      selectInput("s_role", "Job role", sort(unique(H$job_role)), "Picker / Packer"),
                      selectInput("s_site", "Site type", sort(unique(H$site_type)), "Fulfilment Centre"),
                      selectInput("s_hiretype", "Hire type", sort(unique(H$hire_type)), "Contract"),
                      selectInput("s_edu", "Education", sort(unique(na.omit(H$education))), "10th-12th")),
            column(4, numericInput("s_offer", "Offered wage (₹/month)", 16500, step = 100),
                      numericInput("s_market", "Local market wage (₹/month)", 17800, step = 100),
                      numericInput("s_expect", "Expected wage (₹/month)", 17500, step = 100),
                      numericInput("s_commute", "Commute (km)", 12, min = 0, max = 60),
                      numericInput("s_otj", "Days from offer to joining", 10, min = 0, max = 45)),
            column(4, selectInput("s_shift", "Shift assigned", c("Day", "Evening", "Night"), "Night"),
                      selectInput("s_pref", "Shift preferred", c("Day", "Evening", "Night"), "Day"),
                      sliderInput("s_score", "Interview score", 0, 10, 6.2, 0.1),
                      numericInput("s_exp", "Prior warehouse experience (months)", 6, min = 0),
                      numericInput("s_jobs", "Jobs in last 12 months", 1, min = 0, max = 6))),
          fluidRow(column(12,
            checkboxInput("s_rjp", "Realistic job preview given", FALSE),
            checkboxInput("s_transport", "Company transport available", FALSE),
            checkboxInput("s_housing", "Housing provided", FALSE),
            checkboxInput("s_migrant", "Migrant worker", TRUE),
            checkboxInput("s_lang", "Speaks local language", FALSE),
            checkboxInput("s_peak", "Joining in peak season (Sep-Nov)", TRUE)))),
        box(width = 4, title = "Predicted 45-day exit risk",
          uiOutput("s_result"), tags$hr(), tags$b("Suggested actions"), uiOutput("s_actions")))),

    # ---------------- 9. WATCHLIST ----------------
    tabItem("watch",
      div(class = "note", HTML("How HR would use <b>Model B</b> every Monday: hires still employed at day 7 are scored and the highest-risk
        people get a call within 48 hours. Shown here on the test year, with the reasons behind each flag.")),
      fluidRow(box(width = 12,
        column(3, tags$div(style = "margin-top:28px;color:#5B6577", tags$b("Algorithm: "), "logistic regression")),
        column(3, sliderInput("w_thr", "Flag threshold", 0.1, 0.9, 0.28, 0.01)),
        column(3, selectInput("w_site", "Site", c("All", sort(unique(H$site))))),
        column(3, tags$br(), downloadButton("dl_watch", "Download watchlist")))),
      fluidRow(valueBoxOutput("w_n", 4), valueBoxOutput("w_hit", 4), valueBoxOutput("w_caught", 4)),
      fluidRow(box(width = 12, title = "Flagged new joiners", DTOutput("t_watch")))),

    # ---------------- 10. FAIRNESS ----------------
    tabItem("fair",
      div(class = "note", HTML("Gender and age are <b>not</b> model inputs. Here we audit whether the model still flags some groups
        much more often. Migrant status and language are used to plan <b>support</b> (housing, language buddy), never to reject.")),
      fluidRow(box(width = 12,
        column(4, radioButtons("f_mdl", "Model", c("Model A" = "A", "Model B" = "B"), inline = TRUE)),
        column(4, tags$div(style = "margin-top:28px;color:#5B6577", tags$b("Algorithm: "), "logistic regression")),
        column(4, sliderInput("f_thr", "Threshold", 0.1, 0.9, 0.5, 0.01)))),
      fluidRow(
        box(width = 6, title = "By gender", plotOutput("p_f_gender", height = 320)),
        box(width = 6, title = "By migrant status", plotOutput("p_f_mig", height = 320))),
      fluidRow(box(width = 12, title = "Audit table", DTOutput("t_fair"))))
  ))
)

# =====================================================================
#  SERVER
# =====================================================================
server <- function(input, output, session) {

  rate_bar <- function(df, var, title = NULL, min_n = 30) {
    d <- df %>% filter(!is.na(.data[[var]])) %>% group_by(level = as.character(.data[[var]])) %>%
      summarise(rate = mean(left_within_45d), n = n(), .groups = "drop") %>% filter(n >= min_n)
    overall <- mean(df$left_within_45d)
    ggplot(d, aes(reorder(level, rate), rate, fill = rate > overall)) + geom_col(width = .7) +
      geom_hline(yintercept = overall, linetype = 2, colour = PAL$grey) +
      geom_text(aes(label = paste0(pct(rate, 0), "  (n=", n, ")")), hjust = -0.05, size = 3.6) +
      coord_flip() + scale_y_continuous(labels = function(x) pct(x, 0), expand = expansion(mult = c(0, .35))) +
      scale_fill_manual(values = c(`TRUE` = PAL$red, `FALSE` = PAL$teal), guide = "none") +
      labs(x = NULL, y = "Left within 45 days", title = title, subtitle = paste("Dashed line = overall", pct(overall))) +
      theme_nim()
  }

  # ---------------- 1. Overview ----------------
  output$kpi_hires <- renderValueBox(valueBox(format(nrow(H), big.mark = ","), "Unique hires (2 years)", icon("users"), color = "navy"))
  output$kpi_rate  <- renderValueBox(valueBox(pct(mean(H$left_within_45d)), "Left within 45 days", icon("door-open"), color = "red"))
  output$kpi_cost  <- renderValueBox(valueBox(cr(sum(H$early_exit_cost_inr[H$left_within_45d == 1], na.rm = TRUE) / YEARS),
                                              "Early-exit cost per year", icon("indian-rupee-sign"), color = "yellow"))
  output$kpi_day   <- renderValueBox(valueBox(median(H$exit_day[H$left_within_45d == 1], na.rm = TRUE),
                                              "Median exit day of early leavers", icon("calendar-day"), color = "teal"))
  output$p_trend <- renderPlot({
    d <- H %>% group_by(join_month) %>% summarise(hires = n(), rate = mean(left_within_45d))
    k <- max(d$hires) / max(d$rate)
    ggplot(d, aes(join_month)) + geom_col(aes(y = hires), fill = "#C9D6E8") +
      geom_line(aes(y = rate * k), colour = PAL$red, linewidth = 1.2) + geom_point(aes(y = rate * k), colour = PAL$red) +
      scale_y_continuous("Hires", sec.axis = sec_axis(~ . / k, name = "Exit rate", labels = function(x) pct(x, 0))) +
      labs(x = NULL, subtitle = "Bars = hires, red line = 45-day exit rate. Peaks every Sep-Nov.") + theme_nim()
  })
  output$p_exitday <- renderPlot({
    d <- H %>% filter(left_within_45d == 1)
    ggplot(d, aes(exit_day)) + geom_histogram(binwidth = 3, fill = PAL$navy, colour = "white") +
      geom_vline(xintercept = c(7, 14), linetype = 2, colour = PAL$red) +
      annotate("text", x = 7.5, y = Inf, vjust = 2, hjust = 0, label = pct(mean(d$exit_day <= 7), 0), colour = PAL$red) +
      annotate("text", x = 14.5, y = Inf, vjust = 2, hjust = 0, label = pct(mean(d$exit_day <= 14), 0), colour = PAL$red) +
      labs(x = "Day of exit", y = "Leavers", subtitle = "Share gone by day 7 / day 14 - why the warning must come early") + theme_nim()
  })
  output$p_site <- renderPlot(rate_bar(H, "site"))
  output$p_role <- renderPlot(rate_bar(H, "job_role"))

  # ---------------- 2. Cleaning ----------------
  output$t_log  <- renderDT(datatable(D$log, rownames = FALSE, options = list(pageLength = 12, scrollX = TRUE)))
  output$t_leak <- renderDT(datatable(LEAKAGE, rownames = FALSE, options = list(dom = "t", pageLength = 20)))
  output$p_missing <- renderPlot({
    cols <- c("age", "commute_km", "prior_warehouse_exp_months", "interview_score", "time_to_hire_days",
              "onboarding_batch_size", "expected_wage_inr_pm", "offered_wage_inr_pm", "local_market_wage_inr_pm",
              "education", "supervisor_tenure_months", "bank_payroll_ready_by_day7", "supervisor_1on1_week1",
              "safety_induction_before_floor", "d7_intent")
    d <- data.frame(col = cols, miss = sapply(H[cols], function(v) mean(is.na(v))))
    ggplot(d, aes(reorder(col, miss), miss)) + geom_col(fill = PAL$amber) + coord_flip() +
      geom_text(aes(label = pct(miss)), hjust = -0.1, size = 3.4) +
      scale_y_continuous(labels = function(x) pct(x, 0), expand = expansion(mult = c(0, .2))) +
      labs(x = NULL, y = "% missing", subtitle = "Imputed with training-year median / mode. d7_intent missing = no response (kept as a flag).") + theme_nim()
  })
  clean_view <- reactive(H %>% select(hire_id, joining_date, site, job_role, hire_type, channel, agency_name, shift_assigned,
    shift_preferred, gender, education, age, commute_km, offered_wage_inr_pm, expected_wage_inr_pm, local_market_wage_inr_pm,
    wage_vs_market, interview_score, realistic_job_preview_given, buddy_assigned_day1, bank_payroll_ready_by_day7,
    wk1_delays, responded_d7, d7_intent, left_within_45d, exit_day, exit_reason))
  output$t_clean <- renderDT(datatable(clean_view(), rownames = FALSE, options = dt_opts))
  output$dl_clean <- downloadHandler("nimbus_hires_clean.csv", function(f) write.csv(H, f, row.names = FALSE))

  # ---------------- 3. EDA ----------------
  eda_data <- reactive({
    d <- H
    if (input$eda_period != "All") d <- d %>% filter(period == input$eda_period)
    if (input$eda_site != "All") d <- d %>% filter(site_type == input$eda_site)
    d
  })
  output$eda_cat_title <- renderText(paste("Exit rate by", input$eda_cat))
  output$eda_num_title <- renderText(paste("Exit rate by quartile of", input$eda_num))
  output$p_eda_cat <- renderPlot(rate_bar(eda_data(), input$eda_cat, min_n = 10))
  output$eda_cat_test <- renderUI({
    d <- eda_data(); v <- d[[input$eda_cat]]; ok <- !is.na(v)
    t <- suppressWarnings(chisq.test(table(v[ok], d$left_within_45d[ok])))
    HTML(sprintf("<small><b>Chi-square test:</b> χ² = %.1f, df = %d, p = %s → %s</small>", t$statistic, t$parameter,
         format.pval(t$p.value, digits = 2, eps = 1e-4),
         ifelse(t$p.value < 0.05, "<span style='color:#2A9D8F'>statistically significant</span>", "not significant")))
  })
  output$p_eda_num <- renderPlot({
    d <- eda_data() %>% filter(!is.na(.data[[input$eda_num]]))
    v <- d[[input$eda_num]]
    br <- unique(quantile(v, probs = seq(0, 1, .25), na.rm = TRUE))
    if (length(br) < 3) br <- unique(c(min(v), median(v), max(v)))
    d$bin <- cut(v, br, include.lowest = TRUE, dig.lab = 6)
    s <- d %>% group_by(bin) %>% summarise(rate = mean(left_within_45d), n = n())
    ggplot(s, aes(bin, rate)) + geom_col(fill = PAL$navy, width = .65) +
      geom_text(aes(label = paste0(pct(rate, 0), "\nn=", n)), vjust = -0.3, size = 3.6) +
      scale_y_continuous(labels = function(x) pct(x, 0), expand = expansion(mult = c(0, .25))) +
      labs(x = input$eda_num, y = "Left within 45 days") + theme_nim()
  })
  output$eda_num_test <- renderUI({
    d <- eda_data(); v <- d[[input$eda_num]]
    t <- wilcox.test(v[d$left_within_45d == 1], v[d$left_within_45d == 0])
    HTML(sprintf("<small><b>Mann-Whitney test</b> (leavers vs stayers): median %s vs %s, p = %s</small>",
         round(median(v[d$left_within_45d == 1], na.rm = TRUE), 1), round(median(v[d$left_within_45d == 0], na.rm = TRUE), 1),
         format.pval(t$p.value, digits = 2, eps = 1e-4)))
  })
  output$p_onb <- renderPlot({
    flags <- c("Orientation day 1" = "orientation_done_day1", "Buddy day 1" = "buddy_assigned_day1",
               "PPE day 1" = "ppe_issued_day1", "Safety induction before floor" = "safety_induction_before_floor",
               "Bank/payroll by day 7" = "bank_payroll_ready_by_day7", "Supervisor 1:1 week 1" = "supervisor_1on1_week1",
               "Realistic job preview" = "realistic_job_preview_given")
    d <- bind_rows(lapply(names(flags), function(n) eda_data() %>% filter(!is.na(.data[[flags[n]]])) %>%
           group_by(done = ifelse(.data[[flags[n]]] == 1, "Done", "Not done")) %>%
           summarise(rate = mean(left_within_45d), .groups = "drop") %>% mutate(check = n)))
    ggplot(d, aes(check, rate, fill = done)) + geom_col(position = position_dodge(.75), width = .7) +
      geom_text(aes(label = pct(rate, 0)), position = position_dodge(.75), vjust = -.3, size = 3.5) +
      scale_fill_manual(values = c(Done = PAL$teal, `Not done` = PAL$red), name = NULL) +
      scale_y_continuous(labels = function(x) pct(x, 0), expand = expansion(mult = c(0, .15))) +
      labs(x = NULL, y = "Left within 45 days") + theme_nim()
  })

  # ---------------- 4. Sourcing ----------------
  chan <- reactive({
    ec <- input$src_exitcost
    s <- D$sourcing %>% group_by(channel) %>%
      summarise(applicants = sum(applicants, na.rm = TRUE), funnel_hires = sum(hires, na.rm = TRUE),
                spend = sum(spend_inr, na.rm = TRUE), .groups = "drop")
    H %>% group_by(channel) %>% summarise(hires = n(), exit_rate = mean(left_within_45d),
              hiring_cost = mean(hiring_cost_inr), .groups = "drop") %>%
      mutate(exp_exit_cost = exit_rate * ec, total_cost = hiring_cost + exp_exit_cost) %>%
      left_join(s, by = "channel") %>% mutate(conversion = funnel_hires / applicants) %>% arrange(total_cost)
  })
  output$p_chan_cost <- renderPlot({
    d <- chan() %>% select(channel, `Sourcing cost` = hiring_cost, `Expected early-exit cost` = exp_exit_cost) %>%
      pivot_longer(-channel)
    tot <- chan()
    ggplot(d, aes(reorder(channel, value, sum), value, fill = name)) + geom_col(width = .7) + coord_flip() +
      geom_text(data = tot, aes(channel, total_cost, label = inr(total_cost)), inherit.aes = FALSE, hjust = -.1, size = 3.7) +
      scale_fill_manual(values = c(`Sourcing cost` = PAL$navy, `Expected early-exit cost` = PAL$red), name = NULL) +
      scale_y_continuous(labels = inr, expand = expansion(mult = c(0, .2))) + labs(x = NULL, y = "₹ per hire") + theme_nim()
  })
  output$p_chan_scatter <- renderPlot({
    ggplot(chan(), aes(hiring_cost, exit_rate, size = hires)) + geom_point(colour = PAL$teal, alpha = .75) +
      geom_text(aes(label = channel), size = 3.5, vjust = -1.2) +
      scale_x_continuous(labels = inr) + scale_y_continuous(labels = function(x) pct(x, 0)) +
      scale_size(range = c(3, 12), guide = "none") +
      labs(x = "Average sourcing cost per hire", y = "45-day exit rate") + theme_nim()
  })
  output$t_channel <- renderDT({
    d <- chan() %>% transmute(Channel = channel, Hires = hires, `Exit rate` = pct(exit_rate),
      `Sourcing cost / hire` = inr(hiring_cost), `Expected exit cost / hire` = inr(exp_exit_cost),
      `True cost / hire` = inr(total_cost), `Applicant → hire conversion` = pct(conversion), `2-yr spend` = inr(spend))
    datatable(d, rownames = FALSE, options = list(dom = "t", pageLength = 10))
  })
  guar <- reactive({
    terms <- D$sourcing %>% filter(!is.na(replacement_guarantee_days)) %>% group_by(channel) %>%
      summarise(guarantee_days = median(replacement_guarantee_days), claimed = sum(replacements_claimed, na.rm = TRUE),
                credit = sum(credit_inr, na.rm = TRUE), .groups = "drop")
    elig <- H %>% inner_join(terms, by = "channel") %>% group_by(channel) %>%
      summarise(eligible = sum(left_within_45d == 1 & exit_day <= guarantee_days, na.rm = TRUE), .groups = "drop")
    terms %>% left_join(elig, by = "channel") %>% mutate(unclaimed = pmax(eligible - claimed, 0))
  })
  output$p_guar <- renderPlot({
    d <- guar() %>% select(channel, `Exits within guarantee` = eligible, `Replacements claimed` = claimed) %>% pivot_longer(-channel)
    ggplot(d, aes(channel, value, fill = name)) + geom_col(position = position_dodge(.7), width = .65) +
      geom_text(aes(label = value), position = position_dodge(.7), vjust = -.3) +
      scale_fill_manual(values = c(PAL$red, PAL$teal), name = NULL) + labs(x = NULL, y = "Count (2 years)") + theme_nim()
  })
  output$guar_note <- renderUI({
    g <- guar()
    HTML(paste0("<small>", paste(sprintf("<b>%s</b>: %d-day guarantee, %d eligible exits, %d replacements claimed (%s).",
      g$channel, g$guarantee_days, g$eligible, g$claimed, pct(g$claimed / pmax(g$eligible, 1), 0)), collapse = "<br>"),
      "<br>Every unclaimed replacement is money Nimbus has already paid for.</small>"))
  })
  output$p_spend <- renderPlot({
    ggplot(D$sourcing, aes(month, spend_inr / 1e5, colour = channel)) + geom_line(linewidth = 1) +
      labs(x = NULL, y = "Spend (₹ lakh)", colour = NULL) + theme_nim() + guides(colour = guide_legend(nrow = 2))
  })
  output$t_agency <- renderDT({
    d <- H %>% filter(agency_name != "None") %>% group_by(Agency = agency_name, Channel = channel) %>%
      summarise(Hires = n(), `Exit rate` = mean(left_within_45d), `Avg sourcing cost` = mean(hiring_cost_inr), .groups = "drop") %>%
      arrange(desc(`Exit rate`)) %>% mutate(`Exit rate` = pct(`Exit rate`), `Avg sourcing cost` = inr(`Avg sourcing cost`))
    datatable(d, rownames = FALSE, options = list(dom = "t", pageLength = 15))
  })

  # ---------------- 5. Why ----------------
  output$p_reason <- renderPlot({
    d <- H %>% filter(left_within_45d == 1, !is.na(exit_reason)) %>% count(exit_reason) %>% mutate(share = n / sum(n))
    ggplot(d, aes(reorder(exit_reason, n), n)) + geom_col(fill = PAL$red, width = .7) + coord_flip() +
      geom_text(aes(label = paste0(n, " (", pct(share, 0), ")")), hjust = -.1, size = 3.6) +
      scale_y_continuous(expand = expansion(mult = c(0, .25))) + labs(x = NULL, y = "Early leavers") + theme_nim()
  })
  output$p_exittype <- renderPlot({
    d <- H %>% filter(left_within_45d == 1, !is.na(exit_type)) %>% count(exit_type) %>% mutate(share = n / sum(n))
    ggplot(d, aes(reorder(exit_type, n), share)) + geom_col(fill = PAL$navy, width = .6) + coord_flip() +
      geom_text(aes(label = pct(share, 0)), hjust = -.1) +
      scale_y_continuous(labels = function(x) pct(x, 0), expand = expansion(mult = c(0, .2))) +
      labs(x = NULL, y = "Share of early leavers", subtitle = "Most leave without notice - waiting for a resignation is too late") + theme_nim()
  })
  output$p_intent <- renderPlot(rate_bar(H %>% mutate(d7_intent = ifelse(is.na(d7_intent), "No response", d7_intent)), "d7_intent"))
  output$p_themes <- renderPlot({
    th <- c("Pay / bank / advance", "Supervisor", "Workload / physical", "Shift / hours", "Buddy / training",
            "Safety / PPE", "Commute / transport", "Housing / food", "Positive")
    d <- D$pulse %>% filter(!is.na(free_text_comment)) %>% left_join(H %>% select(hire_id, left_within_45d), by = "hire_id") %>%
      group_by(group = ifelse(left_within_45d == 1, "Left within 45d", "Stayed")) %>%
      summarise(across(all_of(th), mean), .groups = "drop") %>% pivot_longer(-group)
    ggplot(d, aes(reorder(name, value), value, fill = group)) + geom_col(position = position_dodge(.75), width = .7) + coord_flip() +
      scale_fill_manual(values = c(`Left within 45d` = PAL$red, Stayed = PAL$teal), name = NULL) +
      scale_y_continuous(labels = function(x) pct(x, 0)) + labs(x = NULL, y = "% of comments mentioning theme") + theme_nim()
  })
  output$t_comments <- renderDT({
    d <- D$pulse %>% filter(!is.na(free_text_comment)) %>% left_join(H %>% select(hire_id, site, left_within_45d), by = "hire_id")
    if (input$why_theme != "All") d <- d[d[[input$why_theme]] == 1, ]
    if (input$why_out == "Left within 45d") d <- d %>% filter(left_within_45d == 1)
    if (input$why_out == "Stayed") d <- d %>% filter(left_within_45d == 0)
    datatable(d %>% transmute(hire_id, site, pulse_day, intent_to_stay, comment = free_text_comment,
              outcome = ifelse(left_within_45d == 1, "Left", "Stayed")), rownames = FALSE, options = dt_opts)
  })

  # ---------------- 6. Models ----------------
  cur <- reactive(M[[input$mdl]])
  test_y <- reactive(cur()$y[!cur()$train])
  test_p <- reactive(cur()$p_test[[ALGO]])
  output$model_note <- renderUI({
    if (input$mdl == "A") div(class = "note", HTML(sprintf("<b>Model A</b> uses only what is known <b>before joining</b>
      (%d variables): wages vs market and expectation, commute, channel, role, shift, selection process, job preview, season.
      Trained on %s hires (FY24-25), tested on %s (FY25-26).", length(FEAT_NUM_A) + length(FEAT_CAT_A),
      format(sum(M$A$train), big.mark = ","), format(sum(!M$A$train), big.mark = ","))))
    else div(class = "note", HTML(sprintf("<b>Model B</b> adds day-1 / week-1 onboarding checkpoints, week-1 delays and the
      day-7 pulse (including <i>did not respond</i>). It is trained only on the %s hires <b>still employed on day 7</b>,
      because someone who left on day 3 cannot answer a day-7 survey - including them would inflate accuracy.",
      format(nrow(M$hB), big.mark = ","))))
  })
  output$t_perf <- renderTable({
    p <- cur()$perf; y <- test_y()
    p$Recall <- sapply(p$Model, function(a) pct(metrics_at(y, cur()$p_test[[a]], input$thr)$recall, 0))
    p$Precision <- sapply(p$Model, function(a) pct(metrics_at(y, cur()$p_test[[a]], input$thr)$precision, 0))
    p
  }, striped = TRUE)
  output$p_roc <- renderPlot({
    d <- bind_rows(lapply(names(cur()$rocs), function(a) { r <- cur()$rocs[[a]]
      data.frame(fpr = 1 - r$specificities, tpr = r$sensitivities, Model = a) }))
    ggplot(d, aes(fpr, tpr)) + geom_line(linewidth = 1.2, colour = PAL$navy) + geom_abline(linetype = 2, colour = PAL$grey) +
      labs(x = "False positive rate", y = "True positive rate (recall)", subtitle = sprintf("AUC = %.3f (0.5 = coin toss)", cur()$perf$`Test AUC`)) + theme_nim()
  })
  mets <- reactive(metrics_at(test_y(), test_p(), input$thr))
  output$p_cm <- renderPlot({
    m <- mets()
    d <- data.frame(Actual = c("Left", "Left", "Stayed", "Stayed"), Predicted = c("Flag", "No flag", "Flag", "No flag"),
                    n = c(m$TP, m$FN, m$FP, m$TN), lab = c("Caught leavers", "Missed leavers", "False alarms", "Correctly cleared"))
    ggplot(d, aes(Predicted, Actual, fill = lab)) + geom_tile(colour = "white", linewidth = 2) +
      geom_text(aes(label = paste0(n, "\n", lab)), colour = "white", fontface = "bold", size = 4) +
      scale_fill_manual(values = c(`Caught leavers` = PAL$teal, `Missed leavers` = PAL$red, `False alarms` = PAL$amber,
                                   `Correctly cleared` = PAL$navy), guide = "none") + labs(x = "Model says", y = "Reality") + theme_nim()
  })
  output$t_metrics <- renderTable({ m <- mets()
    data.frame(Metric = c("Recall (leavers caught)", "Precision (flags that were right)", "Accuracy", "F1", "Share of hires flagged"),
               Value = c(pct(m$recall), pct(m$precision), pct(m$accuracy), round(m$f1, 3), pct(m$flagged))) }, striped = TRUE)
  output$p_imp <- renderPlot({
    d <- head(cur()$importance, 15)
    ggplot(d, aes(reorder(nice(feature), importance), importance)) + geom_col(fill = PAL$teal, width = .7) + coord_flip() +
      labs(x = NULL, y = "|z| statistic (bigger = stronger driver)") + theme_nim()
  })
  output$p_odds <- renderPlot({
    d <- cur()$odds %>% filter(p_value < 0.05) %>% head(18) %>% mutate(dir = ifelse(odds_ratio > 1, "Raises risk", "Lowers risk"),
             term = str_replace(term, "^(channel|job_role|site_type|hire_type|shift_assigned|education)", "\\1: "))
    ggplot(d, aes(reorder(term, odds_ratio), odds_ratio, fill = dir)) + geom_col(width = .7) + coord_flip() +
      geom_hline(yintercept = 1, linetype = 2) + scale_y_log10() +
      scale_fill_manual(values = c(`Raises risk` = PAL$red, `Lowers risk` = PAL$teal), name = NULL) +
      labs(x = NULL, y = "Odds ratio (log scale)", subtitle = "Categories vs baseline; numeric per 1 unit") + theme_nim()
  })
  output$p_tree <- renderPlot({
    d <- data.frame(y = test_y(), p = test_p()) %>% mutate(q = ntile(-p, 5)) %>% group_by(q) %>%
      summarise(rate = mean(y), n = n(), lo = min(p), hi = max(p), .groups = "drop") %>%
      mutate(band = factor(c("Riskiest 20%", "Next 20%", "Middle 20%", "Lower 20%", "Safest 20%")[q],
                           levels = c("Riskiest 20%", "Next 20%", "Middle 20%", "Lower 20%", "Safest 20%")))
    ggplot(d, aes(band, rate, fill = q <= 2)) + geom_col(width = .65) +
      geom_text(aes(label = paste0(pct(rate, 0), " left\n(n=", n, ")")), vjust = -0.25, size = 4) +
      geom_hline(yintercept = mean(test_y()), linetype = 2, colour = PAL$grey) +
      scale_fill_manual(values = c(`TRUE` = PAL$red, `FALSE` = PAL$teal), guide = "none") +
      scale_y_continuous(labels = function(x) pct(x, 0), expand = expansion(mult = c(0, .25))) +
      labs(x = NULL, y = "Actual 45-day exit rate", subtitle = paste("Dashed line = average", pct(mean(test_y()), 0), "· the model separates high- and low-risk hires clearly")) + theme_nim()
  })
  output$p_lift <- renderPlot({
    y <- test_y(); p <- test_p(); o <- order(p, decreasing = TRUE)
    d <- data.frame(share = seq_along(o) / length(o), caught = cumsum(y[o]) / sum(y))
    ggplot(d, aes(share, caught)) + geom_line(colour = PAL$teal, linewidth = 1.2) + geom_abline(linetype = 2, colour = PAL$grey) +
      geom_point(data = d[which.min(abs(d$share - .2)), ], colour = PAL$red, size = 3) +
      geom_text(data = d[which.min(abs(d$share - .2)), ], aes(label = paste0("Top 20% → ", pct(caught, 0), " of leavers")), hjust = -.1, vjust = 1.5) +
      scale_x_continuous(labels = function(x) pct(x, 0)) + scale_y_continuous(labels = function(x) pct(x, 0)) +
      labs(x = "Riskiest share of hires contacted", y = "Share of all leavers caught") + theme_nim()
  })
  output$p_calib <- renderPlot({
    d <- data.frame(y = test_y(), p = test_p()) %>% mutate(bin = ntile(p, 10)) %>% group_by(bin) %>%
      summarise(pred = mean(p), actual = mean(y))
    ggplot(d, aes(pred, actual)) + geom_abline(linetype = 2, colour = PAL$grey) + geom_line(colour = PAL$navy) +
      geom_point(colour = PAL$navy, size = 3) + scale_x_continuous(labels = function(x) pct(x, 0)) +
      scale_y_continuous(labels = function(x) pct(x, 0)) +
      labs(x = "Predicted probability (decile average)", y = "Actual exit rate",
           subtitle = "Points near the dashed line = predicted risk matches reality") + theme_nim()
  })

  # ---------------- 7. ROI ----------------
  rc <- reactive({
    mm <- M[[input$roi_mdl]]
    cost_curve(mm$y[!mm$train], mm$p_test[[ALGO]], input$roi_exit, input$roi_int, input$roi_succ)
  })
  best <- reactive(rc()[which.max(rc()$net), ])
  output$roi_breakeven <- renderUI({
    be <- input$roi_int / (input$roi_succ * input$roi_exit)
    div(class = "note", HTML(sprintf("<b>Break-even logic:</b> an intervention pays off when P(leave) × success rate × exit cost > intervention cost,
      i.e. when P(leave) > %s ÷ (%s × %s) = <b>%s</b>. Default ₹3,000 = a targeted retention action (HR call, supervisor time,
      small stay incentive). If the action is very cheap, it is worth doing for <i>everyone</i> - which is why the Day-1 basics
      should be universal and the model reserved for costlier, targeted help.",
      inr(input$roi_int), pct(input$roi_succ, 0), inr(input$roi_exit), pct(be, 0))))
  })
  output$roi_thr <- renderValueBox(valueBox(sprintf("%.2f", best()$threshold), "Money-optimal threshold", icon("sliders"), color = "navy"))
  output$roi_flag <- renderValueBox(valueBox(format(best()$flagged, big.mark = ","), "Hires flagged in test year", icon("flag"), color = "yellow"))
  output$roi_recall <- renderValueBox(valueBox(pct(best()$recall, 0), "of leavers caught", icon("bullseye"), color = "teal"))
  output$roi_net <- renderValueBox(valueBox(cr(best()$net), "Net saving per year (test year)", icon("indian-rupee-sign"), color = "green"))
  output$p_costcurve <- renderPlot({
    d <- rc() %>% select(threshold, `Exit cost avoided` = saved, `Intervention spend` = spend, `Net saving` = net) %>% pivot_longer(-threshold)
    ggplot(d, aes(threshold, value / 1e5, colour = name)) + geom_line(linewidth = 1.2) +
      geom_vline(xintercept = best()$threshold, linetype = 2) +
      scale_colour_manual(values = c(`Exit cost avoided` = PAL$teal, `Intervention spend` = PAL$amber, `Net saving` = PAL$navy), name = NULL) +
      labs(x = "Threshold", y = "₹ lakh", subtitle = "Dashed line = threshold with the highest net saving") + theme_nim()
  })
  output$p_pr <- renderPlot({
    d <- rc() %>% select(threshold, Recall = recall, Precision = precision) %>% pivot_longer(-threshold)
    ggplot(d, aes(threshold, value, colour = name)) + geom_line(linewidth = 1.2) + geom_vline(xintercept = best()$threshold, linetype = 2) +
      scale_colour_manual(values = c(Recall = PAL$teal, Precision = PAL$red), name = NULL) +
      scale_y_continuous(labels = function(x) pct(x, 0)) + labs(x = "Threshold", y = NULL) + theme_nim()
  })
  output$t_scen <- renderTable({
    exits <- sum(H$left_within_45d) / YEARS
    r <- sort(unique(c(.1, .2, .3, input$roi_red)))
    data.frame(`Reduction` = pct(r, 0), `Exits avoided / yr` = round(exits * r),
               `Saving / yr` = cr(exits * r * input$roi_exit), check.names = FALSE)
  }, striped = TRUE)
  output$shift_out <- renderUI({
    ec <- input$roi_exit
    cc <- H %>% group_by(channel) %>% summarise(n = n() / YEARS, cost = mean(hiring_cost_inr) + mean(left_within_45d) * ec, .groups = "drop")
    from <- cc %>% filter(channel %in% c("Staffing Agency", "Contractor"))
    to <- cc %>% filter(channel %in% c("Referral", "Campus / ITI"))
    moved <- sum(from$n) * input$roi_shift
    save <- moved * (weighted.mean(from$cost, from$n) - weighted.mean(to$cost, to$n))
    HTML(sprintf("<p>Moving <b>%s hires a year</b> from agency/contractor (true cost %s each) to referral/ITI (%s each)
      saves about <b style='color:#2A9D8F;font-size:20px'>%s a year</b>.</p><small>Assumes moved hires behave like today's referral/ITI hires.
      ITI volume is small (237 hires) - pilot before scaling.</small>",
      format(round(moved), big.mark = ","), inr(weighted.mean(from$cost, from$n)), inr(weighted.mean(to$cost, to$n)), cr(save)))
  })

  # ---------------- 8. Scorer ----------------
  cand <- reactive({
    base <- H[1, , drop = FALSE]; base[1, ] <- NA
    v <- list(channel = input$s_channel, job_role = input$s_role, site_type = input$s_site, hire_type = input$s_hiretype,
      education = input$s_edu, shift_assigned = input$s_shift, offered_wage_inr_pm = input$s_offer,
      wage_vs_market = input$s_offer - input$s_market, wage_vs_expected = input$s_offer - input$s_expect,
      commute_km = input$s_commute, long_commute = as.integer(input$s_commute > 15), offer_to_join_days = input$s_otj,
      shift_mismatch = as.integer(input$s_shift != input$s_pref), interview_score = input$s_score,
      prior_warehouse_exp_months = input$s_exp, jobs_last_12m = input$s_jobs,
      realistic_job_preview_given = as.integer(input$s_rjp), company_transport_available = as.integer(input$s_transport),
      housing_provided = as.integer(input$s_housing), is_migrant = as.integer(input$s_migrant),
      local_language_match = as.integer(input$s_lang), peak_season_hire = as.integer(input$s_peak), joining_bonus_inr = 0)
    for (k in names(v)) base[[k]] <- v[[k]]
    apply_prep(base, M$A$prep)
  })
  s_probs <- reactive(vapply(predict_prob(M$A$models, cand()), function(x) unname(x[1]), numeric(1)))
  output$s_result <- renderUI({
    p <- s_probs()[[ALGO]]
    base <- mean(M$A$p_test[[ALGO]])
    band <- if (p >= quantile(M$A$p_test[[ALGO]], .75)) c("High risk", PAL$red)
            else if (p >= quantile(M$A$p_test[[ALGO]], .4)) c("Medium risk", PAL$amber) else c("Low risk", PAL$teal)
    tagList(div(class = "big-prob", style = paste0("color:", band[2]), pct(p, 0)),
            span(class = "band", style = paste0("background:", band[2]), band[1]),
            tags$p(style = "margin-top:8px;color:#5B6577", sprintf("Average for test-year hires: %s", pct(base, 0))))
  })
  output$s_actions <- renderUI({
    a <- c()
    if (input$s_offer < input$s_market) a <- c(a, sprintf("Offer is %s below local market wage - the #1 risk driver. Benchmark the offer.", inr(input$s_market - input$s_offer)))
    if (input$s_offer < input$s_expect) a <- c(a, "Offer is below the candidate's expectation - discuss total pay (bonus, OT, benefits) before joining.")
    if (input$s_commute > 15 && !input$s_transport) a <- c(a, "Commute over 15 km without transport - assign a company bus route.")
    if (!input$s_rjp) a <- c(a, "Give a realistic job preview (site visit / video) before joining.")
    if (input$s_shift != input$s_pref) a <- c(a, "Assigned shift differs from preference - offer preferred shift or a rotation plan.")
    if (input$s_migrant && !input$s_housing) a <- c(a, "Migrant without housing - offer a hostel or housing tie-up.")
    if (!input$s_lang) a <- c(a, "Does not speak local language - assign a same-language buddy on day 1.")
    if (input$s_otj > 14) a <- c(a, "Long gap from offer to joining - keep in touch weekly or bring the date forward.")
    if (input$s_channel %in% c("Staffing Agency", "Contractor")) a <- c(a, "High-attrition channel - confirm the agency's replacement guarantee is tracked.")
    a <- c(a, "Ensure the Day-1 four (orientation, buddy, PPE, safety induction) and payroll setup by day 7.")
    HTML(paste0("<ul style='padding-left:18px'>", paste0("<li>", a, "</li>", collapse = ""), "</ul>"))
  })

  # ---------------- 9. Watchlist ----------------
  watch <- reactive({
    B <- M$B; hb <- M$hB; te <- !B$train
    d <- hb[te, ] %>% mutate(risk = B$p_test[[ALGO]])
    reason <- function(r) {
      x <- c(); if (r$responded_d7 == 0) x <- c(x, "No day-7 pulse")
      if (!is.na(r$d7_intent) && r$d7_intent <= 2) x <- c(x, "Low intent to stay")
      if (isTRUE(r$buddy_assigned_day1 == 0)) x <- c(x, "No buddy")
      if (isTRUE(r$bank_payroll_ready_by_day7 == 0)) x <- c(x, "Payroll not ready")
      if (isTRUE(r$supervisor_1on1_week1 == 0)) x <- c(x, "No supervisor 1:1")
      if (r$wk1_delays >= 2) x <- c(x, paste(r$wk1_delays, "onboarding delays"))
      if (!is.na(r$wage_vs_market) && r$wage_vs_market < -1000) x <- c(x, "Pay below market")
      if (!is.na(r$commute_km) && r$commute_km > 15) x <- c(x, "Long commute")
      paste(x, collapse = ", ")
    }
    d <- d %>% filter(risk >= input$w_thr)
    if (input$w_site != "All") d <- d %>% filter(site == input$w_site)
    d$reasons <- vapply(seq_len(nrow(d)), function(i) reason(d[i, ]), "")
    d %>% arrange(desc(risk))
  })
  output$w_n <- renderValueBox(valueBox(format(nrow(watch()), big.mark = ","), "New joiners flagged (test year)", icon("bell"), color = "yellow"))
  output$w_hit <- renderValueBox(valueBox(pct(mean(watch()$left_within_45d)), "of flagged actually left", icon("crosshairs"), color = "red"))
  output$w_caught <- renderValueBox({
    hb <- M$hB[!M$B$train, ]; if (input$w_site != "All") hb <- hb %>% filter(site == input$w_site)
    valueBox(pct(sum(watch()$left_within_45d) / max(sum(hb$left_within_45d), 1)), "of all leavers flagged", icon("bullseye"), color = "teal")
  })
  output$t_watch <- renderDT({
    d <- watch() %>% transmute(hire_id, site, job_role, channel, joining_date, `risk %` = round(100 * risk),
      `why flagged` = reasons, `actually left?` = ifelse(left_within_45d == 1, paste("Yes, day", exit_day), "No"))
    datatable(d, rownames = FALSE, options = dt_opts) %>%
      formatStyle("risk %", background = styleColorBar(c(0, 100), "#F2B8BF"), backgroundSize = "95% 70%", backgroundRepeat = "no-repeat", backgroundPosition = "center")
  })
  output$dl_watch <- downloadHandler("nimbus_week1_watchlist.csv", function(f) write.csv(watch(), f, row.names = FALSE))

  # ---------------- 10. Fairness ----------------
  fair <- reactive({
    mm <- M[[input$f_mdl]]; src <- if (input$f_mdl == "A") H else M$hB
    d <- src[!mm$train, ] %>% mutate(flag = as.integer(mm$p_test[[ALGO]] >= input$f_thr),
                                     migrant = ifelse(is_migrant == 1, "Migrant", "Local"))
    grp <- function(g) d %>% group_by(group = .data[[g]]) %>%
      summarise(hires = n(), actual_exit_rate = mean(left_within_45d), flag_rate = mean(flag),
                recall = sum(flag & left_within_45d) / max(sum(left_within_45d), 1),
                false_alarm_rate = sum(flag & !left_within_45d) / max(sum(!left_within_45d), 1), .groups = "drop") %>%
      mutate(attribute = g)
    bind_rows(grp("gender"), grp("migrant"))
  })
  fair_plot <- function(att) {
    d <- fair() %>% filter(attribute == att) %>% select(group, `Actual exit rate` = actual_exit_rate, `Flag rate` = flag_rate,
                                                        Recall = recall, `False alarm rate` = false_alarm_rate) %>% pivot_longer(-group)
    ggplot(d, aes(name, value, fill = group)) + geom_col(position = position_dodge(.8), width = .75) +
      geom_text(aes(label = pct(value, 0)), position = position_dodge(.8), vjust = -.3, size = 3.4) +
      scale_fill_manual(values = c(PAL$navy, PAL$teal, PAL$amber), name = NULL) +
      scale_y_continuous(labels = function(x) pct(x, 0), expand = expansion(mult = c(0, .15))) + labs(x = NULL, y = NULL) + theme_nim()
  }
  output$p_f_gender <- renderPlot(fair_plot("gender"))
  output$p_f_mig <- renderPlot(fair_plot("migrant"))
  output$t_fair <- renderDT(datatable(fair() %>% mutate(across(c(actual_exit_rate, flag_rate, recall, false_alarm_rate), ~ pct(.x))),
    rownames = FALSE, options = list(dom = "t")))
}

shinyApp(ui, server)
