# ==============================================================================
# app.R - Surabaya Climate Statistical Inference & Anomaly Detection (GA2)
# Polished Executive Dashboard | Zero-Overlap Plotly & Responsive Bootstrap 5
# Dependencies: shiny, bslib, ggplot2, plotly, DT
# ==============================================================================

library(shiny)
library(bslib)
library(ggplot2)
library(plotly)
library(DT)

source("data.clean2.R")
source("inference.R")
source("GLM.R")
source("outlier.R")

climate_df <- load_climate_data()
decades <- levels(annual_means(climate_df)$Decade)

# ==============================================================================
# UI HELPERS
# ==============================================================================
kpi_card <- function(title, value_id, icon_name = "chart-bar",
                     accent = "#1D4ED8", tint_start = "#F0F7FF", tint_end = "#DBEAFE") {
  div(
    class = "kpi-card",
    style = paste0(
      "border-top: 4px solid ", accent, "; ",
      "background: linear-gradient(145deg, ", tint_start, " 0%, ", tint_end, " 100%);"
    ),
    div(
      class = "kpi-body",
      div(
        class = "kpi-text",
        div(class = "kpi-title", title),
        div(class = "kpi-value", style = paste0("color: ", accent, ";"),
            textOutput(value_id, inline = TRUE))
      ),
      div(
        class = "kpi-icon",
        style = paste0("background-color: ", accent, "1A; color: ", accent, ";"),
        icon(icon_name)
      )
    )
  )
}

styled_header <- function(text, icon_name, color = "#155E75") {
  div(
    class = "card-title-wrap",
    span(
      class = "card-title-icon",
      style = paste0("background-color:", color, "1A; color:", color, ";"),
      icon(icon_name)
    ),
    span(class = "card-title-text", text)
  )
}

section_title <- function(text, subtitle = NULL) {
  sub_el <- if (!is.null(subtitle)) p(class = "section-subtitle", subtitle) else NULL
  div(class = "section-header", h2(class = "section-title", text), sub_el)
}

plot_card <- function(title, id, height = "395px", icon_name = "chart-line") {
  card(
    full_screen = TRUE,
    class = "dash-card",
    card_header(styled_header(title, icon_name, "#155E75")),
    card_body(fillable = FALSE, class = "plot-card-body", plotlyOutput(id, height = height))
  )
}

table_card <- function(title, id, icon_name = "table") {
  card(
    full_screen = TRUE,
    class = "dash-card",
    card_header(styled_header(title, icon_name, "#155E75")),
    card_body(fillable = FALSE, class = "table-card-body", DTOutput(id))
  )
}

# ==============================================================================
# CUSTOM CSS
# ==============================================================================
custom_css <- "
body { background-color: #EDF2F7; font-family: 'Segoe UI', -apple-system, BlinkMacSystemFont, Roboto, Arial, sans-serif; color: #1E293B; overflow-x: hidden; }
.navbar { background: linear-gradient(90deg, #091B2E 0%, #123A5C 55%, #155E75 100%) !important; box-shadow: 0 4px 18px rgba(9,27,46,0.24); padding: 0.6rem 1.2rem; }
.navbar-brand { font-weight: 700; font-size: 1.12rem; color: #FFFFFF !important; white-space: nowrap; margin-right: 1.25rem; }
.navbar .nav-link { color: #E2E8F0 !important; font-weight: 600; font-size: 0.88rem; padding: 0.45rem 0.9rem !important; white-space: nowrap; border-radius: 8px; transition: background-color 0.18s ease; }
.navbar .nav-link:hover { color: #FFFFFF !important; background-color: rgba(255,255,255,0.12) !important; }
.navbar .nav-link.active { color: #FFFFFF !important; background-color: rgba(255,255,255,0.20) !important; }
.navbar .navbar-toggler { background: rgba(255,255,255,0.88); }

.bslib-sidebar-layout > .sidebar { background: linear-gradient(180deg, #0B2239 0%, #123A5C 58%, #155E75 100%) !important; color: #F8FAFC !important; border-right: none !important; box-shadow: 4px 0 18px rgba(9,27,46,0.16); }
.bslib-sidebar-layout > .sidebar .sidebar-title { color: #FFFFFF !important; font-weight: 700; font-size: 1.02rem; margin-bottom: 0.7rem; }
.bslib-sidebar-layout > .sidebar label, .bslib-sidebar-layout > .sidebar .control-label { color: #E2E8F0 !important; font-weight: 600; font-size: 0.84rem; margin-bottom: 4px; line-height: 1.35; }
.bslib-sidebar-layout > .sidebar .form-group { margin-bottom: 13px; }
.bslib-sidebar-layout > .sidebar .selectize-input, .bslib-sidebar-layout > .sidebar select, .bslib-sidebar-layout > .sidebar .form-control { background-color: #FFFFFF !important; color: #0F2942 !important; border-radius: 8px !important; font-weight: 500; font-size: 0.85rem; }
.selectize-dropdown { color: #0F2942 !important; font-size: 0.85rem; z-index: 2500 !important; }
.bslib-sidebar-layout > .sidebar .input-daterange { display: flex; align-items: center; gap: 4px; }
.bslib-sidebar-layout > .sidebar .input-daterange input.form-control { padding: 0.35rem 0.35rem !important; font-size: 0.77rem !important; min-width: 0 !important; text-align: center; }
.bslib-sidebar-layout > .sidebar .input-daterange .input-group-addon { padding: 0 4px; font-size: 0.77rem; color: #CBD5E1; background: transparent; border: none; }
.bslib-sidebar-layout > .sidebar .btn { background: #1F9D8B; border-color: #1F9D8B; color: #FFFFFF; font-weight: 600; font-size: 0.83rem; width: 100%; white-space: normal; border-radius: 8px; padding: 0.45rem 0.75rem; }
.bslib-sidebar-layout > .sidebar .btn:hover { background: #167F70; border-color: #167F70; }
.bslib-sidebar-layout > .sidebar .form-check-input:checked { background-color: #1F9D8B; border-color: #1F9D8B; }
.bslib-sidebar-layout > .sidebar .form-check-label { font-weight: 500 !important; font-size: 0.84rem; line-height: 1.35; }
.bslib-sidebar-layout > .sidebar hr { border-color: rgba(255,255,255,0.22) !important; margin: 14px 0; }
.sidebar-badge { background: rgba(255,255,255,0.11); color: #F1F5F9; padding: 12px 13px; border-radius: 10px; font-size: 0.81rem; line-height: 1.55; border: 1px solid rgba(255,255,255,0.16); border-left: 4px solid #38BDF8; overflow-wrap: break-word; }

.section-header { margin: 4px 0 18px 0; }
.section-title { color: #0F2942; font-size: 1.45rem; font-weight: 800; margin: 0 0 4px 0; line-height: 1.25; }
.section-subtitle { color: #475569; font-size: 0.9rem; margin: 0; line-height: 1.45; }

.kpi-grid { display: grid; grid-template-columns: repeat(auto-fit, minmax(210px, 1fr)); gap: 16px; margin-bottom: 20px; }
.kpi-card { border-radius: 13px; padding: 16px 18px; box-shadow: 0 4px 14px rgba(15,41,66,0.07); min-height: 102px; display: flex; flex-direction: column; justify-content: center; overflow: hidden; transition: transform 0.16s ease, box-shadow 0.16s ease; }
.kpi-card:hover { transform: translateY(-2px); box-shadow: 0 8px 20px rgba(15,41,66,0.11); }
.kpi-body { display: flex; justify-content: space-between; align-items: center; gap: 12px; min-width: 0; }
.kpi-text { min-width: 0; flex: 1 1 auto; }
.kpi-title { font-size: 0.73rem; font-weight: 700; text-transform: uppercase; letter-spacing: 0.55px; color: #475569; margin-bottom: 5px; line-height: 1.3; word-break: normal; overflow-wrap: break-word; }
.kpi-value { font-size: clamp(1.15rem, 1.4vw, 1.55rem); font-weight: 800; line-height: 1.2; word-break: normal; overflow-wrap: break-word; }
.kpi-icon { width: 44px; height: 44px; border-radius: 12px; display: flex; align-items: center; justify-content: center; font-size: 1.18rem; flex: 0 0 44px; }

.card, .dash-card { border: 1px solid #D8E2EC; border-radius: 13px; box-shadow: 0 4px 16px rgba(15,41,66,0.055); margin-bottom: 20px; background: #FFFFFF; overflow: visible; }
.card-header { background: linear-gradient(90deg, #F8FAFC 0%, #FFFFFF 100%); border-bottom: 1px solid #E2E8F0; font-weight: 700; color: #0F2942; font-size: 0.96rem; padding: 0.78rem 1.15rem; border-radius: 13px 13px 0 0 !important; }
.card-title-wrap { display: flex; align-items: center; gap: 10px; min-width: 0; }
.card-title-icon { width: 28px; height: 28px; flex: 0 0 28px; border-radius: 7px; display: inline-flex; align-items: center; justify-content: center; font-size: 0.85rem; }
.card-title-text { min-width: 0; line-height: 1.3; word-break: normal; overflow-wrap: break-word; }
.card-body { padding: 1rem 1.15rem; overflow: visible; }
.plot-card-body { padding: 0.8rem 0.95rem 1.05rem 0.95rem !important; }
.table-card-body { padding: 0.95rem 1.15rem 1.15rem 1.15rem !important; }
.bslib-full-screen-enter { bottom: 6px !important; right: 8px !important; opacity: 0.72; }

.callout-box { background: linear-gradient(90deg, #E8F5F3 0%, #F4F9FC 65%, #FFFFFF 100%); border: 1px solid #DCE4EE; border-left: 4px solid #1F9D8B; padding: 13px 16px; border-radius: 10px; font-size: 0.89rem; line-height: 1.55; color: #1E293B; margin-bottom: 20px; }
.hyp-box { background: #F8FAFC; border: 1px solid #E2E8F0; border-radius: 9px; padding: 11px 14px; margin-bottom: 14px; font-size: 0.89rem; line-height: 1.6; }
.hyp-tag { display: inline-block; background: #0F2942; color: #FFFFFF; font-weight: 700; font-size: 0.76rem; padding: 1px 7px; border-radius: 5px; margin-right: 6px; }
.result-note { padding: 11px 14px; background: #EAF6F3; border-left: 4px solid #1F9D8B; border-radius: 8px; margin-top: 13px; font-size: 0.89rem; line-height: 1.5; color: #0F2942; }
.small-note { color: #475569; font-size: 0.85rem; line-height: 1.5; margin-top: 9px; }
.formula-pill { display: inline-block; background: #F1F5F9; border: 1px solid #CBD5E1; color: #0F2942; font-family: ui-monospace, SFMono-Regular, Menlo, Consolas, monospace; font-size: 0.84rem; padding: 7px 12px; border-radius: 8px; margin-bottom: 13px; word-break: break-word; }
.empty-brush-box { padding: 16px 18px; background: #F8FAFC; border: 1.5px dashed #CBD5E1; border-radius: 10px; color: #475569; font-size: 0.9rem; display: flex; align-items: center; gap: 10px; }

.datatables.html-widget { height: auto !important; min-height: 0 !important; width: 100% !important; }
.dataTables_wrapper { width: 100% !important; }
.dt-table-scroll { width: 100%; overflow-x: auto; overflow-y: hidden; -webkit-overflow-scrolling: touch; border-radius: 8px 8px 0 0; }
table.dataTable { width: 100% !important; min-width: 100%; border-collapse: separate !important; border-spacing: 0 !important; font-size: 0.85rem; margin: 0 !important; }
table.dataTable thead th { background-color: #0F2942 !important; color: #FFFFFF !important; font-weight: 600 !important; white-space: nowrap !important; padding: 10px 14px !important; border-bottom: none !important; vertical-align: middle !important; }
table.dataTable thead th.sorting, table.dataTable thead th.sorting_asc, table.dataTable thead th.sorting_desc, table.dataTable thead th.dt-orderable-asc, table.dataTable thead th.dt-orderable-desc { padding-right: 28px !important; }
table.dataTable thead th:first-child { border-top-left-radius: 8px; }
table.dataTable thead th:last-child { border-top-right-radius: 8px; }
table.dataTable tbody td { padding: 9px 14px !important; white-space: nowrap; vertical-align: middle; }
table.dataTable tbody td.dt-right { padding-right: 28px !important; }
.dataTables_scrollHead { background-color: #0F2942 !important; border-radius: 8px 8px 0 0; overflow: hidden; }
.dataTables_scrollHeadInner, .dataTables_scrollHeadInner table.dataTable { width: 100% !important; background-color: #0F2942 !important; margin-bottom: 0 !important; }
.dataTables_scrollBody table.dataTable thead th, .dataTables_scrollBody table.dataTable thead td { padding-top: 0 !important; padding-bottom: 0 !important; border-top: 0 !important; border-bottom: 0 !important; height: 0 !important; line-height: 0 !important; font-size: 0 !important; background: transparent !important; color: transparent !important; }
.dataTables_scrollBody table.dataTable thead th::before, .dataTables_scrollBody table.dataTable thead th::after { display: none !important; content: none !important; }
.dataTables_wrapper .dataTables_info, .dataTables_wrapper .dataTables_paginate { font-size: 0.8rem; padding-top: 8px; }
.shiny-output-error-validation { color: #B45309; background: #FFFBEB; border: 1px solid #FDE68A; padding: 10px 14px; border-radius: 8px; font-weight: 600; font-size: 0.88rem; }
"

# ==============================================================================
# UI
# ==============================================================================
ui <- page_navbar(
  title = tags$span(icon("globe"), " Surabaya Climate | GA2"),
  id = "main_tab",
  fillable = FALSE,
  theme = bs_theme(version = 5, bootswatch = "flatly", primary = "#0F2942", secondary = "#1F9D8B"),
  header = tags$head(tags$style(HTML(custom_css))),
  
  sidebar = sidebar(
    width = 275,
    open = "desktop",
    title = "Analysis Controls",
    
    conditionalPanel(
      "input.main_tab == 'explorer'",
      selectInput("explore_var", "Climate Indicator:", var_choices, selected = climate_vars[3]),
      dateRangeInput("explore_dates", "Date Range:",
                     start = min(climate_df$Date), end = max(climate_df$Date),
                     min = min(climate_df$Date), max = max(climate_df$Date)),
      div(class = "sidebar-badge",
          tags$strong("Explorer Note"), br(),
          "Daily observations are plotted as recorded. Annual means use complete calendar years only (1955-2013).")
    ),
    
    conditionalPanel(
      "input.main_tab == 'inference'",
      selectInput("test_var", "Climate Indicator:", var_choices, selected = climate_vars[3]),
      selectInput("test_method", "Statistical Test:", choices = c(
        "Paired t-test (Wet vs Dry)" = "paired",
        "Welch t-test (Two Decades)" = "welch",
        "One-way ANOVA (All Decades)" = "anova"
      )),
      conditionalPanel(
        "input.test_method == 'welch'",
        selectInput("decade1", "First Decade:", decades),
        selectInput("decade2", "Second Decade:", decades, selected = tail(decades, 1))
      ),
      selectInput("test_conf", "Confidence Level:",
                  c("90%" = 0.90, "95%" = 0.95, "99%" = 0.99), selected = 0.95),
      div(class = "sidebar-badge",
          tags$strong("Seasonal Definition"), br(),
          "Wet Monsoon: Nov-Apr", br(),
          "Dry Monsoon: May-Oct", br(),
          "Tests use complete block means to reduce daily autocorrelation.")
    ),
    
    conditionalPanel(
      "input.main_tab == 'glm'",
      selectInput("glm_response", "Response Variable:", var_choices, selected = climate_vars[3]),
      selectInput("glm_resolution", "Observation Unit:", c("Annual", "Seasonal")),
      checkboxGroupInput("glm_predictors", "Predictor Variables:",
                         choices = c("Centred year (Time)" = "Time"), selected = "Time"),
      selectInput("glm_family", "Distribution & Link:", c(
        "Suggested family (Auto)" = "auto",
        "Gaussian / identity link" = "gaussian",
        "Gamma / log link" = "gamma"
      )),
      selectInput("glm_conf", "Confidence Level:",
                  c("90%" = 0.90, "95%" = 0.95, "99%" = 0.99), selected = 0.95),
      div(class = "sidebar-badge",
          "Gamma/log models multiplicative effects on positive responses. Gaussian/identity models additive effects.",
          br(), br(),
          downloadButton("download_glm", "Download GLM Coefficients"))
    ),
    
    conditionalPanel(
      "input.main_tab == 'anomaly'",
      selectInput("out_var", "Climate Indicator (X-axis):", var_choices, selected = climate_vars[3]),
      selectInput("out_method", "Outlier Detection Method:", c(
        "Mahalanobis Distance (3 Variables)" = "md",
        "Univariate Z-score" = "z",
        "Univariate IQR Fences" = "iqr"
      ), selected = "md"),
      radioButtons("out_reference", "Reference Baseline:",
                   c("Monthly (Season-Adjusted)" = "Monthly",
                     "Pooled (Full Series)" = "Pooled"),
                   selected = "Monthly"),
      conditionalPanel("input.out_method == 'z'",
                       sliderInput("z_cut", "Absolute Z-score Threshold:", 2, 5, 3, step = 0.25)),
      conditionalPanel("input.out_method == 'iqr'",
                       sliderInput("iqr_cut", "IQR Multiplier:", 1, 3, 1.5, step = 0.25)),
      conditionalPanel("input.out_method == 'md'",
                       selectInput("md_prob", "Chi-Square Quantile Cutoff:", c(
                         "95%" = 0.95, "97.5%" = 0.975, "99%" = 0.99, "99.9%" = 0.999
                       ), selected = 0.99)),
      selectInput("out_y", "Scatterplot Y-axis:", var_choices, selected = climate_vars[2]),
      div(class = "sidebar-badge",
          "Monthly baselines adjust for monsoon seasonality. Mahalanobis distance evaluates all 3 indicators jointly.",
          br(), br(),
          downloadButton("download_outliers", "Download Flagged Dates"))
    ),
    
    hr(),
    div(class = "sidebar-badge",
        tags$strong("Dataset Summary"), br(),
        "Location: Surabaya, Indonesia", br(),
        "Source: NASA GLDAS v2.0", br(),
        paste0("Period: ", min(climate_df$Year), "-", max(climate_df$Year)), br(),
        paste("Daily records:", format(nrow(climate_df), big.mark = ",")), br(),
        "Complete years: 59 (1955-2013)")
  ),
  
  # --- TAB 1: DATA EXPLORER ---
  nav_panel(
    title = "1. Data Explorer", value = "explorer", icon = icon("chart-line"),
    section_title("Climate Data Explorer",
                  "60-year NASA GLDAS daily climate reanalysis for Surabaya, Indonesia (1955-2014)."),
    div(class = "kpi-grid",
        kpi_card("Sample Size (n)", "kpi_n", "database", "#1D4ED8", "#F0F7FF", "#DBEAFE"),
        kpi_card("Sample Mean", "kpi_mean", "calculator", "#047857", "#ECFDF5", "#D1FAE5"),
        kpi_card("Standard Deviation", "kpi_sd", "chart-bar", "#B45309", "#FFFBEB", "#FEF3C7"),
        kpi_card("Lag-1 Autocorrelation", "kpi_lag", "wave-square", "#B91C1C", "#FEF2F2", "#FEE2E2")),
    div(class = "callout-box", textOutput("data_info")),
    plot_card("Daily Climate Time Series", "explore_ts", "395px", "chart-area"),
    layout_columns(
      col_widths = breakpoints(sm = c(12, 12), xl = c(6, 6)),
      gap = "18px",
      plot_card("Monthly Distributions (Monsoon Seasonality)", "explore_box", "395px", "chart-bar"),
      plot_card("Annual Mean Trajectory (Complete Years)", "explore_annual", "395px", "calendar")
    ),
    table_card("Descriptive Statistics - All Climate Indicators", "explore_summary")
  ),
  
  # --- TAB 2: INFERENCE & ANOVA ---
  nav_panel(
    title = "2. Inference & ANOVA", value = "inference", icon = icon("calculator"),
    section_title("Hypothesis Testing & Analysis of Variance",
                  "Parametric mean comparisons across monsoon regimes and historical decades."),
    div(class = "kpi-grid",
        kpi_card("Test Statistic", "kpi_test_stat", "calculator", "#1D4ED8", "#F0F7FF", "#DBEAFE"),
        kpi_card("P-Value", "kpi_p", "chart-bar", "#047857", "#ECFDF5", "#D1FAE5"),
        kpi_card("Decision on H0", "kpi_decision", "check-circle", "#B45309", "#FFFBEB", "#FEF3C7")),
    card(
      class = "dash-card",
      card_header(styled_header("Hypotheses & Test Results", "list-check", "#155E75")),
      card_body(
        fillable = FALSE,
        uiOutput("test_hyp"),
        DTOutput("test_result"),
        div(class = "result-note", textOutput("test_interpret")),
        div(class = "small-note", textOutput("test_note"))
      )
    ),
    layout_columns(
      col_widths = breakpoints(sm = c(12, 12), xl = c(7, 5)),
      gap = "18px",
      plot_card("Group Distribution Comparison", "test_box", "395px", "chart-bar"),
      table_card("Group Summary Statistics", "test_groups")
    ),
    layout_columns(
      col_widths = breakpoints(sm = c(12, 12), xl = c(6, 6)),
      gap = "18px",
      plot_card("Residual / Difference Q-Q Plot", "test_qq", "375px", "chart-line"),
      plot_card("Residuals / Differences in Order", "test_resid", "375px", "wave-square")
    ),
    conditionalPanel(
      "input.test_method == 'anova'",
      table_card("Tukey HSD Pairwise Comparisons", "test_tukey")
    ),
    div(class = "callout-box",
        tags$strong("Statistical Assumptions: "),
        "Classical t-tests and ANOVA assume independent blocks, approximate normality of residuals, and appropriate variance structure. ",
        "Aggregating daily records into seasonal or annual blocks reduces lag-1 dependence, though residual autocorrelation should still be monitored.")
  ),
  
  # --- TAB 3: GLM & REGRESSION ---
  nav_panel(
    title = "3. GLM & Regression", value = "glm", icon = icon("sliders"),
    section_title("Generalized Linear Models (GLM)",
                  "Model long-term climate trends and inter-variable relationships with Gaussian and Gamma-log link families."),
    div(class = "kpi-grid",
        kpi_card("Model Family", "kpi_family", "sliders", "#1D4ED8", "#F0F7FF", "#DBEAFE"),
        kpi_card("Block Observations", "kpi_glm_n", "database", "#047857", "#ECFDF5", "#D1FAE5"),
        kpi_card("Model AIC", "kpi_aic", "calculator", "#B45309", "#FFFBEB", "#FEF3C7"),
        kpi_card("Residual Lag-1 Autocorrelation", "kpi_glm_lag", "wave-square", "#B91C1C", "#FEF2F2", "#FEE2E2")),
    card(
      class = "dash-card",
      card_header(styled_header("Model Specification & Fit Statistics", "list-check", "#155E75")),
      card_body(fillable = FALSE, uiOutput("glm_formula"), DTOutput("glm_stats"))
    ),
    card(
      full_screen = TRUE,
      class = "dash-card",
      card_header(styled_header("Coefficient Estimates & Wald Confidence Intervals", "table", "#155E75")),
      card_body(fillable = FALSE, DTOutput("glm_coeff"), div(class = "result-note", textOutput("glm_interpret")))
    ),
    layout_columns(
      col_widths = breakpoints(sm = c(12, 12), xl = c(6, 6)),
      gap = "18px",
      plot_card("Observed vs Fitted Values", "glm_fit_plot", "385px", "chart-line"),
      plot_card("Deviance Residuals vs Fitted", "glm_resid", "385px", "chart-line")
    ),
    layout_columns(
      col_widths = breakpoints(sm = c(12, 12), xl = c(6, 6)),
      gap = "18px",
      plot_card("Deviance Residual Q-Q Plot", "glm_qq", "375px", "chart-line"),
      plot_card("Deviance Residuals Over Time", "glm_time", "375px", "wave-square")
    ),
    plot_card("Cook's Distance (Screening Threshold 4/n)", "glm_cook", "405px", "chart-bar"),
    table_card("Potentially Influential Observations (Cook's D > 4/n)", "glm_influence"),
    div(class = "callout-box",
        tags$strong("Interpretation Notes: "),
        "Model-based standard errors assume independent blocks and adequate link specification. ",
        "Cook's distance identifies observations with high influence on fitted coefficients rather than meteorological extremes alone. ",
        "Concurrent climate predictors reflect statistical associations, not direct causal effects.")
  ),
  
  # --- TAB 4: ANOMALY DETECTION ---
  nav_panel(
    title = "4. Anomaly Detection", value = "anomaly", icon = icon("magnifying-glass"),
    section_title("Daily Climate Anomaly Detection",
                  "Univariate (Z-score, IQR) and multivariate (Mahalanobis distance) anomaly screening with ENSO cross-referencing."),
    div(class = "kpi-grid",
        kpi_card("Daily Observations", "kpi_out_n", "database", "#1D4ED8", "#F0F7FF", "#DBEAFE"),
        kpi_card("Flagged Anomalies", "kpi_flags", "flag", "#B91C1C", "#FEF2F2", "#FEE2E2"),
        kpi_card("Percentage Flagged", "kpi_flag_pct", "chart-pie", "#B45309", "#FFFBEB", "#FEF3C7")),
    div(class = "callout-box", textOutput("out_summary")),
    plot_card("Daily Timeline with Flagged Observations", "out_timeline", "420px", "chart-area"),
    layout_columns(
      col_widths = breakpoints(sm = c(12, 12), xl = c(6, 6)),
      gap = "18px",
      plot_card("Monthly Boxplots & Flags", "out_box", "430px", "chart-bar"),
      card(
        full_screen = TRUE,
        class = "dash-card",
        card_header(styled_header("Interactive Scatterplot - Drag to Select", "magnifying-glass", "#155E75")),
        card_body(
          fillable = FALSE,
          class = "plot-card-body",
          plotOutput("out_scatter", height = "380px",
                     brush = brushOpts(id = "out_brush", resetOnNew = TRUE)),
          div(class = "small-note", textOutput("brush_info"))
        )
      )
    ),
    card(
      full_screen = TRUE,
      class = "dash-card",
      card_header(styled_header("Selected Observations from Scatterplot", "table", "#155E75")),
      card_body(fillable = FALSE, class = "table-card-body", uiOutput("brushed_table_ui"))
    ),
    table_card("Flagged Dates & Climate Measurements", "out_table"),
    card(
      class = "dash-card",
      card_header(styled_header("Historical El Nino / ENSO Context", "globe", "#155E75")),
      card_body(
        fillable = FALSE,
        DTOutput("enso_context"),
        p(class = "small-note",
          "Windows span major Super El Nino calendar years (1982-1983 and 1997-1998) for climatological context. ",
          "Temporal overlap indicates historical correspondence rather than formal event attribution. Reference: ",
          tags$a(href = "https://www.psl.noaa.gov/enso/", target = "_blank",
                 "NOAA Physical Sciences Laboratory ENSO Records"), ".")
      )
    ),
    div(class = "callout-box",
        tags$strong("Methodological Caveat: "),
        "Flagged dates are statistical anomaly candidates for climatological investigation, not necessarily measurement errors. ",
        "Mahalanobis distance uses classical sample covariance and an approximate chi-square reference under multivariate normality.")
  )
)

# ==============================================================================
# SERVER
# ==============================================================================
server <- function(input, output, session) {
  
  cb_palette <- c("Not flagged" = "#3B528B", "Flagged" = "#D55E00")
  
  theme_app <- function(base_size = 11) {
    theme_minimal(base_size = base_size) +
      theme(
        panel.grid.minor = element_blank(),
        panel.grid.major = element_line(color = "#E2E8F0", linewidth = 0.4),
        axis.title = element_text(color = "#0F2942", face = "bold", size = base_size),
        axis.text = element_text(color = "#334155", size = base_size - 1),
        legend.position = "none",
        legend.title = element_blank(),
        plot.margin = margin(8, 12, 8, 8)
      )
  }
  
  extract_title_text <- function(ax) {
    if (is.null(ax) || is.null(ax$title)) return("")
    if (is.list(ax$title)) {
      if (is.null(ax$title$text)) return("")
      return(as.character(ax$title$text))
    }
    as.character(ax$title)
  }
  
  # Zero-Overlap Plotly wrapper:
  # Places legend cleanly at TOP-LEFT (y = 1.14) with dedicated margin so it
  # NEVER overlaps Month / Date / Index labels even without zooming in.
  as_plotly <- function(p, tooltip = "all", has_legend = FALSE, angle_x = 0) {
    if (has_legend) {
      p <- p + theme(legend.position = "right", legend.title = element_blank())
    }
    g <- ggplotly(p, tooltip = tooltip)
    
    if (!is.null(g$x$layout$annotations) && length(g$x$layout$annotations) > 0) {
      keep <- vapply(g$x$layout$annotations, function(ann) {
        is.null(ann$legendTitle) || !isTRUE(ann$legendTitle)
      }, logical(1))
      g$x$layout$annotations <- g$x$layout$annotations[keep]
    }
    
    x_title <- extract_title_text(g$x$layout$xaxis)
    y_title <- extract_title_text(g$x$layout$yaxis)
    
    x_cfg <- list(
      title = list(text = x_title, standoff = 16, font = list(size = 12, color = "#0F2942")),
      tickfont = list(size = 10.5, color = "#334155"),
      automargin = TRUE
    )
    if (angle_x != 0) x_cfg$tickangle <- angle_x
    
    y_cfg <- list(
      title = list(text = y_title, standoff = 14, font = list(size = 12, color = "#0F2942")),
      tickfont = list(size = 10.5, color = "#334155"),
      automargin = TRUE
    )
    
    b_margin <- if (angle_x != 0) 82 else 66
    
    if (has_legend) {
      g <- plotly::layout(
        g,
        autosize = TRUE,
        xaxis = x_cfg,
        yaxis = y_cfg,
        showlegend = TRUE,
        legend = list(
          orientation = "h",
          x = 0, xanchor = "left",
          y = 1.14, yanchor = "bottom",
          title = list(text = ""),
          font = list(size = 11.5, color = "#1E293B"),
          bgcolor = "rgba(255,255,255,0)"
        ),
        margin = list(l = 78, r = 24, b = b_margin, t = 64)
      )
    } else {
      g <- plotly::layout(
        g,
        autosize = TRUE,
        xaxis = x_cfg,
        yaxis = y_cfg,
        showlegend = FALSE,
        margin = list(l = 78, r = 24, b = b_margin, t = 22)
      )
    }
    
    plotly::config(
      g,
      displaylogo = FALSE,
      responsive = TRUE,
      modeBarButtonsToRemove = c("lasso2d", "select2d", "autoScale2d")
    )
  }
  
  clean_colnames <- function(df) {
    renames <- c(
      "Surface_Skin_Temperature_C" = "Surface Skin Temperature (\u00b0C)",
      "Solar_Radiation_W_m2"       = "Solar Radiation (W/m\u00b2)",
      "Wind_Speed_m_s"             = "Wind Speed (m/s)",
      "N"                          = "Sample Size",
      "SD"                         = "Standard Deviation",
      "SE"                         = "Standard Error",
      "Min"                        = "Minimum",
      "Max"                        = "Maximum",
      "Statistic"                  = "Test Statistic",
      "DF"                         = "Degrees of Freedom",
      "DF1"                        = "Degrees of Freedom 1",
      "DF2"                        = "Degrees of Freedom 2",
      "P_value"                    = "P-value",
      "CI_lower"                   = "Confidence Interval (Lower)",
      "CI_upper"                   = "Confidence Interval (Upper)",
      "Percent_change"             = "Percent Change (%)",
      "Percent"                    = "Percentage Flagged (%)",
      "Residual_deviance"          = "Residual Deviance",
      "Residual_df"                = "Residual Degrees of Freedom",
      "Residual_lag1"              = "Residual Lag-1 Autocorrelation",
      "Cook"                       = "Cook's Distance",
      "Lower"                      = "Lower Bound",
      "Upper"                      = "Upper Bound",
      "p adj"                      = "Adjusted P-value",
      "diff"                       = "Difference",
      "lwr"                        = "Confidence Interval (Lower)",
      "upr"                        = "Confidence Interval (Upper)",
      "Lag1"                       = "Lag-1 Autocorrelation"
    )
    nms <- names(df)
    hit <- nms %in% names(renames)
    nms[hit] <- unname(renames[nms[hit]])
    nms <- gsub("_", " ", nms)
    names(df) <- nms
    df
  }
  
  table_view <- function(x, n = 8, empty_msg = "No records to display.") {
    if (is.null(x) || nrow(x) == 0) {
      return(datatable(
        data.frame(Message = empty_msg, check.names = FALSE),
        rownames = FALSE,
        options = list(dom = '<"dt-table-scroll"t>', ordering = FALSE)
      ))
    }
    x <- clean_colnames(x)
    dom_opt <- if (nrow(x) > n) '<"dt-table-scroll"t>ip' else '<"dt-table-scroll"t>'
    z <- datatable(
      x,
      rownames = FALSE,
      class = "stripe hover compact",
      options = list(pageLength = n, scrollX = FALSE, autoWidth = FALSE, dom = dom_opt)
    )
    int_like <- c("Year", "Sample Size", "Days", "Flagged",
                  "Degrees of Freedom 1", "Degrees of Freedom 2",
                  "Residual Degrees of Freedom")
    num_cols <- names(x)[vapply(x, is.numeric, logical(1))]
    int_cols <- intersect(num_cols, int_like)
    dec_cols <- setdiff(num_cols, int_cols)
    
    if (length(int_cols)) z <- formatRound(z, int_cols, digits = 0)
    if (length(dec_cols)) z <- formatSignif(z, dec_cols, digits = 4)
    z
  }
  
  safe <- function(expr) {
    tryCatch(expr, error = function(e) {
      validate(need(FALSE, conditionMessage(e)))
    })
  }
  
  format_number <- function(x, digits = 3) {
    if (length(x) != 1L || is.na(x)) return("N/A")
    formatC(x, format = "f", digits = digits, big.mark = ",")
  }
  
  # --- TAB 1: DATA EXPLORER ---
  selected_daily <- reactive({
    req(input$explore_dates)
    d <- climate_df[climate_df$Date >= input$explore_dates[1] &
                      climate_df$Date <= input$explore_dates[2], ]
    validate(need(nrow(d) > 1, "Please select a date range with at least two days."))
    d
  })
  
  output$data_info <- renderText({
    d <- selected_daily()
    sprintf("Active window: %s to %s  |  %s daily records  |  Indicator: %s",
            min(d$Date), max(d$Date), format(nrow(d), big.mark = ","),
            label_for(input$explore_var))
  })
  
  output$explore_summary <- renderDT({
    d <- selected_daily()
    res <- do.call(rbind, lapply(climate_vars, function(v) {
      data.frame(Variable = label_for(v), N = nrow(d), Mean = mean(d[[v]]),
                 SD = sd(d[[v]]), Min = min(d[[v]]), Max = max(d[[v]]),
                 Lag1 = lag_one(d[[v]]))
    }))
    table_view(res, n = 5)
  })
  
  output$explore_ts <- renderPlotly({
    d <- selected_daily()
    d$Value <- d[[input$explore_var]]
    p <- ggplot(d, aes(Date, Value)) +
      geom_line(color = "#0072B2", linewidth = 0.35) +
      labs(x = "Date", y = label_for(input$explore_var)) +
      theme_app()
    as_plotly(p)
  })
  
  output$explore_box <- renderPlotly({
    d <- selected_daily()
    d$Value <- d[[input$explore_var]]
    d$MonthName <- factor(d$Month, levels = 1:12, labels = month.abb)
    p <- ggplot(d, aes(MonthName, Value)) +
      geom_boxplot(fill = "#56B4E9", color = "#0F2942", alpha = 0.78,
                   outlier.alpha = 0.25, outlier.size = 0.9) +
      labs(x = "Month", y = label_for(input$explore_var)) +
      theme_app()
    as_plotly(p, angle_x = -35)
  })
  
  output$explore_annual <- renderPlotly({
    d <- annual_means(selected_daily())
    validate(need(nrow(d) > 1, "Select at least two complete calendar years."))
    d$Value <- d[[input$explore_var]]
    p <- ggplot(d, aes(Year, Value)) +
      geom_line(color = "#0072B2", linewidth = 0.85) +
      geom_point(color = "#0F2942", size = 1.7) +
      labs(x = "Year", y = label_for(input$explore_var)) +
      theme_app()
    as_plotly(p)
  })
  
  # --- TAB 2: INFERENCE & ANOVA ---
  test <- reactive({
    req(input$test_var, input$test_method, input$test_conf)
    safe(test_means(
      climate_df, input$test_var, input$test_method,
      c(input$decade1, input$decade2), as.numeric(input$test_conf)
    ))
  })
  
  output$test_hyp <- renderUI({
    r <- test()
    div(
      class = "hyp-box",
      div(tags$span(class = "hyp-tag", "H0"), r$null),
      div(style = "margin-top:4px;",
          tags$span(class = "hyp-tag", style = "background:#1F9D8B;", "H1"),
          r$alternative)
    )
  })
  
  output$test_result <- renderDT(table_view(test()$summary, n = 3))
  
  output$test_interpret <- renderText({
    r <- test()
    alpha <- 1 - as.numeric(input$test_conf)
    dec <- if (r$p < alpha) "Reject" else "Fail to reject"
    msg <- if (r$p < alpha) {
      "Statistically significant evidence of a mean difference under model assumptions."
    } else {
      "Insufficient evidence of a mean difference (not proof of exact equality)."
    }
    sprintf("At alpha = %.2f: %s H0 (p = %s). %s", alpha, dec, format.pval(r$p, digits = 4), msg)
  })
  
  output$test_note <- renderText(test()$details)
  
  output$test_groups <- renderDT({
    g <- test()$groups
    res <- do.call(rbind, lapply(split(g, g$Group), function(x) {
      data.frame(Group = as.character(x$Group[1]), N = nrow(x),
                 Mean = mean(x$Value), SD = sd(x$Value))
    }))
    table_view(res, n = 8)
  })
  
  output$test_box <- renderPlotly({
    g <- test()$groups
    n_grp <- length(unique(g$Group))
    ang <- if (n_grp > 4) -30 else 0
    p <- ggplot(g, aes(Group, Value)) +
      geom_boxplot(fill = "#56B4E9", color = "#0F2942", alpha = 0.72, outlier.shape = NA) +
      geom_jitter(width = 0.14, height = 0, color = "#3B528B", alpha = 0.72, size = 1.6) +
      labs(x = "Group", y = label_for(input$test_var)) +
      theme_app()
    as_plotly(p, angle_x = ang)
  })
  
  qq_plot <- function(x) {
    q <- qqnorm(x, plot.it = FALSE)
    slope <- diff(quantile(x, c(0.25, 0.75))) / diff(qnorm(c(0.25, 0.75)))
    intercept <- quantile(x, 0.25) - qnorm(0.25) * slope
    ggplot(data.frame(Theoretical = q$x, Observed = q$y), aes(Theoretical, Observed)) +
      geom_point(color = "#0072B2", alpha = 0.85, size = 1.8) +
      geom_abline(intercept = intercept, slope = slope, linetype = 2,
                  color = "#D55E00", linewidth = 0.75) +
      labs(x = "Theoretical Normal Quantiles", y = "Observed Quantiles") +
      theme_app()
  }
  
  output$test_qq <- renderPlotly(as_plotly(qq_plot(test()$residuals)))
  
  output$test_resid <- renderPlotly({
    r <- test()
    p <- ggplot(data.frame(Index = seq_along(r$residuals), Residual = r$residuals),
                aes(Index, Residual)) +
      geom_hline(yintercept = 0, linetype = 2, color = "#D55E00") +
      geom_point(color = "#0072B2", size = 1.8, alpha = 0.85) +
      labs(x = "Observation Order", y = "Residual / Paired Difference") +
      theme_app()
    as_plotly(p)
  })
  
  output$test_tukey <- renderDT({
    r <- test()
    req(!is.null(r$posthoc))
    table_view(r$posthoc, n = 10)
  })
  
  # --- TAB 3: GLM & REGRESSION ---
  observeEvent(list(input$glm_response, input$glm_resolution), {
    req(input$glm_response, input$glm_resolution)
    season_opt <- if (input$glm_resolution == "Seasonal") c("Monsoon season" = "Season") else NULL
    available <- c("Centred year (Time)" = "Time",
                   var_choices[var_choices != input$glm_response],
                   season_opt)
    old <- isolate(input$glm_predictors)
    new <- intersect(old, unname(available))
    if (!length(new)) new <- "Time"
    updateCheckboxGroupInput(session, "glm_predictors", choices = available, selected = new)
  })
  
  model <- reactive({
    req(input$glm_response, input$glm_resolution, input$glm_family, input$glm_conf)
    validate(need(length(input$glm_predictors) > 0, "Please select at least one predictor variable."))
    safe(fit_climate_glm(
      climate_df, input$glm_response, input$glm_predictors,
      input$glm_resolution, input$glm_family, as.numeric(input$glm_conf)
    ))
  })
  
  output$glm_formula <- renderUI({
    r <- model()
    fam_label <- paste0(toupper(substr(r$family, 1, 1)), substr(r$family, 2, nchar(r$family)))
    nice_formula <- r$formula
    for (v in climate_vars) {
      nice_formula <- gsub(v, label_for(v), nice_formula, fixed = TRUE)
    }
    div(class = "formula-pill",
        paste0(nice_formula, "   |   Family: ", fam_label,
               " (", r$link, " link)   |   Unit: ", input$glm_resolution))
  })
  
  output$glm_stats <- renderDT(table_view(model()$stats, n = 2))
  output$glm_coeff <- renderDT(table_view(model()$coeff, n = 8))
  
  output$glm_interpret <- renderText({
    r <- model()
    if (r$link == "log") {
      return("Log-link interpretation: For each 1-unit predictor increase (or factor level vs baseline), 100 x [exp(beta) - 1]% gives the estimated percentage change in mean response, holding other predictors constant.")
    }
    "Identity-link interpretation: Each slope represents the estimated additive change in mean response per 1-unit predictor increase (or factor level vs baseline), holding other predictors constant. Time is centred in years."
  })
  
  output$glm_fit_plot <- renderPlotly({
    r <- model()
    p <- ggplot(r$data, aes(Observed, Fitted)) +
      geom_abline(slope = 1, intercept = 0, linetype = 2, color = "#D55E00", linewidth = 0.75) +
      geom_point(color = "#0072B2", size = 2, alpha = 0.85) +
      labs(x = paste("Observed", label_for(input$glm_response)), y = "Fitted Mean") +
      theme_app()
    as_plotly(p)
  })
  
  output$glm_resid <- renderPlotly({
    r <- model()
    p <- ggplot(r$data, aes(Fitted, Residual)) +
      geom_hline(yintercept = 0, linetype = 2, color = "#D55E00") +
      geom_point(color = "#0072B2", size = 2, alpha = 0.85) +
      labs(x = "Fitted Mean", y = "Deviance Residual") +
      theme_app()
    as_plotly(p)
  })
  
  output$glm_qq <- renderPlotly(as_plotly(qq_plot(model()$data$Residual)))
  
  output$glm_time <- renderPlotly({
    r <- model()
    a <- r$data
    a$Index <- seq_len(nrow(a))
    p <- ggplot(a, aes(Index, Residual)) +
      geom_hline(yintercept = 0, linetype = 2, color = "#D55E00") +
      geom_line(color = "#56B4E9", linewidth = 0.65) +
      geom_point(color = "#0072B2", size = 1.7) +
      labs(x = "Chronological Block Index", y = "Deviance Residual") +
      theme_app()
    as_plotly(p)
  })
  
  output$glm_cook <- renderPlotly({
    r <- model()
    a <- r$data
    a$Index <- seq_len(nrow(a))
    a$Period <- if ("Season" %in% names(a)) paste0(a$Year, " (", a$Season, ")") else as.character(a$Year)
    a$FlagLabel <- factor(
      ifelse(a$Influential, "Influential (> 4/n)", "Within Threshold"),
      levels = c("Within Threshold", "Influential (> 4/n)")
    )
    a$HoverText <- paste0(
      "Period: ", a$Period,
      "<br>Cook's D: ", signif(a$Cook, 4),
      "<br>Leverage: ", signif(a$Leverage, 4),
      "<br>Status: ", a$FlagLabel
    )
    p <- ggplot(a, aes(x = Index, y = Cook, color = FlagLabel, text = HoverText)) +
      geom_segment(aes(xend = Index, y = 0, yend = Cook), linewidth = 0.75) +
      geom_point(size = 2) +
      geom_hline(yintercept = r$threshold, linetype = 2, color = "#D55E00", linewidth = 0.7) +
      scale_color_manual(values = c("Within Threshold" = "#3B528B",
                                    "Influential (> 4/n)" = "#D55E00")) +
      labs(x = "Chronological Block Index", y = "Cook's Distance", color = NULL) +
      theme_app()
    as_plotly(p, tooltip = "text", has_legend = TRUE)
  })
  
  output$glm_influence <- renderDT({
    a <- model()$data
    keep_cols <- intersect(c("Year", "Season", "Observed", "Fitted", "Residual", "Cook", "Leverage"), names(a))
    a <- a[a$Influential, keep_cols, drop = FALSE]
    if (nrow(a) > 0) a <- a[order(-a$Cook), , drop = FALSE]
    table_view(a, n = 6, empty_msg = "No observations exceed the 4/n Cook's distance threshold.")
  })
  
  output$download_glm <- downloadHandler(
    filename = function() "GA2_GLM_coefficients.csv",
    content = function(file) write.csv(model()$coeff, file, row.names = FALSE)
  )
  
  # --- TAB 4: ANOMALY DETECTION ---
  anomalies <- reactive({
    req(input$out_var, input$out_method, input$out_reference)
    safe(detect_anomalies(
      climate_df, input$out_var, input$out_method, input$out_reference,
      input$z_cut, input$iqr_cut, as.numeric(input$md_prob)
    ))
  })
  
  out_title <- reactive(switch(
    input$out_method,
    z   = "Univariate Z-score",
    iqr = "IQR Fence Distance",
    md  = "Squared Mahalanobis Distance (3 Variables)"
  ))
  
  output$out_summary <- renderText({
    a <- anomalies()
    sprintf("%s  |  %s baseline  |  %s of %s daily observations flagged (%.2f%%).",
            out_title(), input$out_reference,
            format(sum(a$Flag), big.mark = ","),
            format(nrow(a), big.mark = ","),
            100 * mean(a$Flag))
  })
  
  output$out_timeline <- renderPlotly({
    a <- anomalies()
    a$Value <- a[[input$out_var]]
    has_flags <- any(a$Flag)
    p <- ggplot(a, aes(Date, Value)) +
      geom_line(color = "#94A3B8", linewidth = 0.25) +
      labs(x = "Date", y = label_for(input$out_var), color = NULL) +
      theme_app()
    if (input$out_method != "md") {
      p <- p +
        geom_line(aes(y = Lower), linetype = 2, color = "#64748B", linewidth = 0.3) +
        geom_line(aes(y = Upper), linetype = 2, color = "#64748B", linewidth = 0.3)
    }
    if (has_flags) {
      p <- p +
        geom_point(data = a[a$Flag, , drop = FALSE], aes(color = Status), size = 1.5, alpha = 0.88) +
        scale_color_manual(values = cb_palette)
    }
    as_plotly(p, has_legend = has_flags)
  })
  
  output$out_box <- renderPlotly({
    a <- anomalies()
    a$Value <- a[[input$out_var]]
    a$MonthName <- factor(a$Month, levels = 1:12, labels = month.abb)
    has_flags <- any(a$Flag)
    p <- ggplot(a, aes(MonthName, Value)) +
      geom_boxplot(outlier.shape = NA, fill = "#B9DADC", color = "#0F2942") +
      labs(x = "Month", y = label_for(input$out_var), color = NULL) +
      theme_app()
    if (has_flags) {
      p <- p +
        geom_point(data = a[a$Flag, , drop = FALSE], aes(color = Status),
                   alpha = 0.68, size = 1.3) +
        scale_color_manual(values = cb_palette)
    }
    as_plotly(p, has_legend = has_flags, angle_x = -35)
  })
  
  scatter_data <- reactive({
    req(input$out_y)
    a <- anomalies()
    a$X <- a[[input$out_var]]
    a$Y <- a[[input$out_y]]
    a
  })
  
  output$out_scatter <- renderPlot({
    a <- scatter_data()
    validate(need(input$out_var != input$out_y,
                  "Please choose different variables for X-axis and Y-axis."))
    p <- ggplot(a, aes(X, Y, color = Status)) +
      geom_point(alpha = 0.25, size = 0.85) +
      scale_color_manual(values = cb_palette) +
      labs(x = label_for(input$out_var), y = label_for(input$out_y), color = NULL) +
      theme_app(base_size = 12) +
      theme(legend.position = "top")
    if (any(a$Flag)) {
      p <- p + geom_point(data = a[a$Flag, , drop = FALSE], alpha = 0.88, size = 1.5)
    }
    p
  })
  
  brushed <- reactive({
    req(input$out_brush)
    brushedPoints(scatter_data(), input$out_brush, xvar = "X", yvar = "Y")
  })
  
  output$brush_info <- renderText({
    if (is.null(input$out_brush)) {
      return("Drag a rectangle over the scatterplot above to inspect specific daily observations.")
    }
    sprintf("%s daily observations selected.", format(nrow(brushed()), big.mark = ","))
  })
  
  flag_table <- function(a) {
    a[, c("Date", climate_vars, "Score", "Lower", "Upper", "Flag"), drop = FALSE]
  }
  
  output$brushed_table_ui <- renderUI({
    if (is.null(input$out_brush)) {
      return(div(
        class = "empty-brush-box",
        icon("hand-pointer"),
        span("No observations selected yet - click and drag a rectangle over the scatterplot above to view matching daily records here.")
      ))
    }
    DTOutput("brushed_table")
  })
  
  output$brushed_table <- renderDT({
    req(input$out_brush)
    table_view(flag_table(brushed()), n = 6,
               empty_msg = "No observations inside the selected area. Try dragging over plotted points.")
  })
  
  flagged <- reactive({
    a <- anomalies()
    b <- a[a$Flag, , drop = FALSE]
    if (nrow(b) > 0) b <- b[order(-abs(b$Score)), , drop = FALSE]
    flag_table(b)
  })
  
  output$out_table <- renderDT(
    table_view(flagged(), n = 10, empty_msg = "No anomalies flagged under current threshold.")
  )
  
  output$enso_context <- renderDT({
    a <- anomalies()
    windows <- list(
      "1982-1983 Super El Nino" = a$Year %in% 1982:1983,
      "1997-1998 Super El Nino" = a$Year %in% 1997:1998,
      "All Other Years"         = !a$Year %in% c(1982:1983, 1997:1998)
    )
    res <- do.call(rbind, lapply(names(windows), function(nm) {
      idx <- windows[[nm]]
      data.frame(Window = nm, Days = sum(idx),
                 Flagged = sum(a$Flag[idx]), Percent = 100 * mean(a$Flag[idx]))
    }))
    table_view(res, n = 5)
  })
  
  output$download_outliers <- downloadHandler(
    filename = function() "GA2_flagged_dates.csv",
    content = function(file) write.csv(flagged(), file, row.names = FALSE)
  )
  
  # --- KPI OUTPUTS ---
  output$kpi_n <- renderText(format(nrow(selected_daily()), big.mark = ","))
  output$kpi_mean <- renderText({
    req(input$explore_var)
    format_number(mean(selected_daily()[[input$explore_var]]))
  })
  output$kpi_sd <- renderText({
    req(input$explore_var)
    format_number(sd(selected_daily()[[input$explore_var]]))
  })
  output$kpi_lag <- renderText({
    req(input$explore_var)
    format_number(lag_one(selected_daily()[[input$explore_var]]))
  })
  output$kpi_test_stat <- renderText(format_number(test()$summary$Statistic))
  output$kpi_p <- renderText(format.pval(test()$p, digits = 4))
  output$kpi_decision <- renderText({
    if (test()$p < 1 - as.numeric(input$test_conf)) "Reject H0" else "Fail to Reject H0"
  })
  output$kpi_family <- renderText({
    fam <- model()$family
    paste0(toupper(substr(fam, 1, 1)), substr(fam, 2, nchar(fam)))
  })
  output$kpi_glm_n <- renderText(format(model()$stats$N, big.mark = ","))
  output$kpi_aic <- renderText(format_number(model()$stats$AIC, 2))
  output$kpi_glm_lag <- renderText(format_number(model()$stats$Residual_lag1))
  output$kpi_out_n <- renderText(format(nrow(anomalies()), big.mark = ","))
  output$kpi_flags <- renderText(format(sum(anomalies()$Flag), big.mark = ","))
  output$kpi_flag_pct <- renderText(sprintf("%.2f%%", 100 * mean(anomalies()$Flag)))
}

shinyApp(ui = ui, server = server)