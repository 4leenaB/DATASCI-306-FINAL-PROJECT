# ==============================================================================
# FINAL PROJECT STARTER SHINY APP (3-TAB TEMPLATE - app.R)
# ==============================================================================
# How to run this app:
#   0. Prerequisites: Make sure R (>= 4.1.0, recommended 4.4.x or 4.5.x) and
#      RStudio Desktop are installed on your computer first, along with the
#      required packages (run once inside the R Console):
#        install.packages(c("shiny", "shinydashboard", "tidyverse", "scales", "broom"))
#   1. Download the BLS CSVs into `data/` (run once in Terminal):
#        Rscript fetch_bls_data.R
#   2. Do NOT rename this file - leave it named `app.R` right next to the `data/`
#      folder so RStudio's green "Run App" button and `shiny::runApp()` find it.
#   3. Launch the app using either method:
#      (a) RStudio (easiest): Open `app.R` and click the green "Run App" button
#          at the top-right of the script editor.
#      (b) R Console (the `>` prompt - NOT bash/Terminal!):
#          - In RStudio: click the "Console" tab (bottom-left pane with the `>`
#            prompt), set your working directory (Session -> Set Working
#            Directory -> To Source File Location), then type:
#              shiny::runApp()
#          - From a system Terminal (macOS / Linux / Windows): first `cd` into
#            your project folder, type `R` and press Enter to open the
#            interactive R Console (`>`), then type:
#              shiny::runApp()
#            (Type `q()` to exit the R Console when finished. Do NOT type
#            `shiny::runApp()` directly into bash/Terminal.)
#      To stop the app, click the red Stop icon in RStudio (or press Ctrl+C).
#   4. Fill in your R code at each clearly marked `# TODO (STEP 1..7)` section.
#
# All responsive CSS (side-by-side KPI cards, smooth right-pane scrolling,
# mobile/narrow sidebar overlay, and auto-resizing plots) is ALREADY built in -
# you do NOT need to write any CSS! (You are welcome to customize the styling
# or design a different dashboard layout if you like, but it is not required.)
# ==============================================================================

library(shiny)
library(shinydashboard)
library(tidyverse)
library(lubridate)
library(scales)
library(broom)

# Shared colorblind-safe ggplot2 theme (feel free to customize)
theme_bls <- function(base_size = 12) {
  theme_minimal(base_size = base_size) +
    theme(
      plot.title       = element_text(face = "bold", size = base_size + 1.5, margin = margin(b = 4)),
      plot.subtitle    = element_text(color = "#4a5568", size = base_size - 0.8, margin = margin(b = 8)),
      plot.caption     = element_text(color = "#718096", size = base_size - 2.5, hjust = 0, margin = margin(t = 8)),
      panel.grid.minor = element_blank(),
      strip.text       = element_text(face = "bold", size = base_size - 0.8),
      legend.position  = "top",
      plot.margin      = margin(10, 18, 10, 10)
    )
}

# Helper placeholder plot so the starter app runs cleanly before you add charts
placeholder_plot <- function(msg) {
  ggplot() +
    annotate("text", x = 0.5, y = 0.5, label = msg, size = 4.5, color = "#718096", fontface = "italic") +
    theme_void()
}

# Ready-to-use lookup table: 2-digit State FIPS -> postal abbreviation & U.S. Census Region
# Use with QCEW via: mutate(state_fips = str_sub(area_fips, 1, 2)) |> left_join(state_lookup, by = "state_fips")
state_lookup <- tibble(
  state_fips = c(
    "01","02","04","05","06","08","09","10","11","12","13","15","16","17","18",
    "19","20","21","22","23","24","25","26","27","28","29","30","31","32","33",
    "34","35","36","37","38","39","40","41","42","44","45","46","47","48","49",
    "50","51","53","54","55","56"
  ),
  state_abbr = c(
    "AL","AK","AZ","AR","CA","CO","CT","DE","DC","FL","GA","HI","ID","IL","IN",
    "IA","KS","KY","LA","ME","MD","MA","MI","MN","MS","MO","MT","NE","NV","NH",
    "NJ","NM","NY","NC","ND","OH","OK","OR","PA","RI","SC","SD","TN","TX","UT",
    "VT","VA","WA","WV","WI","WY"
  ),
  region = c(
    "South","West","West","South","West","West","Northeast","South","South","South","South","West","West","Midwest","Midwest",
    "Midwest","Midwest","South","South","Northeast","South","Northeast","Midwest","Midwest","South","Midwest","West","Midwest","West","Northeast",
    "Northeast","West","Northeast","South","Midwest","Midwest","South","West","Northeast","Northeast","South","Midwest","South","South","West",
    "Northeast","South","West","South","Midwest","West"
  )
)

# ==============================================================================
# TODO (STEP 1): LOAD & CLEAN YOUR BLS DATASETS (AT THE TOP OF app.R)
# ==============================================================================
# Put your data-loading, auditing, cleaning, and feature-engineering R code
# right here in the TOP section of app.R (above `ui <-` and `server <-`).
# No separate .Rmd or extra script is needed! Code up here runs ONCE when the
# app starts, and every object you create is automatically available inside
# `server()` below.
#
# Choose at least 2 BLS datasets from `data/` that match your Task 1 lens.
# IMPORTANT: Never call install.packages() or live BLS APIs inside app.R!
#
# 1a. Uncomment and load the CSVs you plan to use from `data/`:
# --- YOUR CODE HERE (STEP 1a: Load CSVs from data/) --------------------------
# qcew_raw <- read_csv(
#   "data/bls_qcew_county.csv",
#   col_types = cols(area_fips = col_character(), industry_code = col_character(), .default = col_guess()),
#   show_col_types = FALSE
# )
# ts_raw   <- read_csv("data/bls_timeseries.csv", show_col_types = FALSE)

# LOADED OUR NATIONAL DATA SET - ALEENA
oews_nat <- read_csv(
  "data/bls_oews_national.csv",
  col_types = cols(area = col_character(), occ_code = col_character(), .default = col_guess()),
  show_col_types = FALSE
)

# LOADED OUR METROPOLITAN DATA SET - ALEENA
oews_msa <- read_csv(
  "data/bls_oews_msa.csv",
  col_types = cols(area = col_character(), occ_code = col_character(), .default = col_guess()),
  show_col_types = FALSE
)


# --- END STEP 1a -------------------------------------------------------------

# 1b. TODO (Task 2): Write your data audit, cleaning, and feature-engineering code here!
#   - Audit missing values (e.g., 2025-10-01 time-series gaps, OEWS hourly/top-coded NAs)
#   - Filter non-county rows ending in 000/999 and territories (> "56") in QCEW
#   - Filter to ONE o_group level in OEWS (e.g., "detailed" or "major") because OEWS
#     stacks nested summary levels (total/major/minor/broad/detailed) in one table,
#     so summing without filtering o_group double-counts the same workers up to 5x!
#   - Guard against zero/non-positive values and apply employment floors where needed
#   - Engineer derived features for your chosen focus area (e.g., Real_Wage,
#     quits_to_layoffs, workers_per_estab, spread_ratio, pay_skew, Metro Pay Premium)
# --- YOUR CODE HERE (STEP 1b: Clean, Audit & Engineer Features) --------------

#SUMMARY STATISTICS/DATA AUDIT - ALEENA

glimpse(oews_nat)
glimpse(oews_msa)

count(oews_nat, o_group)
count(oews_msa, o_group)

# Checked whether either dataset includes a year column - ALEENA
names(oews_nat)
names(oews_msa)

# Found missing values by column - ALEENA
oews_nat %>%
  summarise(across(everything(), ~ sum(is.na(.x))))

oews_msa %>%
  summarise(across(everything(), ~ sum(is.na(.x))))

# Missingness - ALEENA
audit_fields <- c(
  "a_mean",
  "a_median",
  "a_pct10",
  "a_pct90",
  "tot_emp",
  "loc_quotient"
)

oews_nat %>%
  filter(o_group == "detailed") %>%
  summarise(
    across(all_of(audit_fields), ~ sum(is.na(.x)))
  )

oews_msa %>%
  filter(o_group == "detailed") %>%
  summarise(
    across(all_of(audit_fields), ~ sum(is.na(.x)))
  )

# DATA CLEANING - ALEENA

# Keeping only individual occupations and clean display labels - ALEENA
national_clean <- oews_nat %>%
  filter(o_group == "detailed") %>%
  mutate(
    area = as.character(area),
    occ_title = str_squish(occ_title)
  )

metro_clean <- oews_msa %>%
  filter(o_group == "detailed") %>%
  mutate(
    area = as.character(area),
    occ_title = str_squish(occ_title),
    area_title = str_squish(area_title)
  )

# Checking how many detailed rows remain - ALEENA
nrow(national_clean)
nrow(metro_clean)

# FEATURE ENGINEERING - ALEENA
national_clean <- national_clean %>%
  mutate(
    # Only calculate gaps when both percentiles are usable.
    valid_percentiles =
      !is.na(a_pct10) &
      !is.na(a_pct90) &
      a_pct10 > 0 &
      a_pct90 >= a_pct10,
    
    dollar_gap = if_else(
      valid_percentiles,
      a_pct90 - a_pct10,
      NA_real_
    ),
    
    spread_ratio = if_else(
      valid_percentiles,
      a_pct90 / na_if(a_pct10, 0),
      NA_real_
    ),
    
    pay_skew = if_else(
      !is.na(a_mean) & !is.na(a_median) & a_median > 0,
      (a_mean - a_median) / na_if(a_median, 0),
      NA_real_
    )
  )

# CHECK JOIN KEYS - ALEENA
national_duplicates <- national_clean %>%
  count(occ_code) %>%
  filter(n > 1)

metro_duplicates <- metro_clean %>%
  count(area, occ_code) %>%
  filter(n > 1)

# Stop if duplicate keys need investigation.
stopifnot(nrow(national_duplicates) == 0)
stopifnot(nrow(metro_duplicates) == 0)

# NATIONAL BENCHMARK - ALEENA
national_benchmark <- national_clean %>%
  transmute(
    occ_code,
    national_match = TRUE,
    a_median_nat = a_median
  )

# JOIN DATASETS - ALEENA
metro_joined <- metro_clean %>%
  rename(a_median_msa = a_median) %>%
  left_join(national_benchmark, by = "occ_code") %>%
  mutate(
    national_match = replace_na(national_match, FALSE),
    
    metro_pay_premium = if_else(
      !is.na(a_median_msa) & a_median_msa > 0 &
        !is.na(a_median_nat) & a_median_nat > 0,
      100 * (a_median_msa - a_median_nat) /
        na_if(a_median_nat, 0),
      NA_real_
    ),
    
    # Flag eligible rows without dropping them from shared data.
    regression_eligible =
      !is.na(metro_pay_premium) &
      !is.na(loc_quotient) &
      loc_quotient > 0 &
      !is.na(tot_emp) &
      tot_emp >= 500
  )

# Confirm that the join did not multiply rows.
stopifnot(nrow(metro_joined) == nrow(metro_clean))

metro_joined %>%
  select(
    area_title,
    occ_title,
    a_median_msa,
    a_median_nat,
    metro_pay_premium,
    loc_quotient,
    regression_eligible
  ) %>%
  head(10)

# DATA AUDIT TABLE - ALEENA
audit_table <- tibble(
  check = c(
    "National summary rows excluded",
    "Metro summary rows excluded",
    "National detailed rows missing annual median",
    "National detailed rows missing either wage percentile",
    "Metro detailed rows missing annual median",
    "Metro detailed rows missing employment",
    "Metro detailed rows missing location quotient",
    "National duplicate occupation keys",
    "Metro duplicate area-occupation keys",
    "Metro rows without a national occupation match",
    "Valid metro-national wage comparisons",
    "Rows eligible for baseline regression"
  ),
  
  count = c(
    nrow(oews_nat) - nrow(national_clean),
    nrow(oews_msa) - nrow(metro_clean),
    sum(is.na(national_clean$a_median)),
    sum(
      is.na(national_clean$a_pct10) |
        is.na(national_clean$a_pct90)
    ),
    sum(is.na(metro_clean$a_median)),
    sum(is.na(metro_clean$tot_emp)),
    sum(is.na(metro_clean$loc_quotient)),
    nrow(national_duplicates),
    nrow(metro_duplicates),
    sum(!metro_joined$national_match),
    sum(!is.na(metro_joined$metro_pay_premium)),
    sum(metro_joined$regression_eligible)
  ),
  
  decision = c(
    "Keep detailed occupations to avoid double-counting.",
    "Keep detailed occupations to avoid double-counting.",
    "Retain rows; exclude from median rankings.",
    "Retain rows; exclude from percentile-gap analysis.",
    "Retain rows; wage premium is unavailable.",
    "Retain rows; exclude from employment-cutoff regression.",
    "Retain rows; exclude from concentration regression.",
    "Require unique national occupation keys before joining.",
    "Require unique metro-occupation keys.",
    "Retain metro rows; national comparison is unavailable.",
    "Require positive, non-missing metro and national medians.",
    "Require valid premium, positive concentration, and employment >= 500."
  )
)

# FEATURE ENGINEERING TABLE - ALEENA
feature_table <- tribble(
  ~variable, ~formula, ~interpretation,
  
  "valid_percentiles",
  "Both percentiles present; a_pct10 > 0; a_pct90 >= a_pct10",
  "Identifies usable wage-percentile pairs.",
  
  "dollar_gap",
  "a_pct90 - a_pct10",
  "Annual dollar difference between the 90th and 10th percentiles.",
  
  "spread_ratio",
  "a_pct90 / a_pct10",
  "How many times the 90th-percentile wage exceeds the 10th-percentile wage.",
  
  "pay_skew",
  "(a_mean - a_median) / a_median",
  "Difference between mean and median wages relative to the median.",
  
  "metro_pay_premium",
  "100 × (a_median_msa - a_median_nat) / a_median_nat",
  "Percentage above or below the national median for the same occupation.",
  
  "regression_eligible",
  "Valid premium; loc_quotient > 0; tot_emp >= 500",
  "Flags the baseline regression sample without removing other rows."
)

# OVERVIEW KPI VALUES - ALEENA
kpi_occupations <- n_distinct(national_clean$occ_code)

kpi_metros <- n_distinct(metro_clean$area)

kpi_comparisons <- sum(
  !is.na(metro_joined$metro_pay_premium)
)

# --- END STEP 1b -------------------------------------------------------------
# Geographic pay analysis - Sean
geo_data <- metro_joined |>
  rename(
    a_median = a_median_msa,
    national_median = a_median_nat,
    pay_premium = metro_pay_premium
  ) |>
  left_join(
    national_clean |>
      select(occ_code, national_mean = a_mean),
    by = 'occ_code'
  )

# TODO: Replace with real dropdown choices from your cleaned dataset (e.g., sort(unique(qcew_clean$industry_clean)))
filter_choices <- national_clean %>%
  arrange(occ_title) %>%
  select(occ_title, occ_code) %>%
  deframe()

# ==============================================================================
# TODO (STEP 2): RUN YOUR STATISTICAL HYPOTHESIS TEST (Task 5A)
# ==============================================================================
# Run your Module 18 statistical hypothesis test here (t.test, aov, chisq.test,
# or cor.test). Note: Linear regression model building (lm()) goes LAST in
# STEP 7 at the bottom of server(), after your EDA charts!
#
# Pattern:
#   my_test <- aov(your_outcome ~ your_group, data = your_clean_df)  # or t.test / chisq.test / cor.test
#   my_test_summary <- broom::tidy(my_test)
# --- YOUR CODE HERE (STEP 2: Statistical Hypothesis Test) --------------------

rq4_jobs <- c("Software Developers", "Registered Nurses",
              "Accountants and Auditors", "Mechanical Engineers",
              "Marketing Managers")
#selecting the occupations depicted in Chart 3

rq4_data <- geo_data |>
  filter(regression_eligible, occ_title %in% rq4_jobs)
#filter for eligible rows and job names that's one of our selected 5 occupations

rq4_tests <- rq4_data |>
  group_by(occ_title) |>
  group_modify(~ tidy(cor.test(log2(.x$loc_quotient), .x$pay_premium)) |>
                 mutate(n = nrow(.x))) |>
  ungroup()
#finding the correlation between metropolitan employment concentration and wage premium, for each job separately
#to reduce the skewness we observe in loc_quotient, we take log2 of each value

# --- END STEP 2 --------------------------------------------------------------


# ==============================================================================
# 3. USER INTERFACE (UI) - 3-TAB LAYOUT WITH ALL CSS PRE-BUILT
# ==============================================================================
ui <- dashboardPage(
  skin = "blue",
  
  dashboardHeader(title = "BLS Final Project", titleWidth = 260),
  
  dashboardSidebar(
    width = 260,
    div(class = "sidebar-section-label", "Navigation"),
    sidebarMenu(
      id = "tabs",
      menuItem("Overview & Data Audit",  tabName = "overview", icon = icon("info-circle")),
      menuItem("Data Story & Charts",    tabName = "charts",   icon = icon("chart-bar")),
      menuItem("Test, lm() & Predictor", tabName = "model",    icon = icon("calculator"))
    ),
    
    # --- Geographic Analysis Filters for Tab 2 - Sean ---
    conditionalPanel(
      condition = "input.tabs == 'charts'",
      div(
        class = "sidebar-filter-card",
        div(class = 'sidebar-filter-card',
            div(
              class = 'sidebar-card-title',
              icon('sliders-h'),
              ' Geographic Analysis Filters'
            ),
            selectInput(
              'geo_jobs',
              'Select occupations:',
              choices = sort(unique(geo_data$occ_title)),
              selected = c(
                'Software Developers',
                'Registered Nurses',
                'Accountants and Auditors',
                'Mechanical Engineers',
                'Marketing Managers'
              ),
              multiple = TRUE
            ),
            selectInput(
              'geo_metros',
              'Select metropolitan areas:',
              choices = sort(unique(geo_data$area_title)),
              selected = c(
                'Ann Arbor, MI',
                'Atlanta-Sandy Springs-Roswell, GA',
                'Chicago-Naperville-Elgin, IL-IN',
                'Detroit-Warren-Dearborn, MI',
                'Los Angeles-Long Beach-Anaheim, CA',
                'New York-Newark-Jersey City, NY-NJ',
                'San Francisco-Oakland-Fremont, CA',
                'Seattle-Tacoma-Bellevue, WA'
              ),
              multiple = TRUE
            ),
            p(
              'Occupation selections control the KPI cards, boxplot, weighted wage comparison, and heatmap. Metropolitan area selections control the heatmap.',
              style = 'font-size: 12px; color: #475569;'
            )
        )
      )
    ),
    
    # --- Sidebar Note for Tab 3 (Model) ---
    conditionalPanel(
      condition = "input.tabs == 'model'",
      div(
        class = "sidebar-filter-card",
        div(class = "sidebar-card-title", icon("chart-line"), " Task 5 Model Summary"),
        p("After exploring the EDA charts, inspect your hypothesis test, fit lm() in STEP 7, review diagnostics, and test live predictions on this tab.",
          style = "font-size: 12px; color: #475569; margin-bottom: 0;")
      )
    ),
    
    div(
      class = "sidebar-footer-note",
      "Source: U.S. Bureau of Labor Statistics (BLS)."
    )
  ),
  
  dashboardBody(
    # --------------------------------------------------------------------------
    # PRE-BUILT RESPONSIVE CSS & JS (OPTIONAL TO EDIT)
    # You are welcome to customize or build a different dashboard layout,
    # but it is not required. Fixes: (1) Side-by-side equal-height KPI cards,
    # (2) Smooth scrolling when sidebar opens, (3) Overlay sidebar on narrow
    # screens so plots never clip, and (4) Auto-resize plots on sidebar toggle.
    # --------------------------------------------------------------------------
    tags$head(
      tags$style(HTML("
        /* Modern clean header & light pill-based sidebar navigation */
        .skin-blue .main-header .logo {
          background-color: #1e3a5f;
          font-weight: 700;
          letter-spacing: -0.01em;
          border-right: 1px solid rgba(255, 255, 255, 0.08);
        }
        .skin-blue .main-header .logo:hover { background-color: #172e4d; }
        .skin-blue .main-header .navbar {
          background-color: #1e3a5f;
          box-shadow: 0 1px 4px rgba(15, 23, 42, 0.12);
        }
        .skin-blue .main-header .navbar .sidebar-toggle:hover { background-color: #172e4d; }

        .skin-blue .main-sidebar,
        .skin-blue .left-side {
          background-color: #ffffff !important;
          border-right: 1px solid #e2e8f0;
          color: #334155;
        }
        .sidebar-section-label {
          padding: 16px 18px 6px 18px;
          font-size: 11px;
          font-weight: 700;
          letter-spacing: 0.08em;
          text-transform: uppercase;
          color: #94a3b8;
        }
        .skin-blue .sidebar-menu { padding: 0 10px; }
        .skin-blue .sidebar-menu > li { margin-bottom: 4px; }
        .skin-blue .sidebar-menu > li > a {
          color: #334155;
          font-size: 13.5px;
          font-weight: 500;
          border-left: none !important;
          border-radius: 8px;
          padding: 10px 12px;
          transition: background-color 0.15s ease, color 0.15s ease;
        }
        .skin-blue .sidebar-menu > li > a .fa,
        .skin-blue .sidebar-menu > li > a .fas,
        .skin-blue .sidebar-menu > li > a .far {
          width: 20px;
          color: #64748b;
          margin-right: 6px;
        }
        .skin-blue .sidebar-menu > li:hover > a {
          background-color: #f1f5f9 !important;
          color: #0f172a !important;
        }
        .skin-blue .sidebar-menu > li.active > a {
          background-color: #eff6ff !important;
          color: #1d4ed8 !important;
          font-weight: 600;
          box-shadow: inset 3px 0 0 #2563eb;
        }
        .skin-blue .sidebar-menu > li.active > a .fa,
        .skin-blue .sidebar-menu > li.active > a .fas,
        .skin-blue .sidebar-menu > li.active > a .far {
          color: #2563eb;
        }
        .sidebar-filter-card {
          background-color: #f8fafc;
          border: 1px solid #e2e8f0;
          border-radius: 10px;
          margin: 14px 12px 10px 12px;
          padding: 12px 12px 6px 12px;
          color: #1e293b;
        }
        .sidebar-card-title {
          font-size: 11.5px;
          font-weight: 700;
          text-transform: uppercase;
          letter-spacing: 0.06em;
          color: #475569;
          margin-bottom: 10px;
          padding-bottom: 6px;
          border-bottom: 1px solid #e2e8f0;
        }
        .sidebar-filter-card .shiny-input-container {
          padding: 0 !important;
          margin-bottom: 12px !important;
          width: 100% !important;
        }
        .sidebar-filter-card label,
        .sidebar-filter-card .control-label {
          color: #334155 !important;
          font-size: 12.5px;
          font-weight: 600;
        }
        .sidebar-filter-card .radio label,
        .sidebar-filter-card .checkbox label {
          font-weight: 400;
          color: #334155 !important;
        }
        .sidebar-footer-note {
          margin: 14px 14px 20px 14px;
          padding-top: 12px;
          border-top: 1px solid #e2e8f0;
          font-size: 11.5px;
          line-height: 1.45;
          color: #64748b;
        }

        .kpi-row {
          display: flex;
          flex-wrap: nowrap;
          gap: 14px;
          margin: 0 0 18px 0;
          align-items: stretch;
        }
        .kpi-row > div {
          flex: 1 1 0;
          min-width: 0;
          width: auto !important;
          float: none !important;
          padding: 0 !important;
          display: flex;
        }
        .kpi-row .shiny-html-output > div {
          width: 100% !important;
          float: none !important;
          padding: 0 !important;
        }
        .kpi-row .small-box {
          width: 100%;
          margin-bottom: 0 !important;
          display: flex;
          flex-direction: column;
          justify-content: space-between;
        }
        .kpi-row .small-box .inner { padding: 12px 14px; }
        .kpi-row .small-box h3 {
          font-size: clamp(18px, 2vw, 28px);
          margin: 0 0 6px 0;
          white-space: nowrap;
          overflow: hidden;
          text-overflow: ellipsis;
        }
        .kpi-row .small-box p { font-size: 13px; margin: 0; line-height: 1.3; }
        @media (max-width: 680px) {
          .kpi-row { flex-wrap: wrap; }
          .kpi-row > div { flex: 1 1 46%; }
        }

        html, body {
          height: auto !important;
          min-height: 100%;
          overflow-y: auto !important;
          overflow-x: hidden;
        }
        .wrapper {
          height: auto !important;
          min-height: 100vh;
          overflow: visible !important;
        }
        .main-header { position: fixed; top: 0; left: 0; right: 0; z-index: 1050; }
        .main-sidebar {
          position: fixed !important;
          top: 0; bottom: 0;
          overflow-y: auto !important;
          z-index: 1040;
        }
        .content-wrapper, .right-side {
          padding-top: 50px;
          min-height: 100vh !important;
          height: auto !important;
          overflow-x: auto !important;
          overflow-y: visible !important;
          box-sizing: border-box;
        }
        @media (min-width: 768px) {
          .content-wrapper, .right-side { margin-left: 260px; }
          .sidebar-collapse .content-wrapper,
          .sidebar-collapse .right-side { margin-left: 0 !important; }
        }
        @media (max-width: 767px) {
          body.sidebar-open { overflow-y: auto !important; }
          .sidebar-open .content-wrapper,
          .sidebar-open .right-side {
            -webkit-transform: none !important;
            transform: none !important;
            margin-left: 0 !important;
          }
          .sidebar-open .main-sidebar { box-shadow: 4px 0 18px rgba(0, 0, 0, 0.35); }
          .content-wrapper, .right-side { padding-top: 100px; }
        }

        .box-body {
          overflow-x: auto;
          -webkit-overflow-scrolling: touch;
        }
        .shiny-plot-output {
          width: 100% !important;
          max-width: 100% !important;
          overflow-x: auto !important;
          -webkit-overflow-scrolling: touch;
        }
        .shiny-plot-output img {
          min-width: 480px;
          width: 100%;
          height: auto !important;
          display: block;
        }
      ")),
      tags$script(HTML("
        $(document).on('click', '.sidebar-toggle', function() {
          setTimeout(function() { $(window).trigger('resize'); }, 350);
        });
      "))
    ),
    
    tabItems(
      # =======================================================================
      # TAB 1: OVERVIEW & DATA AUDIT (Task 1 & Task 2)
      # TODO (STEP 3): Replace the title, lens, and research questions below
      # =======================================================================
      tabItem(
        tabName = "overview",
        fluidRow(
          box(
            width = 12, status = "primary",
            h3("Occupational Wages Across the United States",style = "margin-top: 0; font-weight: 600;"),
            p("Our focus is Career Earnings & Pay Gaps. We use national and metropolitan Occupational Employment and Wage Statistics (OEWS) datasets from the U.S. Bureau of Labor Statistics to compare annual wages, wage distributions, and local job concentration.",
              style = "color: #4a5568;"),
            tags$ol(
              tags$li(
                "Which detailed occupations have the highest and lowest
     reported annual median wages nationally?"
              ),
              tags$li(
                "How does median pay for the same occupation vary across
     metropolitan areas compared with the national median?"
              ),
              tags$li(
                "Which occupations have the largest wage gaps between
     the 10th and 90th percentiles?"
              ),
              tags$li(
                "Within occupations, is greater metropolitan employment
     concentration associated with a higher wage premium?"
              )
            )
          )
        ),
        
        # Side-by-side KPI cards (always use width = NULL inside .kpi-row)
        div(
          class = "kpi-row",
          valueBoxOutput("kpi_overview_1", width = NULL),
          valueBoxOutput("kpi_overview_2", width = NULL),
          valueBoxOutput("kpi_overview_3", width = NULL)
        ),
        
        fluidRow(
          box(
            title = "Data Cleaning & Audit Summary (Task 2)",
            status = "warning", solidHeader = TRUE, width = 6,
            p("We preserve area and occupation identifiers as text and keep only detailed occupations to avoid double-counting. Annual wage columns support comparisons across occupations with different work schedules. Missing wages remain NA rather than being replaced with zero. Suppression and top-coding can limit wage comparisons; the cleaned NA values alone do not identify their cause. Duplicate keys are checked before joining. Regression eligibility requires valid wages, a positive location quotient, and at least 500 workers. Missingness counts overlap and should not be added together."),
            tableOutput("audit_table")
          ),
          box(
            title = "Engineered Features Summary (Task 2)",
            status = "success", solidHeader = TRUE, width = 6,
            p("We calculate dollar wage gaps, percentile spread ratios, pay skew, and metro pay premiums relative to national occupational medians. Wages are not adjusted for local living costs. Wage percentiles do not directly measure experience or seniority, and the concentration-pay analysis measures association rather than causation."),
            tableOutput("features_table")
          )
        )
      ),
      
      # =======================================================================
      # TAB 2: INTERACTIVE DATA STORY & CHARTS (Task 3 + Task 4: 6+ Chart Types)
      # TODO (STEP 4B): Wire your 6+ distinct ggplot2 charts & written insights
      # =======================================================================
      tabItem(
        tabName = "charts",
        # Task 3 Weighted vs. Unweighted KPIs
        div(
          class = "kpi-row",
          valueBoxOutput("kpi_total_emp", width = NULL),
          valueBoxOutput("kpi_weighted_avg", width = NULL),
          valueBoxOutput("kpi_unweighted_med", width = NULL)
        ),
        
        # Chart 1 + Task 3 Summary Table
        fluidRow(
          box(
            title = "Chart 1: Highest and Lowest Median Wages by Occupation",
            status = "primary", solidHeader = TRUE, width = 12,
            fluidRow(
              column(4, radioButtons("rq1_dir", "Show:",
                                     choices = c("Highest paying" = "high", "Lowest paying" = "low"), inline = TRUE)),
              column(4, sliderInput("rq1_n", "Number of occupations:", min = 5, max = 25, value = 10)),
              column(4, sliderInput("rq1_min_emp", "Minimum national employment:",
                                    min = 0, max = 100000, value = 10000, step = 5000))
            ),
            plotOutput("chart_1", height = 400),
            p(tags$b("Insight (RQ1): "), "Among occupations with at least 10,000 workers, the highest national median wages
              are in medical specialties, executive and management roles, and aviation. Family Medicine Physicians lead at 
              about $240,000, and six of the top ten occupations exceed $200,000. Selecting 'Lowest paying' shows the bottom 
              of the range, which is dominated by food service, retail, childcare, and entertainment service jobs, with medians 
              of roughly $30,000 to $35,000. Thus, the top occupation earns about eight times the typical pay of the lowest, 
              showing how widely typical earnings differ across occupations.", 
              style = "margin-top: 8px; color: #4a5568;")
          ),
          # DELETED 
        ),
        
        # Charts 2 & 3
        fluidRow(
          box(
            title = "Chart 2: Distribution of Wage Gaps Across Occupations",
            status = "primary", solidHeader = TRUE, width = 12,
            selectInput("rq3_metric", "Gap measure:",
                        choices = c("Spread ratio (90th / 10th)" = "spread_ratio",
                                    "Dollar gap ($)" = "dollar_gap")),
            sliderInput("rq3_bins", "Number of bins:", min = 10, max = 80, value = 40),
            plotOutput("chart_2", height = 330),
            p(tags$b("Insight (RQ3): "), "The distribution of wage gaps is right-skewed, 
              indicating that most occupations have small differences between the 
              annual wages of their 10th and 90th percentiles, while a few have much 
              larger gaps. Some occupations experience wage differences over $150,000, 
              suggesting that most fields have moderate wage gaps, but certain areas 
              face significant wage inequality. Comparing the spread ratio and the 
              dollar gap reveals different aspects of this inequality.", 
              style = "margin-top: 8px; color: #4a5568;")
          ),
          
          box(
            title = 'Chart 3: Geographic Pay Differences by Occupation',
            status = 'primary', solidHeader = TRUE, width = 12,
            plotOutput('chart_3', height = 400),
            p(tags$b('Insight: '),
              'For the five default occupations, most metropolitan areas have median wages below the national median. However, geographic wage differences vary considerably across occupations.',
              style = 'margin-top: 8px; color: #4a5568;')
          )
        ),
        
        # Weighted vs. Unweighted Wage Comparison
        fluidRow(
          box(
            title = 'Weighted vs. Unweighted Wage Comparison',
            status = 'info', solidHeader = TRUE, width = 12,
            plotOutput('weighted_chart', height = 350),
            tableOutput('task3_table'),
            p(tags$b('Insight: '),
              'For the five default occupations, employment-weighted mean wages are higher than the unweighted median of metropolitan mean wages and are closer to the national BLS mean wages. Software developers and marketing managers exhibit the largest gaps, at 26.44% and 24.08%, respectively, suggesting that employment may be concentrated in higher-paying metropolitan areas. Differences from the national benchmark may reflect missing data and the exclusion of nonmetropolitan areas. Additionally, because the comparison uses a median and a mean, the observed gaps cannot be attributed solely to employment weighting.',
              style = 'margin-top: 8px; color: #4a5568;'),
            p(
              tags$b('Benchmark Source: '),
              tags$a(
                'U.S. Bureau of Labor Statistics - National OEWS Data Tables',
                href = 'https://www.bls.gov/oes/tables.htm',
                target = '_blank'
              ),
              style = 'font-size: 12px; color: #4a5568;'
            )
          )
        ),
        
        # Charts 4 & 5
        fluidRow(
          box(
            title = "Chart 4: Widest Wage Gaps (10th vs. 90th Percentile)",
            status = "primary", solidHeader = TRUE, width = 12,
            radioButtons("rq3_rank", "Rank by:",
                         choices = c("Dollar gap" = "dollar_gap", "Spread ratio" = "spread_ratio"),
                         inline = TRUE),
            sliderInput("rq3_n", "Number of occupations:", min = 5, max = 25, value = 10),
            sliderInput("rq3_min_emp", "Minimum national employment:",
                        min = 0, max = 100000, value = 10000, step = 5000),
            plotOutput("chart_4", height = 330),
            p(tags$b("Insight (RQ3): "), "The two rankings highlight different types of occupations. The dollar gap ranking features high-paying
            roles like judges, securities and sales agents, and petroleum engineers, where the 90th percentile wage is around $200,000 or more, 
            while the 10th percentile wage ranges from $45,000 to $80,000. In contrast, the spread ratio ranking highlights a different mix of 
            occupations, including legislators and fashion designers, where top earners can make several times more than bottom earners despite a 
            smaller dollar gap. Only four occupations appear in both rankings: judges, producers and directors, securities sales 
            agents, and postsecondary business teachers. The answer to Research Question 3 depends on whether income inequality is measured
            in dollar amounts or relative terms. The gaps reflect variations influenced by experience, employer, and location, with only 
            occupations having at least 10,000 workers included in the rankings.", 
              style = "margin-top: 8px; color: #4a5568;")
          ),
          box(
            title = "Chart 5: Job Concentration vs. Pay Premium",
            status = "primary", solidHeader = TRUE, width = 12,
            selectInput("sc_job", "Occupation:", choices = sort(rq4_jobs),
                        selected = "Software Developers"),
            plotOutput("chart_5", height = 330),
            p(tags$b("Insight: "), "Within an occupation, metros where the job is more concentrated tend to pay a higher premium for marketing managers, 
              software developers, and accountants. Registered nurses show the opposite pattern, while mechanical engineers show no clear relationship.", 
              style = "margin-top: 8px; color: #4a5568;")
          )
        ),
        
        # Chart 6
        fluidRow(
          box(
            title = 'Chart 6: Geographic Pay Premiums by Occupation',
            status = 'primary', solidHeader = TRUE, width = 12,
            plotOutput('chart_6', height = 450),
            p(tags$b('Insight: '),
              'Among the default selections, San Francisco consistently shows positive pay premiums across all five occupations, with registered nurses earning approximately twice the national median wage. However, these wages are not adjusted for local living costs.',
              style = 'margin-top: 8px; color: #4a5568;')
          )
        )
      ),
      
      # =======================================================================
      # TAB 3: HYPOTHESIS TEST, LINEAR MODEL (lm) & LIVE PREDICTOR (Task 5)
      # TODO (STEP 5): Update labels & prediction inputs to match your lm()
      # =======================================================================
      tabItem(
        tabName = "model",
        # Task 5A: Statistical Hypothesis Test
        fluidRow(
          box(
            title = "Task 5A: Statistical Hypothesis Test (t.test, aov, chisq.test, or cor.test)",
            status = "warning", solidHeader = TRUE, width = 12,
            p(tags$b("Test: "), "Pearson correlation test for each of five occupations, alpha = 0.05."),
            p(tags$b("H0: "), "Within an occupation, there is no correlation between job concentration and pay premium across metro areas."),
            p(tags$b("H1: "), "Within an occupation, there is a correlation between job concentration and pay premium across metro areas."),
            tableOutput("hypothesis_test_table"),
            p(tags$b("Conclusion: "), "For 4 out of our 5 occupations, our p-value is below 0.05, 
              so we reject H0: job concentration does appear to be correlated with pay premium. 
              The correlation is positive for marketing managers, software developers, and accountants, but negative for registered nurses. 
              We found no significant correlation for mechanical engineers, indicated by the insignificant p-value (0.29303).")
          )
        ),
        
        # Task 5B: Model Rationale & Goodness-of-Fit KPIs
        fluidRow(
          box(
            width = 12, status = "primary",
            h3("Task 5B: Linear Regression Model (lm) & Live Predictor", style = "margin-top: 0; font-weight: 600;"),
            p(tags$b("Target: "), "metro pay premium (%), meaning how far a metro's median wage is above or below the national median for the same occupation."),
            p(tags$b("Predictors: "), "log2(location quotient), occupation, and their interaction term (Note: each additional unit of log2 LQ representing job concentration doubled)."),
            p(tags$b("Why lm(): "), "pay premium is a continuous variable, and Chart 5 shows roughly linear relationships within each occupation. 
      The slope's sign differs by occupation (negative for nurses), so we let each occupation have its own slope instead of forcing one pooled line. 
      The sample is of metros with at least 500 workers in our five occupations."),
            p(tags$b("Equation: "), "pay_premium = β0 + β1 × log2(LQ) + occupation effects + interaction effects + ε", style = "font-family: monospace;"),
            p(tags$b("F-statistic: "), "The F-test checks whether the model as a whole explains pay premium better than a model with no predictors (just the average).
      H0: all slopes (beside the intercept) are zero, so job concentration and occupation tell us nothing about pay premium. H1: at least one slope is not zero. The p-value for the 
      F-statistic is below 0.05 (<0.001), so we reject H0: the model explains significantly more than one with just the intercept. This only says the model is useful overall, not that it
      is strong. The adjusted R² of 0.106 shows it explains about 10.6% of the variation.")
          )
        ),
        
        div(
          class = "kpi-row",
          valueBoxOutput("kpi_r2", width = NULL),
          valueBoxOutput("kpi_n", width = NULL),
          valueBoxOutput("kpi_fstat", width = NULL)
        ),
        
        # Live Prediction Inputs + Benchmark Plot
        fluidRow(
          box(
            title = "Enter Values for Live Prediction (predict())",
            status = "primary", solidHeader = TRUE, width = 4,
            # TODO: Replace these controls with the exact predictors in your lm()
            selectInput("pred_job", "Occupation", choices = sort(rq4_jobs)),
            sliderInput("pred_lq", "Location Quotient (job concentration)",
                        min = 0.25, max = 4, value = 1, step = 0.05),
            p("LQ = 1 means the metro has the national-average share of this job; 2 means twice the average.",
              style = "font-size: 12px; color: #4a5568;")
          ),
          box(
            title = "Live Prediction & Benchmark Comparison",
            status = "primary", solidHeader = TRUE, width = 8,
            plotOutput("pred_plot", height = 290),
            tableOutput("pred_table")
          )
        ),
        
        # Coefficient Table + Trend & Residual Diagnostics
        fluidRow(
          box(
            title = "OLS Coefficient Table (broom::tidy)",
            status = "info", solidHeader = TRUE, width = 12,
            tableOutput("lm_coef_table")
          )
        ),
        
        fluidRow(
          box(
            title = "Linear Trend Plot (geom_smooth(method = 'lm'))",
            status = "primary", solidHeader = TRUE, width = 12,
            plotOutput("lm_trend_plot", height = 330),
            p(tags$b("Insight: "), "Pay premium rises with job concentration for Accountants and Auditors, Marketing Managers, and Software Developers, 
              with Marketing Managers showing the strongest linear relationship. Mechanical Engineers show a nearly flat line, consistent with our hypothesis 
              test finding no significant correlation between our predictor and response variables. Registered Nurses show a negative relationship: metros where nursing is more concentrated tend to 
              pay a lower premium relative to the national median. The model's adjusted R² is 0.106, so job concentration and occupation together explain about 
              10.6% of the variation in pay premium across metros. The wide scatter around each line shows that other covariates also matter, as there may be some lurking variables.", style = "margin-top: 8px; color: #4a5568;")
          ),
          box(
            title = "Residual Diagnostic Plot (Residuals vs. Fitted)",
            status = "primary", solidHeader = TRUE, width = 12,
            plotOutput("lm_resid_plot", height = 330),
            p(tags$b("Diagnostics & Limitations: "), "Residuals are scattered roughly evenly around the zero line with no strong trend, 
  so a straight-line fit is reasonable within each occupation. However, the model explains only about 10.6% of the variation in pay premium (adjusted R² = 0.106),
  so individual metro predictions are imprecise. In the fitted range of roughly -10% to 0%, a few metros have unusually large residuals, meaning their actual pay premium differs sharply from what the model predicts.
  Limitations: wages are not adjusted for local cost of living, the model covers only five occupations and metros with at least 500 workers, 
  and omitted factors such as industry mix, education levels, and metro size likely drive much of the remaining variation.", style = "margin-top: 8px; color: #4a5568;")
          )
        )
      )
    )
  )
)

# ==============================================================================
# TODO (STEP 6): FILL IN YOUR SERVER LOGIC (REACTIVES, CHARTS, TABLES, PREDICT)
# ==============================================================================
server <- function(input, output, session) {
  
  # --- TAB 1 OUTPUTS (Overview & Data Audit) -------------------------------
  
  output$kpi_overview_1 <- renderValueBox({
    valueBox(
      value = format(kpi_occupations, big.mark = ","),
      subtitle = "Detailed Occupations",
      color = "light-blue",
      width = NULL
    )
  })
  
  output$kpi_overview_2 <- renderValueBox({
    valueBox(
      value = format(kpi_metros, big.mark = ","),
      subtitle = "Metropolitan Areas",
      color = "teal",
      width = NULL
    )
  })
  
  output$kpi_overview_3 <- renderValueBox({
    valueBox(
      value = format(kpi_comparisons, big.mark = ","),
      subtitle = "Valid Metro–Occupation Wage Comparisons",
      color = "purple",
      width = NULL
    )
  })
  
  output$audit_table <- renderTable({
    audit_table %>%
      rename(
        `Audit Check` = check,
        Count = count,
        `Cleaning Decision` = decision
      )
  }, striped = TRUE, width = "100%")
  
  output$features_table <- renderTable({
    feature_table %>%
      rename(
        Feature = variable,
        Formula = formula,
        Meaning = interpretation
      )
  }, striped = TRUE, width = "100%")
  
  # --- TAB 2 OUTPUTS (Interactive Explorer, Task 3 & 6+ Charts) --------------
  # TODO: Create a reactive() that filters your cleaned dataset using input$selected_industry / input$min_emp
  # filtered_data <- reactive({ ... })
  
  weighted_data <- reactive({
    geo_data |>
      filter(
        occ_title %in% input$geo_jobs,
        !is.na(a_mean),
        !is.na(national_mean),
        !is.na(tot_emp),
        tot_emp > 0
      )
  })
  
  # KPI 1: Number of selected occupations
  output$kpi_total_emp <- renderValueBox({
    valueBox(
      n_distinct(weighted_data()$occ_title),
      'Selected Occupations with Valid Wage Data',
      color = 'light-blue',
      width = NULL
    )
  })
  
  # KPI 2: Employment-weighted mean wage
  output$kpi_weighted_avg <- renderValueBox({
    d <- weighted_data()
    req(nrow(d) > 0)
    
    valueBox(
      scales::dollar(
        weighted.mean(d$a_mean, d$tot_emp),
        accuracy = 1
      ),
      'Employment-Weighted Mean Wage (Selected Occupations)',
      color = 'teal',
      width = NULL
    )
  })
  
  # KPI 3: Unweighted median wage
  output$kpi_unweighted_med <- renderValueBox({
    d <- weighted_data()
    req(nrow(d) > 0)
    
    valueBox(
      scales::dollar(median(d$a_mean), accuracy = 1),
      'Unweighted Median Metro-Occupation Mean Wage',
      color = 'purple',
      width = NULL
    )
  })
  
  
  output$task3_table <- renderTable({
    req(input$geo_jobs)
    
    geo_data |>
      filter(
        occ_title %in% input$geo_jobs,
        !is.na(a_mean),
        !is.na(national_mean),
        !is.na(tot_emp),
        tot_emp > 0
      ) |>
      group_by(occ_title) |>
      summarise(
        n_metros = n_distinct(area_title),
        unweighted_median = median(a_mean),
        weighted_mean = weighted.mean(a_mean, tot_emp),
        national_benchmark = first(national_mean),
        .groups = 'drop'
      ) |>
      mutate(
        unweighted_diff = abs(unweighted_median - national_benchmark),
        weighted_diff = abs(weighted_mean - national_benchmark),
        gap_pct = 100 * (weighted_mean - unweighted_median) / unweighted_median
      ) |>
      rename(
        'Occupation' = occ_title,
        'Metro Areas' = n_metros,
        'Unweighted Median ($)' = unweighted_median,
        'Weighted Mean ($)' = weighted_mean,
        'National Mean ($)' = national_benchmark,
        'Unweighted Diff ($)' = unweighted_diff,
        'Weighted Diff ($)' = weighted_diff,
        'Gap (%)' = gap_pct
      )
  }, striped = TRUE, width = '100%', digits = 2)
  
  output$weighted_chart <- renderPlot({
    req(input$geo_jobs)
    geo_data |>
      filter(
        occ_title %in% input$geo_jobs,
        !is.na(a_mean),
        !is.na(national_mean),
        !is.na(tot_emp),
        tot_emp > 0
      ) |>
      group_by(occ_title) |>
      summarise(
        unweighted_median = median(a_mean),
        weighted_mean = weighted.mean(a_mean, tot_emp),
        national_benchmark = first(national_mean),
        .groups = 'drop'
      ) |>
      pivot_longer(
        cols = c(unweighted_median, weighted_mean, national_benchmark),
        names_to = 'metric',
        values_to = 'wage'
      ) |>
      mutate(
        metric = factor(
          metric,
          levels = c('unweighted_median', 'weighted_mean', 'national_benchmark'),
          labels = c('Unweighted Median', 'Weighted Mean', 'National Mean')
        )
      ) |>
      ggplot(aes(x = wage, y = occ_title, fill = metric)) +
      geom_col(position = 'dodge') +
      scale_x_continuous(labels = scales::label_dollar()) +
      labs(
        title = 'Weighted vs. Unweighted Annual Wages',
        subtitle = 'Metropolitan wage estimates compared to national wages',
        x = 'Annual Wage ($)',
        y = 'Occupation',
        fill = 'Wage Metric',
        caption = 'Source: BLS Occupational Employment and Wage Statistics'
      ) +
      theme_minimal() +
      theme(legend.position = 'bottom')
  }, res = 96)
  
  
  # TODO: Replace each placeholder_plot(...) below with your real ggplot2 charts!
  output$chart_1 <- renderPlot({
    d <- national_clean |>
      filter(!is.na(a_median), !is.na(tot_emp), tot_emp >= input$rq1_min_emp)
    d <- if (input$rq1_dir == "high") {
      slice_max(d, a_median, n = input$rq1_n, with_ties = FALSE)
    } else {
      slice_min(d, a_median, n = input$rq1_n, with_ties = FALSE)
    }
    ggplot(d, aes(x = a_median, y = reorder(occ_title, a_median))) +
      geom_col(fill = "steelblue") +
      scale_x_continuous(labels = scales::label_dollar()) +
      labs(title = "National Median Annual Wage by Occupation",
           x = "Annual Median Wage ($)", y = NULL,
           caption = 'Source: BLS Occupational Employment and Wage Statistics') +
      theme_bls()
  }, res = 96)
  
  output$chart_2 <- renderPlot({
    national_clean |>
      filter(valid_percentiles) |>
      ggplot(aes(x = .data[[input$rq3_metric]])) +
      geom_histogram(bins = input$rq3_bins, fill = "steelblue", color = "white") +
      labs(title = "Distribution of Wage Gaps Across Occupations",
           x = names(which(c("Spread ratio (90th / 10th)" = "spread_ratio",
                             "Dollar gap ($)" = "dollar_gap") == input$rq3_metric)),
           y = "Number of occupations", caption = 'Source: BLS Occupational Employment and Wage Statistics') +
      theme_bls()
  }, res = 96)
  output$chart_3 <- renderPlot({
    req(input$geo_jobs)
    geo_data |>
      filter(
        occ_title %in% input$geo_jobs,
        !is.na(pay_premium)
      ) |>
      ggplot(aes(x = pay_premium, y = occ_title)) +
      geom_boxplot(fill = 'steelblue', alpha = 0.6) +
      geom_vline(xintercept = 0, linetype = 'dashed') +
      labs(
        title = 'Geographic Pay Differences by Occupation',
        subtitle = 'Metropolitan wages compared to national median wages',
        x = 'Pay Premium (%)',
        y = 'Occupation',
        caption = 'Source: BLS Occupational Employment and Wage Statistics'
      ) +
      theme_minimal()
  }, res = 96)  
  output$chart_4 <- renderPlot({
    d <- national_clean |>
      filter(valid_percentiles, !is.na(tot_emp), tot_emp >= input$rq3_min_emp) |>
      slice_max(.data[[input$rq3_rank]], n = input$rq3_n, with_ties = FALSE)
    ggplot(d, aes(y = reorder(occ_title, .data[[input$rq3_rank]]))) +
      geom_segment(aes(x = a_pct10, xend = a_pct90), color = "gray60", linewidth = 1) +
      geom_point(aes(x = a_pct10, color = "10th percentile"), size = 3) +
      geom_point(aes(x = a_pct90, color = "90th percentile"), size = 3) +
      scale_x_continuous(labels = scales::label_dollar()) +
      labs(title = "Widest Wage Gaps: 10th vs. 90th Percentile",
           x = "Annual Wage ($)", y = NULL, color = NULL,
           caption = 'Source: BLS Occupational Employment and Wage Statistics') +
      theme_bls()
  }, res = 96)
  output$chart_5 <- renderPlot({
    req(input$sc_job)
    rq4_data |>
      filter(occ_title == input$sc_job) |>
      ggplot(aes(x = loc_quotient, y = pay_premium)) +
      geom_point(aes(size = tot_emp), alpha = 0.5, color = 'steelblue') +
      #one dot per metro, with the size depending on employment
      geom_smooth(method = 'lm', se = FALSE, color = 'firebrick') +
      geom_hline(yintercept = 0, linetype = 'dashed') +
      scale_x_continuous(trans = 'log2') +
      labs(
        title = 'Job Concentration vs. Pay Premium',
        subtitle = 'Each point is one metropolitan area',
        x = 'Location Quotient (log2 scale)',
        y = 'Pay Premium (%)',
        size = 'Employment',
        caption = 'Source: BLS Occupational Employment and Wage Statistics'
      ) +
      theme_minimal()
  }, res = 96)
  output$chart_6 <- renderPlot({
    req(input$geo_jobs, input$geo_metros)
    
    geo_data |>
      filter(
        occ_title %in% input$geo_jobs,
        area_title %in% input$geo_metros,
        !is.na(pay_premium)
      ) |>
      ggplot(aes(x = area_title, y = occ_title, fill = pay_premium)) +
      geom_tile(color = 'white') +
      geom_text(aes(label = paste0(round(pay_premium, 1), '%'))) +
      scale_fill_gradient2(
        low = 'lightcoral',
        mid = 'white',
        high = 'steelblue',
        midpoint = 0
      ) +
      labs(
        title = 'Geographic Pay Premiums by Occupation',
        subtitle = 'Metropolitan median wages relative to national medians',
        x = 'Metropolitan Area',
        y = 'Occupation',
        fill = 'Pay Premium (%)',
        caption = 'Source: BLS Occupational Employment and Wage Statistics'
      ) +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
  }, res = 96)
  
  
  # --- TAB 3A OUTPUT: STATISTICAL HYPOTHESIS TEST (Task 5A) ------------------
  output$hypothesis_test_table <- renderTable({
    rq4_tests |>
      transmute(
        Occupation = occ_title,
        'Sample Size' = n,
        Correlation = sprintf("%.3f", estimate),
        #correlation
        't-stat' = sprintf("%.2f", statistic),
        #t-stat
        `p-value` = format.pval(p.value, digits = 3, eps = 0.001),
        Decision = if_else(p.value < 0.05, "Reject H0", "Fail to reject H0")
        #decide whether or not we reject H0
      )
  }, striped = TRUE, width = "100%")
  
  # ============================================================================
  # TODO (STEP 7 - LAST, AFTER EDA): MODEL BUILDING (lm()), DIAGNOSTICS & PREDICT
  # ============================================================================
  # Fit your linear regression model (lm()) right here OUTSIDE any reactive(),
  # so it runs once per session (after your EDA and hypothesis test) rather than
  # refitting on every slider change. Only put predict() inside a reactive().
  #
  # Pattern:
  #   my_lm        <- lm(your_y ~ your_x1 + your_x2, data = your_clean_df)
  #   my_lm_glance <- broom::glance(my_lm)
  #   my_lm_tidy   <- broom::tidy(my_lm)
  #   my_lm_aug    <- broom::augment(my_lm, data = your_clean_df)
  # --- YOUR CODE HERE (STEP 7: Fit lm() Model) --------------------------------
  # --- STEP 7: Fit lm() ONCE (outside reactive) -------------------------------
  model_data <- rq4_data |>
    mutate(
      log2_lq   = log2(loc_quotient),
      occ_title = factor(occ_title, levels = sort(rq4_jobs))
    )
  
  pay_lm     <- lm(pay_premium ~ log2_lq * occ_title, data = model_data)
  pay_glance <- broom::glance(pay_lm)
  pay_tidy   <- broom::tidy(pay_lm)
  pay_aug    <- broom::augment(pay_lm, data = model_data)
  ref_job    <- levels(model_data$occ_title)[1]   # reference occupation (alphabetical first)
  
  # --- KPI cards --------------------------------------------------------------
  output$kpi_r2 <- renderValueBox({
    valueBox(sprintf("%.3f", pay_glance$adj.r.squared),
             sprintf("Adjusted R² (R² = %.3f)", pay_glance$r.squared),
             color = "light-blue", width = NULL)
  })
  output$kpi_n <- renderValueBox({
    valueBox(format(pay_glance$nobs, big.mark = ","),
             "Model Sample Size (N metro-occupation pairs)",
             color = "teal", width = NULL)
  })
  output$kpi_fstat <- renderValueBox({
    valueBox(sprintf("F = %.1f", pay_glance$statistic),
             paste0("p-value ", format.pval(pay_glance$p.value, digits = 3, eps = 0.001)),
             color = "green", width = NULL)
  })
  
  # --- Coefficient table with plain-English meaning ---------------------------
  base_slope <- pay_tidy$estimate[pay_tidy$term == "log2_lq"]
  
  output$lm_coef_table <- renderTable({
    pay_tidy |>
      mutate(
        name = str_remove(term, "^log2_lq:occ_title|^occ_title"),
        Meaning = case_when(
          term == "(Intercept)" ~ sprintf(
            "Expected pay premium is %.2f percentage points for %s when LQ = 1 (national-average concentration).",
            estimate, ref_job),
          term == "log2_lq" ~ sprintf(
            "Expected change in pay premium for %s: each time job concentration doubles, premium %s by %.2f percentage points, holding occupation constant.",
            ref_job, ifelse(estimate >= 0, "rises", "falls"), abs(estimate)),
          str_detect(term, "^log2_lq:") ~ sprintf(
            "For %s, each doubling of concentration shifts premium %.2f points %s than for %s, giving %s a total slope of %.2f points per doubling.",
            name, abs(estimate), ifelse(estimate >= 0, "more", "less"), ref_job, name, base_slope + estimate),
          TRUE ~ sprintf(
            "At LQ = 1, %s's expected premium is %.2f points %s than %s, holding concentration constant.",
            name, abs(estimate), ifelse(estimate >= 0, "higher", "lower"), ref_job)
        )
      ) |>
      transmute(
        Term = term,
        Estimate = sprintf("%.2f", estimate),
        `Std. Error` = sprintf("%.2f", std.error),
        `t-stat` = sprintf("%.2f", statistic),
        `p-value` = format.pval(p.value, digits = 3, eps = 0.001),
        `Plain-English Meaning` = Meaning
      )
  }, striped = TRUE, width = "100%")
  
  # --- Live prediction (predict() inside reactive) ----------------------------
  pred_ci <- reactive({
    req(input$pred_job, input$pred_lq)
    nd <- tibble(
      log2_lq   = log2(input$pred_lq),
      occ_title = factor(input$pred_job, levels = levels(model_data$occ_title))
    )
    as_tibble(predict(pay_lm, newdata = nd, interval = "confidence", level = 0.95))
  })
  
  output$pred_table <- renderTable({
    p <- pred_ci()
    job_avg <- mean(model_data$pay_premium[model_data$occ_title == input$pred_job])
    tibble(
      Metric = c("Predicted Pay Premium", "95% Confidence Interval",
                 "Benchmark: National Median", "Benchmark: Avg. Premium for This Job"),
      Value = c(
        sprintf("%.1f%%", p$fit),
        sprintf("%.1f%% to %.1f%%", p$lwr, p$upr),
        paste0("0% (this metro would pay ",
               ifelse(p$fit >= 0, "above", "below"), " the national median)"),
        sprintf("%.1f%% (prediction is %.1f pts %s)", job_avg, abs(p$fit - job_avg),
                ifelse(p$fit >= job_avg, "higher", "lower"))
      )
    )
  }, striped = TRUE, width = "100%")
  
  output$pred_plot <- renderPlot({
    req(input$pred_job)
    p <- pred_ci()
    d <- model_data |> filter(occ_title == input$pred_job)
    ggplot(d, aes(log2_lq, pay_premium)) +
      geom_point(alpha = 0.4, color = "steelblue") +
      geom_smooth(method = "lm", se = FALSE, color = "firebrick") +
      geom_hline(yintercept = 0, linetype = "dashed") +
      geom_pointrange(
        data = tibble(log2_lq = log2(input$pred_lq), fit = p$fit, lwr = p$lwr, upr = p$upr),
        aes(x = log2_lq, y = fit, ymin = lwr, ymax = upr),
        color = "darkorange", size = 1, inherit.aes = FALSE
      ) +
      labs(title = paste("Prediction for", input$pred_job),
           subtitle = "Orange = your predicted premium with 95% CI; blue dots = actual metros",
           x = "log2(Location Quotient)", y = "Pay Premium (%)",
           caption = 'Source: BLS Occupational Employment and Wage Statistics') +
      theme_bls()
  }, res = 96)
  
  # --- Trend + residual diagnostics ------------------------------------------
  output$lm_trend_plot <- renderPlot({
    ggplot(model_data, aes(log2_lq, pay_premium)) +
      geom_point(alpha = 0.35, color = "steelblue") +
      geom_smooth(method = "lm", se = TRUE, color = "firebrick") +
      geom_hline(yintercept = 0, linetype = "dashed") +
      facet_wrap(~ occ_title, scales = "free_y") +
      labs(title = "Pay Premium vs. Job Concentration",
           subtitle = "Each point is one metro; red line is the lm() fit per occupation",
           x = "log2(Location Quotient)", y = "Pay Premium (%)",
           caption = 'Source: BLS Occupational Employment and Wage Statistics') +
      theme_bls()
  }, res = 96)
  
  output$lm_resid_plot <- renderPlot({
    ggplot(pay_aug, aes(.fitted, .resid, color = occ_title)) +
      geom_point(alpha = 0.5) +
      geom_hline(yintercept = 0, linetype = "dashed") +
      labs(title = "Residuals vs. Fitted Values",
           subtitle = "Look for a random cloud around zero with even spread",
           x = "Fitted Pay Premium (%)", y = "Residual (pct. points)", color = "Occupation",
           caption = 'Source: BLS Occupational Employment and Wage Statistics') +
      theme_bls()
  }, res = 96)
  
  
  # --- END STEP 7 -------------------------------------------------------------
}
# ==============================================================================
# 4. LAUNCH THE APP
# ==============================================================================
shinyApp(ui, server)
