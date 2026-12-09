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
# oews_nat <- read_csv(
#   "data/bls_oews_national.csv",
#   col_types = cols(area = col_character(), occ_code = col_character(), .default = col_guess()),
#   show_col_types = FALSE
# )
# oews_msa <- read_csv(
#   "data/bls_oews_msa.csv",
#   col_types = cols(area = col_character(), occ_code = col_character(), .default = col_guess()),
#   show_col_types = FALSE
# )
# leading zeros are preserved
qcew_raw <- read_csv(
  "data/bls_qcew_county.csv",
  col_types = cols(
    area_fips = col_character(),
    industry_code = col_character(),
    .default = col_guess()
  ),
  show_col_types = FALSE
)

oews_nat <- read_csv(
  "data/bls_oews_national.csv",
  col_types = cols(
    area = col_character(),
    occ_code = col_character(),
    .default = col_guess()
  ),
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
# dimensions
dim(qcew_raw)
dim(oews_nat)

# missing values
colSums(is.na(qcew_raw))
colSums(is.na(oews_nat))

# number counties for each industry
qcew_raw |>
  group_by(industry_label) |>
  summarise(counties = n_distinct(area_fips))

# occupation groupings
table(oews_nat$o_group)

# check double counting for duplicates
sum(duplicated(qcew_raw))
sum(duplicated(oews_nat))


# clean QCEW county data
qcew_clean <- qcew_raw |>
  distinct() |>
  filter(
    !str_detect(area_fips, "(000|999)$"),
    str_sub(area_fips, 1, 2) <= "56",
    industry_code != "10",
    !is.na(annual_avg_emplvl),
    !is.na(annual_avg_estabs),
    !is.na(annual_avg_wkly_wage),
    annual_avg_emplvl > 0,
    annual_avg_estabs > 0,
    annual_avg_wkly_wage > 0
  ) |>
  mutate(
    state_fips = str_sub(area_fips, 1, 2),
    industry_clean = str_replace_all(industry_label, "_", " "),
    workers_per_estab = annual_avg_emplvl / annual_avg_estabs
  ) |>
  left_join(state_lookup, by = "state_fips") |>
  filter(!is.na(region))

# clean national data
oews_clean <- oews_nat |>
  distinct() |>
  filter(
    # consider multiple levels like software developers have many so we cant count multiple times
    o_group == "detailed",
    !is.na(a_pct10),
    !is.na(a_pct90),
    !is.na(a_median),
    a_pct10 > 0,
    a_pct90 >= a_pct10,
    a_median > 0
  ) |>
  mutate(
    soc_prefix = str_sub(occ_code, 1, 2),
    
    career_group = case_when(
      soc_prefix == "15" ~ "Computer and Math",
      soc_prefix == "29" ~ "Healthcare Practitioners",
      soc_prefix == "51" ~ "Production",
      soc_prefix == "41" ~ "Sales",
      soc_prefix == "35" ~ "Food Preparation",
      soc_prefix == "13" ~ "Business and Finance",
      soc_prefix == "17" ~ "Architecture and Engineering",
      TRUE ~ "Other"
    ),
    
    spread_ratio = a_pct90 / a_pct10,
    dollar_gap = a_pct90 - a_pct10,
    pay_skew = (a_mean - a_median) / a_median
  )
# cleaning done

# summarize
audit_summary <- tibble(
  `Audit Check` = c(
    "Original QCEW rows",
    "Cleaned QCEW rows",
    "QCEW rows removed",
    "Original OEWS rows",
    "Cleaned OEWS rows",
    "OEWS rows removed",
    "Missing OEWS 10th percentile wages",
    "Missing OEWS 90th percentile wages",
    "Missing OEWS median wages",
    "Number of industries"
  ),
  
  Result = c(
    nrow(qcew_raw),
    nrow(qcew_clean),
    nrow(qcew_raw) - nrow(qcew_clean),
    nrow(oews_nat),
    nrow(oews_clean),
    nrow(oews_nat) - nrow(oews_clean),
    sum(is.na(oews_nat$a_pct10)),
    sum(is.na(oews_nat$a_pct90)),
    sum(is.na(oews_nat$a_median)),
    n_distinct(qcew_clean$industry_clean)
  )
)

features_summary <- tibble(
  Feature = c(
    "workers_per_estab",
    "spread_ratio",
    "dollar_gap",
    "pay_skew"
  ),
  
  Meaning = c(
    "Average number of workers per establishment",
    "Ratio of 90th to 10th percentile annual wages",
    "Difference between 90th and 10th percentile wages",
    "Relative difference between mean and median wages"
  )
)

qraw <- qcew_raw
oraw <- oews_nat

qgeo <- qraw |>
  distinct() |>
  filter(
    !str_detect(area_fips, "(000|999)$"),
    str_sub(area_fips, 1, 2) %in% state_lookup$state_fips,
    industry_code != "10",
    own_code == 5
  )

q <- qcew_clean |>
  filter(own_code == 5) |>
  mutate(
    county = area_fips,
    state = state_abbr,
    industry = industry_clean,
    wage = annual_avg_wkly_wage,
    emp = annual_avg_emplvl,
    estabs = annual_avg_estabs,
    wpe = workers_per_estab
  )

soc_lookup <- oews_nat |>
  filter(o_group == "major") |>
  transmute(
    family = str_sub(occ_code, 1, 2),
    family_name = occ_title
  ) |>
  distinct(family, .keep_all = TRUE)

occ <- oews_nat |>
  distinct() |>
  filter(
    o_group == "detailed",
    is.finite(a_median),
    a_median > 0
  ) |>
  mutate(
    family = str_sub(occ_code, 1, 2),
    valid_range = is.finite(a_pct10) &
      is.finite(a_pct90) &
      a_pct10 > 0 &
      a_pct90 >= a_pct10,
    spread = if_else(
      valid_range, a_pct90 / a_pct10, NA_real_
    ),
    dollar_gap = if_else(
      valid_range, a_pct90 - a_pct10, NA_real_
    ),
    pay_skew = (a_mean - a_median) / a_median
  ) |>
  left_join(soc_lookup, by = "family") |>
  mutate(family_name = coalesce(family_name, family))

family_summary <- occ |>
  filter(is.finite(spread)) |>
  group_by(family, family_name) |>
  summarise(
    jobs = n(),
    typical_ratio = median(spread),
    typical_gap = median(dollar_gap),
    .groups = "drop"
  )

missing_audit <- bind_rows(
  tibble(
    Dataset = "QCEW",
    Variable = names(qraw),
    Missing = as.integer(colSums(is.na(qraw)))
  ),
  tibble(
    Dataset = "OEWS",
    Variable = names(oraw),
    Missing = as.integer(colSums(is.na(oraw)))
  )
) |>
  filter(Missing > 0) |>
  arrange(desc(Missing))

upper_tail <- q |>
  group_by(industry) |>
  filter(wpe >= quantile(wpe, 0.99)) |>
  ungroup()

weighted <- function(d) {
  d |>
    group_by(industry) |>
    summarise(
      counties = n_distinct(county),
      employment = sum(emp),
      median = median(wage),
      weighted = weighted.mean(wage, emp),
      gap = 100 * (weighted / median - 1),
      .groups = "drop"
    )
}

benchmark_files <- list.files(
  "data",
  pattern = "^benchmark_.*\\.csv$",
  full.names = TRUE
)

bench <- tibble(
  industry = character(),
  official = numeric(),
  official_emp = numeric()
)

if (length(benchmark_files) > 0) {
  bench <- map_dfr(
    benchmark_files,
    ~ read_csv(.x, show_col_types = FALSE)
  ) |>
    filter(
      area_fips == "US000",
      own_code == 5
    ) |>
    transmute(
      industry = str_replace_all(industry_label, "_", " "),
      official = annual_avg_wkly_wage,
      official_emp = annual_avg_emplvl
    ) |>
    distinct(industry, .keep_all = TRUE)
}

full_comparison <- weighted(q) |>
  left_join(bench, by = "industry") |>
  mutate(
    difference = weighted - official,
    coverage = 100 * employment / official_emp
  )

model_data <- q |>
  filter(
    emp >= 50,
    is.finite(wpe),
    is.finite(wage),
    wpe > 0
  )

short_industry <- function(x) {
  str_wrap(
    str_replace_all(
      x,
      c(
        "Professional Scientific Tech Services" =
          "Professional Services",
        "Healthcare Social Assistance" =
          "Healthcare & Social Assistance",
        "Information Tech Media" =
          "Information & Media",
        "Accommodation Food Services" =
          "Accommodation & Food"
      )
    ),
    width = 25
  )
}

chart_labels <- function(
    title, x, y,
    subtitle = "2024 reported observations") {
  labs(
    title = title,
    subtitle = subtitle,
    x = x,
    y = y,
    caption = "Source: U.S. Bureau of Labor Statistics"
  )
}

pfmt <- function(x) {
  format.pval(x, digits = 3, eps = 0.001)
}

# --- END STEP 1b -------------------------------------------------------------

# TODO: Replace with real dropdown choices from your cleaned dataset (e.g., sort(unique(qcew_clean$industry_clean)))
filter_choices <- sort(unique(q$industry))

industry_palette <- setNames(
  rep(
    c(
      "#167D9A",
      "#D97706",
      "#635BBA",
      "#13866D",
      "#B44C78",
      "#4667A5",
      "#A75E32"
    ),
    length.out = length(filter_choices)
  ),
  filter_choices
)

families <- occ |>
  distinct(family, family_name) |>
  arrange(family_name)

family_choices <- setNames(
  families$family,
  families$family_name
)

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
test_data <- q |>
  filter(
    industry_code == "51",
    emp >= 50
  )

my_test <- cor.test(
  log(test_data$wpe),
  test_data$wage,
  method = "pearson"
)

my_test_summary <- broom::tidy(my_test)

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
    
    # --- Sidebar Filters for Tab 2 (Charts) ---
    # TODO (STEP 4A): Customize these inputs to match your chosen focus area & charts
    conditionalPanel(
      condition = "input.tabs == 'charts'",
      div(
        class = "sidebar-filter-card",
        div(class = "sidebar-card-title", icon("sliders-h"), " Chart Filters"),
        selectInput(
          "selected_industry",
          "Category / Sector Filter",
          choices = filter_choices
        ),
        
        sliderInput(
          "min_emp",
          "Minimum County Employment",
          min = 0,
          max = 5000,
          value = 50,
          step = 50
        ),
        
        selectInput(
          "occ_family",
          "Occupational Family",
          choices = family_choices
        ),
        
        sliderInput(
          "top_n",
          "States shown in ranking (Chart 3)",
          min = 3,
          max = 15,
          value = 10,
          step = 1
        ),
        
        sliderInput(
          "hist_bins",
          "Histogram bins (Chart 2)",
          min = 10,
          max = 60,
          value = 30,
          step = 5
        ),
        
        checkboxInput(
          "same_scale",
          "Same scale for all industries (Chart 5)",
          value = FALSE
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
        .story-banner {
          background: linear-gradient(120deg, #122a48, #195b78);
          color: white;
          padding: 25px;
          border-radius: 12px;
          margin-bottom: 20px;
        }
        
        .story-banner h2 {
          font-weight: 700;
          margin-top: 8px;
        }
        
        .eyebrow {
          color: #8de3dc;
          font-size: 11px;
          font-weight: 700;
          letter-spacing: 2px;
        }
        
        .insight {
          background: #edf6fa;
          border-left: 4px solid #167d9a;
          padding: 14px;
          margin-top: 12px;
          border-radius: 6px;
          line-height: 1.6;
        }
        
        .box {
          border-radius: 10px;
          box-shadow: 0 3px 12px rgba(15, 23, 42, 0.08);
        }
        
        .small-box {
          border-radius: 10px;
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
        div(class="story-banner", div(class="eyebrow","01 / THE BIG PICTURE"), h2("Where Work Pays"), p("An interactive look at the geography of wages, industry structure and occupational earnings in the United States.")),
        fluidRow(
          box(
            width = 12, status = "primary",
            h3("Industry Wages and Geographic Inequality", style = "margin-top: 0; font-weight: 600;"),
            p("2024 QCEW county wages and May 2024 national OEWS occupation wages show how pay differs by industry, geography and career. Occupation families are illustrative, not identical to industries.",
              style = "color: #4a5568;"),
            tags$ol(
              tags$li("How do average weekly wages differ across industries?"),
              tags$li("How does considering the size of each county's workforce change average wages across industries?"),
              tags$li("How does workplace size relate to weekly wages?"),
              tags$li("Which career fields have the largest gap between lower and higher wage percentiles?"),
              tags$li("Can industry and workplace size predict average weekly wages?")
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
            title = "Data Cleaning & Audit Summary",
            status = "warning", solidHeader = TRUE, width = 6,
            p("County FIPS are kept as text; non-county rows, territories and non-private totals are removed. Nonpositive or missing inputs are excluded. OEWS detailed occupations only; suppressed or top-coded values are not imputed. Time series are not used."),
            tableOutput("audit_table"), h4("County coverage by industry"), tableOutput("coverage_table"), p("Coverage varies because confidential county-industry records are suppressed. Upper-tail observations are retained rather than automatically discarded. Log scales and employment filters limit visual distortion."), h4("Largest observed workplaces"), tableOutput("outlier_table"), div(class="insight",textOutput("outlier_note"))
          ),
          box(
            title = "Engineered Features Summary",
            status = "success", solidHeader = TRUE, width = 6,
            p("Workplace size and annual wage percentile spreads are calculated from reported values."),
            tableOutput("features_table"), h4("Missing values in raw inputs"), tableOutput("missing_table")
          )
        )
      ),
      
      # =======================================================================
      # TAB 2: INTERACTIVE DATA STORY & CHARTS (Task 3 + Task 4: 6+ Chart Types)
      # TODO (STEP 4B): Wire your 6+ distinct ggplot2 charts & written insights
      # =======================================================================
      tabItem(
        tabName = "charts",
        div(class="story-banner", div(class="eyebrow","02 / EXPLORE THE EVIDENCE"), h2("The wage landscape"), p("Explore county wages, employment concentration, regional differences and the national occupational pay distribution.")),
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
            title = "Chart 1: County wage distributions",
            status = "primary", solidHeader = TRUE, width = 12,
            plotOutput("chart_1", height = 440),
            div(class="insight",textOutput("insight_1"))
          ),
          box(
            title = "Task 3 Summary Table (Typical County vs. Typical Worker)",
            status = "info", solidHeader = TRUE, width = 12,
            tableOutput("task3_table"), p("Full eligible county sample (not slider-filtered) versus separately downloaded US000 official national totals. Suppression, territorial coverage and rounding may explain differences. Missing US000 values mean the benchmark CSVs have not yet been downloaded."), tableOutput("verification_table"), div(class="insight",textOutput("benchmark_note"))
          )
        ),
        
        # Charts 2 & 3
        fluidRow(
          box(
            title = "Chart 2: Wage histogram",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("chart_2", height = 330),
            div(class="insight",textOutput("insight_2"))
          ),
          box(
            title = "Chart 3: State wage ranking",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("chart_3", height = 330),
            div(class="insight",textOutput("insight_3"))
          )
        ),
        
        # Charts 4 & 5
        fluidRow(
          box(
            title = "Chart 4: Occupational pay ranges",
            status = "primary", solidHeader = TRUE, width = 12,
            plotOutput("chart_4", height = 600),
            div(class="insight",textOutput("insight_4"))
          ),
          box(
            title = "Chart 5: Workplace size and pay",
            status = "primary", solidHeader = TRUE, width = 12,
            plotOutput("chart_5", height = 330),
            div(class="insight",textOutput("insight_5"))
          )
        ),
        
        # Chart 6
        fluidRow(
          box(
            title = "Chart 6: Regional wage heatmap",
            status = "primary", solidHeader = TRUE, width = 12,
            plotOutput("chart_6", height = 420),
            div(class="insight",textOutput("insight_6"))
          )
        ),
        fluidRow(box(title="Chart 7: Career families and earnings gaps",status="primary",solidHeader=TRUE,width=12,
                     radioButtons("gap_metric","Compare typical occupational gaps by",choices=c("90/10 ratio"="ratio","Dollar difference"="dollars"),inline=TRUE),
                     sliderInput("min_jobs","Minimum reported occupations per family",min=1,max=20,value=5),
                     plotOutput("chart_7",height=610),div(class="insight",textOutput("insight_7")))),
        fluidRow(box(title="Chart 8: Employment concentration premium",status="primary",solidHeader=TRUE,width=12,
                     plotOutput("chart_8",height=420),div(class="insight",textOutput("insight_8")))),
        fluidRow(box(title="Chart 9: Occupational pay and employment",status="primary",solidHeader=TRUE,width=12,
                     plotOutput("chart_9",height=430),div(class="insight",textOutput("insight_9")))),
        fluidRow(box(title="Occupation lookup (selected family)",status="primary",solidHeader=TRUE,width=12,
                     p("Every reported detailed occupation in the family chosen in the sidebar, sorted by median annual wage."),
                     tableOutput("occ_table"),div(class="insight",textOutput("occ_note")))),
        fluidRow(box(title="Export the evidence",width=12,status="info",
                     p("Download the currently filtered data for your presentation."),
                     downloadButton("download_summary","Industry wage summary CSV"),
                     downloadButton("download_counties","Selected-industry county CSV"),
                     downloadButton("download_occ","Occupation lookup CSV")))
      ),
      
      # =======================================================================
      # TAB 3: HYPOTHESIS TEST, LINEAR MODEL (lm) & LIVE PREDICTOR (Task 5)
      # TODO (STEP 5): Update labels & prediction inputs to match your lm()
      # =======================================================================
      tabItem(
        tabName = "model",
        div(class="story-banner", div(class="eyebrow","03 / FROM PATTERNS TO PREDICTIONS"), h2("What explains weekly pay?"), p("Test a statistical relationship, inspect model quality and experiment with a live wage prediction.")),
        # Task 5A: Statistical Hypothesis Test
        fluidRow(
          box(
            title = "Task 5A: Statistical Hypothesis Test (t.test, aov, chisq.test, or cor.test)",
            status = "warning", solidHeader = TRUE, width = 12,
            p("Pearson correlation: H0 = no linear association between log workplace size and weekly wage in information counties; H1 = nonzero association. Counties with at least 50 employees are used."),
            tableOutput("hypothesis_test_table")
          )
        ),
        
        # Task 5B: Model Rationale & Goodness-of-Fit KPIs
        fluidRow(
          box(
            width = 12, status = "primary",
            h3("Task 5B: Linear Regression Model (lm) & Live Predictor", style = "margin-top: 0; font-weight: 600;"),
            p("OLS models continuous weekly wage using log workplace size and industry indicators. The coefficients describe associations, not causal effects.", style = "color: #4a5568;")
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
            selectInput("pred_industry", "Category / Sector",
                        choices = sort(unique(model_data$industry))),
            
            numericInput("pred_wpe", "Workers per Establishment", min = 1, max = 10000, value = 25)
          ),
          box(
            title = "Live Prediction & Benchmark Comparison",
            status = "primary", solidHeader = TRUE, width = 8,
            plotOutput("pred_plot", height = 290),
            tableOutput("pred_table"),
            div(class = "insight", textOutput("pred_note"))
          )
        ),
        
        # Coefficient Table + Trend & Residual Diagnostics
        fluidRow(
          box(
            title = "OLS Coefficient Table (broom::tidy)",
            status = "info", solidHeader = TRUE, width = 12,
            textOutput("equation"), tableOutput("lm_coef_table")
          )
        ),
        
        fluidRow(
          box(
            title = "Linear Trend Plot (geom_smooth(method = 'lm'))",
            status = "primary", solidHeader = TRUE, width = 12,
            plotOutput("lm_trend_plot", height = 620),
            p(tags$b("Insight: "), "The industry-specific fitted lines show unadjusted trends; the model uses a common slope and industry intercepts.", style = "margin-top: 8px; color: #4a5568;")
          ),
          box(
            title = "Residual Diagnostic Plot (Residuals vs. Fitted)",
            status = "primary", solidHeader = TRUE, width = 12,
            plotOutput("lm_resid_plot", height = 390),
            div(class="insight",textOutput("diagnostic_summary")), p(tags$b("Diagnostics & Limitations: "), "Look for curvature and unequal residual spread. Local living costs, occupation mix and education are omitted; spatial dependence may affect inference.", style = "margin-top: 8px; color: #4a5568;")
          )
        ),
        fluidRow(box(title="Additional model checks",status="primary",solidHeader=TRUE,width=12,
                     plotOutput("qq_plot",height=350),div(class="insight",textOutput("qq_note")),
                     plotOutput("coef_plot",height=420),div(class="insight",textOutput("coef_note"))))
      )
    )
  )
)

# ==============================================================================
# TODO (STEP 6): FILL IN YOUR SERVER LOGIC (REACTIVES, CHARTS, TABLES, PREDICT)
# ==============================================================================
server <- function(input, output, session) {
  
  # --- TAB 1 OUTPUTS (Overview & Data Audit) ---------------------------------
  output$kpi_overview_1 <- renderValueBox({
    # TODO: Replace with a real dataset count (e.g., comma(nrow(qcew_clean)))
    valueBox(comma(nrow(q)),"County-industry rows",color="light-blue",width=NULL)
  })
  output$kpi_overview_2 <- renderValueBox({
    # TODO: Replace with a second dataset count (e.g., comma(nrow(ts_wide)))
    valueBox(comma(nrow(occ)),"Detailed occupations",color="teal",width=NULL)
  })
  output$kpi_overview_3 <- renderValueBox({
    # TODO: Replace with a third high-level KPI (e.g., number of industries, metros, or years)
    valueBox(length(filter_choices),"Private industries",color="purple",width=NULL)
  })
  output$audit_table <- renderTable({
    # TODO (Task 2): Build a summary tibble of your real audit counts (raw vs. dropped vs. clean)
    tibble(Check=c("QCEW raw rows","Excluded geographic / ownership rows","Missing/nonpositive county inputs removed","QCEW clean rows","OEWS raw rows","Non-detailed occupations","Detailed rows missing median or nonpositive","Detailed usable rows","Missing annual range among usable rows","Missing hourly median in usable rows","Model rows (50+ employees)"),Count=c(nrow(qraw),nrow(qraw)-nrow(qgeo),nrow(qgeo)-nrow(q),nrow(q),nrow(oraw),sum(oraw$o_group!="detailed",na.rm=TRUE),sum(oraw$o_group=="detailed",na.rm=TRUE)-nrow(occ),nrow(occ),sum(is.na(occ$spread)),sum(is.na(occ$h_median)),nrow(model_data)))
  })
  # Additional Tab 1 audit outputs
  output$coverage_table <- renderTable(q |> group_by(industry) |> summarise(Counties=n_distinct(county), `Maximum workers per establishment`=round(max(wpe),1), .groups="drop"))
  output$features_table <- renderTable({
    # TODO (Task 2): List the derived features you engineered and what each measures
    tibble(Feature=c("Workers per establishment","90/10 annual pay ratio","Annual dollar gap","Pay skew","Weighted wage","Weighted gap (%)"),Formula=c("Employment / establishments","Annual p90 / annual p10","Annual p90 minus annual p10","(Annual mean minus median) / median","Sum(wage × employment) / sum(employment)","100 × (weighted wage / county median − 1)"))
  })
  output$missing_table <- renderTable(missing_audit)
  output$outlier_table <- renderTable(q |> slice_max(wpe,n=5,with_ties=FALSE) |> transmute(FIPS=county,State=state,Industry=industry,Employees=emp,Establishments=estabs,`Workers / site`=round(wpe,1)))
  output$outlier_note <- renderText({ d<-q |> slice_max(wpe,n=1,with_ties=FALSE); paste("The largest county-industry observation is",d$county,"in",d$state,"(",d$industry,"): ",round(d$wpe,1)," workers per establishment. ",nrow(upper_tail)," records are at or above their industry's 99th percentile. These can represent genuine large facilities; no winsorization was applied. The model uses log workplace size and a 50-job floor.") })
  output$benchmark_note <- renderText({ d<-full_comparison |> filter(is.finite(official)); if(!nrow(d)) return("Official national benchmarks are missing. Run fetch_benchmarks.R (Rscript fetch_benchmarks.R) to download them before submission."); worst<-d |> slice_max(abs(difference),n=1,with_ties=FALSE); paste(nrow(d),"of",nrow(full_comparison),"industries have published national benchmarks. Largest absolute wage discrepancy:",worst$industry,dollar(worst$difference),"(county estimate minus national value). Reported employment coverage:",round(min(d$coverage,na.rm=TRUE),1),"to",round(max(d$coverage,na.rm=TRUE),1),"percent. Suppression and geographic exclusions can explain differences; benchmark comparison never uses the slider cutoff.") })
  
  # --- TAB 2 OUTPUTS (Interactive Explorer, Task 3 & 6+ Charts) --------------
  # TODO: Create a reactive() that filters your cleaned dataset using input$selected_industry / input$min_emp
  # filtered_data <- reactive({ ... })
  all_filtered <- reactive({ d<-q |> filter(emp>=input$min_emp); validate(need(nrow(d)>1,"Lower the employment cutoff.")); d })
  selected <- reactive({ d <- all_filtered() |> filter(industry==input$selected_industry); validate(need(nrow(d)>1,"Not enough counties; lower employment cutoff.")); d })
  summary_data <- reactive(weighted(all_filtered()))
  occupation_data <- reactive({ d <- occ |> filter(family==input$occ_family, is.finite(spread)) |> slice_max(spread,n=12,with_ties=FALSE); validate(need(nrow(d)>0,"No reported pay ranges.")); d })
  output$kpi_total_emp <- renderValueBox({
    # TODO: Compute a dynamic summary KPI from your reactive filtered dataset
    valueBox(comma(sum(selected()$emp)),"Reported employment",color="light-blue",width=NULL)
  })
  output$kpi_weighted_avg <- renderValueBox({
    # TODO (Task 3): Compute your weighted average here (e.g., employment-weighted wage or workplace size)
    valueBox(dollar(weighted.mean(selected()$wage,selected()$emp)),"Employment-weighted weekly pay",color="teal",width=NULL)
  })
  output$kpi_unweighted_med <- renderValueBox({
    # TODO (Task 3): Compute your unweighted geographic median here
    valueBox(dollar(median(selected()$wage)),"Median county weekly wage",color="purple",width=NULL)
  })
  output$task3_table <- renderTable({
    # TODO (Task 3): Group by industry/category and compute unweighted median, weighted average, and % gap
    full_comparison |> transmute(Industry=industry, Counties=counties, Median=round(median), Weighted=round(weighted), `Gap %`=round(gap,1))
  }, digits = 1)
  output$verification_table <- renderTable(full_comparison |> transmute(Industry=industry, `County weighted`=round(weighted), US000=official, Difference=round(difference,2), `Employment coverage %`=round(coverage,1)),digits=2)
  
  # TODO: Replace each placeholder_plot(...) below with your real ggplot2 charts!
  output$chart_1 <- renderPlot({ d<-all_filtered(); validate(need(nrow(d)>1,"Lower cutoff.")); ggplot(d,aes(industry,wage)) +
    geom_violin(aes(fill=industry),scale="width",trim=TRUE,alpha=.65) +
    scale_fill_manual(values=industry_palette,guide="none") +
    scale_x_discrete(labels=short_industry) +
    geom_boxplot(width=.12,outlier.shape=NA) +
    geom_point(data=summary_data(),aes(industry,weighted),color="#d55e00",shape=23,fill="#f59e0b",size=3.5,inherit.aes=FALSE) +
    coord_flip() +
    scale_y_continuous(labels=dollar) +
    chart_labels("County pay by industry",NULL,"Weekly wage (USD)","Orange diamond = employment-weighted mean") +
    theme_bls(10) })
  output$insight_1 <- renderText({ d<-summary_data() |> slice_max(abs(gap),n=1,with_ties=FALSE); req(nrow(d)); paste0(d$industry," has the largest absolute weighted-versus-median percentage gap (",round(d$gap,1),"%). A positive gap is consistent with employment concentrating in higher-paying places, although skew also matters. The verification table uses no slider cutoff.") })
  output$chart_2 <- renderPlot({ggplot(selected(),aes(wage)) +
      geom_histogram(aes(y=after_stat(density)),bins=input$hist_bins,fill="#167d9a",color="white",alpha=.75) +
      geom_density(color="#183653",linewidth=1) +
      geom_vline(xintercept=median(selected()$wage),linetype=2) +
      scale_x_continuous(labels=dollar) +
      chart_labels("Weekly pay distribution","Weekly wage (USD)","Density","Dashed line = county median; curve = estimated density") +
      theme_bls()})
  output$insight_2 <- renderText({ d<-selected(); paste("Middle half of county wages:",dollar(quantile(d$wage,.25)),"to",dollar(quantile(d$wage,.75)),". Mean:",dollar(mean(d$wage)),"; median:",dollar(median(d$wage)),". Differences indicate asymmetry.") })
  states <- reactive(selected() |> group_by(state) |> summarise(wage=weighted.mean(wage,emp),.groups="drop") |> slice_max(wage,n=input$top_n,with_ties=FALSE))
  output$chart_3 <- renderPlot({ggplot(states(),aes(reorder(state,wage),wage)) +
      geom_col(aes(fill=wage),width=.72) +
      scale_fill_gradient(low="#8bd3c7",high="#14665f",guide="none") +
      coord_flip() +
      scale_y_continuous(labels=dollar) +
      chart_labels(paste("Top",nrow(states()),"states in selected industry"),"State","Weighted weekly wage (USD)","Reported counties meeting cutoff") +
      theme_bls()})
  output$insight_3 <- renderText({ d<-states(); paste(d$state[1],"leads the eligible state comparison at",dollar(d$wage[1]),"per week. This is not adjusted for local prices.") })
  output$chart_4 <- renderPlot({d<-occupation_data() |> mutate(job=reorder(str_wrap(occ_title,29),spread)); ggplot(d,aes(y=job)) +
    geom_segment(aes(x=a_pct10,xend=a_pct90,yend=job),color="#999999",linewidth=1) +
    geom_point(aes(x=a_pct10),color="#0072b2",size=2.5) +
    geom_point(aes(x=a_pct90),color="#d55e00",size=2.5) +
    scale_x_continuous(labels=label_dollar(scale=.001,suffix="k")) +
    chart_labels("Largest reported 90/10 pay ratios","Annual wage (USD)",NULL,"Blue = 10th percentile; orange = 90th") +
    theme_bls(10)})
  output$insight_4 <- renderText({d<-occupation_data(); paste(d$occ_title[1],"has the widest ratio in the selected family:",round(d$spread[1],2),"times. Percentiles describe a wage distribution, not guaranteed career progression; top-coded ranges are excluded.")})
  output$chart_5 <- renderPlot({
    d <- selected()
    if (isTRUE(input$same_scale)) {
      # Axis and bubble-size limits come from ALL industries (current employment cutoff),
      # so charts for different industries can be compared directly.
      ref <- all_filtered()
      x_lim <- range(ref$wpe)
      y_lim <- range(ref$wage)
      s_lim <- c(0, max(ref$emp))
      sub   <- "Same axes and bubble sizes for every industry"
    } else {
      x_lim <- NULL; y_lim <- NULL; s_lim <- NULL
      sub   <- "Axes fit the selected industry; tick 'Same scale' in the sidebar to compare industries"
    }
    ggplot(d,aes(wpe,wage,size=emp)) +
      geom_point(alpha=.35,color="#0072b2") +
      scale_x_log10(limits=x_lim) +
      scale_y_continuous(labels=dollar,limits=y_lim) +
      scale_size_area(max_size=7,labels=comma,limits=s_lim) +
      chart_labels("Workplace size and pay","Workers per establishment (log scale)","Weekly wage (USD)",sub) +
      labs(size="Employment") +
      theme_bls()
  })
  output$insight_5 <- renderText({d<-selected(); r<-if(nrow(d)>2 && sd(log(d$wpe))>0 && sd(d$wage)>0) cor(log(d$wpe),d$wage) else NA_real_; paste("Correlation of log workplace size and weekly pay:",round(r,2),". This association does not establish causation.")})
  regional <- reactive(all_filtered() |> group_by(region,industry) |> summarise(wage=weighted.mean(wage,emp),.groups="drop"))
  output$chart_6 <- renderPlot({ggplot(regional(),aes(region,industry,fill=wage)) +
      geom_tile(color="white") +
      geom_text(aes(label=dollar(wage,accuracy=1),color=wage>median(wage)),size=3.2) +
      scale_color_manual(values=c("TRUE"="white","FALSE"="#162f49"),guide="none") +
      scale_fill_viridis_c(option="C",direction=-1,labels=dollar) +
      scale_y_discrete(labels=short_industry) +
      chart_labels("Regional wage patterns","Census region",NULL,"Employment-weighted weekly wages") +
      labs(fill="USD/week") +
      theme_bls(10)})
  output$insight_6 <- renderText({d<-regional() |> slice_max(wage,n=1,with_ties=FALSE); req(nrow(d)); paste(d$industry,"in the",d$region,"has the highest eligible region-industry weighted wage:",dollar(d$wage),". Differences reflect job mix and local labor markets.")})
  
  # Additional exploratory visualizations (Charts 7–9)
  family_filtered <- reactive({d<-family_summary |> filter(jobs>=input$min_jobs);validate(need(nrow(d)>0,"Lower the occupation minimum."));d |> mutate(metric=if(input$gap_metric=="ratio") typical_ratio else typical_gap)})
  output$chart_7 <- renderPlot({d<-family_filtered(); ggplot(d,aes(metric,reorder(str_wrap(family_name,38),metric),fill=metric)) +
    geom_col(width=.72) +
    scale_fill_viridis_c(option="D",guide="none") +
    scale_x_continuous(labels=if(input$gap_metric=="ratio") label_number(suffix="x") else label_dollar()) +
    chart_labels("Which occupational families have the largest pay gaps?",if(input$gap_metric=="ratio") "Median occupational 90/10 wage ratio" else "Median occupational dollar gap (USD/year)","Occupation family","Each detailed occupation receives equal weight; reported ranges only") +
    theme_bls(11)})
  output$insight_7 <- renderText({d<-family_filtered() |> slice_max(metric,n=1,with_ties=FALSE); paste(d$family_name,"leads with a median occupational",if(input$gap_metric=="ratio") paste0("90/10 ratio of ",round(d$metric,2),"x") else paste("dollar gap of",dollar(d$metric)),"across",d$jobs,"reported occupations. This is a median of occupation-level gaps, not a pooled worker wage percentile. Top-coded ranges are omitted.")})
  output$chart_8 <- renderPlot({d<-summary_data(); ggplot(d,aes(y=reorder(short_industry(industry),gap))) +
    geom_segment(aes(x=median,xend=weighted,yend=reorder(short_industry(industry),gap)),linewidth=1.3,color="#a9bacb") +
    geom_point(aes(x=median,color="Typical county"),size=4) +
    geom_point(aes(x=weighted,color="Employment-weighted"),size=4) +
    scale_color_manual(values=c("Typical county"="#4667a5","Employment-weighted"="#d97706")) +
    scale_x_continuous(labels=dollar) +
    chart_labels("How much does workforce size change the picture?","Weekly wage (USD)","Industry","County median versus employment-weighted mean; current employment filter") +
    labs(color=NULL) +
    theme_bls(11)})
  output$insight_8 <- renderText({d<-summary_data() |> slice_max(abs(gap),n=1,with_ties=FALSE);paste(d$industry,"has the largest absolute gap:",dollar(d$median),"for the typical county versus",dollar(d$weighted),"employment-weighted (",round(d$gap,1),"%). The comparison reflects both weighting and the difference between mean and median; it does not isolate weighting alone.")})
  strip_data <- reactive({d<-occ |> filter(family==input$occ_family,is.finite(tot_emp),tot_emp>0);validate(need(nrow(d)>0,"No employment estimates for this family."));d})
  output$chart_9 <- renderPlot({d<-strip_data();ggplot(d,aes(tot_emp,a_median,color=spread)) +
    geom_point(size=3,alpha=.75) +
    scale_x_log10(labels=comma) +
    scale_y_continuous(labels=dollar) +
    scale_color_viridis_c(option="C",na.value="#9ca3af") +
    chart_labels("Occupational employment and typical annual pay","National employment (log scale)","Median annual wage (USD)","Selected SOC family; color represents reported 90/10 ratio") +
    labs(color="90/10 ratio") +
    theme_bls()})
  output$insight_9 <- renderText({d<-strip_data();top<-d |> slice_max(tot_emp,n=1,with_ties=FALSE);paste(top$occ_title,"is the largest reported occupation in this family, with",comma(top$tot_emp),"jobs and a median annual wage of",dollar(top$a_median),". Gray dots indicate unavailable wage ranges.")})
  occ_lookup <- reactive({
    d <- occ |>
      filter(family == input$occ_family) |>
      arrange(desc(a_median)) |>
      transmute(
        Occupation = occ_title,
        Employment = tot_emp,
        `Median annual wage` = a_median,
        `10th percentile` = a_pct10,
        `90th percentile` = a_pct90,
        `90/10 ratio` = round(spread, 2)
      )
    validate(need(nrow(d) > 0, "No occupations reported for this family."))
    d
  })
  output$occ_note <- renderText({
    d <- occ_lookup()
    top  <- d |> slice_max(`Median annual wage`, n = 1, with_ties = FALSE)
    wide <- d |> filter(is.finite(`90/10 ratio`)) |> slice_max(`90/10 ratio`, n = 1, with_ties = FALSE)
    paste0(
      nrow(d), " detailed occupations are reported in this family. ",
      top$Occupation, " has the highest median annual wage (", dollar(top$`Median annual wage`), ")",
      if (nrow(wide)) paste0(", while ", wide$Occupation, " has the widest pay range, with top earners making about ",
                             wide$`90/10 ratio`, " times the lowest-paid tenth.") else ".",
      " Blank values are suppressed or top-coded by BLS and are not estimated."
    )
  })
  output$occ_table <- renderTable({
    occ_lookup() |>
      mutate(
        Employment = comma(Employment),
        across(c(`Median annual wage`, `10th percentile`, `90th percentile`), dollar)
      )
  }, na = "n/a")
  output$download_counties <- downloadHandler(
    filename = function() paste0("counties-", str_replace_all(tolower(input$selected_industry), "[^a-z0-9]+", "-"), ".csv"),
    content = function(file) {
      selected() |>
        transmute(county_fips = county, state, region, industry, employment = emp,
                  establishments = estabs, workers_per_estab = round(wpe, 2),
                  weekly_wage = wage) |>
        write_csv(file)
    }
  )
  output$download_occ <- downloadHandler(
    filename = function() paste0("occupations-soc-", input$occ_family, ".csv"),
    content = function(file) write_csv(occ_lookup(), file)
  )
  output$download_summary <- downloadHandler(filename=function() "industry-wage-summary.csv",content=function(file) write_csv(summary_data(),file))
  
  # --- TAB 3A OUTPUT: STATISTICAL HYPOTHESIS TEST (Task 5A) ------------------
  output$hypothesis_test_table <- renderTable({
    # TODO: Replace with your real t.test(), aov(), chisq.test(), or cor.test() results
    tibble(Metric=c("Test","H0","H1","Sample size","Correlation","t statistic","p-value","Decision at 5%","Conclusion"),Value=c("Pearson correlation: information sector","Population correlation equals zero","Population correlation differs from zero",nrow(test_data),round(unname(my_test$estimate),3),round(unname(my_test$statistic),3),pfmt(my_test$p.value),if(my_test$p.value<.05) "Reject H0" else "Fail to reject H0",if(my_test$p.value<.05) paste("Evidence of a",if(unname(my_test$estimate)>0) "positive" else "negative","linear association (r =",round(unname(my_test$estimate),3),"). This is not a causal result.") else "Insufficient evidence of a linear association."))
  })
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
  my_lm <- lm(wage ~ log(wpe) + industry,data=model_data)
  fit <- broom::glance(my_lm); coefs <- broom::tidy(my_lm); aug <- broom::augment(my_lm)
  # --- END STEP 7 -------------------------------------------------------------
  
  output$kpi_r2 <- renderValueBox(valueBox(paste(round(fit$r.squared,3),"/",round(fit$adj.r.squared,3)),"R² / adjusted R²",color="light-blue",width=NULL))
  output$kpi_n <- renderValueBox(valueBox(comma(fit$nobs),"Model counties × industries",color="teal",width=NULL))
  output$kpi_fstat <- renderValueBox(valueBox(paste(round(fit$statistic,1),"/",pfmt(fit$p.value)),"F statistic / p-value",color="green",width=NULL))
  output$equation <- renderText(paste("Predicted weekly wage =",round(coef(my_lm)[1],2),paste(sprintf("%+.2f × %s",coef(my_lm)[-1],names(coef(my_lm))[-1]),collapse=" "),". Reference:",my_lm$xlevels$industry[1]))
  output$lm_coef_table <- renderTable({
    # TODO: Return broom::tidy(my_lm) with plain-English slope interpretations
    coefs |> transmute(Term=term,Estimate=round(estimate,2),SE=round(std.error,2),t=round(statistic,2),p=pfmt(p.value),Meaning=case_when(term=="(Intercept)"~"Reference industry at one worker per establishment",term=="log(wpe)"~paste("Doubling workplace size is associated with",dollar(estimate*log(2)),"change in weekly wage at fixed industry"),TRUE~"Difference from reference industry at fixed workplace size"))
  })
  prediction <- reactive({
    req(input$pred_wpe, input$pred_industry)
    
    validate(
      need(
        is.finite(input$pred_wpe) && input$pred_wpe > 0,
        "Enter a positive workplace size."
      )
    )
    
    new_data <- data.frame(
      wpe = input$pred_wpe,
      industry = factor(
        input$pred_industry,
        levels = my_lm$xlevels$industry
      )
    )
    
    predict(
      my_lm,
      newdata = new_data,
      interval = "confidence",
      level = 0.95
    )[1, ]
  })
  pred_group <- reactive({
    req(input$pred_industry)
    model_data |> filter(industry == input$pred_industry)
  })
  output$pred_table <- renderTable({
    # TODO: Build a 1-row newdata tibble from input$pred_* and call predict(my_lm, newdata, interval = "confidence")
    p<-prediction(); d<-pred_group(); b<-weighted.mean(d$wage,d$emp); tibble(Metric=c("Predicted weekly wage","95% CI for mean wage","Employment-weighted benchmark","Difference vs benchmark","Input range check"),Value=c(dollar(p[1]),paste(dollar(p[2]),"to",dollar(p[3])),dollar(b),dollar(p[1]-b),if(input$pred_wpe<min(d$wpe)||input$pred_wpe>max(d$wpe)) "Extrapolation: interpret cautiously" else "Within observed range"))})
  output$pred_plot <- renderPlot({p<-prediction(); d<-pred_group(); ggplot(d,aes(wage)) +
    geom_histogram(bins=30,fill="#9ecae1",color="white") +
    geom_vline(xintercept=p[1],color="#d55e00",linewidth=1) +
    geom_vline(xintercept=weighted.mean(d$wage,d$emp),linetype=2,linewidth=1) +
    scale_x_continuous(labels=dollar) +
    chart_labels("Prediction vs reported county wages","Weekly wage (USD)","County count","Orange = prediction; dashed = weighted benchmark") +
    theme_bls()})
  output$pred_note <- renderText({
    p <- prediction(); d <- pred_group()
    b <- weighted.mean(d$wage, d$emp)
    diff <- p[1] - b
    outside <- input$pred_wpe < min(d$wpe) || input$pred_wpe > max(d$wpe)
    paste0(
      "For ", input$pred_industry, " counties with ", input$pred_wpe,
      " workers per establishment, the model predicts about ", dollar(p[1]),
      " per week (95% confidence interval for the average: ", dollar(p[2]), " to ", dollar(p[3]), "). ",
      "That is ", dollar(abs(diff)), if (diff >= 0) " above" else " below",
      " the industry's employment-weighted average of ", dollar(b), ". ",
      "The interval covers the average wage for counties like this, not every individual county; ",
      "the histogram shows how widely actual county wages vary.",
      if (outside) " This workplace size is outside the range seen in the data, so treat the estimate cautiously." else ""
    )
  })
  output$lm_trend_plot <- renderPlot({ggplot(model_data,aes(log(wpe),wage,color=industry)) +
      geom_point(alpha=.15,size=.7) +
      geom_smooth(method="lm",formula=y~x,se=FALSE) +
      facet_wrap(~industry,scales="free_y",ncol=2,labeller=labeller(industry=short_industry)) +
      scale_color_manual(values=industry_palette) +
      guides(color="none") +
      chart_labels("Within-industry linear trends","Log workers per establishment","Weekly wage (USD)") +
      theme_bls(9)})
  output$lm_resid_plot <- renderPlot({ggplot(aug,aes(.fitted,.resid)) +
      geom_point(alpha=.2,color="#0072b2") +
      geom_hline(yintercept=0,linetype=2) +
      geom_smooth(method="loess",formula=y~x,se=FALSE,color="#d55e00") +
      chart_labels("Residuals vs fitted","Fitted weekly wage (USD)","Residual (USD)") +
      theme_bls()})
  output$diagnostic_summary <- renderText({
    bins<-aug |> mutate(band=ntile(.fitted,5)) |> group_by(band) |> summarise(avg=mean(.resid),spread=sd(.resid),.groups="drop")
    ratio<-max(bins$spread)/max(min(bins$spread),.Machine$double.eps)
    largest<-which.max(abs(aug$.resid))
    paste("Residual standard error:",dollar(fit$sigma),". Across five fitted-wage bands, mean residuals range from",dollar(min(bins$avg)),"to",dollar(max(bins$avg)),"; residual SDs range from",dollar(min(bins$spread)),"to",dollar(max(bins$spread)),"(",round(ratio,2),"x).",if(ratio>1.5) "The unequal spread suggests heteroskedasticity; conventional confidence intervals may be unreliable." else "Spread is relatively similar by this descriptive check, but this does not prove constant variance.", "Largest absolute error:",dollar(abs(aug$.resid[largest])),"in county",model_data$county[largest],"(",model_data$industry[largest],"). Band means indicate possible local bias; inspect the smooth curve for nonlinearity.")
  })
  output$qq_plot <- renderPlot({ggplot(aug,aes(sample=.std.resid)) +
      stat_qq(alpha=.35,color="#167d9a") +
      stat_qq_line(color="#d97706",linewidth=1) +
      chart_labels("Normal Q-Q plot","Theoretical normal quantile","Standardized residual quantile","Tail departures suggest non-normal residuals") +
      theme_bls()})
  output$qq_note <- renderText({z<-aug$.std.resid;paste(round(100*mean(abs(z)>2,na.rm=TRUE),1),"% of standardized residuals exceed 2 in absolute value (approximately 4.6% under a standard normal distribution). Tail departures or unequal spread can affect conventional inference.")})
  output$coef_plot <- renderPlot({d<-broom::tidy(my_lm,conf.int=TRUE) |> filter(term!="(Intercept)") |> mutate(term=str_wrap(str_remove(term,"^industry"),30));ggplot(d,aes(estimate,reorder(term,estimate))) +
    geom_vline(xintercept=0,linetype=2,color="#94a3b8") +
    geom_segment(aes(x=conf.low,xend=conf.high,yend=reorder(term,estimate)),linewidth=1,color="#167d9a") +
    geom_point(size=3,color="#d97706") +
    scale_x_continuous(labels=dollar) +
    chart_labels("Estimated associations and uncertainty","Coefficient estimate (USD/week)","Model term","Conventional 95% coefficient confidence intervals; different predictor units") +
    theme_bls()})
  output$coef_note <- renderText({b<-coef(my_lm)[["log(wpe)"]];paste("Holding industry fixed, doubling workplace size corresponds to a predicted weekly wage change of",dollar(b*log(2)),". Industry coefficients compare against",my_lm$xlevels$industry[1],"at equal workplace size. These are associations, not causal effects.")})
}
# ==============================================================================
# 4. LAUNCH THE APP
# ==============================================================================
shinyApp(ui, server)

