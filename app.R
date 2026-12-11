# ==============================================================================
# FINAL PROJECT: "WHERE WORK PAYS" - U.S. WAGES, INFLATION & GEOGRAPHY
# 3-Tab R Shiny Data Story (app.R), built on the provided 3-tab starter template
# ==============================================================================
# How to run this app:
#   0. Install R (>= 4.1.0) and the packages listed in README.md (once, in the R Console)
#   1. Download the BLS CSVs into data/ (once, in Terminal): Rscript fetch_bls_data.R
#   2. Keep this file named app.R right next to the data/ folder
#   3. Launch: click "Run App" in RStudio, or run shiny::runApp() in the R Console
#
# Layout (top to bottom): STEP 1 cleaning -> STEP 2 hypothesis tests -> UI (STEP 3-5)
#   -> server: EDA outputs first (STEP 6), lm() model LAST (STEP 7)

library(shiny)
library(shinydashboard)
library(tidyverse)
library(lubridate)
library(scales)
library(broom)
library(ggridges)

# Shared colorblind-safe ggplot2 theme (from the starter template)
theme_bls <- function(base_size = 12) {
  theme_minimal(base_size = base_size) +
    theme(
      plot.title       = element_text(face = "bold", size = base_size + 1.5, margin = margin(b = 4)),
      plot.subtitle    = element_text(color = "#4a5568", size = base_size - 0.8, margin = margin(b = 8)),
      plot.caption     = element_text(color = "#718096", size = base_size - 2.5, hjust = 0, margin = margin(t = 8)),
      panel.grid.minor = element_blank(),
      strip.text       = element_text(face = "bold", size = base_size - 0.8),
      legend.position  = "top",
      plot.title.position = "plot",
      plot.margin      = margin(10, 18, 10, 10)
    )
}

# Helper placeholder plot (from the starter template)
placeholder_plot <- function(msg) {
  ggplot() +
    annotate("text", x = 0.5, y = 0.5, label = msg, size = 4.5, color = "#718096", fontface = "italic") +
    theme_void()
}

# Caption, number formatting and auto-wrapping helpers for chart text
bls_caption <- "Source: U.S. Bureau of Labor Statistics"
dollar1  <- function(x) dollar(x, accuracy = 1)
wrap_lab <- function(x, width = 60) str_wrap(x, width = width)

plot_px <- function(session, id, default = 600) {
  w <- session$clientData[[paste0("output_", id, "_width")]]
  if (is.null(w) || w <= 0) default else w
}
fit_text <- function(w) list(
  title    = function(x) str_wrap(x, width = max(30, floor(w / 10.5))),
  subtitle = function(x) str_wrap(x, width = max(40, floor(w / 7.8))),
  base     = if (w < 520) 10.5 else 12
)

# Ready-to-use lookup table: 2-digit State FIPS -> postal abbreviation & U.S. Census Region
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

# ==== STEP 1: Load, audit, clean & engineer features (runs once at startup) ====

# Relative paths only; the app never calls the BLS API
ts_raw <- read_csv("data/bls_timeseries.csv", show_col_types = FALSE)

# Read FIPS as text so "01001" keeps its leading zero
qcew_raw <- read_csv(
  "data/bls_qcew_county.csv",
  col_types = cols(area_fips = col_character(), industry_code = col_character(),
                   .default = col_guess()),
  show_col_types = FALSE
)

oews_nat <- read_csv(
  "data/bls_oews_national.csv",
  col_types = cols(area = col_character(), occ_code = col_character(), .default = col_guess()),
  show_col_types = FALSE
)

# Official BLS US000 / statewide rows for the Task 3 check (optional file)
benchmark_path <- "data/bls_qcew_benchmarks.csv"
qcew_bench <- if (file.exists(benchmark_path)) {
  read_csv(benchmark_path,
           col_types = cols(area_fips = col_character(), industry_code = col_character(),
                            level = col_character(), .default = col_guess()),
           show_col_types = FALSE)
} else {
  NULL
}

# --- Time series ---
# Audit: all NAs are Oct 2025 (2025 lapse in appropriations)
ts_na_cells <- ts_raw |> filter(is.na(value))
ts_na_dates <- ts_na_cells |> distinct(date) |> pull(date)
ts_gap_note <- ts_na_cells |>
  filter(!is.na(footnotes)) |>
  mutate(footnotes = str_remove(footnotes, "\\.$")) |>
  distinct(footnotes) |>
  pull(footnotes) |>
  paste(collapse = "; ")

# Long -> wide (one column per series); arrange(date) is required before lag()
ts_wide <- ts_raw |>
  select(date, metric, value) |>
  pivot_wider(names_from = metric, values_from = value) |>
  arrange(date)

# Real wages are expressed in Dec 2025 dollars
cpi_base_date <- max(ts_wide$date)
cpi_base      <- ts_wide |> filter(date == cpi_base_date) |> pull(CPI_All_Items)

# Oct 2025 NA row is KEPT so lag(x, 12) still compares the same calendar month
ts_wide <- ts_wide |>
  mutate(
    Real_Wage        = Avg_Hourly_Earnings_Private * (cpi_base / CPI_All_Items),
    quits_to_layoffs = JOLTS_Quits_k / JOLTS_Layoffs_Discharges_k,
    wage_yoy_pct     = 100 * (Avg_Hourly_Earnings_Private / lag(Avg_Hourly_Earnings_Private, 12) - 1),
    cpi_yoy_pct      = 100 * (CPI_All_Items / lag(CPI_All_Items, 12) - 1),
    cpi_mom_pct      = 100 * (CPI_All_Items / lag(CPI_All_Items, 1) - 1),
    real_wage_yoy_pct = 100 * (Real_Wage / lag(Real_Wage, 12) - 1),
    year  = year(date),
    month = month(date, label = TRUE, abbr = TRUE),   # ordered factor: Jan..Dec on the heatmap
    era   = case_when(
      year <= 2019 ~ "2015-2019",
      year == 2020 ~ "2020",
      year <= 2023 ~ "2021-2023",
      TRUE         ~ "2024-2025"
    )
  )

# Readable legend labels
ts_labels <- c(
  Avg_Hourly_Earnings_Private = "Avg Hourly Earnings (Private)",
  CPI_All_Items               = "CPI: All Items",
  CPI_Core_Ex_Food_Energy     = "CPI: Core (ex Food & Energy)",
  CPI_Food                    = "CPI: Food",
  CPI_Shelter                 = "CPI: Shelter",
  CPI_Energy                  = "CPI: Energy",
  JOLTS_Job_Openings_k        = "Job Openings (k)",
  JOLTS_Hires_k               = "Hires (k)",
  JOLTS_Quits_k               = "Quits (k)",
  JOLTS_Layoffs_Discharges_k  = "Layoffs & Discharges (k)",
  quits_to_layoffs            = "Quits / Layoffs ratio"
)

# --- QCEW county wages ---
# Audit counts for Tab 1 (rows removed below)
qcew_noncounty <- qcew_raw |> filter(str_detect(area_fips, "(000|999)$"))
qcew_territory <- qcew_raw |> filter(!str_detect(area_fips, "(000|999)$"),
                                     str_sub(area_fips, 1, 2) > "56")
qcew_nonpos    <- qcew_raw |> filter(annual_avg_emplvl <= 0 | annual_avg_estabs <= 0 |
                                       annual_avg_wkly_wage <= 0)

qcew_clean <- qcew_raw |>
  filter(
    !str_detect(area_fips, "(000|999)$"),                                   # drop statewide / unknown-county rows
    str_sub(area_fips, 1, 2) <= "56",                                       # 50 states + DC (no PR, VI)
    annual_avg_emplvl > 0, annual_avg_estabs > 0, annual_avg_wkly_wage > 0  # safe for log() and ratios
  ) |>
  mutate(
    state_fips        = str_sub(area_fips, 1, 2),
    industry_clean    = str_replace_all(industry_label, "_", " "),
    industry_clean    = str_replace(industry_clean, "Information Tech Media", "Information / Tech & Media"),
    industry_clean    = str_replace(industry_clean, "Healthcare Social Assistance", "Healthcare & Social Assistance"),
    industry_clean    = str_replace(industry_clean, "Finance Insurance", "Finance & Insurance"),
    workers_per_estab = annual_avg_emplvl / annual_avg_estabs,   # average workplace size
    log_wage          = log(annual_avg_wkly_wage)
  ) |>
  left_join(state_lookup, by = join_by(state_fips))               # adds state_abbr + region

# "Total All Industries" aggregates the others, so it is excluded from tests and the model
qcew_private <- qcew_clean |> filter(industry_label != "Total_All_Industries")

industry_choices <- qcew_clean |>
  distinct(industry_clean) |>
  arrange(industry_clean) |>
  pull(industry_clean)
private_choices <- industry_choices[industry_choices != "Total All Industries"]

# Healthcare has fewer counties than Retail because of disclosure suppression
qcew_county_counts <- qcew_clean |> count(industry_clean, name = "counties")

# --- OEWS national ---
# Audit: summing all 5 nested o_group levels overcounts workers ~5x
oews_total_all_levels <- sum(oews_nat$tot_emp, na.rm = TRUE)
oews_total_detailed   <- oews_nat |> filter(o_group == "detailed") |> pull(tot_emp) |> sum(na.rm = TRUE)
oews_total_official   <- oews_nat |> filter(o_group == "total") |> pull(tot_emp)

# 2-digit SOC family names, used to filter the dumbbell chart
oews_major <- oews_nat |>
  filter(o_group == "major") |>
  transmute(soc_major = str_sub(occ_code, 1, 2),
            major_title = str_remove(occ_title, " Occupations$"))

# Use ONE o_group level (detailed) so no worker is counted twice
oews_detailed <- oews_nat |>
  filter(o_group == "detailed") |>
  mutate(soc_major = str_sub(occ_code, 1, 2)) |>
  left_join(oews_major, by = join_by(soc_major)) |>
  mutate(
    spread_ratio  = a_pct90 / a_pct10,               # NA when a_pct90 is top-coded
    pay_gap       = a_pct90 - a_pct10,
    pay_skew      = (a_mean - a_median) / a_median,
    top_coded     = is.na(a_pct90) & !is.na(a_pct10),
    occ_short     = str_trunc(occ_title, 38)
  )

# Audit: non-2,080-hour jobs (NA hourly), top-coded / suppressed annual wages
oews_na_h_median <- sum(is.na(oews_detailed$h_median))
oews_na_a_median <- sum(is.na(oews_detailed$a_median))
oews_top_coded   <- sum(oews_detailed$top_coded)

soc_family_choices <- c("All occupation families", sort(unique(oews_detailed$major_title)))

# --- County map polygons, keyed by 5-digit FIPS ---
# 'maps' is optional: if it is not installed, only Chart 6 shows a message
has_maps <- requireNamespace("maps", quietly = TRUE)

if (has_maps) {
  county_fips_lookup <- maps::county.fips |>
    as_tibble() |>
    mutate(fips = str_pad(fips, 5, pad = "0"),
           polyname = str_remove(polyname, ":.*$")) |>
    distinct(polyname, fips)

  county_map <- map_data("county") |>
    as_tibble() |>
    mutate(polyname = paste(region, subregion, sep = ",")) |>
    left_join(county_fips_lookup, by = join_by(polyname))

  state_map <- map_data("state") |> as_tibble()
}

# Small-area noise vs. real large-employer extremes (for the audit table)
small_rows <- qcew_clean |> filter(annual_avg_emplvl < 50)
small_top  <- small_rows |> slice_max(annual_avg_wkly_wage, n = 1, with_ties = FALSE)
wage_top   <- qcew_clean |> slice_max(annual_avg_wkly_wage, n = 1, with_ties = FALSE)
wpe_top    <- qcew_clean |> slice_max(workers_per_estab, n = 1, with_ties = FALSE)

# --- Tab 1 tables (every number computed from the data) ---
audit_tbl <- tibble(
  `Audit Check` = c(
    "Time series: missing values",
    "Time series: shape",
    "QCEW: leading zeros",
    "QCEW: non-county 000/999 rows dropped",
    "QCEW: territory rows (FIPS > 56) dropped",
    "QCEW: non-positive values",
    "QCEW: clean county rows kept",
    "OEWS: o_group double-counting",
    "OEWS: top-coded / suppressed wages",
    "Small-area outlier noise"
  ),
  Result = c(
    sprintf("%d NA cells, all at %s (%d CPI series + unemployment). Footnote: \"%s\". Kept as NA (not dropped) so lag(value, 12) stays aligned; masked in YoY/real-wage charts and labelled 'n/a' on the heatmap.",
            nrow(ts_na_cells), format(ts_na_dates, "%b %Y"), nrow(ts_na_cells) - 1,
            str_trunc(ts_gap_note, 60)),
    sprintf("%s long rows (date x metric x value) -> pivot_wider() -> %d months x %d series; M13 annual rows already removed by fetch script.",
            comma(nrow(ts_raw)), nrow(ts_wide), n_distinct(ts_raw$metric)),
    "area_fips read with col_character() so \"01001\" is not coerced to 1001.",
    sprintf("%d rows matched the end-anchored regex (000|999)$ (statewide totals / unknown counties).", nrow(qcew_noncounty)),
    sprintf("%d rows for Puerto Rico (72) and U.S. Virgin Islands (78).", nrow(qcew_territory)),
    sprintf("%d rows with zero employment, establishments or wage (guarded before log/ratios).", nrow(qcew_nonpos)),
    sprintf("%s of %s raw rows kept across %d industries; Healthcare reports only %d counties vs. %d for Retail (county-level disclosure suppression).",
            comma(nrow(qcew_clean)), comma(nrow(qcew_raw)), n_distinct(qcew_clean$industry_clean),
            qcew_county_counts$counties[qcew_county_counts$industry_clean == "Healthcare & Social Assistance"],
            qcew_county_counts$counties[qcew_county_counts$industry_clean == "Retail Trade"]),
    sprintf("Summing tot_emp over all 5 nested o_group levels gives %.0fM workers vs. the real %.0fM (official total row: %.0fM). Every chart filters to ONE level (detailed).",
            oews_total_all_levels / 1e6, oews_total_detailed / 1e6, oews_total_official / 1e6),
    sprintf("Among %d detailed occupations: %d have NA a_pct90 (top-coded, e.g. CEOs), %d have NA a_median (e.g. surgeons, actors), %d have NA h_median (non-2,080-hour jobs). Annual columns used; NAs dropped per chart.",
            nrow(oews_detailed), oews_top_coded, oews_na_a_median, oews_na_h_median),
    sprintf("%s county-industry rows have < 50 workers (e.g. FIPS %s, %s, paying %s/wk); the 'Minimum County Employment' slider (default 50) trims these from the violin, ridgeline, map and KPIs. The overall extremes (%s/wk in FIPS %s, %s workers; %.0f workers per site in FIPS %s) are large real employers, not noise, so they are kept.",
            comma(nrow(small_rows)), small_top$area_fips, small_top$industry_clean, dollar(small_top$annual_avg_wkly_wage),
            dollar(wage_top$annual_avg_wkly_wage), wage_top$area_fips, comma(wage_top$annual_avg_emplvl),
            wpe_top$workers_per_estab, wpe_top$area_fips)
  )
)

features_tbl <- tibble(
  Feature = c("Real_Wage", "quits_to_layoffs", "wage_yoy_pct / cpi_yoy_pct", "workers_per_estab",
              "spread_ratio & pay_gap", "pay_skew", "Weighted-vs-Unweighted Gap (%)", "Index = 100 series"),
  Formula = c(
    sprintf("Avg_Hourly_Earnings_Private * (CPI_%s / CPI_All_Items)", format(cpi_base_date, "%b %Y")),
    "JOLTS_Quits_k / JOLTS_Layoffs_Discharges_k",
    "100 * (value / lag(value, 12) - 1)",
    "annual_avg_emplvl / annual_avg_estabs",
    "a_pct90 / a_pct10  and  a_pct90 - a_pct10",
    "(a_mean - a_median) / a_median",
    "100 * (weighted_avg / unweighted_median - 1)",
    "100 * value / first_value_in_window"
  ),
  Meaning = c(
    sprintf("Hourly pay in constant %s dollars: does a paycheck buy more than it used to?", format(cpi_base_date, "%b %Y")),
    "Worker bargaining power: > 1 means workers quit faster than they are laid off.",
    "Year-over-year growth vs. the same calendar month (removes seasonality).",
    "Average workplace size: 1,000 workers across 50 stores = 20 per business.",
    "Career upside: how many times (and dollars) more the top 10% earn than the bottom 10%.",
    "Top-heaviness: a few very high earners pull the mean above the median.",
    "Geographic concentration of pay: typical worker vs. typical county.",
    "Rescales mixed units so every line starts at 100 at the start of the selected window."
  )
)

# --- Task 3: typical county (unweighted median) vs typical worker (employment-weighted) ---
task3_summary <- function(df) {
  df |>
    group_by(industry_clean) |>
    summarize(
      counties          = n(),
      total_employment  = sum(annual_avg_emplvl),
      total_wages       = sum(total_annual_wages),
      unweighted_median = median(annual_avg_wkly_wage),
      unweighted_mean   = mean(annual_avg_wkly_wage),
      weighted_avg      = sum(total_annual_wages) / (52 * sum(annual_avg_emplvl)),   # payroll / worker-weeks
      .groups = "drop"
    ) |>
    mutate(gap_pct = 100 * (weighted_avg / unweighted_median - 1)) |>
    arrange(desc(gap_pct))
}

task3_all <- task3_summary(qcew_clean)   # all clean counties, no employment floor

# Verify against BLS official US000 national totals
bench_national <- if (!is.null(qcew_bench)) {
  qcew_bench |>
    filter(level == "national") |>
    mutate(industry_clean = str_replace_all(industry_label, "_", " "),
           industry_clean = str_replace(industry_clean, "Information Tech Media", "Information / Tech & Media"),
           industry_clean = str_replace(industry_clean, "Healthcare Social Assistance", "Healthcare & Social Assistance"),
           industry_clean = str_replace(industry_clean, "Finance Insurance", "Finance & Insurance")) |>
    select(industry_clean, bls_us000_wkly_wage = annual_avg_wkly_wage,
           bls_us000_emplvl = annual_avg_emplvl, bls_us000_wages = total_annual_wages)
} else {
  tibble(industry_clean = character(), bls_us000_wkly_wage = numeric(), bls_us000_emplvl = numeric(),
         bls_us000_wages = numeric())
}

task3_all <- task3_all |>
  left_join(bench_national, by = join_by(industry_clean)) |>
  mutate(diff_vs_us000_pct = 100 * (weighted_avg / bls_us000_wkly_wage - 1),
         emp_coverage_pct  = 100 * total_employment / bls_us000_emplvl,
         # Implied weekly wage of everything BLS counts but our file excludes
         # (suppressed counties, unknown-county 999 rows, territories)
         excluded_wkly_wage = (bls_us000_wages - total_wages) / (52 * (bls_us000_emplvl - total_employment)))

filter_choices <- industry_choices

# ==== STEP 2: Hypothesis tests ====

anova_fit  <- aov(log_wage ~ industry_clean, data = qcew_private)
anova_tidy <- tidy(anova_fit)
anova_F    <- anova_tidy$statistic[1]
anova_p    <- anova_tidy$p.value[1]
anova_df1  <- anova_tidy$df[1]
anova_df2  <- anova_tidy$df[2]
anova_group_means <- qcew_private |>
  group_by(industry_clean) |>
  summarize(geo_mean_wage = exp(mean(log_wage)), n = n(), .groups = "drop") |>
  arrange(desc(geo_mean_wage))

era_early <- ts_wide |> filter(year <= 2019, !is.na(Real_Wage)) |> pull(Real_Wage)
era_late  <- ts_wide |> filter(year >= 2021, !is.na(Real_Wage)) |> pull(Real_Wage)
ttest_fit  <- t.test(era_late, era_early)
ttest_tidy <- tidy(ttest_fit)
real_wage_diff <- mean(era_late) - mean(era_early)

decision_at_05 <- function(p) if (p < 0.05) "Reject H0 (p < 0.05)" else "Fail to reject H0 (p >= 0.05)"
fmt_p <- function(p) if (p < 0.001) "p < 0.001" else sprintf("p = %.3f", p)

hypothesis_tbl <- tibble(
  Item = c("Research question", "Test", "Variables / groups", "Sample size",
           "H0 (null)", "H1 (alternative)", "Test statistic", "p-value",
           "Decision at alpha = 0.05", "Plain-English conclusion"),
  `Test A: One-way ANOVA (county wages by industry)` = c(
    "Do county-level weekly wages differ across private industries?",
    "One-way ANOVA, aov(log(annual_avg_wkly_wage) ~ industry_clean)",
    sprintf("log(weekly wage) across %d industries: %s", n_distinct(qcew_private$industry_clean),
            paste(private_choices, collapse = ", ")),
    sprintf("N = %s county-industry rows (2024, 50 states + DC)", comma(nrow(qcew_private))),
    "The average (log) weekly wage is the same in every industry - industry does not matter.",
    "At least one industry pays a different average weekly wage than the others.",
    sprintf("F(%d, %d) = %s", anova_df1, anova_df2, comma(anova_F, accuracy = 0.1)),
    fmt_p(anova_p),
    decision_at_05(anova_p),
    sprintf("Industry explains a large share of county wage differences: the typical (geometric-mean) county pays %s/week in %s but only %s/week in %s. A gap this large across %s county-industry rows is essentially impossible under random chance (%s).",
            dollar1(anova_group_means$geo_mean_wage[1]), anova_group_means$industry_clean[1],
            dollar1(anova_group_means$geo_mean_wage[nrow(anova_group_means)]),
            anova_group_means$industry_clean[nrow(anova_group_means)],
            comma(nrow(qcew_private)), fmt_p(anova_p))
  ),
  `Test B: Welch two-sample t-test (real wages by era)` = c(
    "Did inflation-adjusted hourly pay change between 2015-2019 and 2021-2025?",
    "Welch two-sample t-test, t.test(Real_Wage[2021-2025], Real_Wage[2015-2019])",
    sprintf("Real_Wage (constant %s dollars) in two eras", format(cpi_base_date, "%b %Y")),
    sprintf("n = %d months (2015-2019) vs. n = %d months (2021-2025; Oct 2025 NA dropped)",
            length(era_early), length(era_late)),
    "Average real hourly pay was the same in both eras - no change in purchasing power.",
    "Average real hourly pay differs between the two eras.",
    sprintf("t = %.2f, df = %.1f, 95%% CI of difference [%s, %s]",
            ttest_tidy$statistic, ttest_tidy$parameter,
            dollar(ttest_tidy$conf.low, accuracy = 0.01), dollar(ttest_tidy$conf.high, accuracy = 0.01)),
    fmt_p(ttest_tidy$p.value),
    decision_at_05(ttest_tidy$p.value),
    sprintf("After adjusting for inflation into %s dollars, average hourly pay was %s/hr higher in 2021-2025 (%s) than in 2015-2019 (%s): paychecks really do buy more now, and the gap is far too large to be explained by random month-to-month noise (%s).",
            format(cpi_base_date, "%b %Y"), dollar(real_wage_diff, accuracy = 0.01),
            dollar(mean(era_late), accuracy = 0.01), dollar(mean(era_early), accuracy = 0.01),
            fmt_p(ttest_tidy$p.value))
  )
)

# ==== 3. USER INTERFACE (UI) - 3-TAB LAYOUT WITH PRE-BUILT CSS ====
ui <- dashboardPage(
  skin = "blue",

  dashboardHeader(title = "Where Work Pays (BLS)", titleWidth = 260),

  dashboardSidebar(
    width = 260,
    div(class = "sidebar-section-label", "Navigation"),
    sidebarMenu(
      id = "tabs",
      menuItem("Overview & Data Audit", tabName = "overview", icon = icon("info-circle")),
      menuItem("Data Story & Charts",    tabName = "charts",  icon = icon("chart-bar")),
      menuItem("Test, lm() & Predictor", tabName = "model",   icon = icon("calculator"))
    ),

    # --- Sidebar Filters for Tab 2 (Charts) - STEP 4A ---
    conditionalPanel(
      condition = "input.tabs == 'charts'",
      div(
        class = "sidebar-filter-card",
        div(class = "sidebar-card-title", icon("sliders-h"), " County Wage Filters (Charts 1, 5, 6 & KPIs)"),
        selectInput("selected_industry", "Industry (QCEW sector)", choices = industry_choices,
                    selected = "Information / Tech & Media"),
        sliderInput("min_emp", "Minimum County Employment", min = 0, max = 5000, value = 50, step = 50),
        selectizeInput("ridge_states", "States for Ridgeline (Chart 5)",
                       choices = sort(state_lookup$state_abbr),
                       selected = c("CA", "TX", "NY", "OH", "MI", "FL"), multiple = TRUE,
                       options = list(maxItems = 8))
      ),
      div(
        class = "sidebar-filter-card",
        div(class = "sidebar-card-title", icon("clock"), " Time-Series Filters (Charts 2, 3 & 7)"),
        sliderInput("year_range", "Year Window", min = 2015, max = 2025, value = c(2015, 2025), sep = ""),
        checkboxGroupInput("cpi_series", "CPI Categories vs. Wages (Chart 2)",
                           choices = c("All Items" = "CPI_All_Items", "Shelter" = "CPI_Shelter",
                                       "Food" = "CPI_Food", "Energy" = "CPI_Energy",
                                       "Core" = "CPI_Core_Ex_Food_Energy"),
                           selected = c("CPI_All_Items", "CPI_Shelter", "CPI_Food", "CPI_Energy")),
        radioButtons("heat_metric", "Calendar Heatmap Metric (Chart 3)",
                     choices = c("Unemployment rate (%)" = "Unemployment_Rate_Pct",
                                 "CPI month-over-month (%)" = "cpi_mom_pct",
                                 "Quits / Layoffs ratio" = "quits_to_layoffs"))
      ),
      div(
        class = "sidebar-filter-card",
        div(class = "sidebar-card-title", icon("briefcase"), " Occupation Filter (Chart 4)"),
        selectInput("soc_family", "Occupation Family (2-digit SOC)", choices = soc_family_choices),
        sliderInput("dumbbell_n", "Occupations to Show", min = 8, max = 20, value = 14, step = 1)
      )
    ),

    # --- Sidebar Note for Tab 3 (Model) ---
    conditionalPanel(
      condition = "input.tabs == 'model'",
      div(
        class = "sidebar-filter-card",
        div(class = "sidebar-card-title", icon("chart-line"), " Task 5 Model Summary"),
        p("Two hypothesis tests (ANOVA + t-test), then a log-linear lm() of county weekly wages fit once per session. Use the prediction box to score a hypothetical county.",
          style = "font-size: 12px; color: #475569; margin-bottom: 0;")
      )
    ),

    div(
      class = "sidebar-footer-note",
      "Source: U.S. Bureau of Labor Statistics (BLS) - CPI, CES, LAUS, JOLTS, QCEW 2024, OEWS May 2024."
    )
  ),

  dashboardBody(

    # PRE-BUILT RESPONSIVE CSS & JS (from the starter template)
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
          min-width: 400px;
          width: 100%;
          height: auto !important;
          display: block;
        }
        .insight-text { margin-top: 8px; color: #4a5568; }
        .audit-table td { font-size: 12.5px; vertical-align: top; }
      ")),
      tags$script(HTML("
        $(document).on('click', '.sidebar-toggle', function() {
          setTimeout(function() { $(window).trigger('resize'); }, 350);
        });
      "))
    ),

    tabItems(

      # ===== TAB 1: OVERVIEW & DATA AUDIT (Task 1 & Task 2) - STEP 3 =====
      tabItem(
        tabName = "overview",
        fluidRow(
          box(
            width = 12, status = "primary",
            h3("Where Work Pays: U.S. Wages, Inflation & Geography (2015-2025)",
               style = "margin-top: 0; font-weight: 600;"),
            p(tags$b("Focus lens: "), "Wages, Inflation & Geography. Three BLS datasets are combined: ",
              tags$code("bls_timeseries.csv"), " (monthly CPI, private-sector hourly earnings, unemployment and JOLTS turnover, 2015-2025), ",
              tags$code("bls_qcew_county.csv"), " (2024 annual employment and weekly wages for U.S. counties (50 states + DC) in Retail, Information/Tech, Healthcare, Finance & Insurance, and the all-industry total), and ",
              tags$code("bls_oews_national.csv"), " (May 2024 wage percentiles for 831 detailed occupations). ",
              "The story moves from the national paycheck-vs-prices question, to how unevenly pay is spread across the map, to a model that predicts a county's weekly wage.",
              style = "color: #4a5568;"),
            p(tags$b("Research questions:"), style = "margin-bottom: 4px;"),
            tags$ol(
              tags$li("Did private-sector hourly pay keep pace with inflation from 2015 to 2025, and which CPI categories (shelter, food, energy) outran wages?"),
              tags$li("How much more does the 'typical worker' earn than the 'typical county' pays in each industry - i.e., how geographically concentrated is high-wage work?"),
              tags$li("Where are high- and low-wage counties clustered, and do county weekly wages differ significantly across industries?"),
              tags$li("Which occupations offer the widest entry-level (10th pct) to senior (90th pct) pay range?"),
              tags$li("Can a county's weekly wage be predicted from its industry, number of business establishments, and average workplace size?")
            )
          )
        ),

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
            p("All cleaning runs once at the top of app.R before ui/server. Each row below is computed live from the CSVs, not typed in."),
            div(class = "audit-table", tableOutput("audit_table"))
          ),
          box(
            title = "Engineered Features Summary (Task 2)",
            status = "success", solidHeader = TRUE, width = 6,
            p("Derived columns built with mutate() on the pivoted-wide time series and the cleaned county/occupation tables."),
            div(class = "audit-table", tableOutput("features_table"))
          )
        )
      ),

      # ===== TAB 2: INTERACTIVE DATA STORY & CHARTS (Task 3 + Task 4) - STEP 4B =====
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
            title = "Chart 1 (Task 3): Violin + Boxplot of County Weekly Wages + Weighted Mean",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("chart_1", height = 430),
            uiOutput("insight_1")
          ),
          box(
            title = "Task 3 Summary Table: Typical County vs. Typical Worker (all counties, no floor)",
            status = "info", solidHeader = TRUE, width = 6,
            div(class = "audit-table", tableOutput("task3_table")),
            uiOutput("task3_note")
          )
        ),

        # Charts 2 & 3
        fluidRow(
          box(
            title = "Chart 2: Indexed Line Chart - Are Wages Keeping Pace with Inflation? (Index = 100 at window start)",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("chart_2", height = 370),
            uiOutput("insight_2")
          ),
          box(
            title = "Chart 3: Calendar Heatmap (Year x Month) - Seasonality & Shocks",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("chart_3", height = 370),
            uiOutput("insight_3")
          )
        ),

        # Charts 4 & 5
        fluidRow(
          box(
            title = "Chart 4: Dumbbell Plot - Entry-Level (10th pct) to Senior (90th pct) Annual Pay by Occupation",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("chart_4", height = 400),
            uiOutput("insight_4")
          ),
          box(
            title = "Chart 5: Ridgeline Plot - County Wage Distributions by State",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("chart_5", height = 400),
            uiOutput("insight_5")
          )
        ),

        # Chart 6: County choropleth map
        fluidRow(
          box(
            title = "Chart 6: County Choropleth Map - Where Are High- and Low-Wage Counties?",
            status = "primary", solidHeader = TRUE, width = 12,
            plotOutput("chart_6", height = 460),
            uiOutput("insight_6")
          )
        ),

        # Chart 7: Faceted small multiples
        fluidRow(
          box(
            title = "Chart 7: Small Multiples - JOLTS Openings, Hires, Quits, Layoffs & the Quits/Layoffs Ratio",
            status = "primary", solidHeader = TRUE, width = 12,
            plotOutput("chart_7", height = 300),
            uiOutput("insight_7")
          )
        )
      ),

      # ===== TAB 3: HYPOTHESIS TESTS, LINEAR MODEL (lm) & LIVE PREDICTOR (Task 5) - STEP 5 =====
      tabItem(
        tabName = "model",

        # Task 5A: Statistical Hypothesis Tests
        fluidRow(
          box(
            title = "Task 5A: Statistical Hypothesis Tests (one-way ANOVA + Welch t-test)",
            status = "warning", solidHeader = TRUE, width = 12,
            p("Both tests run once at startup (STEP 2 at the top of app.R). Test A formalizes Chart 1/5/6; Test B formalizes Chart 2."),
            div(class = "audit-table", tableOutput("hypothesis_test_table"))
          )
        ),

        # Task 5B: Model Rationale & Goodness-of-Fit KPIs
        fluidRow(
          box(
            width = 12, status = "primary",
            h3("Task 5B: Linear Regression Model (lm) & Live Predictor", style = "margin-top: 0; font-weight: 600;"),
            uiOutput("model_rationale")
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
            selectInput("pred_industry", "Industry (QCEW private sector)", choices = private_choices,
                        selected = "Information / Tech & Media"),
            numericInput("pred_estabs", "Number of Establishments in the County", value = 200, min = 1, max = 50000),
            sliderInput("pred_wpe", "Average Workers per Establishment", min = 1, max = 100, value = 12, step = 1),
            p("Tip: a rural county might have 20 establishments of 6 workers; a metro core might have 5,000 establishments of 25.",
              style = "font-size: 12px; color: #64748b;")
          ),
          box(
            title = "Live Prediction & Benchmark Comparison",
            status = "primary", solidHeader = TRUE, width = 8,
            plotOutput("pred_plot", height = 340),
            tableOutput("pred_table")
          )
        ),

        # Coefficient Table + Trend & Residual Diagnostics
        fluidRow(
          box(
            title = "OLS Coefficient Table (broom::tidy) with Plain-English Interpretation",
            status = "info", solidHeader = TRUE, width = 12,
            div(class = "audit-table", tableOutput("lm_coef_table"))
          )
        ),

        fluidRow(
          box(
            title = "Linear Trend Plot (geom_smooth(method = 'lm'))",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("lm_trend_plot", height = 400),
            uiOutput("insight_trend")
          ),
          box(
            title = "Residual Diagnostic Plot (Residuals vs. Fitted)",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("lm_resid_plot", height = 400),
            uiOutput("insight_resid")
          )
        )
      )
    )
  )
)

# ==== STEP 6: SERVER LOGIC (REACTIVES, CHARTS, TABLES) - EDA FIRST, lm() LAST ====
server <- function(input, output, session) {

  insight <- function(...) p(tags$b("Insight: "), ..., class = "insight-text")

  # --- TAB 1 OUTPUTS (Overview & Data Audit) ---
  output$kpi_overview_1 <- renderValueBox({
    valueBox(comma(nrow(qcew_clean)), "Clean QCEW county x industry rows (2024)", color = "light-blue", width = NULL)
  })
  output$kpi_overview_2 <- renderValueBox({
    valueBox(sprintf("%d x %d", nrow(ts_wide), n_distinct(ts_raw$metric)),
             "Months x BLS series in the wide time series (2015-2025)", color = "teal", width = NULL)
  })
  output$kpi_overview_3 <- renderValueBox({
    valueBox(comma(nrow(oews_detailed)), "Detailed OEWS occupations (one o_group level)", color = "purple", width = NULL)
  })

  output$audit_table    <- renderTable(audit_tbl,    striped = TRUE, width = "100%")
  output$features_table <- renderTable(features_tbl, striped = TRUE, width = "100%")

  # --- TAB 2 OUTPUTS (Task 3 & 7 charts) ---
  filtered_qcew <- reactive({
    req(input$selected_industry)
    qcew_clean |>
      filter(industry_clean == input$selected_industry,
             annual_avg_emplvl >= input$min_emp)
  })

  private_floor <- reactive({
    qcew_private |> filter(annual_avg_emplvl >= input$min_emp)
  })

  task3_selected <- reactive({
    df <- filtered_qcew()
    validate(need(nrow(df) > 0, "No counties match the current filters."))
    task3_summary(df)
  })

  ts_window <- reactive({
    ts_wide |> filter(year >= input$year_range[1], year <= input$year_range[2])
  })
  in_window <- function(y) y >= input$year_range[1] && y <= input$year_range[2]
  window_label <- function() if (input$year_range[1] == input$year_range[2]) sprintf("In %d", input$year_range[1]) else
    sprintf("Over %d-%d", input$year_range[1], input$year_range[2])

  output$kpi_total_emp <- renderValueBox({
    s <- task3_selected()
    valueBox(comma(s$total_employment), sprintf("Workers in %d counties (%s)", s$counties, input$selected_industry), color = "light-blue", width = NULL)
  })
  output$kpi_weighted_avg <- renderValueBox({
    s <- task3_selected()
    valueBox(dollar1(s$weighted_avg), "Typical WORKER: employment-weighted avg weekly wage", color = "teal", width = NULL)
  })
  output$kpi_unweighted_med <- renderValueBox({
    s <- task3_selected()
    valueBox(dollar1(s$unweighted_median),
             sprintf("Typical COUNTY: unweighted median weekly wage (gap %+.0f%%)", s$gap_pct), color = "purple", width = NULL)
  })

  output$task3_table <- renderTable({
    task3_all |>
      transmute(
        Industry = sprintf("%s (%s counties)", industry_clean, comma(counties)),
        `Typical county (median)` = dollar1(unweighted_median),
        `Typical worker (weighted)` = dollar1(weighted_avg),
        Gap = sprintf("%+.0f%%", gap_pct),
        `BLS US000 (ours vs.)` = if_else(is.na(bls_us000_wkly_wage), "n/a",
                                         sprintf("%s (%+.1f%%)", dollar1(bls_us000_wkly_wage), diff_vs_us000_pct))
      )
  }, striped = TRUE, width = "100%")

  output$task3_note <- renderUI({
    biggest  <- task3_all |> slice_max(gap_pct, n = 1, with_ties = FALSE)
    smallest <- task3_all |> slice_min(gap_pct, n = 1, with_ties = FALSE)
    verification <- if (is.null(qcew_bench)) {
      "US000 verification: data/bls_qcew_benchmarks.csv not found - re-run fetch_bls_data.R to download BLS's official US000 national rows."
    } else {
      cov   <- task3_all |> filter(!is.na(diff_vs_us000_pct))
      above <- cov |> slice_max(diff_vs_us000_pct, n = 1, with_ties = FALSE)
      below <- cov |> slice_min(diff_vs_us000_pct, n = 1, with_ties = FALSE)
      sprintf("US000 verification: our county-summed weighted averages sit within %+.1f%% to %+.1f%% of BLS's official national weekly wage, and our counties cover %.1f%%-%.1f%% of official national employment. Both gaps are expected: counties with confidential values (disclosure_code == \"N\"), territories and unknown-county rows are excluded from our county file but included in BLS's US000 total. Backing them out of the official totals shows why the sign differs: the excluded %s workers average %s/wk vs. %s/wk in our counties, so leaving them out pushes our average slightly above BLS; in %s the excluded workers earn more (%s/wk vs. %s/wk), so ours comes out slightly below.",
              min(cov$diff_vs_us000_pct), max(cov$diff_vs_us000_pct),
              min(cov$emp_coverage_pct), max(cov$emp_coverage_pct),
              above$industry_clean[1], dollar1(above$excluded_wkly_wage[1]), dollar1(above$weighted_avg[1]),
              below$industry_clean[1], dollar1(below$excluded_wkly_wage[1]), dollar1(below$weighted_avg[1]))
    }
    p(tags$b("Reading the gap: "),
      sprintf("The weighted average is what the typical worker earns; the unweighted median is what the typical county pays. %s shows the largest gap (%+.0f%%): its high-paying jobs are packed into a few big metro counties, so most counties sit far below the national paycheck. %s has the smallest gap (%+.0f%%), meaning its pay is spread fairly evenly across the map. ",
              biggest$industry_clean, biggest$gap_pct, smallest$industry_clean, smallest$gap_pct),
      verification, class = "insight-text")
  })

  output$chart_1 <- renderPlot({
    ft <- fit_text(plot_px(session, "chart_1"))
    df <- private_floor()
    validate(need(nrow(df) > 0, "No counties above the employment floor."))
    wt <- task3_summary(df) |>
      pivot_longer(c(unweighted_median, weighted_avg), names_to = "stat", values_to = "wage") |>
      mutate(stat = recode(stat, unweighted_median = "Typical county (unweighted median)",
                           weighted_avg = "Typical worker (employment-weighted mean)"))
    ggplot(df, aes(x = fct_reorder(industry_clean, annual_avg_wkly_wage, .fun = median),
                   y = annual_avg_wkly_wage)) +
      geom_violin(fill = "#bfdbfe", color = "#60a5fa", alpha = 0.8) +
      geom_boxplot(width = 0.12, outlier.size = 0.6, outlier.alpha = 0.4, fill = "white") +
      geom_point(data = wt, aes(x = industry_clean, y = wage, shape = stat, color = stat), size = 3.4) +
      scale_shape_manual(values = c(17, 18)) +
      scale_color_manual(values = c("#1d4ed8", "#dc2626")) +
      scale_y_log10(labels = label_dollar()) +
      scale_x_discrete(labels = label_wrap(13)) +
      labs(title = ft$title("How unequal are county weekly wages within each industry?"),
           subtitle = ft$subtitle(sprintf("2024 county averages; counties with >= %s workers in the industry", comma(input$min_emp))),
           x = NULL, y = "Weekly wage (US$, log)", shape = NULL, color = NULL,
           caption = bls_caption) +
      theme_bls(ft$base) + theme(legend.position = "bottom") + guides(shape = guide_legend(nrow = 2), color = guide_legend(nrow = 2))
  }, res = 96)

  output$insight_1 <- renderUI({
    s <- task3_summary(private_floor()) |> arrange(desc(gap_pct))
    insight(sprintf("In every industry the red diamond (typical worker) sits above the blue triangle (typical county), and the violins are heavy-tailed: a few hub counties pay several times the median. %s has the widest spread and biggest gap (%+.0f%%), while %s is flattest (%+.0f%%). Raising the employment floor removes tiny counties whose single large employer distorts the tails.",
                    s$industry_clean[1], s$gap_pct[1], s$industry_clean[nrow(s)], s$gap_pct[nrow(s)]))
  })

  indexed_window <- reactive({
    req(input$cpi_series)
    ts_window() |>
      select(date, Avg_Hourly_Earnings_Private, all_of(input$cpi_series)) |>
      pivot_longer(-date, names_to = "metric", values_to = "value") |>
      group_by(metric) |>
      arrange(date, .by_group = TRUE) |>
      mutate(index = 100 * value / first(value)) |>
      ungroup() |>
      mutate(metric = factor(ts_labels[metric], levels = ts_labels))
  })

  output$chart_2 <- renderPlot({
    ft <- fit_text(plot_px(session, "chart_2"))
    df <- indexed_window()
    end_vals <- df |> filter(!is.na(index)) |> group_by(metric) |> slice_max(date, n = 1, with_ties = FALSE) |> ungroup()
    legend_labels <- end_vals |>
      mutate(lab = sprintf("%s: %.0f", str_remove(str_remove(metric, " \\(Private\\)"), "^CPI: "), index)) |>
      select(metric, lab) |> deframe()
    show_gap <- in_window(2025)
    ggplot(df, aes(date, index, color = metric)) +
      geom_hline(yintercept = 100, linetype = "dashed", color = "grey60") +
      (if (show_gap) annotate("rect", xmin = as.Date("2025-10-01"), xmax = as.Date("2025-10-31"),
                              ymin = -Inf, ymax = Inf, fill = "grey80", alpha = 0.5)) +
      geom_line(linewidth = 1.05, na.rm = TRUE) +
      scale_color_manual(values = c("#111827", "#2563eb", "#7c3aed", "#059669", "#dc2626", "#d97706"),
                         labels = legend_labels, drop = TRUE) +
      scale_x_date(expand = expansion(mult = c(0.01, 0.02))) +
      labs(title = ft$title("Private-sector hourly pay vs. consumer prices"),
           subtitle = ft$subtitle(sprintf("Each series rescaled to 100 in %s%s", format(min(df$date), "%b %Y"),
                                          if (show_gap) "; grey band = Oct 2025 CPI gap (shutdown)" else "")),
           x = NULL, y = "Index (window start = 100)", color = "Value at window end:", caption = bls_caption) +
      theme_bls(ft$base) + theme(legend.title = element_text(size = rel(0.8))) +
      guides(color = guide_legend(ncol = 2, title.position = "top"))
  }, res = 96)

  output$insight_2 <- renderUI({
    df  <- indexed_window() |> filter(!is.na(index)) |> group_by(metric) |> slice_max(date, n = 1, with_ties = FALSE) |> ungroup()
    wage <- df |> filter(metric == ts_labels["Avg_Hourly_Earnings_Private"]) |> pull(index)
    cpi  <- df |> filter(metric != ts_labels["Avg_Hourly_Earnings_Private"])
    ahead  <- cpi |> filter(index > wage) |> pull(metric) |> as.character()
    behind <- cpi |> filter(index <= wage) |> pull(metric) |> as.character()
    insight(sprintf("Over %d-%d, hourly earnings grew %.0f%%. %s%s Rescaling to 100 at the window start is what makes dollars-per-hour and index points comparable on one axis - drag the year window to see how 2021-2023 inflation briefly outran wages before pay caught back up.",
                    input$year_range[1], input$year_range[2], wage - 100,
                    if (length(ahead) > 0) sprintf("Prices rose faster than pay for: %s. ", paste(ahead, collapse = ", ")) else "",
                    if (length(behind) > 0) sprintf("Pay outran: %s.", paste(behind, collapse = ", ")) else ""))
  })

  output$chart_3 <- renderPlot({
    ft <- fit_text(plot_px(session, "chart_3"))
    metric <- input$heat_metric
    df <- ts_window() |> select(year, month, value = all_of(metric))
    lab <- c(Unemployment_Rate_Pct = "Unemployment rate (%)", cpi_mom_pct = "CPI month-over-month change (%)",
             quits_to_layoffs = "Quits / Layoffs ratio")[[metric]]
    ggplot(df, aes(month, factor(year), fill = value)) +
      geom_tile(color = "white", linewidth = 0.6) +
      geom_text(aes(label = if_else(is.na(value), "n/a", sprintf("%.1f", value))),
                size = 2.9, color = if_else(is.na(df$value), "#b91c1c", "white")) +
      scale_fill_viridis_c(option = "C", na.value = "grey85", name = NULL) +
      scale_y_discrete(limits = rev) +
      labs(title = ft$title(lab), subtitle = ft$subtitle(paste0("Rows = years, columns = calendar months",
                                                       if (!in_window(2025) || metric == "quits_to_layoffs") "" else
                                                       if (metric == "cpi_mom_pct") "; 'n/a' marks Oct-Nov 2025 (Oct CPI was not published)" else "; 'n/a' marks the Oct 2025 data gap")),
           x = NULL, y = NULL, caption = bls_caption) +
      theme_bls(ft$base) + theme(panel.grid = element_blank(), legend.key.width = unit(1.6, "cm"))
  }, res = 96)

  output$insight_3 <- renderUI({
    metric <- input$heat_metric
    df <- ts_window() |> select(date, value = all_of(metric)) |> filter(!is.na(value))
    validate(need(nrow(df) > 0, "No data in the selected years."))
    hi <- df |> slice_max(value, n = 1, with_ties = FALSE); lo <- df |> slice_min(value, n = 1, with_ties = FALSE)
    span <- window_label()
    covid <- in_window(2020)
    gap   <- in_window(2025) && metric != "quits_to_layoffs"
    msg <- switch(metric,
      Unemployment_Rate_Pct = paste0(
        sprintf("%s, unemployment peaks at %.1f%% in %s and bottoms out at %.1f%% in %s. ",
                span, hi$value, format(hi$date, "%b %Y"), lo$value, format(lo$date, "%b %Y")),
        if (covid && in_window(2022)) "The bright 2020 row is the COVID shock; it fades back to the 3-4% range by 2022, the fastest labor-market recovery in the series. " else
        if (covid) "The bright spring-2020 cells are the COVID shock. " else
                   "Include 2020 in the year window to see the COVID shock. "),
      cpi_mom_pct = paste0(
        sprintf("%s, the largest monthly price increase is %.1f%% in %s; %s ",
                span, hi$value, format(hi$date, "%b %Y"),
                if (round(lo$value, 1) < 0) sprintf("the largest drop is %.1f%% in %s.", lo$value, format(lo$date, "%b %Y"))
                else sprintf("the smallest change is %.1f%% in %s (essentially flat).", abs(round(lo$value, 1)), format(lo$date, "%b %Y"))),
        if (in_window(2021) || in_window(2022)) "The bright 2021-2022 band is the post-pandemic inflation surge. " else "",
        if (round(lo$value, 1) < 0) "The darkest cells are months when prices fell, mostly from energy. " else ""),
      quits_to_layoffs = paste0(
        sprintf("%s, worker bargaining power peaks at %.1f quits per layoff in %s and is weakest at %.1f in %s. ",
                span, hi$value, format(hi$date, "%b %Y"), lo$value, format(lo$date, "%b %Y")),
        if (in_window(2022)) "The 2021-2022 high is the 'Great Resignation'. " else "",
        if (covid) "The ratio falls below 1 in spring 2020, when layoffs exploded and quits froze. " else "",
        "Values well above 1 mean workers leave voluntarily far faster than they are let go."))
    if (gap) msg <- paste0(msg, if (metric == "cpi_mom_pct")
      "Oct and Nov 2025 are both 'n/a': no CPI was published for October during the lapse in appropriations, and a month-over-month change needs October on both sides."
    else "The Oct 2025 cell is 'n/a': the survey was not published during the lapse in appropriations, and it stays NA rather than being interpolated.")
    insight(msg)
  })

  dumbbell_data <- reactive({
    df <- oews_detailed |> filter(!is.na(a_pct10), !is.na(a_pct90))
    if (input$soc_family != "All occupation families") df <- df |> filter(major_title == input$soc_family)
    validate(need(nrow(df) > 0, "No occupations with both 10th and 90th percentile wages in this family."))
    df |>
      slice_max(pay_gap, n = input$dumbbell_n, with_ties = FALSE) |>
      mutate(occ_short = fct_reorder(occ_short, pay_gap))
  })

  output$chart_4 <- renderPlot({
    w <- plot_px(session, "chart_4"); ft <- fit_text(w)
    df <- dumbbell_data() |> mutate(occ_short = fct_reorder(str_trunc(as.character(occ_short), if (w < 520) 30 else 38), pay_gap))
    ggplot(df) +
      geom_segment(aes(x = a_pct10, xend = a_pct90, y = occ_short, yend = occ_short), color = "#cbd5e1", linewidth = 2.2) +
      geom_point(aes(x = a_pct10, y = occ_short, color = "Entry-level (10th pct)"), size = 3.2) +
      geom_point(aes(x = a_pct90, y = occ_short, color = "Senior (90th pct)"), size = 3.2) +
      geom_text(aes(x = a_pct90, y = occ_short, label = sprintf("%.1fx", spread_ratio)), hjust = -0.35, size = 3, color = "#475569") +
      scale_color_manual(values = c("#2563eb", "#dc2626")) +
      scale_x_continuous(labels = label_dollar(scale = 1e-3, suffix = "k"), breaks = pretty_breaks(4), expand = expansion(mult = c(0.03, 0.2))) +
      labs(title = ft$title(sprintf("Widest 10th-to-90th percentile pay ranges: %s", input$soc_family)),
           subtitle = ft$subtitle("May 2024 annual wages; label = 90/10 spread ratio. Top-coded occupations (NA a_pct90) excluded."),
           x = "Annual wage (US$)", y = NULL, color = NULL, caption = bls_caption) +
      theme_bls(ft$base) + theme(axis.text.y = element_text(size = if (w < 520) 8 else 9)) +
      guides(color = guide_legend(nrow = if (w < 520) 2 else 1))
  }, res = 96)

  output$insight_4 <- renderUI({
    df <- dumbbell_data() |> arrange(desc(pay_gap))
    insight(sprintf("%s has the largest dollar gap: a 10th-percentile earner makes %s while a 90th-percentile earner makes %s (%.1fx). Long bars mean careers with big upside; short bars mean compressed pay ladders. Note that %d occupations (CEOs, many physicians) are missing entirely because BLS top-codes their 90th percentile - they would sit even further right.",
                    df$occ_title[1], dollar(df$a_pct10[1]), dollar(df$a_pct90[1]), df$spread_ratio[1], oews_top_coded))
  })

  ridge_data <- reactive({
    req(input$ridge_states)
    df <- filtered_qcew() |> filter(state_abbr %in% input$ridge_states)
    validate(need(nrow(df) >= 10, "Select states with at least a few counties above the employment floor."))
    df |> mutate(state_abbr = fct_reorder(state_abbr, annual_avg_wkly_wage, .fun = median))
  })

  output$chart_5 <- renderPlot({
    ft <- fit_text(plot_px(session, "chart_5"))
    df <- ridge_data()
    ggplot(df, aes(x = annual_avg_wkly_wage, y = state_abbr, fill = state_abbr)) +
      geom_density_ridges(alpha = 0.75, scale = 1.4, rel_min_height = 0.01,
                          jittered_points = TRUE, point_size = 0.7, point_alpha = 0.4,
                          position = position_points_jitter(height = 0)) +
      scale_x_log10(labels = label_dollar()) +
      scale_fill_viridis_d(option = "D", guide = "none") +
      labs(title = ft$title(sprintf("County weekly wages in %s, by state", input$selected_industry)),
           subtitle = ft$subtitle(sprintf("Each dot is one county (>= %s workers); ridges ordered by state median", comma(input$min_emp))),
           x = "Average weekly wage (US$, log scale)", y = NULL, caption = bls_caption) +
      theme_bls(ft$base)
  }, res = 96)

  output$insight_5 <- renderUI({
    s <- ridge_data() |> group_by(state_abbr) |> summarize(med = median(annual_avg_wkly_wage), n = n(), .groups = "drop") |> arrange(desc(med))
    insight(sprintf("Among the selected states, %s has the highest typical county wage (%s across %d counties) and %s the lowest (%s). Wide, right-skewed ridges reveal states where one metro (e.g., a tech or finance hub) dwarfs the rest; narrow ridges mean uniform pay. Compare the shapes, not just the medians - two states with the same median can have very different tails.",
                    s$state_abbr[1], dollar1(s$med[1]), s$n[1], s$state_abbr[nrow(s)], dollar1(s$med[nrow(s)])))
  })

  map_data_sel <- reactive({
    req(has_maps)
    df <- filtered_qcew() |> select(fips = area_fips, annual_avg_wkly_wage, annual_avg_emplvl)
    county_map |> left_join(df, by = join_by(fips))
  })

  output$chart_6 <- renderPlot({
    if (!has_maps) return(placeholder_plot("County map needs the 'maps' package - install it, then restart the app"))
    ft <- fit_text(plot_px(session, "chart_6", 1000))
    df <- map_data_sel()
    rng <- range(df$annual_avg_wkly_wage, na.rm = TRUE)
    ggplot() +
      geom_polygon(data = df, aes(long, lat, group = group, fill = log10(annual_avg_wkly_wage)),
                   color = NA) +
      geom_polygon(data = state_map, aes(long, lat, group = group), fill = NA, color = "white", linewidth = 0.3) +
      coord_quickmap() +
      scale_fill_viridis_c(option = "D", na.value = "grey92", name = "Avg weekly wage",
                           breaks = log10(log_breaks(n = 5)(rng)), labels = function(b) dollar1(10^b)) +
      labs(title = ft$title(sprintf("Average weekly wage by county: %s (2024)", input$selected_industry)),
           subtitle = ft$subtitle(sprintf("Counties with >= %s workers; grey = suppressed, below the floor, or not in the map's county outlines (Connecticut's 2022 planning regions, Virginia independent cities). Lower 48 + DC shown.", comma(input$min_emp))),
           x = NULL, y = NULL, caption = bls_caption) +
      theme_bls() +
      theme(axis.text = element_blank(), panel.grid = element_blank(), legend.key.width = unit(1.8, "cm"))
  }, res = 96)

  output$insight_6 <- renderUI({
    df <- filtered_qcew() |> arrange(desc(annual_avg_wkly_wage))
    validate(need(nrow(df) > 0, ""))
    top <- df |> slice_head(n = 3)
    by_region <- df |> group_by(region) |> summarize(med = median(annual_avg_wkly_wage), .groups = "drop") |> arrange(desc(med))
    insight(sprintf("For %s, the highest-paying counties are %s. By Census region the typical county pays most in the %s (%s) and least in the %s (%s). %s Grey areas mark counties where the industry is suppressed, below the floor, or (for Connecticut and Virginia's independent cities) missing from the map outlines.",
                    input$selected_industry,
                    paste(sprintf("%s (FIPS %s, %s/wk)", top$state_abbr, top$area_fips, dollar1(top$annual_avg_wkly_wage)), collapse = "; "),
                    by_region$region[1], dollar1(by_region$med[1]), by_region$region[nrow(by_region)], dollar1(by_region$med[nrow(by_region)]),
                    if (input$selected_industry %in% c("Information / Tech & Media", "Finance & Insurance"))
                      "High pay is concentrated in a handful of metro counties, the visual version of this industry's large Task 3 gap." else
                      "Pay is spread more evenly across the map, matching this industry's smaller Task 3 gap."))
  })

  output$chart_7 <- renderPlot({
    ft <- fit_text(plot_px(session, "chart_7", 1000))
    df <- ts_window() |>
      select(date, JOLTS_Job_Openings_k, JOLTS_Hires_k, JOLTS_Quits_k, JOLTS_Layoffs_Discharges_k, quits_to_layoffs) |>
      pivot_longer(-date, names_to = "metric", values_to = "value") |>
      mutate(metric = factor(ts_labels[metric], levels = ts_labels))
    covid <- in_window(2020)
    ggplot(df, aes(date, value)) +
      (if (covid) geom_vline(xintercept = as.Date("2020-04-01"), linetype = "dotted", color = "#dc2626")) +
      geom_line(color = "#1d4ed8", linewidth = 0.9) +
      facet_wrap(~ metric, scales = "free_y", nrow = 1) +
      scale_y_continuous(labels = label_comma()) +
      labs(title = ft$title(if (covid) "Labor-market turnover around the 2020 shock (dotted line = April 2020)"
                            else sprintf("Labor-market turnover: %s", sub("^(Over|In) ", "", window_label()))),
           subtitle = ft$subtitle("Each panel has its own y-axis (free_y) because units differ; the last panel is the engineered Quits/Layoffs ratio"),
           x = NULL, y = NULL, caption = bls_caption) +
      theme_bls() + theme(axis.text.x = element_text(size = 8))
  }, res = 96)

  output$insight_7 <- renderUI({
    df <- ts_window() |> filter(!is.na(JOLTS_Job_Openings_k))
    validate(need(nrow(df) > 0, "No data in the selected years."))
    pk <- df |> slice_max(JOLTS_Job_Openings_k, n = 1, with_ties = FALSE)
    lo <- df |> slice_max(JOLTS_Layoffs_Discharges_k, n = 1, with_ties = FALSE)
    qr <- df |> slice_max(quits_to_layoffs, n = 1, with_ties = FALSE)
    insight(sprintf("%s, layoffs peak at %s thousand in %s, job openings peak at %s thousand in %s, and quits outnumber layoffs by up to %.1f-to-1 (%s). %sFaceting with free y-axes is the right fix for mixed units (thousands of workers vs. a ratio); forcing them onto one axis would flatten the ratio panel to a line at zero.",
                    window_label(),
                    comma(lo$JOLTS_Layoffs_Discharges_k), format(lo$date, "%b %Y"),
                    comma(pk$JOLTS_Job_Openings_k), format(pk$date, "%b %Y"),
                    qr$quits_to_layoffs, format(qr$date, "%b %Y"),
                    if (in_window(2020)) "The 2020 layoff spike, while hires and quits cratered, is the COVID shock. " else ""))
  })

  # --- TAB 3A OUTPUT: STATISTICAL HYPOTHESIS TESTS (Task 5A) ---
  output$hypothesis_test_table <- renderTable(hypothesis_tbl, striped = TRUE, width = "100%")

  # ==== STEP 7 (LAST, AFTER EDA): lm() is fit ONCE per session here, outside any
  # reactive(); only predict() below is reactive ====
  qcew_model <- qcew_private |>
    select(area_fips, state_abbr, industry_clean, annual_avg_wkly_wage, log_wage,
           annual_avg_estabs, workers_per_estab, annual_avg_emplvl)

  wage_lm <- lm(log_wage ~ log(annual_avg_estabs) + workers_per_estab + industry_clean,
                data = qcew_model)
  wage_lm_glance <- glance(wage_lm)
  wage_lm_tidy   <- tidy(wage_lm)
  wage_lm_aug    <- augment(wage_lm, data = qcew_model)

  coef_of <- function(term) wage_lm_tidy$estimate[wage_lm_tidy$term == term]
  baseline_industry <- setdiff(private_choices, str_remove(wage_lm_tidy$term[str_starts(wage_lm_tidy$term, "industry_clean")], "industry_clean"))

  output$model_rationale <- renderUI({
    eq <- sprintf("log(weekly wage) = %.3f + %.3f x log(establishments) + %.4f x workers_per_estab %s",
                  coef_of("(Intercept)"), coef_of("log(annual_avg_estabs)"), coef_of("workers_per_estab"),
                  paste(sprintf("%+.3f x [%s]",
                                wage_lm_tidy$estimate[str_starts(wage_lm_tidy$term, "industry_clean")],
                                str_remove(wage_lm_tidy$term[str_starts(wage_lm_tidy$term, "industry_clean")], "industry_clean")),
                        collapse = " "))
    tagList(
      p(tags$b("Target: "), "log(annual_avg_wkly_wage) - the 2024 average weekly wage of a county in one private industry (QCEW). ",
        tags$b("Predictors: "), "log(annual_avg_estabs) (how many business locations the industry has in the county), workers_per_estab (average workplace size, an engineered feature), and industry_clean (4-level categorical; baseline = ", baseline_industry, ").",
        style = "color: #4a5568;"),
      p(tags$b("Why lm() fits: "), sprintf("Weekly wages are strictly positive and right-skewed, so modelling the log makes the relationship with log(establishments) close to linear (Chart 1's violins become symmetric on a log scale). Rows are independent county-industry observations with no summary/suppressed rows, no NAs, and N = %s, so OLS inference is reasonable. The target is not derived from any predictor (no leakage). Fitted equation:", comma(nrow(qcew_model))),
        style = "color: #4a5568;"),
      tags$pre(eq, style = "font-size: 12px; white-space: pre-wrap;"),
      p("Back-transform with exp() to get dollars; because the response is logged, each slope is read as a percentage change in the weekly wage.", style = "color: #4a5568; font-size: 12.5px;")
    )
  })

  output$kpi_r2 <- renderValueBox({
    valueBox(sprintf("%.3f / %.3f", wage_lm_glance$r.squared, wage_lm_glance$adj.r.squared),
             "R-squared / Adjusted R-squared (broom::glance)", color = "light-blue", width = NULL)
  })
  output$kpi_n <- renderValueBox({
    valueBox(comma(wage_lm_glance$nobs), sprintf("Model Sample Size N (county x industry rows); RSE = %.3f log-units", wage_lm_glance$sigma), color = "teal", width = NULL)
  })
  output$kpi_fstat <- renderValueBox({
    valueBox(sprintf("F = %s", comma(wage_lm_glance$statistic, accuracy = 1)),
             sprintf("F-statistic on %d and %d df, %s", wage_lm_glance$df, wage_lm_glance$df.residual, fmt_p(wage_lm_glance$p.value)), color = "green", width = NULL)
  })

  output$lm_coef_table <- renderTable({
    wage_lm_tidy |>
      mutate(
        Term = case_when(
          term == "(Intercept)" ~ "(Intercept)",
          term == "log(annual_avg_estabs)" ~ "log(Establishments)",
          term == "workers_per_estab" ~ "Workers per establishment",
          TRUE ~ paste0("Industry: ", str_remove(term, "industry_clean"))
        ),
        `Plain-English Meaning` = case_when(
          term == "(Intercept)" ~ sprintf("A %s county with 1 establishment and ~0 workers per establishment is predicted to pay exp(%.2f) = %s/week - a mathematical anchor, not a real county.",
                                          baseline_industry, estimate, dollar1(exp(estimate))),
          term == "log(annual_avg_estabs)" ~ sprintf("Elasticity: doubling the number of establishments in a county is associated with a %.1f%% higher weekly wage (2^%.3f - 1), holding workplace size and industry fixed. Bigger local markets pay more.",
                                                     100 * (2^estimate - 1), estimate),
          term == "workers_per_estab" ~ sprintf("Each additional worker per establishment is associated with a %.2f%% higher weekly wage; +10 workers per site = about %.1f%% more pay. Larger workplaces pay better.",
                                                100 * (exp(estimate) - 1), 100 * (exp(10 * estimate) - 1)),
          TRUE ~ sprintf("Relative to %s counties with the same size profile, %s counties pay %.1f%% %s per week%s.",
                         baseline_industry, str_remove(term, "industry_clean"), abs(100 * (exp(estimate) - 1)),
                         if_else(estimate < 0, "less", "more"),
                         if_else(p.value >= 0.05, " - but p >= 0.05, so this difference is NOT statistically distinguishable from zero", ""))
        ),
        Estimate = sprintf("%.4f", estimate), `Std. Error` = sprintf("%.4f", std.error),
        `t-statistic` = sprintf("%.1f", statistic), `p-value` = if_else(p.value < 0.001, "< 0.001", sprintf("%.3f", p.value))
      ) |>
      select(Term, Estimate, `Std. Error`, `t-statistic`, `p-value`, `Plain-English Meaning`)
  }, striped = TRUE, width = "100%")

  pred_ci <- reactive({
    req(input$pred_industry, input$pred_estabs, input$pred_wpe)
    validate(need(input$pred_estabs >= 1, "Establishments must be at least 1."))
    user_row <- tibble(
      annual_avg_estabs = input$pred_estabs,
      workers_per_estab = input$pred_wpe,
      industry_clean    = input$pred_industry
    )
    p <- predict(wage_lm, newdata = user_row, interval = "confidence", level = 0.95)
    tibble(fit = exp(p[, "fit"]), lwr = exp(p[, "lwr"]), upr = exp(p[, "upr"]))
  })

  pred_bench <- reactive({
    task3_all |> filter(industry_clean == input$pred_industry)
  })

  output$pred_table <- renderTable({
    pr <- pred_ci(); b <- pred_bench()
    tibble(
      Metric = c("Predicted average weekly wage", "95% confidence interval (mean wage for such counties)",
                 "Implied annual pay (x 52)",
                 sprintf("Benchmark: typical %s county (unweighted median)", input$pred_industry),
                 sprintf("Benchmark: typical %s worker (employment-weighted avg)", input$pred_industry),
                 "Where the prediction sits"),
      Value = c(dollar1(pr$fit), sprintf("%s to %s", dollar1(pr$lwr), dollar1(pr$upr)),
                dollar1(52 * pr$fit),
                dollar1(b$unweighted_median), dollar1(b$weighted_avg),
                sprintf("%+.0f%% vs. the typical county; %+.0f%% vs. the typical worker",
                        100 * (pr$fit / b$unweighted_median - 1), 100 * (pr$fit / b$weighted_avg - 1)))
    )
  }, striped = TRUE, width = "100%")

  output$pred_plot <- renderPlot({
    w <- plot_px(session, "pred_plot", 700); ft <- fit_text(w)
    pr <- pred_ci(); b <- pred_bench()
    df <- qcew_model |> filter(industry_clean == input$pred_industry)
    ref_lines <- tibble(
      what = factor(c(sprintf("Predicted: %s", dollar1(pr$fit)),
                      sprintf("Typical county (median): %s", dollar1(b$unweighted_median)),
                      sprintf("Typical worker (weighted): %s", dollar1(b$weighted_avg))),
                    levels = c(sprintf("Predicted: %s", dollar1(pr$fit)),
                               sprintf("Typical county (median): %s", dollar1(b$unweighted_median)),
                               sprintf("Typical worker (weighted): %s", dollar1(b$weighted_avg)))),
      x = c(pr$fit, b$unweighted_median, b$weighted_avg)
    )
    ggplot(df, aes(annual_avg_wkly_wage)) +
      geom_histogram(bins = 45, fill = "#bfdbfe", color = "white") +
      annotate("rect", xmin = pr$lwr, xmax = pr$upr, ymin = -Inf, ymax = Inf, fill = "#dc2626", alpha = 0.15) +
      geom_vline(data = ref_lines, aes(xintercept = x, color = what, linetype = what), linewidth = 1.1) +
      scale_color_manual(values = c("#dc2626", "#1d4ed8", "#059669")) +
      scale_linetype_manual(values = c("solid", "dashed", "dotdash")) +
      scale_x_log10(labels = label_dollar()) +
      labs(title = ft$title(sprintf("Your hypothetical county vs. all %s counties", input$pred_industry)),
           subtitle = ft$subtitle("Histogram = 2024 county weekly wages (log scale); red band = 95% CI of the prediction"),
           x = "Average weekly wage (US$, log scale)", y = "Counties", color = NULL, linetype = NULL, caption = bls_caption) +
      theme_bls(ft$base) + guides(color = guide_legend(nrow = if (w < 640) 3 else 1), linetype = guide_legend(nrow = if (w < 640) 3 else 1))
  }, res = 96)

  output$lm_trend_plot <- renderPlot({
    ft <- fit_text(plot_px(session, "lm_trend_plot"))
    ggplot(qcew_model, aes(annual_avg_estabs, annual_avg_wkly_wage, color = industry_clean)) +
      geom_point(alpha = 0.18, size = 0.9) +
      geom_smooth(method = "lm", formula = y ~ x, se = TRUE, linewidth = 1.1) +
      scale_x_log10(labels = label_comma()) + scale_y_log10(labels = label_dollar()) +
      scale_color_manual(values = c("#7c3aed", "#059669", "#2563eb", "#d97706"),
                         labels = c("Finance", "Healthcare", "Info / Tech", "Retail")) +
      labs(title = ft$title("County weekly wage vs. number of establishments (log-log)"),
           subtitle = ft$subtitle("One point per county; per-industry OLS fits with 95% bands"),
           x = "Establishments in county (log scale)", y = "Weekly wage (US$, log scale)", color = NULL, caption = bls_caption) +
      theme_bls(ft$base) + guides(color = guide_legend(nrow = 1, override.aes = list(alpha = 1, size = 2.5, fill = NA)))
  }, res = 96)

  industry_slopes <- qcew_model |>
    group_by(industry_clean) |>
    summarize(slope = coef(lm(log_wage ~ log(annual_avg_estabs)))[2], .groups = "drop") |>
    arrange(desc(slope))
  interaction_lm <- lm(log_wage ~ log(annual_avg_estabs) * industry_clean + workers_per_estab, data = qcew_model)

  output$insight_trend <- renderUI({
    insight(sprintf("On log-log axes the relationship is close to linear and positive in every industry: counties with more establishments pay more (model elasticity %.3f, i.e. doubling establishments = %.1f%% higher wages). But the lines are NOT parallel: the slope is steepest for %s (%.3f) and flattest for %s (%.3f), so size matters more in concentrated industries. The model uses one common slope as a simplification; letting the slope differ by industry would raise adjusted R-squared only from %.3f to %.3f.",
                    coef_of("log(annual_avg_estabs)"), 100 * (2^coef_of("log(annual_avg_estabs)") - 1),
                    industry_slopes$industry_clean[1], industry_slopes$slope[1],
                    industry_slopes$industry_clean[nrow(industry_slopes)], industry_slopes$slope[nrow(industry_slopes)],
                    wage_lm_glance$adj.r.squared, summary(interaction_lm)$adj.r.squared))
  })

  output$lm_resid_plot <- renderPlot({
    ft <- fit_text(plot_px(session, "lm_resid_plot"))
    ggplot(wage_lm_aug, aes(.fitted, .resid)) +
      geom_point(alpha = 0.18, size = 0.9, color = "#1e3a5f") +
      geom_hline(yintercept = 0, color = "#dc2626", linewidth = 0.9) +
      geom_smooth(method = "loess", formula = y ~ x, se = FALSE, color = "#d97706", linewidth = 1) +
      labs(title = ft$title("Residuals vs. fitted values"),
           subtitle = ft$subtitle("Residual = actual - fitted log(weekly wage); orange = LOESS trend of residuals"),
           x = "Fitted log(weekly wage)", y = "Residual (log units)", caption = bls_caption) +
      theme_bls(ft$base)
  }, res = 96)

  output$insight_resid <- renderUI({
    big <- wage_lm_aug |> slice_max(abs(.resid), n = 1, with_ties = FALSE)
    top5 <- wage_lm_aug |> filter(.fitted >= quantile(.fitted, 0.95)) |> pull(.resid) |> mean()
    mid  <- wage_lm_aug |> filter(.fitted > quantile(.fitted, 0.10), .fitted < quantile(.fitted, 0.90)) |> pull(.resid) |> mean()
    p(tags$b("Diagnostics & Limitations: "),
      sprintf("Across the middle 80%% of fitted values the residuals are centred on zero (mean %+.3f) with fairly constant spread (RSE = %.3f, so typical predictions are within about +/-%.0f%% of the actual wage). The orange LOESS line curves upward at the high end: for the top 5%% of fitted values the mean residual is %+.2f, i.e. the model underpredicts the highest-wage counties by about %.0f%%, because one common slope cannot capture the steeper Tech/Finance relationship shown in the trend plot. The upper tail has outliers - the largest residual is county FIPS %s (%s) in %s, where the actual wage is %.1fx the model's prediction; that row has only %s workers, the kind of small-area noise flagged in the Tab 1 audit. Limitations: one common slope for all industries, only three predictors (no cost of living, education, or urban/rural flag), one year of data, and county-industry rows are not fully independent (counties in the same metro share labor markets), so the F-statistic and p-values overstate certainty.",
              mid, wage_lm_glance$sigma, 100 * (exp(wage_lm_glance$sigma) - 1), top5, 100 * (exp(top5) - 1),
              big$area_fips, big$state_abbr, big$industry_clean, exp(big$.resid), comma(big$annual_avg_emplvl)),
      class = "insight-text")
  })
}

# ==== 4. LAUNCH THE APP ====
shinyApp(ui, server)
