# ==============================================================================
# BLS Data Acquisition Script - Final Project (Deliverable 1)
# Project: "Where Work Pays" - U.S. Wages, Inflation, and Geography
#
# Downloads 4 official U.S. Bureau of Labor Statistics (BLS) datasets into data/:
#   1. Time Series (CPI, CES, Unemployment, JOLTS): BLS Public API returns JSON
#      in year chunks/batches -> parsed, combined into one tibble, saved as CSV.
#   2. QCEW County Wages: BLS Slice API returns per-industry CSVs -> filtered to
#      county-level rows, combined across sectors, saved as CSV.
#   3. OEWS National & Metro Wages: BLS publishes ZIPs with Excel (.xlsx) files
#      -> unzipped, suppression markers converted to NA, saved as CSV.
#
# Run once locally from the project directory (Terminal / bash, NOT the R console):
#     Rscript fetch_bls_data.R
#
# CUSTOMIZATION FOR THIS PROJECT (vs. the starter script):
#   * qcew_industries now includes NAICS 52 (Finance & Insurance) in addition to
#     the 4 starter sectors. Finance is the most geographically concentrated
#     sector (NYC, Charlotte, Chicago), which makes the Task 3 weighted-vs-
#     unweighted gap and the violin/ridgeline tails much more visible.
#   * Everything else (series IDs, years, filters) is unchanged from the starter.
# ==============================================================================

required_pkgs <- c("httr2", "dplyr", "readr", "readxl", "purrr", "stringr", "tibble")
missing_pkgs <- setdiff(required_pkgs, rownames(installed.packages()))
if (length(missing_pkgs) > 0) {
  stop(
    "Missing required packages: ", paste(missing_pkgs, collapse = ", "),
    "\nInstall them first with:\n  install.packages(c(",
    paste(sprintf('"%s"', missing_pkgs), collapse = ", "), "))",
    call. = FALSE
  )
}

suppressPackageStartupMessages({
  library(httr2)
  library(dplyr)
  library(readr)
  library(readxl)
  library(purrr)
  library(stringr)
  library(tibble)
})

dir.create("data", showWarnings = FALSE, recursive = TRUE)

# Re-running the script only downloads files that are missing from data/, so a
# transient BLS outage (HTTP 503) on one endpoint doesn't force re-downloading
# everything. To force a full refresh:  Sys.setenv(BLS_FORCE_REFRESH = "TRUE")
force_refresh <- toupper(Sys.getenv("BLS_FORCE_REFRESH", "FALSE")) == "TRUE"
already_have  <- function(...) !force_refresh && all(file.exists(c(...)))

BLS_USER_AGENT <- "Mozilla/5.0 (compatible; StudentResearchProject/1.0; +https://www.bls.gov)"

# ==============================================================================
# 1. TIME SERIES: CPI, CES, Unemployment, and JOLTS (via BLS Public Data API)
# The BLS API returns nested JSON (max 10 yrs / 25 series per request in v1, or
# 20 yrs / 50 series with a free v2 key). We fetch each chunk/batch, parse all
# JSON responses, combine them into one tidy tibble, and write bls_timeseries.csv.
# ==============================================================================
series_map <- c(
  "CUSR0000SA0"            = "CPI_All_Items",
  "CUSR0000SA0L1E"         = "CPI_Core_Ex_Food_Energy",
  "CUSR0000SAF1"           = "CPI_Food",
  "CUSR0000SAH1"           = "CPI_Shelter",
  "CUSR0000SA0E"           = "CPI_Energy",
  "CES0000000001"          = "Total_Nonfarm_Payrolls_k",
  "CES0500000003"          = "Avg_Hourly_Earnings_Private",
  "LNS14000000"            = "Unemployment_Rate_Pct",
  "JTS000000000000000JOL"  = "JOLTS_Job_Openings_k",
  "JTS000000000000000HIL"  = "JOLTS_Hires_k",
  "JTS000000000000000QUL"  = "JOLTS_Quits_k",
  "JTS000000000000000LDL"  = "JOLTS_Layoffs_Discharges_k"
  # Optional: add more BLS series IDs from https://www.bls.gov/help/hlpforma.htm
  # , "LNS14000003"    = "Unemployment_Rate_White_Pct"
  # , "CUSR0000SETB01" = "CPI_Gasoline_All_Types"
)

fetch_bls_timeseries <- function(series_map, start_year = 2015, end_year = 2025) {
  api_key <- Sys.getenv("BLS_API_KEY", unset = "")
  has_key <- nzchar(api_key)

  url <- if (has_key) {
    "https://api.bls.gov/publicAPI/v2/timeseries/data/"
  } else {
    "https://api.bls.gov/publicAPI/v1/timeseries/data/"
  }
  max_span   <- if (has_key) 20L else 10L
  max_series <- if (has_key) 50L else 25L

  chunk_starts   <- seq(start_year, end_year, by = max_span)
  series_ids     <- names(series_map)
  series_batches <- split(series_ids, ceiling(seq_along(series_ids) / max_series))

  purrr::map(series_batches, function(batch_ids) {
    purrr::map(chunk_starts, function(cs) {
      ce <- min(cs + max_span - 1L, end_year)

      payload <- list(
        seriesid  = as.list(batch_ids),
        startyear = as.character(cs),
        endyear   = as.character(ce)
      )
      if (has_key) payload$registrationkey <- api_key

      resp <- request(url) |>
        req_user_agent(BLS_USER_AGENT) |>
        req_body_json(payload) |>
        req_timeout(30) |>
        req_retry(max_tries = 3) |>
        req_perform()

      parsed <- resp_body_json(resp, simplifyVector = FALSE)
      if (!identical(parsed$status, "REQUEST_SUCCEEDED")) {
        stop("BLS API error: ", paste(unlist(parsed$message), collapse = "; "), call. = FALSE)
      }

      purrr::map(parsed$Results$series, function(s) {
        sid <- s$seriesID
        purrr::map(s$data, function(item) {
          # Keep monthly periods M01-M12 only; drop M13 (annual average duplicate)
          if (!str_starts(item$period, "M") || item$period == "M13") return(NULL)
          fn_list <- if (is.null(item$footnotes)) list() else item$footnotes
          fn_text <- paste(
            keep(map_chr(fn_list, ~ if (is.null(.x$text)) "" else .x$text), nzchar),
            collapse = "; "
          )
          tibble(
            series_id = sid,
            metric    = unname(series_map[[sid]]),
            year      = as.integer(item$year),
            month     = as.integer(str_sub(item$period, 2, 3)),
            date      = as.Date(sprintf("%s-%s-01", item$year, str_sub(item$period, 2, 3))),
            value     = suppressWarnings(as.numeric(item$value)),
            footnotes = if (nzchar(fn_text)) fn_text else NA_character_
          )
        }) |> list_rbind()
      }) |> list_rbind()
    }) |> list_rbind()
  }) |>
    list_rbind() |>
    arrange(metric, date)
}

if (already_have("data/bls_timeseries.csv")) {
  message("data/bls_timeseries.csv already exists - skipping (set BLS_FORCE_REFRESH=TRUE to re-download)")
} else {
  message("Fetching CPI, CES, Unemployment, and JOLTS time series...")
  ts_df <- fetch_bls_timeseries(series_map, start_year = 2015, end_year = 2025)
  write_csv(ts_df, "data/bls_timeseries.csv")
  message(sprintf("Saved data/bls_timeseries.csv (%d rows)", nrow(ts_df)))
}


# ==============================================================================
# 2. QCEW: County-Level Employment & Weekly Wages by Industry (CSV Slice API)
# ==============================================================================
qcew_industries <- c(
  # Starter sectors
  "10"    = "Total_All_Industries",
  "44_45" = "Retail_Trade",
  "51"    = "Information_Tech_Media",
  "62"    = "Healthcare_Social_Assistance",
  # Added for this project: Finance & Insurance (sharpest hub concentration)
  "52"    = "Finance_Insurance"
  # Optional additional sectors - uncomment any you want to include:
  # , "31_33" = "Manufacturing"
  # , "72"    = "Accommodation_Food_Services"
  # , "54"    = "Professional_Scientific_Tech_Services"
  # , "21"    = "Mining_Oil_Gas_Extraction"
  # , "23"    = "Construction"
  # , "48_49" = "Transportation_Warehousing"
  # , "61"    = "Educational_Services_Private"
  # , "71"    = "Arts_Entertainment_Recreation"
)

qcew_keep_cols <- c(
  "area_fips", "own_code", "industry_code", "industry_label",
  "agglvl_code", "year", "qtr",
  "annual_avg_estabs", "annual_avg_emplvl",
  "total_annual_wages", "annual_avg_wkly_wage", "avg_annual_pay",
  "qtrly_estabs", "month1_emplvl", "month2_emplvl", "month3_emplvl",
  "total_qtrly_wages", "avg_wkly_wage"
)

# Download one raw QCEW industry slice (all aggregation levels, all ownerships)
download_qcew_slice <- function(code, year = 2024, quarter = "a") {
  url <- sprintf("https://data.bls.gov/cew/data/api/%d/%s/industry/%s.csv", year, quarter, code)
  resp <- request(url) |>
    req_user_agent(BLS_USER_AGENT) |>
    req_timeout(60) |>
    req_retry(max_tries = 3) |>
    req_perform()

  read_csv(
    I(resp_body_string(resp)),
    col_types = cols(
      area_fips       = col_character(),
      industry_code   = col_character(),
      disclosure_code = col_character(),
      .default        = col_guess()
    ),
    show_col_types = FALSE
  )
}

fetch_qcew_counties <- function(year = 2024, quarter = "a", industries = qcew_industries) {
  qtr_label <- if (tolower(as.character(quarter)) == "a") "Annual" else paste0("Q", quarter)

  slices <- purrr::map(names(industries), function(code) {
    message("  Downloading QCEW ", year, " ", qtr_label, " - ", industries[[code]])
    download_qcew_slice(code, year, quarter) |> mutate(industry_label = industries[[code]])
  })
  names(slices) <- names(industries)

  # Raw QCEW industry CSVs mix national (US000), statewide (XX000), MSA, and county
  # rows across ownership types (0 = All, 1-3 = Federal/State/Local Gov, 5 = Private).
  # Keep county-level rows only so national/state summaries are never double-counted:
  #   - "10" (Total All Industries): agglvl_code == 70 (County total) & own_code == 0 (All ownerships)
  #   - 2-digit NAICS sectors:       agglvl_code == 74 (County by NAICS sector) & own_code == 5 (Private sector)
  counties <- imap(slices, function(df, code) {
    if (code == "10") {
      df <- df |> filter(agglvl_code == 70, own_code == 0)
    } else {
      df <- df |> filter(agglvl_code == 74, own_code == 5)
    }
    df |>
      filter(is.na(disclosure_code) | disclosure_code != "N") |>
      select(any_of(qcew_keep_cols))
  }) |> list_rbind()

  # OFFICIAL BLS BENCHMARK ROWS (Task 3 verification): the same CSVs contain
  # BLS's pre-computed national total "US000" and statewide "XX000" rows:
  #   - Total (code "10"):  US000 -> agglvl_code 10 / own_code 0 ; states -> agglvl_code 50 / own_code 0
  #   - NAICS sectors:      US000 -> agglvl_code 14 / own_code 5 ; states -> agglvl_code 54 / own_code 5
  # These are kept in a SEPARATE file so county rows are never double-counted,
  # but app.R can compare its county-summed weighted averages against them.
  benchmarks <- imap(slices, function(df, code) {
    if (code == "10") {
      df <- df |> filter(own_code == 0, agglvl_code %in% c(10, 50))
    } else {
      df <- df |> filter(own_code == 5, agglvl_code %in% c(14, 54))
    }
    df |>
      mutate(level = if_else(area_fips == "US000", "national", "state")) |>
      select(any_of(c("level", qcew_keep_cols)))
  }) |> list_rbind()

  list(counties = counties, benchmarks = benchmarks)
}

if (already_have("data/bls_qcew_county.csv", "data/bls_qcew_benchmarks.csv")) {
  message("data/bls_qcew_county.csv and data/bls_qcew_benchmarks.csv already exist - skipping")
} else {
  message("Fetching QCEW county-level wages (plus official US000 / state benchmark rows)...")
  qcew_out <- fetch_qcew_counties(year = 2024, quarter = "a")
  write_csv(qcew_out$counties, "data/bls_qcew_county.csv")
  message(sprintf("Saved data/bls_qcew_county.csv (%d rows)", nrow(qcew_out$counties)))
  write_csv(qcew_out$benchmarks, "data/bls_qcew_benchmarks.csv")
  message(sprintf("Saved data/bls_qcew_benchmarks.csv (%d rows: official US000 national + statewide totals)",
                  nrow(qcew_out$benchmarks)))
}


# ==============================================================================
# 3. OEWS: Occupation Wages & Percentiles (Metro Areas & National)
# ==============================================================================
fetch_oews_zip <- function(two_digit_year = "24", geo_suffix = "ma", file_keyword = NULL) {
  url <- sprintf("https://www.bls.gov/oes/special-requests/oesm%s%s.zip", two_digit_year, geo_suffix)
  message("  Downloading ", url)

  tmp_zip <- tempfile(fileext = ".zip")
  tmp_dir <- tempfile()
  dir.create(tmp_dir, recursive = TRUE)
  on.exit(unlink(c(tmp_zip, tmp_dir), recursive = TRUE, force = TRUE), add = TRUE)

  request(url) |>
    req_user_agent(BLS_USER_AGENT) |>
    req_timeout(120) |>
    req_retry(max_tries = 3) |>
    req_perform(path = tmp_zip)

  unzip(tmp_zip, exdir = tmp_dir)
  xlsx_files <- list.files(tmp_dir, pattern = "\\.xlsx$", recursive = TRUE, full.names = TRUE)
  if (length(xlsx_files) == 0) stop("No .xlsx file found inside ", url, call. = FALSE)

  keyword <- if (!is.null(file_keyword)) file_keyword else if (geo_suffix == "ma") "msa" else NULL
  xlsx_path <- xlsx_files[1]
  if (!is.null(keyword) && length(xlsx_files) > 1) {
    matches <- xlsx_files[str_detect(tolower(basename(xlsx_files)), fixed(tolower(keyword)))]
    if (length(matches) > 0) xlsx_path <- matches[1]
  }

  # Read all columns as text first so BLS '*', '#', '**' markers convert cleanly to NA
  df <- read_excel(xlsx_path, col_types = "text") |>
    rename_with(tolower)

  numeric_cols <- c(
    "tot_emp", "emp_prse", "jobs_1000", "loc_quotient",
    "h_mean", "a_mean", "mean_prse",
    "h_pct10", "h_pct25", "h_median", "h_pct75", "h_pct90",
    "a_pct10", "a_pct25", "a_median", "a_pct75", "a_pct90"
  )

  df |>
    mutate(across(any_of(numeric_cols), ~ suppressWarnings(as.numeric(.x))))
}

if (already_have("data/bls_oews_msa.csv")) {
  message("data/bls_oews_msa.csv already exists - skipping")
} else {
  message("Fetching OEWS May 2024 Metro occupational wage data...")
  oews_msa <- fetch_oews_zip("24", "ma")
  write_csv(oews_msa, "data/bls_oews_msa.csv")
  message(sprintf("Saved data/bls_oews_msa.csv (%d rows)", nrow(oews_msa)))
}

if (already_have("data/bls_oews_national.csv")) {
  message("data/bls_oews_national.csv already exists - skipping")
} else {
  message("Fetching OEWS May 2024 National occupational wage data...")
  oews_nat <- fetch_oews_zip("24", "nat")
  write_csv(oews_nat, "data/bls_oews_national.csv")
  message(sprintf("Saved data/bls_oews_national.csv (%d rows)", nrow(oews_nat)))
}

# ------------------------------------------------------------------------------
# Optional extra datasets - uncomment any lines below to download:
# ------------------------------------------------------------------------------
# 1) OEWS Statewide occupational wages (May 2024):
# oews_state <- fetch_oews_zip("24", "st")
# write_csv(oews_state, "data/bls_oews_state.csv")

# 2) OEWS Nonmetropolitan / Balance-of-State areas (May 2024):
# oews_nonmetro <- fetch_oews_zip("24", "ma", file_keyword = "bos")
# write_csv(oews_nonmetro, "data/bls_oews_nonmetro.csv")

# 3) Prior-year or quarterly QCEW county wages (e.g., 2023 annual or 2024 Q1):
# qcew_2023 <- fetch_qcew_counties(year = 2023, quarter = "a")$counties
# write_csv(qcew_2023, "data/bls_qcew_county_2023.csv")
# qcew_q1 <- fetch_qcew_counties(year = 2024, quarter = "1")$counties
# write_csv(qcew_q1, "data/bls_qcew_county_2024q1.csv")

message("\nAll done! data/ now contains:")
print(list.files("data"))
