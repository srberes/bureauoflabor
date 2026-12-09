# ==============================================================================
# Official national benchmarks (US000) for Task 3 verification
# Run once from the project folder (same place as app.R), AFTER fetch_bls_data.R:
#   Rscript fetch_benchmarks.R
#
# What it does:
#   - Reads data/bls_qcew_county.csv to see which industries your app uses
#   - Downloads the same QCEW 2024 annual industry files from the BLS Slice API
#   - Keeps ONLY the national row (area_fips == "US000") for private ownership
#     (own_code == 5), which is what app.R compares against
#   - Saves data/benchmark_qcew_us000.csv  (app.R picks up benchmark_*.csv)
# ==============================================================================

suppressPackageStartupMessages({
  library(httr2)
  library(dplyr)
  library(readr)
  library(purrr)
  library(stringr)
})

BLS_USER_AGENT <- "Mozilla/5.0 (compatible; StudentResearchProject/1.0; +https://www.bls.gov)"
YEAR    <- 2024
QUARTER <- "a"

if (!file.exists("data/bls_qcew_county.csv")) {
  stop("data/bls_qcew_county.csv not found. Run fetch_bls_data.R first.", call. = FALSE)
}

industries <- read_csv(
  "data/bls_qcew_county.csv",
  col_types = cols(industry_code = col_character(), .default = col_guess()),
  show_col_types = FALSE
) |>
  distinct(industry_code, industry_label) |>
  filter(industry_code != "10")   # total row has no private-sector national benchmark

fetch_one <- function(code, label) {
  # The file's industry_code can be "44-45" but the API URL uses "44_45"
  url_code <- str_replace_all(code, "-", "_")
  url <- sprintf("https://data.bls.gov/cew/data/api/%d/%s/industry/%s.csv", YEAR, QUARTER, url_code)
  message("  Downloading national benchmark: ", label)

  resp <- request(url) |>
    req_user_agent(BLS_USER_AGENT) |>
    req_timeout(60) |>
    req_retry(max_tries = 3) |>
    req_perform()

  df <- read_csv(
    resp_body_string(resp),
    col_types = cols(
      area_fips       = col_character(),
      industry_code   = col_character(),
      disclosure_code = col_character(),
      .default        = col_guess()
    ),
    show_col_types = FALSE
  ) |>
    filter(area_fips == "US000", own_code == 5)

  if (nrow(df) == 0) {
    warning("No US000 private-sector row found for ", label, call. = FALSE)
    return(NULL)
  }

  df |>
    slice(1) |>
    mutate(industry_label = label) |>
    select(any_of(c(
      "area_fips", "own_code", "industry_code", "industry_label",
      "year", "qtr", "annual_avg_estabs", "annual_avg_emplvl",
      "total_annual_wages", "annual_avg_wkly_wage", "avg_annual_pay"
    )))
}

bench <- map2(industries$industry_code, industries$industry_label, fetch_one) |>
  list_rbind()

if (nrow(bench) == 0) stop("No benchmark rows were downloaded.", call. = FALSE)

write_csv(bench, "data/benchmark_qcew_us000.csv")
message(sprintf("Saved data/benchmark_qcew_us000.csv (%d industries)", nrow(bench)))
print(bench |> select(industry_label, annual_avg_emplvl, annual_avg_wkly_wage))
