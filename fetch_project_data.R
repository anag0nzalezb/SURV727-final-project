# SURV727 Final Project: data acquisition
# ACS 2024 5-year metro data + Google Trends setup

library(jsonlite)
library(tidyverse)
library(gtrendsR)

project_dir <- "/Users/anagonzalezb/Documents/Grad School 2025/JPSM 2025/SURV727/Final Project"
raw_dir <- file.path(project_dir, "data", "raw")
dir.create(raw_dir, recursive = TRUE, showWarnings = FALSE)

# -----------------------------------------------------------------------------
# 1. American Community Survey, 2024 5-year estimates
# -----------------------------------------------------------------------------
# B05005_004E is foreign-born residents who entered in 2010 or later.
# This is a proxy for newer arrivals because the standard ACS 5-year table
# does not provide a 2020-2024 category. B05002_013E is total foreign-born;
# B01003_001E is total population; B17001 and B19013 provide poverty and
# median household income measures.

acs_year <- 2024
acs_key <- Sys.getenv("CENSUS_API_KEY")
if (acs_key == "") {
  stop(
    "Census API key missing. Request a key at https://api.census.gov/data/key_signup.html, ",
    "then run Sys.setenv(CENSUS_API_KEY = 'your-key') in R before sourcing this script."
  )
}
acs_vars <- c(
  "NAME",
  "B01003_001E", # total population
  "B05002_013E", # foreign-born population
  "B05005_004E", # foreign-born entered 2010 or later
  "B17001_001E", # poverty universe
  "B17001_002E", # below poverty level
  "B19013_001E"  # median household income
)

acs_url <- paste0(
  "https://api.census.gov/data/", acs_year,
  "/acs/acs5?get=", paste(acs_vars, collapse = ","),
  "&for=metropolitan%20statistical%20area/micropolitan%20statistical%20area:*",
  "&key=", acs_key
)

acs_raw <- fromJSON(acs_url, simplifyVector = TRUE)
acs <- as_tibble(acs_raw[-1, , drop = FALSE], .name_repair = "minimal")
names(acs) <- as.character(acs_raw[1, ])

acs_metro <- acs |>
  transmute(
    metro_name = NAME,
    total_population = as.numeric(B01003_001E),
    foreign_born = as.numeric(B05002_013E),
    entered_2010_or_later = as.numeric(B05005_004E),
    poverty_universe = as.numeric(B17001_001E),
    below_poverty = as.numeric(B17001_002E),
    median_household_income = as.numeric(B19013_001E),
    metro_code = `metropolitan statistical area/micropolitan statistical area`
  ) |>
  mutate(
    foreign_born_share = 100 * foreign_born / total_population,
    newer_arrival_share_total = 100 * entered_2010_or_later / total_population,
    newer_arrival_share_foreign_born = 100 * entered_2010_or_later / foreign_born,
    poverty_rate = 100 * below_poverty / poverty_universe,
    acs_year = acs_year,
    arrival_measure = "Foreign-born entered 2010 or later"
  )

write_csv(acs_metro, file.path(raw_dir, "acs_2024_5yr_metro.csv"))
saveRDS(acs_metro, file.path(raw_dir, "acs_2024_5yr_metro.rds"))

# -----------------------------------------------------------------------------
# 2. Google Trends
# -----------------------------------------------------------------------------
# Google Trends requires a Google Trends metro code. Create or edit this file
# with one row per selected metro and its corresponding Trends geo code.
# Example format: US-NY-501 for the New York-Newark-Jersey City metro area.

metro_lookup_path <- file.path(raw_dir, "metro_google_geo_lookup.csv")

if (!file.exists(metro_lookup_path)) {
  acs_metro |>
    arrange(desc(total_population)) |>
    slice_head(n = 25) |>
    transmute(
      metro_name,
      metro_code,
      google_geo = NA_character_
    ) |>
    write_csv(metro_lookup_path)
  message("Created ", metro_lookup_path,
          ". Fill in google_geo codes before running the Trends download.")
}

terms <- c(
  "green card", "work permit", "immigration lawyer", "citizenship",
  "asylum", "deportation", "ICE", "border patrol", "immigration raid"
)

trend_start <- "2020-01-01"
trend_end <- "2025-12-31"
trend_time <- paste(trend_start, trend_end)

metro_lookup <- read_csv(metro_lookup_path, show_col_types = FALSE)

if (all(is.na(metro_lookup$google_geo))) {
  message("No Google Trends geo codes supplied yet; ACS download is complete.")
} else {
  trends_out <- map_dfr(
    terms,
    function(term) {
      map_dfr(
        metro_lookup$google_geo[!is.na(metro_lookup$google_geo)],
        function(geo_code) {
          Sys.sleep(2)
          result <- gtrendsR::gtrends(
            keyword = term,
            geo = geo_code,
            time = trend_time,
            gprop = "web",
            onlyInterest = TRUE
          )
          result$interest_over_time |>
            transmute(
              date,
              hits,
              term = term,
              google_geo = geo_code
            )
        }
      )
    }
  )

  write_csv(trends_out, file.path(raw_dir, "google_trends_metro_monthly.csv"))
  saveRDS(trends_out, file.path(raw_dir, "google_trends_metro_monthly.rds"))
}

