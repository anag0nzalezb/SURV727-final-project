library(tidyverse)

project_dir <- "/Users/anagonzalezb/Documents/Grad School 2025/JPSM 2025/SURV727/Final Project"
raw_dir <- file.path(project_dir, "data", "raw")

services <- read_csv(
  file.path(raw_dir, "google_trends_services.csv"),
  show_col_types = FALSE
) |>
  pivot_longer(
    cols = -Region,
    names_to = "term",
    values_to = "search_interest"
  ) |>
  mutate(search_category = "Services")

enforcement <- read_csv(
  file.path(raw_dir, "google_trends_enforcement.csv"),
  show_col_types = FALSE
) |>
  pivot_longer(
    cols = -Region,
    names_to = "term",
    values_to = "search_interest"
  ) |>
  mutate(search_category = "Enforcement")

trends_tidy <- bind_rows(services, enforcement) |>
  rename(google_region = Region) |>
  mutate(search_interest = as.numeric(search_interest))

write_csv(
  trends_tidy,
  file.path(raw_dir, "google_trends_tidy.csv")
)

acs_metro <- read_csv(
  file.path(raw_dir, "acs_2024_5yr_metro.csv"),
  show_col_types = FALSE
)

crosswalk <- trends_tidy |>
  distinct(google_region) |>
  arrange(google_region) |>
  mutate(
    acs_metro_name = NA_character_,
    metro_code = NA_character_,
    match_type = NA_character_,
    notes = NA_character_
  )

write_csv(
  crosswalk,
  file.path(raw_dir, "google_acs_crosswalk_template.csv")
)

cat("Created tidy Trends data with", nrow(trends_tidy), "rows.\n")
cat("Created crosswalk with", nrow(crosswalk), "unique Google regions.\n")
cat("ACS metro areas available:", nrow(acs_metro), "\n")



crosswalk <- read_csv(
  "data/raw/google_acs_crosswalk_template.csv",
  show_col_types = FALSE
)

acs <- read_csv(
  "data/raw/acs_2024_5yr_metro.csv",
  show_col_types = FALSE
)

clean_name <- function(x) {
  x |>
    str_to_upper() |>
    str_replace_all("FT\\.?\\s*", "FORT ") |>
    str_replace_all("METRO AREA|MICRO AREA", "") |>
    str_replace_all("[^A-Z0-9]", "")
}

google_clean <- clean_name(crosswalk$google_region)
acs_clean <- clean_name(acs$metro_name)

acs_clean_all <- clean_name(acs$metro_name)
google_clean <- clean_name(crosswalk$google_region)

suggestions_all <- map_dfr(seq_along(google_clean), function(i) {
  distances <- as.numeric(adist(google_clean[i], acs_clean_all))
  best <- order(distances)[1:3]
  
  tibble(
    google_region = crosswalk$google_region[i],
    suggested_acs_name = acs$metro_name[best],
    metro_code = acs$metro_code[best],
    distance = distances[best]
  )
})

suggestions_all |>
  filter(google_region == first(google_region))

review_table <- suggestions_all |>
  group_by(google_region) |>
  arrange(distance, .by_group = TRUE) |>
  mutate(
    candidate_rank = row_number(),
    area_type = case_when(
      str_detect(suggested_acs_name, "Metro Area") ~ "Metro",
      str_detect(suggested_acs_name, "Micro Area") ~ "Micro",
      TRUE ~ "Other"
    ),
    decision = NA_character_,
    notes = NA_character_
  ) |>
  ungroup()

write_csv(
  review_table,
  "data/raw/google_acs_match_review.csv"
)

View(review_table)

review_table <- read_csv(
  "data/raw/google_acs_match_review_completed.csv",
  show_col_types = FALSE
)

accepted_matches <- review_table |>
  filter(decision == "accept") |>
  transmute(
    google_region,
    acs_metro_name = suggested_acs_name,
    metro_code,
    match_type = "Manual review",
    distance,
    notes
  )

# Create the final crosswalk
accepted_matches <- review_table |>
  filter(decision == "accept") |>
  transmute(
    google_region,
    acs_metro_name = suggested_acs_name,
    metro_code,
    match_type = "Manual review",
    distance,
    notes
  )

write_csv(
  accepted_matches,
  "data/raw/google_acs_crosswalk.csv"
)

# Merge
trends <- read_csv(
  "data/raw/google_trends_tidy.csv",
  show_col_types = FALSE
)

acs <- read_csv(
  "data/raw/acs_2024_5yr_metro.csv",
  show_col_types = FALSE
)

analysis_df <- trends |>
  inner_join(accepted_matches, by = "google_region") |>
  left_join(
    acs,
    by = c(
      "acs_metro_name" = "metro_name",
      "metro_code"
    )
  )

# check merge
analysis_df |>
  summarise(
    rows = n(),
    google_regions = n_distinct(google_region),
    acs_metros = n_distinct(acs_metro_name),
    missing_acs = sum(is.na(total_population))
  )

# Save dataset
write_csv(
  analysis_df,
  "data/analysis_df.csv"
)

#Validate saved dataset
analysis_df |>
  count(search_category)

analysis_df |>
  summarise(
    rows = n(),
    metros = n_distinct(acs_metro_name),
    missing_population = sum(is.na(total_population)),
    missing_arrival_share = sum(
      is.na(newer_arrival_share_foreign_born)
    )
  )

