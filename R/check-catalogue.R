# Check the COVID-19 data catalogue and summarise its coverage
#
# Reads the three catalogue tables in data/covid19/catalogue/:
#   sources.csv     one row per data source or publication
#   indicators.csv  one row per metric, linked to one or more sources
#   baselines.csv   one row per baseline (denominator, capacity, expected level, lookup)
# Checks ids and links, then summarises access, status and discovery routes.
library(here)
library(readr)
library(dplyr)
library(tidyr)
library(stringr)

catalogue_dir <- here("data", "covid19", "catalogue")

# Read tables ---------------------------------------------------------------
# Read everything as character so that blank dates stay blank
read_catalogue <- function(file) {
  read_csv(file.path(catalogue_dir, file),
           col_types = cols(.default = col_character()))
}
sources <- read_catalogue("sources.csv")
indicators <- read_catalogue("indicators.csv")
baselines <- read_catalogue("baselines.csv")

# Helper: split a semicolon-separated column into one row per value
split_long <- function(data, id_col, list_col) {
  data |>
    select(all_of(c(id_col, list_col))) |>
    separate_longer_delim(all_of(list_col), delim = ";") |>
    filter(!is.na(.data[[list_col]]), .data[[list_col]] != "")
}

# Check ids are unique ------------------------------------------------------
check_unique <- function(data, id_col, table) {
  dupes <- data |> count(.data[[id_col]]) |> filter(n > 1)
  if (nrow(dupes) > 0) {
    warning(table, ": duplicate ids: ", paste(dupes[[id_col]], collapse = ", "))
  }
}
check_unique(sources, "source_id", "sources")
check_unique(indicators, "indicator_id", "indicators")
check_unique(baselines, "baseline_id", "baselines")

# Check links between tables ------------------------------------------------
# Every indicator must point to sources and baselines that exist
missing_sources <- split_long(indicators, "indicator_id", "source_id") |>
  anti_join(sources, by = "source_id")
missing_baselines <- split_long(indicators, "indicator_id", "baseline_ids") |>
  anti_join(baselines, by = c("baseline_ids" = "baseline_id"))
if (nrow(missing_sources) > 0) print(missing_sources)
if (nrow(missing_baselines) > 0) print(missing_baselines)

# Check controlled vocabularies and dates -----------------------------------
allowed <- list(
  access = c("open", "restricted", "foi", "unknown"),
  status = c("live", "stopped", "changed", "paused", "unknown"),
  verified = c("yes", "partial", "no")
)
for (col in names(allowed)) {
  bad <- setdiff(unique(c(sources[[col]], baselines[[col]])), allowed[[col]])
  if (length(bad) > 0) warning(col, ": unexpected values: ", toString(bad))
}
bad_dates <- bind_rows(sources, baselines) |>
  select(any_of(c("source_id", "baseline_id")), time_start, time_end) |>
  pivot_longer(c(time_start, time_end), values_to = "date") |>
  filter(!is.na(date), is.na(as.Date(date, optional = TRUE)))
if (nrow(bad_dates) > 0) print(bad_dates)

# Summarise coverage --------------------------------------------------------
# Priority: 1 England and UK-wide, 2 Wales, 3 Scotland and Northern Ireland
sources |> count(tier, stage) |> print(n = 30)
sources |> count(priority, access)
sources |> count(access, status)
indicators |> count(verified)
baselines |> count(priority, baseline_type)

# Indicators without any baseline yet
indicators |>
  filter(is.na(baseline_ids)) |>
  select(indicator_id, metric_label)

# Discovery routes and a rough capture-recapture estimate -------------------
# Compare two groups of routes: official publications versus
# Inquiry evidence or literature. The Chapman estimator gives a rough
# estimate of the total number of sources. The routes are not independent,
# so treat it as a lower bound.
routes <- split_long(sources, "source_id", "discovery_routes")
routes |> count(discovery_routes)

found_official <- routes |>
  filter(discovery_routes %in% c("official", "collator")) |>
  distinct(source_id)
found_other <- routes |>
  filter(discovery_routes %in% c("inquiry", "literature")) |>
  distinct(source_id)
n1 <- nrow(found_official)
n2 <- nrow(found_other)
m <- nrow(semi_join(found_official, found_other, by = "source_id"))
chapman <- (n1 + 1) * (n2 + 1) / (m + 1) - 1
cat("Official:", n1, " Inquiry/literature:", n2, " Both:", m,
    " Chapman estimate of total sources:", round(chapman, 1), "\n")
