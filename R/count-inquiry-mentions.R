# Count mentions of each catalogued data source in the UK Covid-19 Inquiry reports
#
# A rough signal of how much each source was relied on in decision-making
# and in the Inquiry's own assessment. Uses the search terms in the
# `inquiry_terms` column of sources.csv (ICU regular expressions) and the
# module report text files in data/covid19/inquiry/module-reports/txt.
# Writes the total count and a per-module breakdown back to sources.csv.
#
# Caveats: counts mentions, not use; generic terms (for example "excess
# deaths") are shared by several sources; only modules with a published
# report in this repo are counted.
library(here)
library(readr)
library(dplyr)
library(purrr)
library(stringr)

catalogue_file <- here("data", "covid19", "catalogue", "sources.csv")
report_dir <- here("data", "covid19", "inquiry", "module-reports", "txt")

# Read the full module reports ------------------------------------------------
# One string per module, line breaks collapsed so terms can span lines
reports <- tibble(file = list.files(report_dir, pattern = "full-report.*\\.txt$",
                                    full.names = TRUE)) |>
  mutate(module = str_extract(basename(file), "module-\\d+") |>
           str_replace("module-", "M"),
         text = map_chr(file, \(f) read_file(f) |> str_squish())) |>
  group_by(module) |>
  summarise(text = str_c(text, collapse = " "), .groups = "drop")

# Count matches per source and module ----------------------------------------
sources <- read_csv(catalogue_file, col_types = cols(.default = col_character()))

count_terms <- function(pattern) {
  if (is.na(pattern) || pattern == "") {
    return(list(total = NA_character_, modules = NA_character_))
  }
  n <- str_count(reports$text, regex(pattern))
  by_module <- str_c(reports$module, ":", n)[n > 0] |> str_c(collapse = ";")
  list(total = as.character(sum(n)), modules = by_module)
}

counts <- map(sources$inquiry_terms, count_terms)
sources <- sources |>
  mutate(inquiry_mentions = map_chr(counts, "total"),
         inquiry_modules = map_chr(counts, "modules"))

# Save and show the most-mentioned sources -----------------------------------
write_csv(sources, catalogue_file, na = "")

sources |>
  filter(!is.na(inquiry_mentions)) |>
  mutate(inquiry_mentions = as.integer(inquiry_mentions)) |>
  arrange(desc(inquiry_mentions)) |>
  select(source_id, stage, inquiry_mentions, inquiry_modules) |>
  print(n = 25)
