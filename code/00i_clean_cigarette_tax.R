# -----------------------------------------------------------------------------
# This script etracts state cigarette excise tax rates by year from the Urban-Brookings
# Tax Policy Center (TPC) PDF "State Cigarette Taxes" (compiled by FTA).
#
# Output: long panel (state x year) and wide table, saved as CSV.
# -----------------------------------------------------------------------------

#install.packages("pdftools")
library(pdftools)
library(tidyverse)
library(here)

years_wanted <- 2019:2023

url      <- "https://taxpolicycenter.org/sites/default/files/statistics/pdf/state_cigarette_rates_12.pdf"
pdf_file <- file.path(tempdir(), "state_cigarette_rates.pdf")
download.file(url, pdf_file, mode = "wb")   # "wb" keeps the PDF intact on Windows

pages <- pdf_text(pdf_file)                 # character vector, one element per page

# --- 1. Which year is each page? ---------------------------------------------
# Titles vary: "[as of January 1, 2023]", "January 1, 2020",
# "State Cigarette Taxes, 2019". Dates like "December 31, 2023" in the
# Minnesota footnote are deliberately not matched.
page_year <- function(txt) {
  y <- str_match(txt, "January 1, (\\d{4})")[, 2]
  if (is.na(y)) y <- str_match(txt, "State Cigarette Tax(?:es| Rates)[^\\n]*?,\\s*(\\d{4})")[, 2]
  as.integer(y)
}

# --- 2. Parse the state rows on a page ---------------------------------------
# Match only real jurisdiction names, longest first, so "West Virginia" is not
# read as "Virginia" and "Arkansas" is not read as "Kansas".
jurisdictions <- c(state.name, "Dist. of Columbia")
jur_regex <- jurisdictions[order(-nchar(jurisdictions))] |>
  str_replace_all("\\.", "\\\\.") |>
  paste(collapse = "|")

# name, optional footnote markers "(a)" "(a) (c)" "(a)(c)", rate, rank
row_regex <- paste0(
  "\\b(", jur_regex, ")",
  "\\s*((?:\\([a-z]\\)\\s*)*)",
  "\\s+(\\d+(?:\\.\\d+)?)",
  "\\s+(\\d{1,2})\\b"
)

parse_page <- function(txt) {
  lines <- str_split(txt, "\n")[[1]]
  m <- do.call(rbind, str_match_all(lines, row_regex))   # up to 2 matches per line
  tibble(
    state     = m[, 2],
    footnotes = str_remove_all(m[, 3], "\\s"),            # e.g. "(a)(c)"
    tax_cents = as.numeric(m[, 4]),
    rank      = as.integer(m[, 5])
  )
}

# --- 3. Run over the pages for the years wanted ------------------------------
cig_tax <- bind_rows(lapply(pages, function(txt) {
  yr <- page_year(txt)
  if (is.na(yr) || !yr %in% years_wanted) return(NULL)
  parse_page(txt) |> mutate(year = yr, .before = 1)
})) |>
  mutate(
    state      = recode(state, "Dist. of Columbia" = "District of Columbia"),
    state_abb  = c(setNames(state.abb, state.name), "District of Columbia" = "DC")[state],
    tax_dollars = tax_cents / 100,
    local_tax_possible = str_detect(footnotes, "\\(a\\)")  # footnote (a) = local add-on taxes
  ) |>
  distinct(year, state, .keep_all = TRUE) |>
  arrange(year, state)

# --- 4. Checks ---------------------------------------------------------------
counts <- count(cig_tax, year)
print(counts)
if (any(counts$n != 51)) warning("Some years do not have 51 jurisdictions; inspect the page text.")

missing_years <- setdiff(years_wanted, counts$year)
if (length(missing_years) > 0)
  message("Not in this PDF: ", paste(missing_years, collapse = ", "),
          " (latest page is January 1, 2023). Add these from another source.")

# Spot-check known changes: Colorado 84 -> 194 (2021), Maryland 200 -> 375 (2022),
# Virginia 30 -> 60 (2021)
cig_tax |>
  filter(state %in% c("Colorado", "Maryland", "Virginia")) |>
  select(year, state, tax_cents) |>
  pivot_wider(names_from = year, values_from = tax_cents) |>
  print()

# --- 5. Save -----------------------------------------------------------------
cig_tax_wide <- cig_tax |>
  select(state, state_abb, year, tax_cents) |>
  pivot_wider(names_from = year, values_from = tax_cents, names_prefix = "cents_")

write_csv(cig_tax, here("data", "2_intermediate", "state_cigarette_tax_long.csv"))   # for merging into a panel
write_csv(cig_tax_wide, here("data", "2_intermediate", "state_cigarette_tax_wide.csv"))   # for eyeballing
