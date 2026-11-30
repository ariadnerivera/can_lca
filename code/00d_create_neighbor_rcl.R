library(sf)
library(spdep)
library(tigris)
library(tidyverse)
library(here)

options(tigris_use_cache = TRUE)

# Load state boundaries and exclude territories
states_sf <- tigris::states(cb = TRUE, year = 2020) |>
  filter(!STUSPS %in% c("AS", "GU", "MP", "PR", "VI"))

# Get neighbor list using Queen contiguity
neighbors <- poly2nb(states_sf)

adj_matrix <- nb2mat(neighbors, style = "B", zero.policy = TRUE)
rownames(adj_matrix) <- states_sf$STUSPS
colnames(adj_matrix) <- states_sf$STUSPS


# List of neighbor pairs
adj_long <- as.data.frame(adj_matrix) %>%
  rownames_to_column(var = "stabbr") %>%
  pivot_longer(cols = -stabbr, names_to = "neighbor_state", values_to = "is_neighbor") %>%
  filter(is_neighbor == 1)

### Load cannabis dataset
cannabisdata <- read.csv(here("data", "3_analytic", "cannabis_lca_analytic_2013_2024_updated.csv"))

cannabis <- subset(cannabisdata, select = c("styr", "stname", "stabbr", 
                                            "stfips", "year",  "rml"))

# Get all neighbor pairs for each year
neighbors_panel <- cannabis %>%
  left_join(adj_long, by = "stabbr") %>%
  rename(focal_state = stabbr, neighbor = neighbor_state)

neighbors_panel2 <- neighbors_panel %>%
  left_join(cannabis, by = c("neighbor" = "stabbr", "year" = "year")) %>%
  rename(neighbor_has_rml = rml.y, has_policy = rml.x)


neighbors_rml_indicator <- neighbors_panel2 %>%
  group_by(focal_state, year) %>%
  summarize(any_neighbor_has_rml = as.integer(any(neighbor_has_rml == 1, na.rm = TRUE)), .groups = "drop")


# This script extends to 
neighbors_rml_summary <- neighbors_panel2 %>%
  group_by(focal_state, year) %>%
  summarize(
    any_neighbor_has_rml = as.integer(any(neighbor_has_rml == 1, na.rm = TRUE)),
    pct_neighbors_with_rml = mean(neighbor_has_rml == 1, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    pct_neighbors_with_rml = ifelse(is.nan(pct_neighbors_with_rml), 0, pct_neighbors_with_rml),
    pct_neighbors_with_rml = round(pct_neighbors_with_rml, 3)
  )

write.csv(neighbors_rml_indicator, here("data", "2_intermediate", "any_neighbor_has_rml.csv"))

write.csv(neighbors_rml_summary, here("data", "2_intermediate", "any_pct_neighbor_rml_2013_2024.csv"))

