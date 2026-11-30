# -------------------------------------
# Script: 02b_local_dependence_sd.R
# Author: Ariadne Rivera
# Updated: 11/10/2026
# Purpose:
#  This script assesses the local independence assumption of the 4-class solution
#  It extracts TECH10 bivariate Pearson chi-squares, flags residual
#  associations using df = (r-1)(c-1) and a Bonferroni correction,
#  summarizes model fit, and compares class membership across models.
# -------------------------------------

# Load libraries
library(tidyverse)
library(here)
library(MplusAutomation)
library(glue)
library(gt)

# Set directories
dir_orig   <- here("results", "revision", "main")
dir_updated  <- here("results", "lca", "main", "sd")
dir_c1     <- here("results", "revision", "collapsed1")
dir_c2     <- here("results", "revision", "collapsed2")
dir_tables <- here("results", "tables", "main", "sd")

walk(c(dir_c2, dir_tables), ~ if (!dir.exists(.x)) dir.create(.x, recursive = TRUE))

########################
# Collapsed2 recodes (expected counts):
# tax3c   0 - No tax law, 1 - Sales based only, 2 - Weight or potency based (497/83/32)
# lcauth2 0 - No local authority, 1 - Any local authority (510/102)
# adgn2   0 - No advertising restrictions, 1 - Any restrictions (511/101)
# drvpr4  drvpr2 categories 1 and 2 combined (481/93/38)



########################
# Models to compare
########################

models <- tribble(
  ~label,                         ~file,
  "Original (tax 5 categories)",  file.path(dir_orig, "c4_lca_standard.out"),
  "Main (tax 4 categories)",      file.path(dir_updated, "c4_lca_main_sd.out"),
  "Collapsed1",                   file.path(dir_c1, "c4_lca_collapsed1.out"),
  "Collapsed2",                   file.path(dir_c2, "c4_lca_collapsed2.out")
)

# Check all output files exist
stopifnot(all(file.exists(models$file)))

########################
# Functions to extract TECH10 bivariate fit
########################

# Read bivariate Pearson chi-squares and number of categories per pair
parse_tech10 <- function(out_file) {
  
  out_lines <- readLines(out_file, warn = FALSE)
  
  start <- grep("BIVARIATE MODEL FIT INFORMATION", out_lines, fixed = TRUE)
  end   <- grep("Overall Bivariate Pearson Chi-Square", out_lines, fixed = TRUE)
  
  if (length(start) != 1 | length(end) != 1) {
    stop(glue("TECH10 bivariate section not found in {out_file}"))
  }
  
  out_lines <- out_lines[(start + 1):end]
  
  pairs_list <- list()
  current <- NULL
  
  for (ln in out_lines) {
    
    # Pair header (e.g., "LCAUTH   THCLIM")
    if (str_detect(ln, "^\\s+[A-Z][A-Z0-9_]*\\s+[A-Z][A-Z0-9_]*\\s*$")) {
      vars <- str_split(str_trim(ln), "\\s+")[[1]]
      current <- list(var1 = vars[1], var2 = vars[2], r = 0L, c = 0L)
      
      # Category rows: track number of categories for each variable
    } else if (!is.null(current) & str_detect(ln, "^\\s+Category\\s+\\d+\\s+Category\\s+\\d+")) {
      cats <- as.integer(str_match(ln, "Category\\s+(\\d+)\\s+Category\\s+(\\d+)")[, 2:3])
      current$r <- max(current$r, cats[1])
      current$c <- max(current$c, cats[2])
      
      # Bivariate Pearson chi-square for the pair
    } else if (!is.null(current) & str_detect(ln, "^\\s+Bivariate Pearson Chi-Square")) {
      current$chisq <- as.numeric(str_trim(str_extract(ln, "[-0-9.]+\\s*$")))
      pairs_list[[length(pairs_list) + 1]] <- as_tibble(current)
      current <- NULL
    }
  }
  
  overall <- as.numeric(str_trim(str_extract(out_lines[length(out_lines)], "[-0-9.]+\\s*$")))
  
  list(pairs = bind_rows(pairs_list), overall = overall)
}

# Use base names for recoded variables so pairs line up across models
harmonize_names <- function(v) {
  str_replace(v, "^(LCAUTH|TAX|ADGN|DRVPR)\\w*$", "\\1")
}

# Flag residual associations: df = (r-1)(c-1), alpha = .05 and Bonferroni
ld_summary <- function(out_file, label, alpha = 0.05) {
  
  tech10 <- parse_tech10(out_file)
  n_pairs <- nrow(tech10$pairs)
  
  pairs <- tech10$pairs %>% 
    mutate(
      df       = (r - 1L) * (c - 1L),
      p        = pchisq(chisq, df, lower.tail = FALSE),
      flag05   = p < alpha,
      flagbonf = p < alpha / n_pairs,
      pair     = paste(harmonize_names(var1), harmonize_names(var2), sep = "–"),
      model    = label
    )
  
  summary <- tibble(
    model    = label,
    n_pairs  = n_pairs,
    n_flag05 = sum(pairs$flag05),
    n_bonf   = sum(pairs$flagbonf),
    overall  = tech10$overall
  )
  
  list(pairs = pairs, summary = summary)
}

########################
# Extract local dependence results
########################

ld_results <- map2(models$file, models$label, ld_summary)

ld_pairs <- map_dfr(ld_results, "pairs") %>% 
  mutate(model = factor(model, levels = models$label))

ld_overall <- map_dfr(ld_results, "summary") %>% 
  mutate(model = factor(model, levels = models$label))

# Check overall bivariate chi-square
# Expected: Original = 337.795; Main = 297.162; Collapsed2 = 144.218
ld_overall

########################
# Create local dependence tables
########################

# Cell text: chi-square (df); bold = Bonferroni, * = p < .05
ld_cells <- ld_pairs %>% 
  mutate(cell = case_when(
    flagbonf ~ sprintf("**%.2f** (%d)", chisq, df),
    flag05   ~ sprintf("%.2f* (%d)", chisq, df),
    TRUE     ~ sprintf("%.2f (%d)", chisq, df)
  ))

ld_wide <- ld_cells %>% 
  select(pair, model, cell) %>% 
  pivot_wider(names_from = model, values_from = cell)

# Pairs with p < .05 in any model
flagged_pairs <- ld_pairs %>% 
  group_by(pair) %>% 
  filter(any(flag05)) %>% 
  distinct(pair) %>% 
  pull(pair)

# Summary rows
ld_summary_rows <- ld_overall %>% 
  transmute(
    model,
    `Pairs flagged at p < .05` = as.character(n_flag05),
    `Pairs flagged after Bonferroni` = as.character(n_bonf),
    `Overall bivariate Pearson χ²` = sprintf("%.1f", overall)
  ) %>% 
  pivot_longer(-model, names_to = "pair", values_to = "cell") %>% 
  pivot_wider(names_from = model, values_from = cell)

ld_all     <- bind_rows(ld_wide, ld_summary_rows)
ld_flagged <- bind_rows(ld_wide %>% filter(pair %in% flagged_pairs), ld_summary_rows)

write.csv(
  ld_all,
  file.path(dir_tables, "TableS5_LCA_LocalDependence_All_2013-2024.csv"),
  row.names = FALSE
)

write.csv(
  ld_flagged,
  file.path(dir_tables, "TableS5b_LCA_LocalDependence_Flagged_2013-2024.csv"),
  row.names = FALSE
)

# Table function
make_ld_table <- function(df, title) {
  df %>% 
    gt() %>% 
    tab_header(
      title = md(glue("<b>{title}</b>")),
      subtitle = md("All States 2013 - 2024")) %>% 
    cols_label(pair = "Pair") %>% 
    fmt_markdown(columns = -pair) %>% 
    sub_missing(columns = everything(), missing_text = "--") %>% 
    tab_footnote(
      footnote = md(glue(
        "*Note.* Values are TECH10 bivariate Pearson chi-squares (degrees of freedom), 
        df = (r-1)(c-1). * p < .05; **bold** = significant after Bonferroni correction 
        (α = .05/{ld_overall$n_pairs[1]}). Recoded indicators are labeled by their base name. 
        Original: tax with 5 categories. Main: tax collapsed to 4 categories. 
        Collapsed2: local authority, tax, advertising, and driving provisions further collapsed. 
        Tests treat state-years as independent and may flag more pairs than expected.")),
      locations = cells_title()) %>% 
    tab_options(
      column_labels.font.weight = "bold",
      table.font.size = "small",
      data_row.padding = px(3)) %>% 
    cols_align(align = "left", columns = pair) %>% 
    cols_align(align = "center", columns = -pair)
}

TableS5 <- make_ld_table(ld_all, "Bivariate Residuals for All Pairs of Provisions")

TableS5b <- make_ld_table(ld_flagged, "Pairs of Provisions with Residual Associations (p < .05) in Any Model")

gtsave(TableS5, file.path(dir_tables, "TableS5_LCA_LocalDependence_All_2013-2024.docx"))
gtsave(TableS5b, file.path(dir_tables, "TableS5b_LCA_LocalDependence_Flagged_2013-2024.docx"))

########################
# Model summary across codings
########################

# Load back executed models
lca_models <- map(models$file, ~ readModels(.x, quiet = TRUE))
names(lca_models) <- models$label

# Fit and class sizes for each model
model_summary <- map2_dfr(lca_models, models$label, function(mod, label) {
  
  class_sizes <- mod$savedata %>% 
    count(C) %>% 
    arrange(desc(n)) %>% 
    pull(n) %>% 
    paste(collapse = " / ")
  
  tibble(
    model       = label,
    LL          = mod$summaries$LL,
    Parameters  = mod$summaries$Parameters,
    BIC         = mod$summaries$BIC,
    Entropy     = mod$summaries$Entropy,
    class_sizes = class_sizes
  )
}) %>% 
  left_join(ld_overall %>% select(model, n_flag05, n_bonf, overall), by = "model")

# Check log-likelihood
# Expected: Original = -1182.280; Main = -1182.280; Collapsed2 = -1028.869
model_summary

write.csv(
  model_summary,
  file.path(dir_tables, "TableS6_LCA_CodingSensitivity_2013-2024.csv"),
  row.names = FALSE
)

TableS6 <- model_summary %>% 
  gt() %>% 
  tab_header(
    title = md("<b>Four-Class LCA Solution Across Indicator Codings</b>"), 
    subtitle = md("All States 2013 - 2024")) %>% 
  cols_label(
    model = "Model",
    LL = "Log-likelihood",
    Parameters = "Parameters",
    BIC = "BIC",
    Entropy = "Entropy",
    class_sizes = "Class sizes (state-years)",
    n_flag05 = "Pairs p < .05",
    n_bonf = "Pairs Bonferroni",
    overall = md("Overall bivariate χ²")) %>% 
  tab_footnote(
    footnote = md(
      "*Note.* BIC = bayesian information criterion. Pairs p < .05 and Pairs Bonferroni 
      are the number of 55 provision pairs with significant bivariate residuals. 
      Original: tax with 5 categories. Main: tax collapsed to 4 categories. 
      Collapsed2: local authority, tax, advertising, and driving provisions further collapsed. 
      Log-likelihoods are not comparable across models with different indicator codings."), 
    locations = cells_title()) %>% 
  tab_options(column_labels.font.weight = "bold") %>% 
  fmt_number(columns = c(LL, BIC, overall), decimals = 1) %>% 
  fmt_number(columns = Entropy, decimals = 3) %>% 
  cols_align(align = "left", columns = model) %>% 
  cols_align(align = "center", columns = -model)

gtsave(TableS6, file.path(dir_tables, "TableS6_LCA_CodingSensitivity_2013-2024.docx"))

########################
# Class stability: main vs other codings
########################

# Cross-tab of modal class assignment against the main model
compare_classes <- function(mod_ref, mod_comp, label) {
  mod_ref$savedata %>% 
    select(ID, C_main = C) %>% 
    inner_join(mod_comp$savedata %>% select(ID, C_comp = C), by = "ID") %>% 
    count(C_main, C_comp) %>% 
    mutate(comparison = label)
}

class_stability <- bind_rows(
  compare_classes(lca_models[["Main (tax 4 categories)"]],
                  lca_models[["Original (tax 5 categories)"]],
                  "Main vs Original"),
  compare_classes(lca_models[["Main (tax 4 categories)"]],
                  lca_models[["Collapsed2"]],
                  "Main vs Collapsed2")
)

# Agreement: share of state-years in the matching class
# (each main class matched to the class it overlaps with most)
class_agreement <- class_stability %>% 
  group_by(comparison, C_main) %>% 
  summarise(n_match = max(n), n_total = sum(n), .groups = "drop") %>% 
  group_by(comparison) %>% 
  summarise(agreement = sum(n_match) / sum(n_total), .groups = "drop")

# Check: agreement should be 1.000 for both comparisons
class_agreement

class_stability_tab <- class_stability %>% 
  pivot_wider(names_from = C_comp, values_from = n, 
              names_prefix = "Comparison_C", values_fill = 0) %>% 
  relocate(comparison)

write.csv(
  class_stability_tab,
  file.path(dir_tables, "TableS6b_LCA_ClassStability_2013-2024.csv"),
  row.names = FALSE
)
