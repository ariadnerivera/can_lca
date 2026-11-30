# ============================================================
# Table 1: RCL policy domains, provisions, category distribution
# ============================================================

library(here)
library(tidyverse)

# Load dataset
cannabispol <- read_csv(here("data", "3_analytic", "cannabis_lca_analytic_2013_2024_updated.csv"), show_col_types = FALSE)

# Relabel RML to RCL 
                        
cannabispol <- cannabispol %>% mutate(rcl = rml == 1L)

table(cannabispol$rcl)

# Obtain denominator counts
n_all_styr <- nrow(cannabispol)
n_rcl_styr <- sum (cannabispol$rcl)
n_states_dc <- n_distinct(cannabispol$stabbr[ cannabispol$rcl])

cat("state-years:", n_all_styr, "| RCL state-years:", n_rcl_styr,
    "| RCL states + DC:", n_states_dc, "\n")

# Flag if denominators are not the expected 612 / 131 / 25
if (n_all_styr != 612 || n_rcl_styr != 131 || n_states_dc != 25) {
  cat("FLAG: denominators differ from expected (612 / 131 / 25) -- check rml coding\n")
} else {
  cat("PASS: denominators are 612 state-years, 131 RCL state-years, 25 jurisdictions\n")
}

cannabispol <- cannabispol %>%
  mutate(rmlhc_raw = rmlhc,
         rmlhc     = if_else(rml == 1, rmlhc, 0))

recoded_hc <- cannabispol %>%
  filter(rmlhc != rmlhc_raw) %>%
  select(stabbr, year, rml, rmlhc_raw, rmlhc)
print(recoded_hc)   # expect VA 2021, NM 2021, RI 2022

# Collapse tax category 

cannabispol <- cannabispol %>% 
  mutate(tax3 = replace_values(tax2, 3 ~2, 4~3))


cannabispol %>% count(tax2, tax3)


# Create table labels that include domain, provision, variable name, level, 
# if included in the final LCA model, the full label, 
# and short a label to be used in Figure 2" 

labels <- tribble(
  ~domain,                    ~provision,                    ~var,      ~level, ~lca,  ~full_label,                                                                              ~short_label,
  # --- Governance -------------------------------------------
  "Governance",               "Regulatory agency composition", "regag",   0L, FALSE, "Does not apply",                                                                          "Agency - N/A",
  "Governance",               "Regulatory agency composition", "regag",   1L, FALSE, "Regulatory agencies did not include a public health or consumer protection agency",          "Agency - No PH",
  "Governance",               "Regulatory agency composition", "regag",   2L, FALSE, "Regulatory agencies included a public health or consumer protection agency",                 "Agency - PH",
  "Governance",               "Role of local authority",       "lcauth",  0L, TRUE,  "Does not apply or no local authority provision",                                           "Local - None",
  "Governance",               "Role of local authority",       "lcauth",  1L, TRUE,  "Localities authorized to regulate recreational cannabis within their borders",             "Local - Regulate",
  "Governance",               "Role of local authority",       "lcauth",  2L, TRUE,  "Localities authorized to opt out of the statewide system or to regulate within their borders", "Local - Opt-out + regulate",
  # --- Products permitted -----------------------------------
  "Products permitted",       "THC potency limits",            "thclim",  0L, TRUE,  "Does not apply or no potency limit specified for retail products",                                             "THC limit - None",
  "Products permitted",       "THC potency limits",            "thclim",  1L, TRUE,  "Potency limit specified for one or more product types",                                    "THC limit - Yes",
  # --- Access and retail controls ----------------------------
  "Access and retail controls","Home cultivation",              "rmlhc",   0L, FALSE, "Does not apply or home cultivation not permitted",                                         "Cultivation - No",
  "Access and retail controls","Home cultivation",              "rmlhc",   1L, FALSE, "Home cultivation permitted",                                                              "Cultivation - Yes",
  "Access and retail controls","Home delivery",                 "hmdl",    0L, TRUE,  "Does not apply or no home delivery provision",                                             "Delivery - None",
  "Access and retail controls","Home delivery",                 "hmdl",    1L, TRUE,  "Home delivery allowed, with or without restrictions",                                     "Delivery - Allowed",
  "Access and retail controls","Home delivery",                 "hmdl",    2L, TRUE,  "Home delivery prohibited",                                                                "Delivery - Prohibited",
  "Access and retail controls","Statewide retail outlet limits", "estlm",   0L, FALSE, "Does not apply or no limit on number of retail licenses specified",                        "Outlet cap - No",
  "Access and retail controls","Statewide retail outlet limits", "estlm",   1L, FALSE, "Limit on number of retail licenses",                       "Outlet cap - Yes",
  # --- Consumption restrictions -----------------------------
  "Consumption restrictions", "Public use restrictions",       "pblus",   0L, TRUE,  "Does not apply or no public use provision",                                                "Public use - None",
  "Consumption restrictions", "Public use restrictions",       "pblus",   1L, TRUE,  "Public use restricted but not prohibited",                                                "Public use - Restricted",
  "Consumption restrictions", "Public use restrictions",       "pblus",   2L, TRUE,  "Public use prohibited",                                                                   "Public use - Prohibited",
  "Consumption restrictions", "Permitted consumption setting for retail cannabis", "rtl", 0L, TRUE, "Does not apply or no retail sales permitted (neither on- nor off-premises)",                               "Retail - None",
  "Consumption restrictions", "Permitted consumption setting for retail cannabis", "rtl", 1L, TRUE, "Retail sales for off-premises consumption only",                            "Retail - Off-premises only",
  "Consumption restrictions", "Permitted consumption setting for retail cannabis", "rtl", 2L, TRUE, "Retail sales for both on- and off-premises consumption",                    "Retail - On + off",
  # --- Pricing and taxation ---------------------------------
  "Pricing and taxation",     "Pricing controls",              "prcng",   0L, TRUE,  "Does not apply or no pricing controls in place",                                          "Pricing - None",
  "Pricing and taxation",     "Pricing controls",              "prcng",   1L, TRUE,  "One or more pricing controls in place",                                                   "Pricing - Yes",
  "Pricing and taxation",     "Taxation regime",               "tax2",    0L, FALSE,  "Does not apply or no taxation provision",                                                  "Tax - None",
  "Pricing and taxation",     "Taxation regime",               "tax2",    1L, FALSE,  "Sales-based tax only",                                                                    "Tax - Sales",
  "Pricing and taxation",     "Taxation regime",               "tax2",    2L, FALSE,  "Weight-based tax only",                                                                   "Tax - Weight",
  "Pricing and taxation",     "Taxation regime",               "tax2",    3L, FALSE,  "Combined sales- and weight-based tax",                                                    "Tax - Sales + weight",
  "Pricing and taxation",     "Taxation regime",               "tax2",    4L, FALSE,  "Potency-based (THC) tax",                                                                 "Tax - Potency",
  "Pricing and taxation", "Taxation regime", "tax3", 0L, TRUE, "Does not apply or no taxation provision",                           "Tax - None",
  "Pricing and taxation", "Taxation regime", "tax3", 1L, TRUE, "Sales-based tax only",                                              "Tax - Sales",
  "Pricing and taxation", "Taxation regime", "tax3", 2L, TRUE, "Weight-based tax, with or without an accompanying sales-based tax",  "Tax - Weight (±sales)",
  "Pricing and taxation", "Taxation regime", "tax3", 3L, TRUE, "Potency-based (THC) tax",                                           "Tax - Potency",
  # --- Marketing --------------------------------------------
  "Marketing", "Packaging requirements", "pkr", 0L, FALSE, "Does not apply or no packaging requirements",                                                       "Packaging - None",
  "Marketing", "Packaging requirements", "pkr", 1L, FALSE, "Packaging requirements in place (e.g., child-resistant, tamper-resistant); serving size not required", "Packaging - No serving size",
  "Marketing", "Packaging requirements", "pkr", 2L, FALSE, "Packaging required to state serving size",                                                           "Packaging - Serving size",
  "Marketing", "Warning labeling requirements", "warnr", 0L, FALSE, "Does not apply or no warning labeling requirements",                                       "Warning - None",
  "Marketing", "Warning labeling requirements", "warnr", 1L, FALSE, "Warning label required to state THC content or serving size, but not both",               "Warning - THC or serving size",
  "Marketing", "Warning labeling requirements", "warnr", 2L, FALSE, "Warning label required to state both THC content and serving size",                       "Warning - THC + serving size",
  "Marketing", "Packaging or warning labeling (combined indicator)", "pkwrn", 0L, TRUE, "Neither serving size on packaging nor both THC content and serving size on warning label required, or does not apply", "Label - None",
  "Marketing", "Packaging or warning labeling (combined indicator)", "pkwrn", 1L, TRUE, "Serving size required on packaging, or both THC content and serving size required on warning label",                  "Label - Serving size/THC",
  "Marketing",                "Advertising restrictions",      "adgn",    0L, TRUE,  "Does not apply or no advertising restrictions",                                            "Advertising - None",
  "Marketing",                "Advertising restrictions",      "adgn",    1L, TRUE,  "Advertising content or placement restricted, not both",                                    "Advertising - Content or placement",
  "Marketing",                "Advertising restrictions",      "adgn",    2L, TRUE,  "Advertising content and placement both restricted",                                       "Advertising - Content + placement",
  # --- Underage restrictions --------------------------------
  "Underage restrictions",    "Underage prohibitions",         "undrg2",  0L, FALSE, "Does not apply",                                                                          "Underage - N/A",
  "Underage restrictions",    "Underage prohibitions",         "undrg2",  1L, FALSE, "Furnishing, possession and/or purchase prohibited; consumption not explicitly prohibited", "Underage - No consumption ban",
  "Underage restrictions", "Underage prohibitions", "undrg2", 2L, FALSE, "Consumption explicitly prohibited", "Underage - Consumption banned",
  # --- Driving restrictions ---------------------------------
  "Driving restrictions",     "Adult impaired driving",        "drvpr2",  0L, TRUE,  "Does not apply",                                                                          "Driving - N/A",
  "Driving restrictions",     "Adult impaired driving",        "drvpr2",  1L, TRUE,  "No cannabis-specific prohibition; general impaired-driving laws apply",                    "Driving - General",
  "Driving restrictions",     "Adult impaired driving",        "drvpr2",  2L, TRUE,  "Driving prohibited; no THC limit or evidentiary standard specified",                       "Driving - No THC limit",
  "Driving restrictions",     "Adult impaired driving",        "drvpr2",  3L, TRUE,  "Driving prohibited; THC limit specified",                                                 "Driving - THC limit",
  "Driving restrictions",     "Open container in the passenger compartment",               "opncn",   0L, TRUE,  "Does not apply",                                                                          "Open container - N/A",
  "Driving restrictions",     "Open container in the passenger compartment",               "opncn",   1L, TRUE,  "No open container law",                                                                   "Open container - No law",
  "Driving restrictions",     "Open container in the passenger compartment",               "opncn",   2L, TRUE,  "Open containers prohibited in passenger compartments",                                    "Open container - Prohibited"
) %>%
  mutate(provision = factor(provision, levels = unique(provision)),
         domain    = factor(domain,    levels = unique(domain)))

vars <- unique(labels$var)

# Save labels to use later in figures and other tables
write_csv(labels, here("data", "3_analytic", "lca_provisions_category_labels.csv"))


missing_vars <- setdiff(vars, names(cannabispol))
if (length(missing_vars) > 0) {
  cat("FLAG: variables in labels but not in data:", paste(missing_vars, collapse = ", "), "\n")
}

observed_levels <- cannabispol %>%
  select(all_of(vars)) %>%
  pivot_longer(everything(), names_to = "var", values_to = "level") %>%
  mutate(level = as.integer(level)) %>%
  distinct(var, level)


unlabelled <- anti_join(observed_levels, labels, by = c("var", "level"))
if (nrow(unlabelled) > 0) {
  cat("FLAG: observed levels with no label row:\n"); print(unlabelled)
} else {
  cat("PASS: every observed level has a label row\n")
}


# Obtain counts per variable 
long <- cannabispol %>%
  select(stabbr, year, rcl, all_of(vars)) %>%
  pivot_longer(all_of(vars), names_to = "var", values_to = "level") %>%
  mutate(level = as.integer(level))

counts_all <- long %>% count(var, level, name = "n_all")

counts_rcl <- long %>% filter(rcl) %>%
  group_by(var, level) %>%
  summarise(n_rcl    = n(),
            n_states = n_distinct(stabbr),
            .groups = "drop")

# Create table 1 
tab1 <- labels %>%
  left_join(counts_all, by = c("var", "level")) %>%
  left_join(counts_rcl, by = c("var", "level")) %>%
  mutate(across(c(n_all, n_rcl, n_states), ~ as.integer(replace_na(.x, 0L))),
         pct_all  = round(100 * n_all / n_all_styr, 1),
         pct_rcl  = round(100 * n_rcl / n_rcl_styr, 1),
         lca_flag = if_else(lca, "Yes", "No")) %>%
  arrange(domain, provision, level)

# Check all provisions sums to 612 state-years, and 131 state-years with RCL
chk <- tab1 %>%
  group_by(provision) %>%
  summarise(sum_all = sum(n_all),
            sum_rcl = sum(n_rcl),
            ok_all  = sum_all == n_all_styr,
            ok_rcl  = sum_rcl == n_rcl_styr,
            .groups = "drop")

if (all(chk$ok_all) && all(chk$ok_rcl)) {
  cat("PASS: every provision sums to", n_all_styr, "and", n_rcl_styr, "\n")
} else {
  cat("FAIL -- inspect:\n"); print(filter(chk, !ok_all | !ok_rcl))
}

# any jurisdiction appearing in >1 category of the same provision?
tab1 %>% group_by(provision) %>%
  summarise(state_appearances = sum(n_states), .groups = "drop") %>%
  mutate(exceeds_25 = state_appearances > n_states_dc) %>%
  print(n = Inf)

# Flag non-baseline categories where the two columns do not reconcile
# (i.e. the provision was in effect in state-years before the RCL flag turns on).
# Expected: home cultivation permitted, 117 vs 114 (VA 2021, NM 2021, RI 2022).
mismatch <- tab1 %>%
  filter(level > 0, n_all != n_rcl) %>%
  select(provision, full_label, n_all, n_rcl)

if (nrow(mismatch) > 0) {
  cat("FLAG: non-baseline categories where all state-years != RCL state-years:\n")
  print(mismatch, n = Inf)
  cat("  -> footnote these in Table 1; confirm which state-years drive the gap\n")
} else {
  cat("PASS: all non-baseline categories reconcile across columns\n")
}

# Specific state-years driving each mismatch, for the footnote
if (nrow(mismatch) > 0) {
  mismatch_vars <- tab1 %>% filter(level > 0, n_all != n_rcl) %>% pull(var) %>% unique()
  long %>%
    filter(var %in% mismatch_vars, level > 0, !rcl) %>%
    arrange(var, stabbr, year) %>%
    print(n = Inf)
}

# Flag sparse categories (<10% of RCL state-years), per Sinha et al. (2021)
sparse <- tab1 %>%
  filter(lca, level > 0, pct_rcl < 10) %>%
  select(provision, full_label, n_rcl, pct_rcl)

if (nrow(sparse) > 0) {
  cat("FLAG: LCA indicator categories below 10% of RCL state-years:\n")
  print(sparse, n = Inf)
} else {
  cat("PASS: no LCA indicator category below 10% of RCL state-years\n")
}

#### Format table to save
# Em dash for zero cells so empty is distinguishable from a true zero
fmt_np <- function(n, pct) if_else(n == 0, "\u2014", sprintf("%d (%.1f)", n, pct))

Table1 <- tab1 %>%
  transmute(Domain = as.character(domain),
            Provision = as.character(provision),
            LCA = lca_flag,
            Category = full_label,
            `All state-years n (%)` = fmt_np(n_all, pct_all),
            `RCL state-years n (%)` = fmt_np(n_rcl, pct_rcl),
            `States (n)` = if_else(n_states == 0, "\u2014", as.character(n_states))) %>%
  # blank repeated Domain/Provision so the CSV reads like the final table
  group_by(Provision) %>%
  mutate(Domain    = if_else(row_number() == 1, Domain, ""),
         Provision = if_else(row_number() == 1, as.character(Provision), ""),
         LCA       = if_else(Provision != "", LCA, "")) %>%
  ungroup()

table1_note <- paste0(
  "Values are n (%); the States column reports counts only. 'LCA' indicates whether the ",
  "provision was retained as an indicator in the final latent class model; 11 of the 16 ",
  "candidate provisions were retained. Packaging and warning labeling requirements were coded ",
  "as two separate provisions and combined into a single indicator before analysis, so the 16 ",
  "candidate provisions appear as 15 rows (see Table S1). Percentages in column 5 are of all ",
  n_all_styr, " state-years (51 jurisdictions x 12 years, 2013-2024); percentages in column 6 ",
  "are of the ", n_rcl_styr, " state-years in which an RCL was in effect. Within each provision, ",
  "the two columns sum to ", n_all_styr, " and ", n_rcl_styr, " respectively. States = number of ",
  "jurisdictions (including the District of Columbia) with at least one RCL state-year in that ",
  "category between 2013 and 2024; because provisions changed within jurisdictions over time, a ",
  "jurisdiction may appear in more than one category, so row totals may exceed the ", n_states_dc,
  " jurisdictions with an RCL in effect at any point during the study period."
)
cat(table1_note, "\n")

write_csv(Table1, here("results", "tables", "Table1_provision_distribution.csv"))

