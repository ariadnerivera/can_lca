# -------------------------------------
# Script: 05a_correlates_multinomial_3step
# Purpose:
#   Manual three-step approach (Vermunt, 2010; Asparouhov & Muthen, 2014)
#   Step 1: main four-class LCA on all 612 state-years (02a_main_sd.R)
#   Step 2: modal class assignment + classification-error logits
#   Step 3: multinomial regression of latent class on lagged state
#           characteristics (2020-2024), measurement fixed at step-2 logits,
#           SEs adjusted for clustering within states
# Output:
#   results/correlates/lca4_3step.inp/.out/.dat
#   results/correlates/3step_rrr_results.csv
#   results/tables/3step_rrr_table3.html
#   results/tables/3step_rrr_table3.docx
# -------------------------------------

library(tidyverse)
library(here)
library(MplusAutomation)
library(glue)
library(gt)

dir_main   <- here("results", "lca", "main", "sd")
output_dir <- here("results", "correlates")
tables_dir <- here("results", "tables")
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

# STEP 1: Read the main four-class model (all 612 state-years)

main_c4 <- readModels(file.path(dir_main, "c4_lca_main_sd.out"), quiet = TRUE)

main_sd <- main_c4$savedata          # indicators, CPROB1-4, C, ID
stopifnot(nrow(main_sd) == 612)

# Map ID -> state and year from the main analytic file
state_info <- read.csv(here("data", "3_analytic",
                            "cannabis_lca_analytic_2013_2024_updated.csv")) |>
  rename(ID = id) |>
  select(ID, stfips, stabbr, year)

main_sd <- main_sd |> left_join(state_info, by = "ID")
stopifnot(!anyNA(main_sd$year))

# Class labels from the main model (same mapping as 02a_main_sd.R)
class_labels <- c("1" = "Dispensary Access",
                  "2" = "Full Access",
                  "3" = "Pre-commercial",
                  "4" = "No RCL")

# Sanity check: No RCL must be class 4 (reference class in step 3)
stopifnot(sum(main_sd$C == 4) == 481)
table(main_sd$C)

############################################################
# STEP 2: Classification-error logits
############################################################
# D[k, j] = P(modal class = j | true class = k)
#         = sum_i CPROBk_i * 1(C_i = j) / sum_i CPROBk_i
# Logits use the last modal class as reference; probabilities are bounded
# at 1e-6, which reproduces Mplus's +/-13.816.

cp <- main_sd |> select(starts_with("CPROB")) |> as.matrix()
K  <- ncol(cp)

D <- sapply(1:K, function(j) colSums(cp[main_sd$C == j, , drop = FALSE])) /
     colSums(cp)
D <- pmax(D, 1e-6)
logits <- log(D / D[, K])

dimnames(logits) <- list(paste0("true_c", 1:K), paste0("n#", 1:K))
round(logits, 3)

# CHECK: compare with "Logits for the Classification Probabilities for the
# Most Likely Latent Class Membership" in c4_lca_main_sd.out.
# Expected (current output):
#   c1:  13.815   0.000   6.248   0
#   c2:   0.000  13.816   0.000   0
#   c3:   6.997   0.000  13.814   0
#   c4: -13.816 -13.816 -13.816   0

############################################################
# Prepare step-3 data (2020-2024 state-years)
############################################################

covars_raw <- read.csv(here("data", "3_analytic", "analytic_allvars_2020_2024.csv"))

covars <- covars_raw |>
  transmute(
    stfips, year,
    mrjprev  = MRJMON_12_plus_prev,
    cansls   = cansls_pc ,
    neighrml = pct_neighbors_with_rml,    # CHECK coding: 0-1 vs 0-100 vs binary
    yrsmml   = years_since_mml,
    beertax  = beertaxp100,               # cents per gallon
    cigtax = tax_cents, #did not include because it is highly colinear with pctrep
    pctrep   = pct_republican,
    socorg   = socialorg_pc,
    pcturban = pct_urbanpop_2010,
    medage,
    pctwhite = pct_NH_white,
    income   = medhhincp1K,
    unemp    = unemprate
  )

# Scaling checks before running
summary(covars$neighrml)
summary(covars$beertax)
summary(covars$cansls)

step3_data <- main_sd |>
  filter(year >= 2020, year <= 2024) |>
  transmute(ID, stfips, year, n = C) |>
  inner_join(covars, by = c("stfips", "year"))

stopifnot(nrow(step3_data) == 255)
stopifnot(!anyNA(step3_data))         # Mplus would drop cases missing on x

# Expected modal classes 2020-2024: Disp 42, Full 34, Pre 16, No RCL 163
table(class_labels[as.character(step3_data$n)])

############################################################
# STEP 3: Regression with measurement fixed at the logits
############################################################

covariate_names <- c("mrjprev", "cansls", "neighrml", "yrsmml", "beertax",
                     "cigtax", "pctrep", "socorg", "pcturban", "medage", 
                     "pctwhite", "income", "unemp")

class_statements <- map_chr(1:K, function(k) {
  vals <- logits[k, 1:(K - 1)]
  glue("%c#{k}%\n  [",
       paste0("n#", 1:(K - 1), "@", sprintf("%.3f", vals), collapse = " "),
       "];")
})

model_text <- model_text <- "
  %OVERALL%
  c ON mrjprev cansls neighrml yrsmml beertax
       cigtax pctrep socorg pcturban medage
       pctwhite income unemp;

  %c#1%
  [n#1@13.815 n#2@0 n#3@6.248];

  %c#2%
  [n#1@0 n#2@13.816 n#3@0];

  %c#3%
  [n#1@6.997 n#2@0 n#3@13.814];

  %c#4%
  [n#1@-13.816 n#2@-13.816 n#3@-13.816];
"

cat(model_text)

step3_model <- mplusObject(
  TITLE = "Manual three-step: latent class on state characteristics (2020-2024);",
  
  VARIABLE = "
    usevariables = n mrjprev cansls neighrml yrsmml beertax
                   cigtax pctrep socorg pcturban medage
                   pctwhite income unemp;
    nominal = n;
    classes = c(4);
    cluster = stfips;
    idvariable = ID;
  ",
  
  ANALYSIS = "
    type = complex mixture;
    estimator = mlr;
    starts = 0;
  ",
  
  MODEL  = model_text,
  OUTPUT = "tech1 cinterval;",
  
  usevariables = c("ID", "stfips", "n",
                   "mrjprev", "cansls", "neighrml", "yrsmml", "beertax",
                   "cigtax", "pctrep", "socorg", "pcturban", "medage",
                   "pctwhite", "income", "unemp"),
  rdata = step3_data
)


step3_fit <- mplusModeler(
  step3_model,
  dataout  = file.path(output_dir, "lca4_3step.dat"),
  modelout = file.path(output_dir, "lca4_3step.inp"),
  check = TRUE, run = TRUE, hashfilename = FALSE
)

############################################################
# Extract RRRs (reference = class 4, No RCL)
############################################################
out_lines <- readLines(file.path(output_dir, "lca4_3step.out"), warn = FALSE)

# MODEL RESULTS -> 'Categorical Latent Variables' block (reference = class 4, No RCL)
start <- grep("^MODEL RESULTS", out_lines)[1]
cat_start <- grep("Categorical Latent Variables", out_lines)
cat_start <- cat_start[cat_start > start][1]
cat_end <- grep("^\\s+Intercepts", out_lines)
cat_end <- cat_end[cat_end > cat_start][1]

predictors <- c("MRJPREV", "CANSLS", "NEIGHRML", "YRSMML", "BEERTAX", "CIGTAX",
                "PCTREP", "SOCORG", "PCTURBAN", "MEDAGE",
                "PCTWHITE", "INCOME", "UNEMP")

class_labels <- c("C#1" = "Dispensary Access",
                  "C#2" = "Full Access",
                  "C#3" = "Pre-commercial")

rrr_results <- tibble(line = trimws(out_lines[(cat_start + 1):(cat_end - 1)])) |>
  mutate(class = if_else(str_detect(line, "^C#[1-3]\\s+ON"),
                         str_extract(line, "C#[1-3]"), NA_character_)) |>
  fill(class, .direction = "down") |>
  filter(str_detect(line, paste0("^(", paste(predictors, collapse = "|"), ")\\s+"))) |>
  separate(line, into = c("variable", "estimate", "se", "z", "p_value"),
           sep = "\\s+", convert = TRUE) |>
  transmute(
    class = class_labels[class],
    variable = tolower(variable),
    estimate, se, p_value,
    RRR       = exp(estimate),
    conf.low  = exp(estimate - 1.96 * se),
    conf.high = exp(estimate + 1.96 * se)
  )

stopifnot(nrow(rrr_results) == length(covariate_names) * 3)

write_csv(rrr_results, file.path(output_dir, "3step_rrr_results.csv"))

############################################################
# Manuscript table
############################################################

var_labels <- c(
  mrjprev  = "Past-month cannabis use (%) (Ages 12+)",
  cansls   = "Annual cannabis sales per capita ($)",
  neighrml = "Neighboring states with RCL (%)",
  yrsmml   = "Years since MCL",
  beertax  = "Beer excise tax (cents per gallon)",
  cigtax   = "Tobacco excise tax (cents per package)",
  pctrep   = "Votes in favor of the Republican Party in presidential elections (%)",
  socorg   = "Social organizations per 10,000 people",
  pcturban = "Urban population (%)",
  medage   = "Median age (years)",
  pctwhite = "Non-Hispanic white population (%)",
  income   = "Median household income (in $1,000)",
  unemp    = "Unemployment rate (%)"
)

table_rrr <- rrr_results |>
  mutate(
    stars = case_when(p_value < 0.001 ~ "***", p_value < 0.01 ~ "**",
                      p_value < 0.05 ~ "*", TRUE ~ ""),
    rrr_ci = sprintf("%.2f%s (%.2f, %.2f)", RRR, stars, conf.low, conf.high),
    characteristic = factor(var_labels[variable], levels = var_labels)
  ) |>
  select(characteristic, class, rrr_ci) |>
  pivot_wider(names_from = class, values_from = rrr_ci) |>
  arrange(characteristic) |>
  select(characteristic, `Pre-commercial`, `Full Access`, `Dispensary Access`)

table_gt <- table_rrr |>
  gt() |>
  cols_label(
    characteristic      = "Characteristic",
    `Pre-commercial`    = "Pre-commercial RRR (95% CI)",
    `Full Access`       = "Full Access RRR (95% CI)",
    `Dispensary Access` = "Dispensary Access RRR (95% CI)"
  ) |>
  tab_header(title = "Table 3: Associations between state-year characteristics (2019-2023) and latent classes of cannabis regulatory approaches, 2020-2024") |>
  tab_source_note("N = 255 state-years. Reference category: No RCL. RRR = relative risk ratio; CI = confidence interval.") |>
  tab_source_note("Manual three-step approach accounting for classification error; standard errors adjusted for clustering within states.") |>
  tab_source_note("*p < 0.05; **p < 0.01; ***p < 0.001.")

table_gt

gtsave(table_gt, file.path(output_dir, "Table3_3step_rrr_table.html"))

gtsave(table_gt, file.path(output_dir, "Table3_3step_rrr_table.docx"))
