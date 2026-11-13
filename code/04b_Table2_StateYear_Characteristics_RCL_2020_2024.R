# -------------------------------------
# Script: 04b_Table2_StateYear_Characteristics_RCL_2020_2024.R
# Author: Ariadne Rivera
# Updated: 10/20/2026
# Purpose:
#  This script creates Table 2, which presents state-year descriptive
#  characteristics (2019–2023) by recreational cannabis regulatory approaches
#  from 2020 to 2024. Values are reported as mean (SD) for continuous
#  variables, % (SD%) for binary variables, and median [IQR] for discrete
#  variables.
# Output files:
#  - Table2_StateYear_Characteristics_RCL_2020_2024.html
#  - Table2_StateYear_Characteristics_RCL_2020_2024.docx
# -------------------------------------
library(dplyr)
library(gtsummary)
library(gt)
library(here)
library(MplusAutomation)


dir_lca_results <- here("results", "lca", "main", "sd")
dir_output <- here("results", "tables")
main_c4 <- readModels(file.path(dir_lca_results, "c4_lca_main_sd.out"), quiet = TRUE)

main_sd <- main_c4$savedata          # indicators, CPROB1-4, C, ID
stopifnot(nrow(main_sd) == 612)

# Covariate tables
# Map ID -> state and year from the main analytic file
df_analytic <- read.csv(here(
  "data",
  "3_analytic",
  "analytic_allvars_2020_2024.csv")) |>
  rename(ID = id)


# df_analytic <- main_sd |> inner_join(cannabispol, by = "ID", "year")
# stopifnot(!anyNA(main_sd$year))

# Check the variables available from the analytic data
names(df_analytic)


# Recode LCA/RCL classes for the table
table1_df <- df_analytic %>%
  mutate(
    lawtype_sd = factor(
      lawtype_sd,
      levels = c(1, 2, 3, 4),
      labels = c(
        "No RCL",
        "Pre-commercial",
        "Full Access",
        "Dispensary Access"
      )
    ),
    # Convert binary variables from 0/1 to percentages.
    # This allows mean (SD) to be displayed as % (SD%).
    medicaloutlets_pct = mmlout * 100,
    smokelaws_pct = smokelaws * 100,
    medicaidexpansion_pct = medicaidexpansion * 100,
    ballot_pct = ballot * 100
  ) %>%
  select(
    lawtype_sd,
    # Cannabis market
    MRJMON_12_plus_prev,
    cansls_pc,
    dsprys_pc,
    # Cannabis policy adoption and diffusion
    pct_neighbors_with_rml,
    years_since_mml,
    medicaloutlets_pct,
    # Substance use and health policy
    beertax,
    tax_dollars,
    smokelaws_pct,
    medicaidexpansion_pct,
    # Political characteristics
    ballot_pct,
    pct_republican,
    socialorg_pc,
    statefin,
    # Demographic and socioeconomic characteristics
    pct_male,
    medage,
    pct_NH_white,
    pct_urbanpop_2020,
    pct_HSplus,
    medhhincp1K,
    unemprate
  )

# Check sample size in each RCL class
table(table1_df$lawtype_sd, useNA = "ifany")

# Section mapping (defined once and reused, so names can't drift)
section_vars <- list(
  "Cannabis market" = c(
    "MRJMON_12_plus_prev", "cansls_pc", "dsprys_pc"
  ),
  "Cannabis policy adoption and diffusion" = c(
    "pct_neighbors_with_rml", "years_since_mml", "medicaloutlets_pct"
  ),
  "Substance use and health policy" = c(
    "beertax", "tax_dollars", "smokelaws_pct", "medicaidexpansion_pct"
  ),
  "Political characteristics" = c(
    "ballot_pct", "pct_republican", "socialorg_pc", "statefin"
  ),
  "Demographic and socioeconomic characteristics" = c(
    "pct_male", "medage", "pct_NH_white", "pct_urbanpop_2020",
    "pct_HSplus", "medhhincp1K", "unemprate"
  )
)

# Sanity check: every mapped variable exists in table1_df, and vice versa
stopifnot(
  all(unlist(section_vars) %in% names(table1_df)),
  all(setdiff(names(table1_df), "lawtype_sd") %in% unlist(section_vars))
)

# Create N and frequency (%) note for the bottom of table
class_frequency_note <- table1_df %>%
  filter(!is.na(lawtype_sd)) %>%
  count(lawtype_sd, name = "n") %>%
  mutate(
    pct = 100 * n / sum(n),
    note_text = sprintf(
      "%s: N = %d (%.1f%%)",
      as.character(lawtype_sd),
      n,
      pct
    )
  ) %>%
  pull(note_text) %>%
  paste(collapse = "; ")


# Create Table 1

table1 <- table1_df %>%
  tbl_summary(
    by = lawtype_sd,
    
    # Treat all variables as continuous so each appears on one row
    type = list(
      everything() ~ "continuous"
    ),
    
    statistic = list(
      # Default summary for continuous and binary measures
      all_continuous() ~ "{mean} ({sd})",
      
      # Discrete measure
      years_since_mml ~ "{median} [{p25}–{p75}]"
    ),
    
    label = list(
      MRJMON_12_plus_prev ~ "Past-month cannabis use (%) (Ages 12+)",
      cansls_pc ~ "Annual cannabis sales per capita ($)",
      dsprys_pc ~ "Dispensaries per 10,000 people*",
      
      pct_neighbors_with_rml ~ "Neighboring states with RCL (%)",
      years_since_mml ~ "Years since MCL",
      medicaloutlets_pct ~ "Medical cannabis outlets operational (%)",
      
      beertax ~ "Beer excise tax (USD per gallon)",
      tax_dollars ~ "Tobacco excise tax (USD per package)",
      smokelaws_pct ~ "Smoke-free laws in effect (%)",
      medicaidexpansion_pct ~ "State adopted Medicaid expansion (%)",
      
      ballot_pct ~ "Citizen ballot initiatives allowed (%)",
      pct_republican ~ "Votes in favor of the Republican Party in presidential elections (%)",
      socialorg_pc ~ "Social organizations per 10,000 people",
      statefin ~ "Revenue-to-expenditure ratio",
      
      pct_male ~ "Male population (%)",
      medage ~ "Median age (years)",
      pct_NH_white ~ "Non-Hispanic white population (%)",
      pct_urbanpop_2020 ~ "Urban population (%)",
      pct_HSplus ~ "Population 25 or older with High School+ (%)",
      medhhincp1K ~ "Median household income (in $1,000)",
      unemprate ~ "Unemployment rate (%)"
    ),
    
    digits = list(
      all_continuous() ~ 2,
      
      c(
        pct_neighbors_with_rml,
        medicaloutlets_pct,
        smokelaws_pct,
        medicaidexpansion_pct,
        ballot_pct
      ) ~ 1,
      
      years_since_mml ~ 2
    ),
    
    missing = "no"
  ) %>%
  
  # Keep RCL-class labels in the headers, without N values
  modify_header(
    label ~ "**Characteristic**",
    all_stat_cols() ~ "**{level}**"
  ) %>%
  
  modify_spanning_header(
    all_stat_cols() ~ "**RCL class**"
  ) %>%
  
  modify_caption(
    "**Table 2: State-year descriptive characteristics (2019-2023) by recreational cannabis regulatory approaches, 2020-2024.**"
  ) %>%
  
  # Add a hidden variable identifying the desired row-group section
  modify_table_body(
    ~ .x %>%
      mutate(
        section = case_when(
          variable %in% section_vars[["Cannabis market"]] ~
            "Cannabis market",
          
          variable %in% section_vars[["Cannabis policy adoption and diffusion"]] ~
            "Cannabis policy adoption and diffusion",
          
          variable %in% section_vars[["Substance use and health policy"]] ~
            "Substance use and health policy",
          
          variable %in% section_vars[["Political characteristics"]] ~
            "Political characteristics",
          
          variable %in% section_vars[["Demographic and socioeconomic characteristics"]] ~
            "Demographic and socioeconomic characteristics",
          
          TRUE ~ NA_character_
        )
      )
  ) %>%
  
  # Keep section variable available for grouping but do not display it
  modify_table_styling(
    columns = section,
    hide = TRUE
  )

table1


table1_gt <- table1 %>%
  as_gt()

# Add visible row-group headings based on section membership
section_order <- names(section_vars)

for (section_name in rev(section_order)) {
  
  section_rows <- which(
    table1$table_body$section == section_name
  )
  
  if (length(section_rows) > 0) {
    table1_gt <- table1_gt %>%
      tab_row_group(
        label = md(paste0("**", section_name, "**")),
        id = gsub("[^A-Za-z0-9]", "_", section_name),
        rows = section_rows
      )
  }
}

# Add bottom notes and final journal-style formatting
table1_gt <- table1_gt %>%
  tab_source_note(
    source_note = md(
      paste0(
        "**RCL class frequency:** ", class_frequency_note,
        "<br><br>",
        "Values are mean (SD) for continuous measures, % (SD%) for binary measures, ",
        "and median [25th–75th percentile] for discrete measures.",
        "<br><br>",
        "*Does not include data for Hawaii, Illinois, Iowa, Louisiana, Maine, ",
        "Maryland, Tennessee, Vermont, Virginia, Washington, or West Virginia."
      )
    )
  ) %>%
  
  cols_align(
    align = "left",
    columns = label
  ) %>%
  
  cols_align(
    align = "center",
    columns = starts_with("stat_")
  ) %>%
  
  tab_options(
    table.font.names = "Arial",
    table.font.size = px(10),
    
    heading.title.font.size = px(11),
    heading.title.font.weight = "bold",
    
    column_labels.font.size = px(10),
    column_labels.font.weight = "bold",
    column_labels.border.top.width = px(1),
    column_labels.border.bottom.width = px(1),
    
    row_group.font.size = px(10),
    row_group.font.weight = "bold",
    row_group.padding = px(4),
    row_group.border.top.width = px(1),
    row_group.border.bottom.width = px(0),
    
    data_row.padding = px(4),
    table_body.hlines.color = "transparent",
    
    source_notes.font.size = px(8),
    source_notes.padding = px(4),
    
    table.border.top.width = px(1),
    table.border.bottom.width = px(1)
  )

# Display final table
table1_gt


gtsave(
  data = table1_gt,
  filename = file.path(
    dir_output,
    ,
    "Table2_StateYear_Characteristics_RCL_2020_2024.html"
  )
)

gtsave(
  data = table1_gt,
  filename = file.path(
    dir_output,
    ,
    "Table2_StateYear_Characteristics_RCL_2020_2024.docx"
  )
)
