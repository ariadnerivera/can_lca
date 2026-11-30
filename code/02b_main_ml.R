# -------------------------------------
# Script: 02a_main_ml.R
# Author: Ariadne Rivera
# Updated: 10/20/2026
# Purpose:
#  This script executes pooled Latent Class Analysis (LCA) on state-level 
#  cannabis policy data spanning 2013 to 2024. It fits 1- to 5-class solutions 
#  in Mplus, extracts fit statistics, item response probabilities, 
#  a figure of the latent class by state and year.
# Output files:
#   1. Results for LCA models for 1-5 classes
#      - results/main/lca/ml/c{1..5}_lca_main_ml.dat (.inp, .out, .txt)
#   2. Table S3: Model Fit Table 
#      - results/tables/main/ml/LCA_ModelFit_Standard_2013-2024.csv
#      - results/tables/main/ml/LCA_ModelFit_Standard_2013-2024.docx
#   3. Table S4: Item Response Probability Tables
#      - results/tables/main/ml/Item_Response_Probabilities_4class_solution.csv
#      - results/tables/main/ml/Item_Response_Probabilities_4class_solution.docx
#   4. Figures (Deliverable 3):
#      - results/figures/main/ml/LCA_State_Transitions_2013_2024.pdf
# -------------------------------------

# Install required packages
#install.packages(c("tidyverse", "here", "MplusAutomation", "glue", "gt", "scales"))

# Load libraries
library(tidyverse)
library(here)
library(MplusAutomation)
library(glue)
library(gt)
library(scales)

# Set directories
dir_mplus   <- here("results", "lca", "main", "ml")
dir_tables  <- here("results", "tables", "main", "ml")
dir_figures <- here("results", "figures", "main", "ml")

walk(c(dir_mplus, dir_tables, dir_figures), ~ if (!dir.exists(.x)) dir.create(.x, recursive = TRUE))

#1. Read the data 
cannabispol <- read.csv(here("data", "3_analytic", "cannabis_lca_analytic_2013_2024_updated.csv"))

names(cannabispol)

# Recode tax variable (Collapse tax2 values: 3 -> 2, 4 -> 3)
# Now the values mean
# 0 - Does not apply or no law   
# 1 - Sales based only  
# 2 - Weight based (+/- sales)
# 3 - Potency based taxes 
cannabispol <- cannabispol |> 
  mutate(tax3 = replace_values(tax2, 3 ~ 2, 4 ~ 3))

cannabispol |> count(tax2, tax3)

col_names <- c("rml", "mml", "rmlsl", "regag", "lcauth", "edib", "hemp",
               "adgn", "adyth", "pkr", "warnr", "pkwrn", "prcng", "hmdl",
               "thclim", "rtl", "pblus", "mmlhc", "rmlhc", "tax", "tax2", 
               "tax3",  "undrg2", "drvpr2", "opncn", "estlm")

all(col_names %in% colnames(cannabispol))

########################
# Prepare data for Mplus
########################

# Standardize ID column name and prepare subset

cannabispol <- cannabispol %>% rename(ID = id)

cannabispol_subset <- cannabispol %>%
  select(ID, styr, stabbr, stfips, year, all_of(col_names)) %>%
  arrange(styr)

state_info <- cannabispol %>%
  select(ID, styr, stname, stabbr, stfips, year) %>%
  arrange(styr)

########################
# Run Mplus LCA Enumeration (Classes 2–5)
########################
# Run models 2-5 classes with the same variables as in main

lca_multilevel_k2_5 <-  lapply(2:5, function(k) {
  
  class_indicators <- paste0("C#", 1:(k - 1), collapse = " ")
  
  lca_mlca_enum <- mplusObject(
    TITLE = glue("Class {k} Multilevel LCA"),
    
    VARIABLE = glue(
      "categorical = lcauth thclim rtl pblus hmdl
      tax3 prcng pkwrn adgn drvpr2 opncn;
      
      usevar =  lcauth thclim rtl pblus hmdl
      tax3 prcng pkwrn adgn drvpr2 opncn;
      
      classes = c({k});
      
      idvariable = ID;
      cluster = stfips;  ! Level 2 clustering variable (State)
    "),
    
    ANALYSIS = "
      type = twolevel mixture;
      starts = 500 100;
      lrtstarts = 0 0 1000 500;
      stiteration = 20;
    ",
    
    MODEL = glue("
      %WITHIN%
      %OVERALL%
      %BETWEEN%
      %OVERALL%
      f BY {class_indicators};"),
    
    SAVEDATA = glue("
      file = c{k}_lca_main_ml.txt;
      save = cprob;
      format = free;
    "),
    
    OUTPUT = "tech1 cinterval;",
    
    usevariables = colnames(cannabispol_subset),
    rdata = cannabispol_subset
  )
  
  mplusModeler(
    lca_mlca_enum,
    dataout = file.path(dir_mplus, glue("c{k}_lca_main_ml.dat")),
    modelout = file.path(dir_mplus, glue("c{k}_lca_main_ml.inp")),
    check = TRUE,
    run = TRUE,
    hashfilename = FALSE
  )
})

lca_mlca_enum

###############################################
# Check results
################################

# Load back executed models
lca_main_multilevel <- readModels(dir_mplus, quiet = TRUE)

# Calculate & Export Fit Parameters

enum_summary_ml <- SummaryTable(
  lca_main_multilevel,
  keepCols = c("Title", "Parameters", "LL", "BIC", "AIC", "aBIC", 
               "BLRT_PValue", "T11_VLMR_PValue", "Observations", "Entropy"),
  sortBy = "Title"
)

# Process fit indices for analysis
allFit_main_ml <- enum_summary_ml %>% 
  as_tibble() %>% 
  mutate(
    # Clean Title string
    Title = str_remove_all(Title, " Multilevel LCA| Class| LCA Enumeration"),
    
    # Ensure numeric types for calculations
    LL           = as.numeric(LL),
    Parameters   = as.numeric(Parameters),
    Observations = as.numeric(Observations),
    BIC          = as.numeric(BIC),
    
    # Fit index calculations
    aBIC   = -2 * LL + Parameters * log((Observations + 2) / 24),
    CAIC   = -2 * LL + Parameters * (log(Observations) + 1),
    AWE    = -2 * LL + 2 * Parameters * (log(Observations) + 1.5),
    SIC    = -0.5 * BIC,
    expSIC = exp(SIC - max(SIC, na.rm = TRUE)),
    BF     = exp(SIC - lead(SIC)),
    cmPk   = expSIC / sum(expSIC, na.rm = TRUE)
  ) %>% 
  select(Title, BIC, aBIC, CAIC, cmPk) %>% 
  arrange(Title)

# Format & Export Fit Summary Table (gt)
TableS3 <- allFit_main_ml %>% 
  gt() %>%
  tab_header(
    title = md("<b>Model Fit Summary for Multilevel LCA Model (2–5 Class Solutions)</b>"), 
    subtitle = md("All States 2013–2024")
  ) %>% 
  cols_label(
    Title = "Classes",
    BIC = "BIC",
    aBIC = "aBIC",
    CAIC = "CAIC",
    cmPk = md("*cmPk*")
  ) %>%
  tab_footnote(
    footnote = md(
      "*Note.* BIC = Bayesian Information Criterion;
       aBIC = sample-size adjusted BIC; CAIC = Consistent Akaike Information Criterion;
       VLMR = Vuong-Lo-Mendell-Rubin adjusted likelihood ratio test p-value;
       cmPk = approximate correct model probability."
    ), 
    locations = cells_title()
  ) %>% 
  tab_options(column_labels.font.weight = "bold") %>% 
  fmt_number(columns = c(BIC, aBIC, CAIC), decimals = 0) %>% 
  sub_missing(columns = everything(), missing_text = "--") %>% 
  fmt(
    columns = c( cmPk),
    fns = function(x) ifelse(x < 0.001, "<.001", scales::number(x, accuracy = 0.01))
  )

TableS3

# Save fit summary outputs
write.csv(
  allFit_main_ml,
  file.path(dir_tables, "TableS3_MLCA_ModelFit_2013-2024.csv"),
  row.names = FALSE
)

TableS3

gtsave(TableS3, file.path(dir_tables, "TableS3_MLCA_ModelFit_2013-2024.docx"))

# Process & Save Item Response Probability Tables

thresholds <- lca_main_multilevel$c4_lca_main_ml.out$parameters$unstandardized |> 
  filter(paramHeader == "Thresholds", BetweenWithin == "Between") |> 
  select(param, est, LatentClass) |> 
  mutate(item_prob = round((1/(1+exp(est))), 2)) |> 
  select(param, item_prob, LatentClass) |> 
  pivot_wider(names_from = LatentClass, values_from = item_prob,
              names_prefix = "Class")


item_probs <- lca_main_multilevel$c4_lca_main_ml.out$parameters$unstandardized |> 
  filter(paramHeader == "Thresholds") |>
  separate(param, into = c("item", "thr"), sep = "\\$", convert = TRUE) |>
  arrange(LatentClass, item, thr) |>
  group_by(LatentClass, item) |>
  reframe(category = 1:(n() + 1),
          prob = { p_above <- plogis(-est); c(1, p_above) - c(p_above, 0) }) |>
  mutate(prob = round(prob, 2)) |>
  pivot_wider(names_from = LatentClass, values_from = prob, names_prefix = "Class")

# View in R Console to inspect class definitions
print(item_probs, n = 50)

# Now process and save 
labels_df <- read.csv(here("data", "3_analytic", "lca_provisions_category_labels.csv"))

itemprobability_named_ml <- item_probs %>% 
  mutate(
    param = str_to_lower(str_trim(item)), 
    match_level = as.numeric(category) - 1
  ) %>% 
  select(param, match_level, Class1, Class2, Class3, Class4) %>% 
  # pivot_wider(
  #   names_from = LatentClass, 
  #   values_from = est,
  #   names_prefix = "Class"
  # ) %>% 
  left_join(labels_df, by = c("param" = "var", "match_level" = "level")) %>% 
  select(
    `Item Name` = short_label,       
    Description = full_label,        
    `No RCL` = Class4,
    `Pre-commercial` = Class3,
    `Full Access` = Class1,
    `Dispensary Access` = Class2
  )

write.csv(
  itemprobability_named_ml ,
  file.path(dir_tables, "Item_Response_Probabilities_4class_multilevel_solution.csv"),
  row.names = FALSE
)

TableS4 <- itemprobability_named_ml  %>% 
  gt() %>% 
  tab_header(
    title = md("<b>Item Response Probabilities by Latent Class</b>"),
    subtitle = "Recreational Cannabis Law (RCL) Provisions"
  ) %>% 
  fmt_number(
    columns = c(`No RCL`, `Pre-commercial`, `Full Access`, `Dispensary Access`),
    decimals = 2
  ) %>% 
  tab_options(
    column_labels.font.weight = "bold",
    table.font.size = "small",
    data_row.padding = px(3)
  ) %>% 
  cols_align(align = "left", columns = c(`Item Name`, Description)) %>% 
  cols_align(align = "center", columns = c(`No RCL`, `Pre-commercial`, `Full Access`, `Dispensary Access`))

gtsave(TableS4, file.path(dir_tables, "TableS4_Item_Response_Probabilities_4class_solution_multilevel.docx"))


# Figure S1: State-year LCA plot 
lca4_ml <- state_info %>% 
  inner_join(lca_main_multilevel$c4_lca_main_ml.out$savedata, by = "ID") %>%
  mutate(
    lawtype_ml = case_when(
      C == 4 ~ 0, # States without RML
      C == 3 ~ 1, # Pre-commercial
      C == 1 ~ 2, # Full Access
      C == 2 ~ 3  # Dispensary Access
    ))

# Extract first year RML and RML sales were active
rmlyear <- cannabispol_subset %>%
  filter(rml == 1) %>% 
  group_by(stabbr) %>% 
  slice_min(styr, n = 1) %>% 
  ungroup()

rmlslyear <- cannabispol_subset %>% 
  filter(rmlsl == 1) %>% 
  group_by(stabbr) %>% 
  slice_min(styr, n = 1) %>% 
  ungroup()

cols <- c(
  "0" = "#dddddd",
  "1" = "#FFB000",
  "2" = "#19c691",
  "3" = "#ba91ff"
)

# Build state-by-year transition tile plot
dummy_pt <- with(lca4_ml, data.frame(
  year   = as.factor(sort(unique(year))[1]),
  stabbr = sort(unique(stabbr))[1]
))

lca4_ml_gp <- ggplot(lca4_ml, aes(x = as.factor(year), y = stabbr, fill = as.factor(lawtype_ml))) +
  geom_tile(color = "gray100") +
  
  # Tile border outline for law enactment (No direct legend entry from this layer)
  geom_tile(
    data = rmlyear,
    aes(x = as.factor(year), y = stabbr),
    linewidth = 0.25, color = "black", fill = NA,
    inherit.aes = FALSE, show.legend = FALSE
  ) +
  
  # Sales start point layer (Shape = 15)
  geom_point(
    data = rmlslyear,
    aes(x = as.factor(year), y = stabbr, shape = "Sales start"),
    color = "black", size = 1.2, inherit.aes = FALSE
  ) +
  
  # Invisible point layer mapping RCL start (Shape = 0 for open square border)
  geom_point(
    data = dummy_pt,
    aes(x = year, y = stabbr, shape = "RCL start"),
    color = "black", size = 0, alpha = 0, inherit.aes = FALSE
  ) +
  
  scale_y_discrete(limits = rev) +
  
  # Latent Class Legend
  scale_fill_manual(
    name = "Latent Class",
    values = cols,
    labels = c("1: No RCL", "2: Pre-commercial", "3: Full Access", "4: Dispensary Access")
  ) +
  
  # Combined Marker Scale (No Title, Shapes 0 and 15)
  scale_shape_manual(
    name   = "",
    breaks = c("RCL start", "Sales start"),
    values = c("RCL start" = 0, "Sales start" = 15),
    labels = c("RCL start" = "RCL starts", "Sales start" = "RCL sales start")
  ) +
  
  # Legend Guide Layout
  guides(
    fill = guide_legend(
      order = 1,
      byrow = TRUE, 
      keyheight = unit(10, "pt")
    ),
    shape = guide_legend(
      order = 2,
      byrow = TRUE,
      override.aes = list(size = 3, color = "black", alpha = 1),
      keyheight = unit(11, "pt")
    )
  ) +
  
  theme_minimal() +
  theme(
    legend.spacing.y   = unit(3, "pt"),
    legend.key.height  = unit(10, "pt"),
    legend.box.spacing = unit(4, "pt"),
    plot.caption       = element_text(size = 8, face = "italic", hjust = 0, margin = margin(t = 10))
  ) +
  labs(
    x = "Year", 
    y = "State",
    title = "Figure 1: Results of the 4 latent class solution by state and year from 2013 to 2024",
    caption = "Note. This figure shows policy clusters present in a given year; it does not represent longitudinal intra-state policy changes."
  )

# Print Plot
print(lca4_ml_gp)

ggsave(
  filename = file.path(dir_figures, "FigureS1_LCA_State_Year_ClassAssignments_2013_2024_multilevel.pdf"),
  plot = lca4_ml_gp,
  width = 10,
  height = 12
)

