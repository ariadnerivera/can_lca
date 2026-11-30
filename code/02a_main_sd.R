# -------------------------------------
# Script: 02a_main_sd.R
# Author: Ariadne Rivera
# Updated: 10/20/2026
# Purpose:
#  This script executes pooled Latent Class Analysis (LCA) on state-level 
#  cannabis policy data spanning 2013 to 2024. It fits 1- to 5-class solutions 
#  in Mplus, extracts fit statistics, item response probabilities, 
#  a figure of the latent class by state and year.
# Output files:
#   1. Results for LCA models for 1-5 classes
#      - results/main/sd/c{1..5}_lca_main_sd.dat (.inp, .out, .txt)
#   2. Table S3: Model Fit Table 
#      - results/tables/TableS3_LCA_ModelFit_Standard_2013-2024.csv
#      - results/tables/TableS3_LCA_ModelFit_Standard_2013-2024.html
#   3. Table S4: Item Response Probability Tables
#      - results/tables/TableS3_LCA_ModelFit_Standard_2013-2024.csv
#      - results/tables/TableS3_LCA_ModelFit_Standard_2013-2024.html
#   4. Figure 1:
#      - results/figures/Figure1_LCA_State_Year_2013_2024.pdf
# -------------------------------------

# Load libraries
library(tidyverse)
library(here)
library(MplusAutomation)
library(glue)
library(gt)
library(scales)

# Set directories
dir_mplus   <- here("results", "lca", "main", "sd")
dir_tables  <- here("results", "tables", "main", "sd")
dir_figures <- here("results", "figures", "main", "sd")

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
# Run Mplus LCA Enumeration (Classes 1–5)
########################
# Run models 1-5 classes with all variables 

lca_pooled_rml_k1_5 <- lapply(1:5, function(k) {
  lca_pooled_rml_enum <- mplusObject(
    TITLE = glue("Class {k} Standard LCA"),
    
    VARIABLE = glue(
      "categorical = lcauth thclim rtl pblus hmdl
      tax3 prcng pkwrn adgn drvpr2 opncn;
      
      usevar =  lcauth thclim rtl pblus hmdl
      tax3 prcng pkwrn adgn drvpr2 opncn;
      
      classes = c({k});
      
      idvariable = id;
     " 
    ),
    
    ANALYSIS =
      "type = mixture;
      starts = 500 100;
      lrtstarts = 0 0 1000 500;
      stiteration = 20;",
    
    
    SAVEDATA = glue("file = c{k}_lca_main_sd.txt;
      save = cprob;
      format = free;"),
    
    OUTPUT = "tech10 tech11 tech14;",
    
    usevariables = colnames(cannabispol_subset),
    rdata = cannabispol_subset
  )
  
  lca_pooled_rml_enum_fit <- mplusModeler(
    lca_pooled_rml_enum,
    dataout = file.path(dir_mplus, glue("c{k}_lca_main_sd.dat")),
    modelout = file.path(dir_mplus, glue("c{k}_lca_main_sd.inp")),
    check = TRUE,
    run = TRUE,
    hashfilename = FALSE
  )
})

###############################################
# Check results
################################

# Load back executed models
lca_main_standard <- readModels(dir_mplus, quiet = TRUE)

# Calculate & Export Fit Parameters

enum_summary <- SummaryTable(
  lca_main_standard,
  keepCols = c("Title", "Parameters", "LL", "BIC", "AIC", "aBIC", 
               "BLRT_PValue", "T11_VLMR_PValue", "Observations", "Entropy"),
  sortBy = "Title"
)


# Create final table for analysis
allFit_main_standard <- enum_summary %>% 
  as_tibble() %>% 
  mutate(
    # Clean Title
    Title = str_remove(Title, " Standard LCA"),
    
    # Ensure numeric types for calculation
    LL           = as.numeric(LL),
    Parameters   = as.numeric(Parameters),
    Observations = as.numeric(Observations),
    BIC          = as.numeric(BIC),
    
    # Fit calculations
    aBIC   = -2 * LL + Parameters * log((Observations + 2) / 24),
    CAIC   = -2 * LL + Parameters * (log(Observations) + 1),
    AWE    = -2 * LL + 2 * Parameters * (log(Observations) + 1.5),
    SIC    = -0.5 * BIC,
    expSIC = exp(SIC - max(SIC, na.rm = TRUE)),
    BF     = exp(SIC - lead(SIC)),
    cmPk   = expSIC / sum(expSIC, na.rm = TRUE)
  ) %>% 
  select(Title, BIC, aBIC, CAIC, T11_VLMR_PValue, cmPk) %>% 
  arrange(Title)



allFit_main_standard <- enum_summary %>% 
  mutate(
    Title = str_remove(Title, " Standard LCA"),
    aBIC  = -2 * LL + Parameters * log((Observations + 2) / 24),
    CAIC  = -2 * LL + Parameters * (log(Observations) + 1),
    AWE   = -2 * LL + 2 * Parameters * (log(Observations) + 1.5),
    SIC   = -0.5 * BIC,
    expSIC = exp(SIC - max(SIC, na.rm = TRUE)),
    BF    = exp(SIC - lead(SIC)),
    cmPk  = expSIC / sum(expSIC, na.rm = TRUE)
  ) %>% 
  select(Title, BIC, aBIC, CAIC, T11_VLMR_PValue, cmPk) %>% 
  arrange(Title)


TableS3 <- allFit_main_standard %>% 
  mutate(Title = str_remove(Title, " LCA Enumeration ")) %>% 
  gt() %>%
  tab_header(
    title = md("<b>Model Fit Summary for Standard LCA Model 1-5 Class Solution</b>"), 
    subtitle = md("All States 2013 - 2024")) %>% 
  cols_label(
    Title = "Classes",
    BIC = "BIC",
    aBIC = "aBIC",
    CAIC = "CAIC",
    T11_VLMR_PValue = "VLMR",
    cmPk = md("*cmPk*")) %>%
  tab_footnote(
    footnote = md(
      "Note: BIC = Bayesian Information Criterion;
      aBIC = sample size adjusted BIC;
      CAIC = consistent Akaike information criterion (lower values indicate better fit for all information criteria);
      VLMR = Vuong-Lo-Mendell-Rubin adjusted likelihood ratio test (p<0.05 indicates the k-class model fits significantly better than the k-1 model); 
      cmPk = approximate correct model probability (values closer to 1 indicate stronger support for that model relative to the others)"), 
    locations = cells_title()) %>% 
  tab_options(column_labels.font.weight = "bold") %>% 
  # Format BIC, aBIC, and CAIC as whole integers (columns 2 through 4)
  fmt_number(columns = c(BIC, aBIC, CAIC), decimals = 0) %>% 
  # Handle missing values
  sub_missing(columns = everything(), missing_text = "--") %>% 
  # Format p-values and proportions (VLMR and cmPk)
  fmt(columns = c(T11_VLMR_PValue, cmPk),
      fns = function(x) 
        ifelse(x < 0.001, "<.001",
               scales::number(x, accuracy = 0.01)))

TableS3

gtsave(TableS3, file.path(dir_tables, "TableS3_LCA_ModelFit_Standard_2013-2024.docx"))


# Process & Save Item Response Probability Tables
labels_df <- read.csv(here("data", "3_analytic", "lca_provisions_category_labels.csv"))

itemprobability_named <- lca_main_standard$c4_lca_main_sd.out$parameters$probability.scale %>% 
  mutate(
    param = str_to_lower(str_trim(param)), 
    match_level = as.numeric(category) - 1
  ) %>% 
  select(param, match_level, est, LatentClass) %>% 
  pivot_wider(
    names_from = LatentClass, 
    values_from = est,
    names_prefix = "Class"
  ) %>% 
  left_join(labels_df, by = c("param" = "var", "match_level" = "level")) %>%
  mutate(provision = factor(provision, levels = unique(labels_df$provision))) %>%
  arrange(provision, match_level) %>%
  select(
    `Policy provision - category` = short_label,       
    Description = full_label,        
    `No RCL` = Class4,
    `Pre-commercial` = Class3,
    `Full Access` = Class2,
    `Dispensary Access` = Class1
  )

itemprobability_named

write.csv(
  itemprobability_named,
  file.path(dir_tables, "TableS4_Item_Response_Probabilities_4class_solution.csv"),
  row.names = FALSE
)

TableS4 <- itemprobability_named %>% 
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
  cols_align(align = "left", columns = c(`Policy provision - category`, Description)) %>% 
  cols_align(align = "center", columns = c(`No RCL`, `Pre-commercial`, `Full Access`, `Dispensary Access`))

TableS4

gtsave(TableS4, file.path(dir_tables, "TableS4_Item_Response_Probabilities_4class_solution.docx"))


# Figure 1: State-year LCA plot 
lca4_sd <- state_info %>% 
  inner_join(lca_main_standard$c4_lca_main_sd.out$savedata, by = "ID") %>%
  mutate(
    lawtype_sd = case_when(
      C == 4 ~ 0, # States without RML
      C == 3 ~ 1, # Pre-commercial
      C == 2 ~ 2, # Full Access
      C == 1 ~ 3  # Dispensary Access
    )
  )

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

# Build state-by-year tile plot
dummy_pt <- with(lca4_sd, data.frame(
  year   = as.factor(sort(unique(year))[1]),
  stabbr = sort(unique(stabbr))[1]
))

lca4_sd_gp <- ggplot(lca4_sd, aes(x = as.factor(year), y = stabbr, fill = as.factor(lawtype_sd))) +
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
    caption = "Note. Each tile shows a state’s most likely latent class in a given year, changes across years within a state are descriptive and were not modeled as transitions."
  )

# Print Plot
print(lca4_sd_gp)

ggsave(
  filename = file.path(dir_figures, "Figure1_LCA_State_Year_2013_2024.pdf"),
  plot = lca4_sd_gp,
  width = 10,
  height = 12
)

