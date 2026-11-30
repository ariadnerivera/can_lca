# -------------------------------------
# Script: 02c_sensitivity_noDC.R
# Author: Ariadne Rivera
# Updated: 10/20/2026
# Purpose:
  #  This script executes pooled Standard and Multilevel Latent Class Analysis (LCA) 
  #  on state-level cannabis policy data spanning 2013 to 2024, EXCLUDING Washington D.C.
  #  Runs ONLY the 4-class solution.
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
# Standard LCA Directories
dir_mplus_sd   <- here("results", "lca", "sensitivity", "noDC", "sd")
dir_tables_sd  <- here("results", "tables", "sensitivity", "noDC", "sd")
dir_figures_sd <- here("results", "figures", "sensitivity", "noDC", "sd")

# Multilevel LCA Directories
dir_mplus_ml   <- here("results", "lca", "sensitivity", "noDC", "ml")
dir_tables_ml  <- here("results", "tables", "sensitivity", "noDC", "ml")
dir_figures_ml <- here("results", "figures", "sensitivity", "noDC", "ml")

# Create all directories
walk(c(dir_mplus_sd, dir_tables_sd, dir_figures_sd, 
       dir_mplus_ml, dir_tables_ml, dir_figures_ml), 
     ~ if (!dir.exists(.x)) dir.create(.x, recursive = TRUE))


#1. Data prep
cannabispol <- read.csv(here("data", "3_analytic", "cannabis_lca_analytic_2013_2024_updated.csv"))

# Recode tax variable
cannabispol <- cannabispol |> 
  mutate(tax3 = replace_values(tax2, 3 ~ 2, 4 ~ 3))

col_names <- c("rml", "mml", "rmlsl", "regag", "lcauth", "edib", "hemp",
               "adgn", "adyth", "pkr", "warnr", "pkwrn", "prcng", "hmdl",
               "thclim", "rtl", "pblus", "mmlhc", "rmlhc", "tax", "tax2", 
               "tax3",  "undrg2", "drvpr2", "opncn", "estlm")

cannabispol <- cannabispol %>% rename(ID = id)

# Prepare subset and exclude DC
cannabispol_subset <- cannabispol %>%
  select(ID, styr, stabbr, stfips, year, all_of(col_names)) %>%
  arrange(styr)

cannabispol_subset_noDC <- subset(cannabispol_subset, stabbr != "DC")

state_info_noDC <- cannabispol %>%
  select(ID, styr, stname, stabbr, stfips, year) %>%
  filter(stabbr != "DC") %>%
  arrange(styr)

# Load labels for later use
labels_df <- read.csv(here("data", "3_analytic", "lca_provisions_category_labels.csv"))


# Run standard LCA (4 class solution)
lca_pooled_rml_k4 <- lapply(4, function(k) {
  lca_pooled_rml_enum <- mplusObject(
    TITLE = glue("Class {k} Standard LCA noDC"),
    
    VARIABLE = glue(
      "categorical = lcauth thclim rtl pblus hmdl
      tax3 prcng pkwrn adgn drvpr2 opncn;
      
      usevar =  lcauth thclim rtl pblus hmdl
      tax3 prcng pkwrn adgn drvpr2 opncn;
      
      classes = c({k});
      
      idvariable = ID;
      " 
    ),
    
    ANALYSIS =
      "type = mixture;
      starts = 500 100;
      lrtstarts = 0 0 1000 500;
      stiteration = 20;",
    
    SAVEDATA = glue("file = c{k}_lca_noDC_sd.txt;
      save = cprob;
      format = free;"),
    
    OUTPUT = "tech10 tech11 tech14;",
    
    usevariables = colnames(cannabispol_subset_noDC),
    rdata = cannabispol_subset_noDC
  )
  
  lca_pooled_rml_enum_fit <- mplusModeler(
    lca_pooled_rml_enum,
    dataout = file.path(dir_mplus_sd, glue("c{k}_lca_noDC_sd.dat")),
    modelout = file.path(dir_mplus_sd, glue("c{k}_lca_noDC_sd.inp")),
    check = TRUE,
    run = TRUE,
    hashfilename = FALSE
  )
})


########################
# Load back executed models
lca_noDC_standard <- readModels(dir_mplus_sd, quiet = TRUE)

# # Calculate & Export Fit Parameters
# enum_summary_sd <- SummaryTable(
#   lca_noDC_standard,
#   keepCols = c("Title", "Parameters", "LL", "BIC", "AIC", "aBIC", 
#                "BLRT_PValue", "T11_VLMR_PValue", "Observations", "Entropy"),
#   sortBy = "Title"
# )
# 
# allFit_noDC_standard <- enum_summary_sd %>% 
#   as_tibble() %>% 
#   mutate(
#     Title = str_remove(Title, " Standard LCA noDC"),
#     LL           = as.numeric(LL),
#     Parameters   = as.numeric(Parameters),
#     Observations = as.numeric(Observations),
#     BIC          = as.numeric(BIC),
#     aBIC   = -2 * LL + Parameters * log((Observations + 2) / 24),
#     CAIC   = -2 * LL + Parameters * (log(Observations) + 1),
#     AWE    = -2 * LL + 2 * Parameters * (log(Observations) + 1.5),
#     SIC    = -0.5 * BIC,
#     expSIC = exp(SIC - max(SIC, na.rm = TRUE)),
#     BF     = exp(SIC - lead(SIC)),
#     cmPk   = expSIC / sum(expSIC, na.rm = TRUE)
#   ) %>% 
#   select(Title, BIC, aBIC, CAIC, T11_VLMR_PValue, cmPk) %>% 
#   arrange(Title)
# 
# TableS3_sd <- allFit_noDC_standard %>% 
#   mutate(Title = str_remove(Title, " LCA Enumeration ")) %>% 
#   gt() %>%
#   tab_header(
#     title = md("<b>Model Fit Summary for Standard LCA Model 4 Class Solution (No DC)</b>"), 
#     subtitle = md("All States 2013 - 2024")) %>% 
#   cols_label(
#     Title = "Classes",
#     BIC = "BIC",
#     aBIC = "aBIC",
#     CAIC = "CAIC",
#     T11_VLMR_PValue = "VLMR",
#     cmPk = md("*cmPk*")) %>%
#   tab_footnote(
#     footnote = md("*Note.* BIC = bayesian information criterion; aBIC = sample size adjusted BIC; CAIC = consistent Akaike information criterion; VLMR = Vuong-Lo-Mendell-Rubin adjusted likelihood ratio test p-value; cmPk = approximate correct model probability."), 
#     locations = cells_title()) %>% 
#   tab_options(column_labels.font.weight = "bold") %>% 
#   fmt_number(columns = c(BIC, aBIC, CAIC), decimals = 0) %>% 
#   sub_missing(columns = everything(), missing_text = "--") %>% 
#   fmt(columns = c(T11_VLMR_PValue, cmPk),
#       fns = function(x) ifelse(x < 0.001, "<.001", scales::number(x, accuracy = 0.01)))
# 
# gtsave(TableS3_sd, file.path(dir_tables_sd, "TableS3_LCA_ModelFit_Standard_noDC_4class.docx"))

# Process & Save Item Response Probability Tables
itemprobability_named_sd <- lca_noDC_standard$parameters$probability.scale %>%
  mutate(param = str_to_lower(str_trim(param)),
         match_level = as.numeric(category) - 1) %>%
  select(param, match_level, est, LatentClass) %>%
  pivot_wider(names_from = LatentClass,
              values_from = est,
              names_prefix = "Class") %>%
  left_join(labels_df, by = c("param" = "var", "match_level" = "level")) %>%
  # select(`Item Name` = short_label,
  #        Description = full_label,
  #        Class1,
  #        Class2,
  #        Class3,
  #        Class4)
  select(
    `Item Name` = short_label,
    Description = full_label,
    `No RCL` = Class2,
    `Pre-commercial` = Class4,
    `Full Access` = Class1,
    `Dispensary Access` = Class2
  )


print(itemprobability_named_sd, n=Inf)

write.csv(itemprobability_named_sd, file.path(dir_tables_sd, "TableS4_Item_Response_Probabilities_4class_noDC_sd.csv"), row.names = FALSE)

TableS4_sd <- itemprobability_named_sd %>% 
  gt() %>% 
  tab_header(title = md("<b>Item Response Probabilities by Latent Class (No DC)</b>"), subtitle = "Recreational Cannabis Law (RCL) Provisions") %>% 
  fmt_number(columns = c(`No RCL`, `Pre-commercial`, `Full Access`, `Dispensary Access`), decimals = 2) %>% 
  tab_options(column_labels.font.weight = "bold", table.font.size = "small", data_row.padding = px(3)) %>% 
  cols_align(align = "left", columns = c(`Item Name`, Description)) %>% 
  cols_align(align = "center", columns = c(`No RCL`, `Pre-commercial`, `Full Access`, `Dispensary Access`))

gtsave(TableS4_sd, file.path(dir_tables_sd, "TableS4_Item_Response_Probabilities_4class_noDC_sd.docx"))


# Figure 1: State-year LCA plot (Standard)
lca4_sd <- lca_noDC_standard$savedata %>% 
  inner_join(state_info_noDC, by = "ID") %>%
  mutate(
    lawtype_sd = case_when(
      C == 2 ~ 0, # No RCL
      C == 4 ~ 1, # Pre-commercial
      C == 1 ~ 2, # Full Access
      C == 3 ~ 3  # Dispensary Access
    )
  )

# Extract first year RML and RML sales were active
rmlyear <- cannabispol_subset_noDC %>%
  filter(rml == 1) %>% 
  group_by(stabbr) %>% 
  slice_min(styr, n = 1) %>% 
  ungroup()

rmlslyear <- cannabispol_subset_noDC %>% 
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
    title = "Figure S2: Results of the 4 latent class solution from the standard latent class model by state\n and year from 2013 to 2024, excluding DC",
    caption = "Note. This figure shows policy clusters present in a given year; it does not represent longitudinal intra-state policy changes."
  )

# Print Plot
print(lca4_sd_gp)

ggsave(
  filename = file.path(dir_figures_sd, "FigureS2_LCA_State_Year_ClassAssignments_2013_2024_standard.pdf"),
  plot = lca4_sd_gp,
  width = 10,
  height = 12
)

###########################################################################################
# Multilevel model 

lca_multilevel_k4 <- lapply(4, function(k) {
  
  class_indicators <- paste0("C#", 1:(k - 1), collapse = " ")
  
  lca_mlca_enum <- mplusObject(
    TITLE = glue("Class {k} Multilevel LCA noDC"),
    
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
      file = c{k}_lca_noDC_ml.txt;
      save = cprob;
      format = free;
    "),
    
    OUTPUT = "tech1 cinterval;",
    
    usevariables = colnames(cannabispol_subset_noDC),
    rdata = cannabispol_subset_noDC
  )
  
  mplusModeler(
    lca_mlca_enum,
    dataout = file.path(dir_mplus_ml, glue("c{k}_lca_noDC_ml.dat")),
    modelout = file.path(dir_mplus_ml, glue("c{k}_lca_noDC_ml.inp")),
    check = TRUE,
    run = TRUE,
    hashfilename = FALSE
  )
})

# Load back executed models
lca_noDC_multilevel <- readModels(dir_mplus_ml, quiet = TRUE)

# Calculate & Export Fit Parameters
# enum_summary_ml <- SummaryTable(
#   lca_noDC_multilevel,
#   keepCols = c("Title", "Parameters", "LL", "BIC", "AIC", "aBIC", 
#                "BLRT_PValue", "T11_VLMR_PValue", "Observations", "Entropy"),
#   sortBy = "Title"
# )
# 
# allFit_noDC_ml <- enum_summary_ml %>% 
#   as_tibble() %>% 
#   mutate(
#     Title = str_remove_all(Title, " Multilevel LCA noDC| Class| LCA Enumeration"),
#     LL           = as.numeric(LL),
#     Parameters   = as.numeric(Parameters),
#     Observations = as.numeric(Observations),
#     BIC          = as.numeric(BIC),
#     aBIC   = -2 * LL + Parameters * log((Observations + 2) / 24),
#     CAIC   = -2 * LL + Parameters * (log(Observations) + 1),
#     AWE    = -2 * LL + 2 * Parameters * (log(Observations) + 1.5),
#     SIC    = -0.5 * BIC,
#     expSIC = exp(SIC - max(SIC, na.rm = TRUE)),
#     BF     = exp(SIC - lead(SIC)),
#     cmPk   = expSIC / sum(expSIC, na.rm = TRUE)
#   ) %>% 
#   select(Title, BIC, aBIC, CAIC, cmPk) %>% 
#   arrange(Title)


# Process & Save Item Response Probability Tables (ML - Generic Names)
item_probs <- lca_noDC_multilevel$parameters$unstandardized |> 
  filter(paramHeader == "Thresholds") |>
  separate(param, into = c("item", "thr"), sep = "\\$", convert = TRUE) |>
  arrange(LatentClass, item, thr) |>
  group_by(LatentClass, item) |>
  reframe(category = 1:(n() + 1),
          prob = { p_above <- plogis(-est); c(1, p_above) - c(p_above, 0) }) |>
  mutate(prob = round(prob, 2)) |>
  pivot_wider(names_from = LatentClass, values_from = prob, names_prefix = "Class")

itemprobability_named_ml <- item_probs %>% 
  mutate(param = str_to_lower(str_trim(item)), match_level = as.numeric(category) - 1) %>% 
  select(param, match_level, Class1, Class2, Class3, Class4) %>% 
  left_join(labels_df, by = c("param" = "var", "match_level" = "level")) %>% 
  # select(`Item Name` = short_label,
  #        Description = full_label,
  #        Class1,
  #        Class2,
  #        Class3,
  #        Class4)
  select(
    `Item Name` = short_label,
    Description = full_label,
    `No RCL` = Class4,
    `Pre-commercial` = Class3,
    `Full Access` = Class2,
    `Dispensary Access` = Class1
  )

write.csv(itemprobability_named_ml, file.path(dir_tables_ml, "Item_Response_Probabilities_4class_noDC_ml.csv"), row.names = FALSE)

TableS4_ml <- itemprobability_named_ml %>%
  gt() %>%
  tab_header(
    title = md("<b>Item Response Probabilities by Latent Class (ML, No DC)</b>"),
    subtitle = "Recreational Cannabis Law (RCL) Provisions"
  ) %>%
  fmt_number(columns = c(`No RCL`, `Pre-commercial`, `Full Access`, `Dispensary Access`),
             decimals = 2) %>%
  tab_options(
    column_labels.font.weight = "bold",
    table.font.size = "small",
    data_row.padding = px(3)
  ) %>%
  cols_align(align = "left",
             columns = c(`Item Name`, Description)) %>%
  cols_align(align = "center", columns = c(`No RCL`, `Pre-commercial`, `Full Access`, `Dispensary Access`))

gtsave(TableS4_ml, file.path(dir_tables_ml, "TableS4_Item_Response_Probabilities_4class_noDC_ml.docx"))


# Figure 1: State-year LCA plot (Multilevel - Raw Classes)
lca4_ml <- state_info_noDC %>%
  inner_join(lca_noDC_multilevel$savedata, by = "ID") %>%
  mutate(
    lawtype_ml = case_when(
      C == 4 ~ 0, # No RCL
      C == 3 ~ 1, # Pre-commercial
      C == 2 ~ 2, # Full Access
      C == 1 ~ 3  # Dispensary Access
    )
  )

dummy_pt_ml <- with(lca4_ml, data.frame(year = as.factor(sort(unique(
  year
))[1]), stabbr = sort(unique(stabbr))[1]))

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
    title = "Figure S2: Results of the 4 latent class solution from the multilevel latent class model by state\n and year from 2013 to 2024, excluding DC",
    caption = "Note. This figure shows policy clusters present in a given year; it does not represent longitudinal intra-state policy changes."
  )

lca4_ml_gp

ggsave(
  filename = file.path(
    dir_figures_ml,
    "FigureS3_LCA_State_Year_ClassAssignments_noDC_ml_4class.pdf"
  ),
  plot = lca4_ml_gp,
  width = 10,
  height = 12
)





