# -------------------------------------
# Script: 02e_sensitivity_rcl_styr_only.R
# Author: Ariadne Rivera
# Updated: 10/21/2026
# Purpose:
#  This script executes pooled Standard Latent Class Analysis (LCA) 
#  on state-level cannabis policy data, subset to state-years where rml == 1.
#  Runs ONLY the 3-class solution.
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
dir_mplus_sd   <- here("results", "lca", "sensitivity", "rcl_styr_only", "sd")
dir_tables_sd  <- here("results", "tables", "sensitivity", "rcl_styr_only", "sd")
dir_figures_sd <- here("results", "figures", "sensitivity", "rcl_styr_only", "sd")

# Create all directories
walk(c(dir_mplus_sd, dir_tables_sd, dir_figures_sd), 
     ~ if (!dir.exists(.x)) dir.create(.x, recursive = TRUE))


# 1. Data prep
cannabispol <- read.csv(here("data", "3_analytic", "cannabis_lca_analytic_2013_2024_updated.csv"))

# Recode tax variable
cannabispol <- cannabispol |> 
  mutate(tax3 = replace_values(tax2, 3 ~ 2, 4 ~ 3))

col_names <- c("rml", "mml", "rmlsl", "regag", "lcauth", "edib", "hemp",
               "adgn", "adyth", "pkr", "warnr", "pkwrn", "prcng", "hmdl",
               "thclim", "rtl", "pblus", "mmlhc", "rmlhc", "tax", "tax2", 
               "tax3",  "undrg2", "drvpr2", "opncn", "estlm")

cannabispol <- cannabispol %>% rename(ID = id)

# Prepare subset and filter for rml == 1
cannabispol_subset <- cannabispol %>%
  select(ID, styr, stabbr, stfips, year, all_of(col_names)) %>%
  arrange(styr)

cannabispol_rml1 <- cannabispol_subset %>%
  filter(rml == 1)

state_info_rml1 <- cannabispol %>%
  select(ID, styr, stname, stabbr, stfips, year, rml) %>%
  filter(rml == 1) %>%
  arrange(styr)

# Load labels for later use
labels_df <- read.csv(here("data", "3_analytic", "lca_provisions_category_labels.csv"))


# Run standard LCA (3 class solution)
lca_pooled_rml_k3 <- lapply(3, function(k) {
  lca_pooled_rml_enum <- mplusObject(
    TITLE = glue("Class {k} Standard LCA RML1"),
    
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
    
    SAVEDATA = glue("file = c{k}_lca_rml1_sd.txt;
      save = cprob;
      format = free;"),
    
    OUTPUT = "tech10 tech11 tech14;",
    
    usevariables = colnames(cannabispol_rml1),
    rdata = cannabispol_rml1
  )
  
  lca_pooled_rml_enum_fit <- mplusModeler(
    lca_pooled_rml_enum,
    dataout = file.path(dir_mplus_sd, glue("c{k}_lca_rml1_sd.dat")),
    modelout = file.path(dir_mplus_sd, glue("c{k}_lca_rml1_sd.inp")),
    check = TRUE,
    run = TRUE,
    hashfilename = FALSE
  )
})


########################
# Load back executed models
lca_rml1_standard <- readModels(dir_mplus_sd, quiet = TRUE)

# Process & Save Item Response Probability Tables
itemprobability_named_sd <- lca_rml1_standard$parameters$probability.scale %>%
  mutate(param = str_to_lower(str_trim(param)),
         match_level = as.numeric(category) - 1) %>%
  select(param, match_level, est, LatentClass) %>%
  pivot_wider(names_from = LatentClass,
              values_from = est,
              names_prefix = "Class") %>%
  left_join(labels_df, by = c("param" = "var", "match_level" = "level")) %>%
  # select(
  #   `Item Name` = short_label,
  #   Description = full_label,
  #   `Class 1` = Class1,
  #   `Class 2` = Class2,
  #   `Class 3` = Class3
  # )
  select(
    `Item Name` = short_label,
    Description = full_label,
    `Pre-commercial` = Class3,
    `Full Access` = Class2,
    `Dispensary Access` = Class1
  )


print(itemprobability_named_sd, n=Inf)

write.csv(itemprobability_named_sd, file.path(dir_tables_sd, "TableS4_Item_Response_Probabilities_3class_rml1_sd.csv"), row.names = FALSE)

TableS4_sd <- itemprobability_named_sd %>% 
  gt() %>% 
  tab_header(title = md("<b>Item Response Probabilities by Latent Class (3-Class, RML active only)</b>"), subtitle = "Recreational Cannabis Law (RCL) Provisions") %>% 
  fmt_number(columns = c(`Pre-commercial`, `Full Access`, `Dispensary Access`), decimals = 2) %>% 
  tab_options(column_labels.font.weight = "bold", table.font.size = "small", data_row.padding = px(3)) %>% 
  cols_align(align = "left", columns = c(`Item Name`, Description)) %>% 
  cols_align(align = "center", columns = c(`Pre-commercial`, `Full Access`, `Dispensary Access`))

gtsave(TableS4_sd, file.path(dir_tables_sd, "TableS4_Item_Response_Probabilities_3class_rml1_sd.docx"))


# Figure 1: State-year LCA plot (Standard)
lca3_sd <- lca_rml1_standard$savedata %>% 
  inner_join(state_info_rml1, by = "ID") %>%
  mutate(
    lawtype_sd = case_when(
    C == 3 ~ 1, # Pre-commercial
    C == 2 ~ 2, # Full Access
    C == 1 ~ 3, # Dispensary Access
  ))

# Extract first year RML and RML sales were active (for plotting contexts)
rmlyear <- cannabispol_rml1 %>%
  filter(rml == 1) %>% 
  group_by(stabbr) %>% 
  slice_min(styr, n = 1) %>% 
  ungroup()

rmlslyear <- cannabispol_rml1 %>% 
  filter(rmlsl == 1) %>% 
  group_by(stabbr) %>% 
  slice_min(styr, n = 1) %>% 
  ungroup()

# Adjusted colors for 3 classes
cols <- c(
  "1" = "#FFB000",
  "2" = "#19c691",
  "3" = "#ba91ff"
)

# Build state-by-year transition tile plot
dummy_pt <- with(lca3_sd, data.frame(
  year   = as.factor(sort(unique(year))[1]),
  stabbr = sort(unique(stabbr))[1]
))

lca3_sd_gp <- ggplot(lca3_sd, aes(x = as.factor(year), y = stabbr, fill = as.factor(lawtype_sd))) +
  geom_tile(color = "gray100") +
  
  # Tile border outline for law enactment
  geom_tile(
    data = rmlyear,
    aes(x = as.factor(year), y = stabbr),
    linewidth = 0.25, color = "black", fill = NA,
    inherit.aes = FALSE, show.legend = FALSE
  ) +
  
  # Sales start point layer
  geom_point(
    data = rmlslyear,
    aes(x = as.factor(year), y = stabbr, shape = "Sales start"),
    color = "black", size = 1.2, inherit.aes = FALSE
  ) +
  
  # Invisible point layer mapping RCL start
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
    labels = c("1: Pre-commercial", "2: Full Access", "3: Dispensary Access")  ) +
  
  # Combined Marker Scale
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
    title = "Figure S2: Results of the 3 latent class solution from the standard latent class model by state\n and year (States with RML Active)",
    caption = "Note. This figure shows policy clusters present in a given year for state-years with RML active."
  )

# Print Plot
print(lca3_sd_gp)

ggsave(
  filename = file.path(dir_figures_sd, "Figure1_LCA_State_Year_ClassAssignments_rml1_standard_3class.pdf"),
  plot = lca3_sd_gp,
  width = 10,
  height = 12
)
