# -------------------------------------
# Script: LCA_annual_2020_2024.R
# Purpose:
#  Runs Standard Latent Class Analysis (LCA) on state-level cannabis policy data 
#  by year (2020-2024) using tax3.
# -------------------------------------

library(tidyverse)
library(here)
library(MplusAutomation)
library(glue)
library(gt)
library(scales)

# -------------------------------------------------------------------------
# Set Directories
# -------------------------------------------------------------------------
# Standard LCA Directories
dir_mplus_sd   <- here("results", "lca", "sensitivity", "annual_2020_2024", "sd")
dir_tables_sd  <- here("results", "tables", "sensitivity", "annual_2020_2024", "sd")
dir_figures_sd <- here("results", "figures", "sensitivity", "annual_2020_2024", "sd")

# Create all directories
walk(c(dir_mplus_sd, dir_tables_sd, dir_figures_sd), 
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

# Prepare subset and filter for years 2020-2024
cannabispol_subset <- cannabispol %>%
  select(ID, styr, stabbr, stfips, year, all_of(col_names)) %>%
  arrange(styr)

cannabispol_years_2020_2024 <- cannabispol_subset %>%
  filter(year >= 2020 & year <= 2024)

state <- cannabispol %>%
  select(ID, styr, stname, stabbr, stfips, year) %>%
  filter(year >= 2020 & year <= 2024) %>%
  arrange(styr)


# -------------------------------------------------------------------------
# 1. Run Standard LCA for all years (2020-2024) in a single loop
# -------------------------------------------------------------------------
years <- 2020:2024
k <- 4 # 4-class solution

purrr::walk(years, function(yr) {
  df_yr <- subset(cannabispol_subset, year == yr)
  
  lca_model <- mplusObject(
    TITLE = glue("Class {k} {yr} LCA"),
    
    VARIABLE = glue(
      "categorical = lcauth thclim rtl pblus hmdl tax3 prcng 
      pkwrn adgn drvpr2 opncn;
      
      usevar = lcauth thclim rtl pblus hmdl tax3 prcng 
      pkwrn adgn drvpr2 opncn;
      
      classes = c({k});
      idvariable = id;"
    ),
    
    ANALYSIS = 
      "type = mixture;
      starts = 500 100;
      lrtstarts = 0 0 1000 500;
      stiteration = 20;",
    
    SAVEDATA = glue(
      "file = c{k}_lca_{yr}.txt;
      save = cprob;
      format = free;"
    ),
    
    OUTPUT = "tech10 tech11 tech14;",
    
    usevariables = colnames(df_yr),
    rdata = df_yr
  )
  
  mplusModeler(
    lca_model,
    dataout = file.path(dir_mplus_sd, glue("c{k}_lca_{yr}.dat")),
    modelout = file.path(dir_mplus_sd, glue("c{k}_lca_{yr}.inp")),
    check = TRUE,
    run = TRUE,
    hashfilename = FALSE
  )
})

# -------------------------------------------------------------------------
# 2. Load Results
# -------------------------------------------------------------------------
results_yr <- readModels(dir_mplus_sd, quiet = TRUE)

res_2020 <- results_yr$c4_lca_2020.out$savedata
res_2021 <- results_yr$c4_lca_2021.out$savedata
res_2022 <- results_yr$c4_lca_2022.out$savedata
res_2023 <- results_yr$c4_lca_2023.out$savedata
res_2024 <- results_yr$c4_lca_2024.out$savedata

# -------------------------------------------------------------------------
# 2.5 Quick Check: Item Response Probabilities by Class
# -------------------------------------------------------------------------
# RUN THIS BLOCK AND STOP to inspect the profiles of each class for each year.
# This will tell you how to map the raw 'C' values to 'C_recoded' in Step 3.

cat("\n--- ITEM ENDORSEMENT PROBABILITIES BY YEAR ---\n")
purrr::walk(2020:2024, function(yr) {
  cat(glue::glue("\n\n================ YEAR {yr} ================\n"))
  
  model_name <- glue::glue("c4_lca_{yr}.out")
  model_params <- results_yr[[model_name]]$parameters$probability.scale
  
  if (!is.null(model_params)) {
    prob_table <- model_params %>%
      dplyr::mutate(param = stringr::str_to_lower(stringr::str_trim(param))) %>%
      dplyr::select(param, category, LatentClass, est) %>%
      tidyr::pivot_wider(
        names_from = LatentClass, 
        values_from = est, 
        names_prefix = "Class "
      ) %>%
      dplyr::arrange(param, category)
    
    print(as.data.frame(prob_table), row.names = FALSE)
  } else {
    cat("No probability scale found.\n")
  }
})


# -------------------------------------------------------------------------
# 3. Recode Classes
# -------------------------------------------------------------------------

# 0 = No RCL, 1 = Pre-commercial, 2 = Full Access, 3 = Dispensary Access

res_2020 <- res_2020 %>% mutate(C_recoded = case_when(
  C == 4 ~ 0, C == 3 ~ 1, C == 2 ~ 2, C == 1 ~ 3))

res_2022 <- res_2022 %>% mutate(C_recoded = case_when(
  C == 4 ~ 0, C == 1 ~ 1, C == 3 ~ 2, C == 2 ~ 3))

res_2023 <- res_2023 %>% mutate(C_recoded = case_when(
  C == 4 ~ 0, C == 2 ~ 1, C == 3 ~ 2, C == 1 ~ 3))

res_2024 <- res_2024 %>% mutate(C_recoded = case_when(
  C == 4 ~ 0, C == 2 ~ 1, C == 3 ~ 2, C == 1 ~ 3))   # your original was correct

res_2021 <- res_2021 %>% mutate(C_recoded = case_when(
  C == 2 ~ 0,          # No RCL
  C == 4 ~ 1,          # Pre-commercial (DC, MT, NJ)
  C == 1 ~ 2,          # Dispensary-like, but includes AK, CO, MA
  C == 3 ~ 3))         # Retail with limited regulation (AZ, MI, VT): no match in final model

table(res_2020$C)
table(res_2021$C)
table(res_2022$C)
table(res_2023$C)
table(res_2024$C)

# -------------------------------------------------------------------------
# 4. Combine and Merge Data
# -------------------------------------------------------------------------
results_yr_2020_2024 <- bind_rows(res_2020, res_2021, res_2022, res_2023, res_2024)

results_yr_2020_2024 <- state %>% 
  inner_join(results_yr_2020_2024, by = 'ID')

# -------------------------------------------------------------------------
# 5. Plotting (Following Previous Model Structure)
# -------------------------------------------------------------------------
cols <- c(
  "0" = "#dddddd",
  "1" = "#FFB000",
  "2" = "#19c691",
  "3" = "#ba91ff"
)

# Prepare plot dataframe
plot_df <- results_yr_2020_2024 %>%
  mutate(
    year = factor(year),
    C_recoded = factor(C_recoded, levels = c(0, 1, 2, 3)) 
  )

lca_yr_2020_2024_gp <- ggplot(plot_df, aes(x = as.factor(year), y = stabbr,
                                           fill = factor(C_recoded, levels = 0:4))) +
  geom_tile(color = "gray100") +
  
  scale_y_discrete(limits = rev) +
  
  # Latent Class Legend
  scale_fill_manual(
    name   = "Latent Class",
    values = cols,
    breaks = as.character(0:4),
    labels = c("1: No RCL", "2: Pre-commercial", "3: Full Access",
               "4: Dispensary Access", "Retail, limited regulation\n(2021 only)"),
    drop   = FALSE
  ) +
  
  # Legend Guide Layout
  guides(
    fill = guide_legend(
      order = 1,
      byrow = TRUE,
      keyheight = unit(10, "pt")
    )
  ) +
  
  theme_minimal() +
  theme(
    legend.spacing.y   = unit(3, "pt"),
    legend.key.height  = unit(10, "pt"),
    legend.box.spacing = unit(4, "pt"),
    plot.caption       = element_text(size = 8, face = "italic", hjust = 0,
                                      margin = margin(t = 10))
  ) +
  labs(
    x = "Year",
    y = "State",
    fill = "Latent Class",
    title = "Figure S7: Standard LCA Class Assignments (2020-2024)",
    caption = "Note. This figure shows policy clusters present in a given year for all states."
  )

# Print the plot to the Viewer
print(lca_yr_2020_2024_gp)

# Save the plot to the figures directory
ggsave(
  filename = file.path(dir_figures_sd, "FigureS7_LCA_State_Year_ClassAssignments_Annual_2020_2024.pdf"),
  plot = lca_yr_2020_2024_gp,
  width    = 6.5,
  height   = 9.5,
)
