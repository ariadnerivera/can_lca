

library(MplusAutomation)
library(tidyverse)
library(here)
library(caret)


dir_lca_results <- here("results", "lca")

cannabispol <- read.csv(here(
  "data",
  "3_analytic",
  "cannabis_lca_analytic_2013_2024_updated.csv"))

cannabispol <- cannabispol[order(cannabispol$id), ] 

row.names(cannabispol) <- NULL

cannabispol <- cannabispol %>%
  rename(ID = id)

state <- subset(cannabispol, select = c("ID", "styr", "stname", "stabbr", "stfips", "year"))
state <- state %>% arrange(styr)

state_noDC <- subset(state, stabbr != "DC")
state_2020_2024 <- subset(state, year > 2019)

# Reference coding:
# 0 = No RCL
# 1 = Pre-commercial
# 2 = Full Access
# 3 = Dispensary Access


check_recode <- function(data, raw_class = "C", recoded_class) {
  
  print(table(
    Raw_class = data[[raw_class]],
    Recoded_class = data[[recoded_class]],
    useNA = "ifany"
  ))
  
  if (any(is.na(data[[recoded_class]]))) {
    stop(
      "Recoding problem in ", recoded_class,
      ": one or more observations were not assigned a class."
    )
  }
}


## Main results: standard LCA
main_sd <- readModels(
  file.path(dir_lca_results, "main", "sd", "c4_lca_main_sd.out"),
  quiet = TRUE
)

main_results <- state |>
  inner_join(main_sd$savedata, by = "ID")

main_results <- subset(
  main_results,
  select = c("styr", "stabbr", "year", "C")
)

table(main_results$C)

# `No RCL` = Class4,
# `Pre-commercial` = Class3,
# `Full Access` = Class2,
# `Dispensary Access` = Class1

#Recoded
main_results$lca_main[main_results$C == 4] <- 0 #No RCL
main_results$lca_main[main_results$C == 3] <- 1 #Pre-commercial
main_results$lca_main[main_results$C == 2] <- 2 #Full Access
main_results$lca_main[main_results$C == 1] <- 3 #Dispensary Access


## S1: Multilevel LCA
multilevel <- readModels(
  file.path(dir_lca_results, "main", "ml", "c4_lca_main_ml.out"),
  quiet = TRUE
)

multilevel_results <- state |>
  inner_join(multilevel$savedata, by = "ID")

multilevel_results <- subset(
  multilevel_results,
  select = c("styr", "stabbr", "year", "C")
)

table(multilevel_results$C)

# C4 = No RCL
# C3 = Pre-commercial
# C1 = Full Access
# C2 = Dispensary Access
multilevel_results$lca_ml <- NA_integer_
multilevel_results$lca_ml[multilevel_results$C == 4] <- 0 # No RCL
multilevel_results$lca_ml[multilevel_results$C == 3] <- 1 # Pre-commercial
multilevel_results$lca_ml[multilevel_results$C == 1] <- 2 # Full Access
multilevel_results$lca_ml[multilevel_results$C == 2] <- 3 # Dispensary Access

check_recode(multilevel_results, recoded_class = "lca_ml")

multilevel_results <- subset(
  multilevel_results,
  select = c("styr", "stabbr", "year", "lca_ml")
)

###############
## S2: Standard LCA excluding DC
lca_noDC_standard <- readModels(
  file.path(
    dir_lca_results,
    "sensitivity",
    "noDC",
    "sd",
    "c4_lca_nodc_sd.out"
  ),
  quiet = TRUE
)

results_noDC <- state_noDC |>
  inner_join(lca_noDC_standard$savedata, by = "ID")

results_noDC <- subset(
  results_noDC,
  select = c("styr", "stabbr", "year", "C")
)

table(results_noDC$C)

# C2 = No RCL
# C4 = Pre-commercial
# C1 = Full Access
# C3 = Dispensary Access
results_noDC$lca_noDC <- NA_integer_
results_noDC$lca_noDC[results_noDC$C == 2] <- 0 # No RCL
results_noDC$lca_noDC[results_noDC$C == 4] <- 1 # Pre-commercial
results_noDC$lca_noDC[results_noDC$C == 1] <- 2 # Full Access
results_noDC$lca_noDC[results_noDC$C == 3] <- 3 # Dispensary Access

check_recode(results_noDC, recoded_class = "lca_noDC")

results_noDC <- subset(
  results_noDC,
  select = c("styr", "stabbr", "year", "lca_noDC")
)


## S3: Multilevel LCA excluding DC
lca_noDC_multilevel <- readModels(
  file.path(
    dir_lca_results,
    "sensitivity",
    "noDC",
    "ml",
    "c4_lca_nodc_ml.out"
  ),
  quiet = TRUE
)

lca4_noDC_ml <- state_noDC |>
  inner_join(lca_noDC_multilevel$savedata, by = "ID")

lca4_noDC_ml <- subset(
  lca4_noDC_ml,
  select = c("styr", "stabbr", "year", "C")
)

table(lca4_noDC_ml$C)

# C4 = No RCL
# C3 = Pre-commercial
# C2 = Full Access
# C1 = Dispensary Access
lca4_noDC_ml$lca_noDC_ml <- NA_integer_
lca4_noDC_ml$lca_noDC_ml[lca4_noDC_ml$C == 4] <- 0 # No RCL
lca4_noDC_ml$lca_noDC_ml[lca4_noDC_ml$C == 3] <- 1 # Pre-commercial
lca4_noDC_ml$lca_noDC_ml[lca4_noDC_ml$C == 2] <- 2 # Full Access
lca4_noDC_ml$lca_noDC_ml[lca4_noDC_ml$C == 1] <- 3 # Dispensary Access

check_recode(lca4_noDC_ml, recoded_class = "lca_noDC_ml")

results_noDC_ml <- subset(
  lca4_noDC_ml,
  select = c("styr", "stabbr", "year", "lca_noDC_ml")
)


###############
## S4a: 2020-2024 pooled standard LCA
lca_2020_2024_sd <- readModels(
  file.path(
    dir_lca_results,
    "sensitivity",
    "years_2020_2024",
    "sd",
    "c4_lca_years_2020_2024_sd.out"
  ),
  quiet = TRUE
)

lca4_2020_2024_state <- state_2020_2024 |>
  inner_join(lca_2020_2024_sd$savedata, by = "ID")

lca4_2020_2024_state <- subset(
  lca4_2020_2024_state,
  select = c("styr", "stabbr", "year", "C")
)

table(lca4_2020_2024_state$C)

# C1 = No RCL
# C3 = Pre-commercial
# C2 = Full Access
# C4 = Dispensary Access
lca4_2020_2024_state$lca_2020_2024 <- NA_integer_
lca4_2020_2024_state$lca_2020_2024[lca4_2020_2024_state$C == 1] <- 0 # No RCL
lca4_2020_2024_state$lca_2020_2024[lca4_2020_2024_state$C == 3] <- 1 # Pre-commercial
lca4_2020_2024_state$lca_2020_2024[lca4_2020_2024_state$C == 2] <- 2 # Full Access
lca4_2020_2024_state$lca_2020_2024[lca4_2020_2024_state$C == 4] <- 3 # Dispensary Access

check_recode(
  lca4_2020_2024_state,
  recoded_class = "lca_2020_2024"
)

results_2020_2024 <- subset(
  lca4_2020_2024_state,
  select = c("styr", "stabbr", "year", "lca_2020_2024")
)

## S4b: 2020-2024 pooled multilevel LCA
lca_2020_2024_ml <- readModels(
  file.path(
    dir_lca_results,
    "sensitivity",
    "years_2020_2024",
    "ml",
    "c4_lca_years_2020_2024_ml.out"
  ),
  quiet = TRUE
)

lca4_2020_2024_state_ml <- state_2020_2024 |>
  inner_join(lca_2020_2024_ml$savedata, by = "ID")

lca4_2020_2024_state_ml <- subset(
  lca4_2020_2024_state_ml,
  select = c("styr", "stabbr", "year", "C")
)

table(lca4_2020_2024_state_ml$C)

# C4 = No RCL
# C3 = Pre-commercial
# C2 = Full Access
# C1 = Dispensary Access
lca4_2020_2024_state_ml$lca_2020_2024_ml <- NA_integer_
lca4_2020_2024_state_ml$lca_2020_2024_ml[lca4_2020_2024_state_ml$C == 4] <- 0 # No RCL
lca4_2020_2024_state_ml$lca_2020_2024_ml[lca4_2020_2024_state_ml$C == 3] <- 1 # Pre-commercial
lca4_2020_2024_state_ml$lca_2020_2024_ml[lca4_2020_2024_state_ml$C == 2] <- 2 # Full Access
lca4_2020_2024_state_ml$lca_2020_2024_ml[lca4_2020_2024_state_ml$C == 1] <- 3 # Dispensary Access

check_recode(
  lca4_2020_2024_state_ml,
  recoded_class = "lca_2020_2024_ml"
)

results_2020_2024_ml <- subset(
  lca4_2020_2024_state_ml,
  select = c("styr", "stabbr", "year", "lca_2020_2024_ml")
)

## S5: Annual models, 2020-2024
results_yr <- readModels(
  file.path(
    dir_lca_results,
    "sensitivity",
    "annual_2020_2024",
    "sd"
  ),
  quiet = TRUE
)

results_yr_2020 <- results_yr$c4_lca_2020.out$savedata
results_yr_2021 <- results_yr$c4_lca_2021.out$savedata
results_yr_2022 <- results_yr$c4_lca_2022.out$savedata
results_yr_2023 <- results_yr$c4_lca_2023.out$savedata
results_yr_2024 <- results_yr$c4_lca_2024.out$savedata

# C4 = No RCL
# C3 = Pre-commercial
# C2 = Full Access
# C1 = Dispensary Access
results_yr_2020$C_recoded <- NA_integer_
results_yr_2020$C_recoded[results_yr_2020$C == 4] <- 0 # No RCL
results_yr_2020$C_recoded[results_yr_2020$C == 3] <- 1 # Pre-commercial
results_yr_2020$C_recoded[results_yr_2020$C == 2] <- 2 # Full Access
results_yr_2020$C_recoded[results_yr_2020$C == 1] <- 3 # Dispensary Access

check_recode(results_yr_2020, recoded_class = "C_recoded")

# C2 = No RCL
# C4 = Pre-commercial
# C3 = Full Access
# C1 = Dispensary Access
results_yr_2021$C_recoded <- NA_integer_
results_yr_2021$C_recoded[results_yr_2021$C == 2] <- 0 # No RCL
results_yr_2021$C_recoded[results_yr_2021$C == 4] <- 1 # Pre-commercial
results_yr_2021$C_recoded[results_yr_2021$C == 3] <- 2 # Full Access
results_yr_2021$C_recoded[results_yr_2021$C == 1] <- 3 # Dispensary Access

check_recode(results_yr_2021, recoded_class = "C_recoded")

# C4 = No RCL
# C1 = Pre-commercial
# C3 = Full Access
# C2 = Dispensary Access
results_yr_2022$C_recoded <- NA_integer_
results_yr_2022$C_recoded[results_yr_2022$C == 4] <- 0 # No RCL
results_yr_2022$C_recoded[results_yr_2022$C == 1] <- 1 # Pre-commercial
results_yr_2022$C_recoded[results_yr_2022$C == 3] <- 2 # Full Access
results_yr_2022$C_recoded[results_yr_2022$C == 2] <- 3 # Dispensary Access

check_recode(results_yr_2022, recoded_class = "C_recoded")

# C4 = No RCL
# C2 = Pre-commercial
# C3 = Full Access
# C1 = Dispensary Access
results_yr_2023$C_recoded <- NA_integer_
results_yr_2023$C_recoded[results_yr_2023$C == 4] <- 0 # No RCL
results_yr_2023$C_recoded[results_yr_2023$C == 2] <- 1 # Pre-commercial
results_yr_2023$C_recoded[results_yr_2023$C == 3] <- 2 # Full Access
results_yr_2023$C_recoded[results_yr_2023$C == 1] <- 3 # Dispensary Access

check_recode(results_yr_2023, recoded_class = "C_recoded")

# C4 = No RCL
# C2 = Pre-commercial
# C3 = Full Access
# C1 = Dispensary Access
results_yr_2024$C_recoded <- NA_integer_
results_yr_2024$C_recoded[results_yr_2024$C == 4] <- 0 # No RCL
results_yr_2024$C_recoded[results_yr_2024$C == 2] <- 1 # Pre-commercial
results_yr_2024$C_recoded[results_yr_2024$C == 3] <- 2 # Full Access
results_yr_2024$C_recoded[results_yr_2024$C == 1] <- 3 # Dispensary Access

check_recode(results_yr_2024, recoded_class = "C_recoded")

# Combine annual results
results_yr_2020_2024 <- rbind(
  results_yr_2020,
  results_yr_2021,
  results_yr_2022,
  results_yr_2023,
  results_yr_2024
)

results_yr_2020_2024 <- state |>
  inner_join(results_yr_2020_2024, by = "ID")

results_yr_2020_2024_subset <- subset(
  results_yr_2020_2024,
  select = c("styr", "stabbr", "year", "C_recoded")
) |>
  rename(lca_annual_2020_2024 = C_recoded)

## S6: Among RCL states
results_rcl_all <- readModels(
  file.path(
    dir_lca_results,
    "sensitivity",
    "rcl",
    "sd",
    "c4_lca_rcl_sd.out"
  ),
  quiet = TRUE
)

results_RCL <- state |>
  inner_join(results_rcl_all$savedata, by = "ID")

results_RCL <- subset(
  results_RCL,
  select = c("styr", "stabbr", "year", "C")
)

table(results_RCL$C)

# C2 = No RCL
# C1 = Pre-commercial
# C3 = Full Access
# C4 = Dispensary Access
results_RCL$lca_rclonly <- NA_integer_
results_RCL$lca_rclonly[results_RCL$C == 2] <- 0 # No RCL
results_RCL$lca_rclonly[results_RCL$C == 1] <- 1 # Pre-commercial
results_RCL$lca_rclonly[results_RCL$C == 3] <- 2 # Full Access
results_RCL$lca_rclonly[results_RCL$C == 4] <- 3 # Dispensary Access

check_recode(results_RCL, recoded_class = "lca_rclonly")

results_RCLonly <- subset(
  results_RCL,
  select = c("styr", "stabbr", "year", "lca_rclonly")
)


## S7: RCL state-years only, 3-class solution
rcl_styr_only <- readModels(
  file.path(
    dir_lca_results,
    "sensitivity",
    "rcl_styr_only",
    "sd",
    "c3_lca_rml1_sd.out"
  ),
  quiet = TRUE
)

results_rcl_styr <- state |>
  inner_join(rcl_styr_only$savedata, by = "ID")

results_rcl_styr <- subset(
  results_rcl_styr,
  select = c("styr", "stabbr", "year", "C")
)

table(results_rcl_styr$C)

# C3 = Pre-commercial
# C2 = Full Access
# C1 = Dispensary Access
results_rcl_styr$lca_rcl_styr <- NA_integer_
results_rcl_styr$lca_rcl_styr[results_rcl_styr$C == 3] <- 1 # Pre-commercial
results_rcl_styr$lca_rcl_styr[results_rcl_styr$C == 2] <- 2 # Full Access
results_rcl_styr$lca_rcl_styr[results_rcl_styr$C == 1] <- 3 # Dispensary Access

check_recode(results_rcl_styr, recoded_class = "lca_rcl_styr")

results_rcl_styr <- subset(
  results_rcl_styr,
  select = c("styr", "stabbr", "year", "lca_rcl_styr")
)

results_compiled <- main_results |>
  inner_join(multilevel_results, by = c("styr", "stabbr", "year")) |>
  left_join(results_noDC, by = c("styr", "stabbr", "year")) |>
  left_join(results_noDC_ml, by = c("styr", "stabbr", "year")) |>
  left_join(results_RCLonly, by = c("styr", "stabbr", "year")) |>
  left_join(results_2020_2024, by = c("styr", "stabbr", "year")) |>
  left_join(results_2020_2024_ml, by = c("styr", "stabbr", "year")) |>
  left_join(results_yr_2020_2024_subset, by = c("styr", "stabbr", "year")) |>
  left_join(results_rcl_styr, by = c("styr", "stabbr", "year"))

head(results_compiled)
names(results_compiled)

# Senstivity analyses agreement 
all_levels <- c("0", "1", "2", "3")

#S1: Main multilevel model 
results_s1 <- results_compiled |>
  filter(!is.na(lca_ml))

results_s1$lca_main <- factor(results_s1$lca_main, levels = all_levels)
results_s1$lca_ml <- factor(results_s1$lca_ml, levels = all_levels)

main_ml <- confusionMatrix(
  results_s1$lca_main,
  results_s1$lca_ml
)

main_ml

# S2: Excluding DC
results_s2 <- results_compiled |>
  filter(stabbr != "DC") |>
  filter(!is.na(lca_noDC))

results_s2$lca_main <- factor(results_s2$lca_main, levels = all_levels)
results_s2$lca_noDC <- factor(results_s2$lca_noDC, levels = all_levels)

main_noDC <- confusionMatrix(
  results_s2$lca_main,
  results_s2$lca_noDC
)

main_noDC

#S3: Excluding DC, multilevel
results_s3 <- results_compiled |>
  filter(stabbr != "DC") |>
  filter(!is.na(lca_noDC_ml))

results_s3$lca_main <- factor(results_s3$lca_main, levels = all_levels)
results_s3$lca_noDC_ml <- factor(results_s3$lca_noDC_ml, levels = all_levels)

main_noDC_ml <- confusionMatrix(
  results_s3$lca_main,
  results_s3$lca_noDC_ml
)

main_noDC_ml

# S4a: Restricted to 2020–2024, pooled standard model
results_s4a <- results_compiled |>
  filter(year > 2019) |>
  filter(!is.na(lca_2020_2024))

results_s4a$lca_main <- factor(results_s4a$lca_main, levels = all_levels)
results_s4a$lca_2020_2024 <- factor(
  results_s4a$lca_2020_2024,
  levels = all_levels
)

main_2020_2024pooled <- confusionMatrix(
  results_s4a$lca_main,
  results_s4a$lca_2020_2024
)

main_2020_2024pooled

# S4b: Restricted to 2020–2024, pooled multilevel model
results_s4b <- results_compiled |>
  filter(year > 2019) |>
  filter(!is.na(lca_2020_2024_ml))

results_s4b$lca_main <- factor(results_s4b$lca_main, levels = all_levels)
results_s4b$lca_2020_2024_ml <- factor(
  results_s4b$lca_2020_2024_ml,
  levels = all_levels
)

main_2020_2024pooled_ml <- confusionMatrix(
  results_s4b$lca_main,
  results_s4b$lca_2020_2024_ml
)

main_2020_2024pooled_ml

# S5: Annual models, 2020–2024
results_s5 <- results_compiled |>
  filter(year > 2019) |>
  filter(!is.na(lca_annual_2020_2024))

results_s5$lca_main <- factor(results_s5$lca_main, levels = all_levels)
results_s5$lca_annual_2020_2024 <- factor(
  results_s5$lca_annual_2020_2024,
  levels = all_levels
)

main_2020_2024annual <- confusionMatrix(
  results_s5$lca_main,
  results_s5$lca_annual_2020_2024
)

main_2020_2024annual

# S6: RCL states
results_s6 <- results_compiled |>
  filter(!is.na(lca_rclonly))

results_s6$lca_main <- factor(results_s6$lca_main, levels = all_levels)
results_s6$lca_rclonly <- factor(
  results_s6$lca_rclonly,
  levels = all_levels
)

main_rclstates <- confusionMatrix(
  results_s6$lca_main,
  results_s6$lca_rclonly
)

main_rclstates

# S7: RCL state-years only, three-class solution
results_s7 <- results_compiled |>
  filter(lca_main %in% c(1, 2, 3)) |>
  filter(!is.na(lca_rcl_styr))

results_s7$lca_main <- factor(
  results_s7$lca_main,
  levels = c("1", "2", "3")
)

results_s7$lca_rcl_styr <- factor(
  results_s7$lca_rcl_styr,
  levels = c("1", "2", "3")
)

main_rcl_styr <- confusionMatrix(
  results_s7$lca_main,
  results_s7$lca_rcl_styr
)

main_rcl_styr

nrow(results_s7)
table(results_s7$lca_main)
table(results_s7$lca_rcl_styr)


#########

# Function to extract summary from confusionMatrix

class_labels <- c(
  "0" = "No RCL",
  "1" = "Pre-commercial",
  "2" = "Full Access",
  "3" = "Dispensary Access"
)
# Function to extract summary from confusionMatrix
extract_cm_summary <- function(cm, comparison_name) {
  
  mat <- cm$table
  diag(mat) <- 0
  
  misclass_pairs <- which(mat > 0, arr.ind = TRUE)
  
  if (nrow(misclass_pairs) > 0) {
    
    confused <- paste(
      sapply(1:nrow(misclass_pairs), function(i) {
        
        main_class <- rownames(mat)[misclass_pairs[i, 1]]
        sensitivity_class <- colnames(mat)[misclass_pairs[i, 2]]
        n_misclassified <- mat[misclass_pairs[i, 1], misclass_pairs[i, 2]]
        
        paste0(
          class_labels[main_class], " -> ",
          class_labels[sensitivity_class],
          " (n = ", n_misclassified, ")"
        )
      }),
      collapse = "; "
    )
    
  } else {
    
    confused <- "None"
  }
  
  data.frame(
    Comparison = comparison_name,
    N = sum(cm$table),
    Accuracy = round(cm$overall["Accuracy"], 4),
    CI_lower = round(cm$overall["AccuracyLower"], 4),
    CI_upper = round(cm$overall["AccuracyUpper"], 4),
    Kappa = round(cm$overall["Kappa"], 4),
    Misclassified = sum(mat),
    Classes_Confused = confused,
    row.names = NULL
  )
}


summary_table <- bind_rows(
  extract_cm_summary(main_ml, "S1: Multilevel estimation, full sample"),
  extract_cm_summary(main_noDC, "S2: Standard estimation, excluding DC"),
  extract_cm_summary(main_noDC_ml, "S3: Multilevel estimation, excluding DC"),
  extract_cm_summary(main_2020_2024pooled, "S4a: Standard estimation, restricted to 2020-2024, pooled"),
  extract_cm_summary(main_2020_2024pooled_ml, "S4b: Multilevel estimation, restricted to 2020-2024, pooled"),
  extract_cm_summary(main_2020_2024annual, "S5: Standard estimation, annual LCA models, 2020-2024"),
  extract_cm_summary(main_rclstates, "S6: Standard estimation, RCL states only"),
  extract_cm_summary(main_rcl_styr, "S7: Standard estimation, RCL state-years only")
)

summary_table

write.csv(summary_table, here("results", "tables", "Table_S5_classification_agreement.csv"), row.names = FALSE)










