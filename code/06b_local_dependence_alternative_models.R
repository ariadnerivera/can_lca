# =============================================================================
# 4-class standard LCA with No RCL fixed as class 3 (Mplus TRAINING option)
# Runs through MplusAutomation and compares the result with the main solution.
# Responds to Reviewer 1, Suggestion 5 (known class for states without RCLs).
# =============================================================================

library(here)
library(MplusAutomation)
library(tidyverse)
library(glue)
library(tibble)

# 1. Read the data 
cannabispol <- read.csv(here("data", "3_analytic", "cannabis_lca_analytic_2013_2024_updated.csv"))

names(cannabispol)

col_names <- c("rml", "mml", "rmlsl", "regag", "lcauth", "edib", "hemp",
               "adgn", "adyth", "pkr", "warnr", "pkwrn", "prcng", "hmdl",
               "thclim", "rtl", "pblus", "mmlhc", "rmlhc", "tax", "tax2", 
               "undrg2", "drvpr2", "opncn", "estlm")

all(col_names %in% colnames(cannabispol))

# Recode variables 

# Taxes 
# 0 - Does not apply or no law   
# 1 - Sales based only  
# 2 - Weight based only 
# 3 - Weight + taxes  
# 4 - Potency based taxes 

# collapse 2-4 
cannabispol <- cannabispol |> 
  mutate(tax3 = recode_values(tax2, c(3, 4) ~ 2, default = tax2)) |> 
  mutate(lcauth2 = recode_values(lcauth, c(2) ~ 1, default = lcauth)) |> 
  mutate(adgn2 = recode_values(adgn, c(2) ~ 1, default = adgn)) |> 
  mutate(drvpr4 = replace_values(drvpr2, 2 ~ 1, 3 ~ 2))

cannabispol |> count(tax2, tax3)
cannabispol |> count(lcauth, lcauth2)
cannabispol |> count(adgn, adgn2)
cannabispol |> count(drvpr2, drvpr4)

col_names2 <- c("rml", "mml", "rmlsl", "regag", "lcauth", "edib", "hemp",
               "adgn", "adyth", "pkr", "warnr", "pkwrn", "prcng", "hmdl",
               "thclim", "rtl", "pblus", "mmlhc", "rmlhc", "tax", "tax2", 
               "tax3", "lcauth2", "adgn2", "drvpr4", "undrg2", 
               "drvpr2", "opncn", "estlm")

cannabispol[,col_names2] <- lapply(cannabispol[, col_names2], factor) 

#Prepare data for Mplus

#All state-years
cannabispol_subset <- cannabispol[, c("id", "styr" ,"stabbr", "stfips", "year", col_names2)]
cannabispol_subset <- cannabispol_subset %>% arrange(styr)

names(cannabispol_subset)


items <- c("lcauth", "thclim", "rtl", "pblus", "hmdl", "tax2",
           "prcng", "pkwrn", "adgn", "drvpr2", "opncn")

############## Main analyses
out_dir <- file.path(here("results", "revision", "main"))

# Run models 1-5 classes with all variables 
lca_pooled_rml_k1_6 <- lapply(1:6, function(k) {
  lca_pooled_rml_enum <- mplusObject(
    TITLE = glue("Class {k} Standard LCA"),
    
    VARIABLE = glue(
      "categorical = lcauth thclim rtl pblus hmdl
      tax2 prcng pkwrn adgn drvpr2 opncn;
      
      usevar =  lcauth thclim rtl pblus hmdl
      tax2 prcng pkwrn adgn drvpr2 opncn;
      
      classes = c({k});
      
      idvariable = id;
     " 
    ),
    
    ANALYSIS =
      "type = mixture;
      starts = 500 100;
      lrtstarts = 0 0 1000 500;
      stiteration = 20;",
    
    
    SAVEDATA = glue("file = c{k}_lca_standard.txt;
      save = cprob;
      format = free;"),
    
    OUTPUT = "tech10 tech11 tech14;",
    
    usevariables = colnames(cannabispol_subset),
    rdata = cannabispol_subset
  )
  
  lca_pooled_rml_enum_fit <- mplusModeler(
    lca_pooled_rml_enum,
    dataout = file.path(out_dir, glue("c{k}_lca_standard.dat")),
    modelout = file.path(out_dir, glue("c{k}_lca_standard.inp")),
    check = TRUE,
    run = TRUE,
    hashfilename = FALSE
  )
})

############## Main analyses, recoding adgn2
out_dir <- file.path(here("results", "revision", "main_adgn2"))
if (!dir.exists(out_dir)) {
  dir.create(out_dir, recursive = TRUE)
}
# Run models 1-5 classes with all variables 
lca_pooled_rml_k1_6 <- lapply(1:6, function(k) {
  lca_pooled_rml_enum <- mplusObject(
    TITLE = glue("Class {k} Standard LCA"),
    
    VARIABLE = glue(
      "categorical = lcauth thclim rtl pblus hmdl
      tax2 prcng pkwrn adgn2 drvpr2 opncn;
      
      usevar =  lcauth thclim rtl pblus hmdl
      tax2 prcng pkwrn adgn2 drvpr2 opncn;
      
      classes = c({k});
      
      idvariable = id;
     " 
    ),
    
    ANALYSIS =
      "type = mixture;
      starts = 500 100;
      lrtstarts = 0 0 1000 500;
      stiteration = 20;",
    
    
    SAVEDATA = glue("file = c{k}_lca_main_adgn2.txt;
      save = cprob;
      format = free;"),
    
    OUTPUT = "tech10 tech11 tech14;",
    
    usevariables = colnames(cannabispol_subset),
    rdata = cannabispol_subset
  )
  
  lca_pooled_rml_enum_fit <- mplusModeler(
    lca_pooled_rml_enum,
    dataout = file.path(out_dir, glue("c{k}_lca_main_adgn2.dat")),
    modelout = file.path(out_dir, glue("c{k}_lca_main_adgn2.inp")),
    check = TRUE,
    run = TRUE,
    hashfilename = FALSE
  )
})


############## Main analyses, recoding adgn2
out_dir <- file.path(here("results", "revision", "main_adgn2_drpr3"))
if (!dir.exists(out_dir)) {
  dir.create(out_dir, recursive = TRUE)
}
# Run models 1-5 classes with all variables 
lca_pooled_rml_k1_6 <- lapply(1:6, function(k) {
  lca_pooled_rml_enum <- mplusObject(
    TITLE = glue("Class {k} Standard LCA"),
    
    VARIABLE = glue(
      "categorical = lcauth thclim rtl pblus hmdl
      tax2 prcng pkwrn adgn2 drvpr3 opncn;
      
      usevar =  lcauth thclim rtl pblus hmdl
      tax2 prcng pkwrn adgn2 drvpr3 opncn;
      
      classes = c({k});
      
      idvariable = id;
     " 
    ),
    
    ANALYSIS =
      "type = mixture;
      starts = 500 100;
      lrtstarts = 0 0 1000 500;
      stiteration = 20;",
    
    
    SAVEDATA = glue("file = c{k}_lca_main_adgn2_drpr3.txt;
      save = cprob;
      format = free;"),
    
    OUTPUT = "tech10 tech11 tech14;",
    
    usevariables = colnames(cannabispol_subset),
    rdata = cannabispol_subset
  )
  
  lca_pooled_rml_enum_fit <- mplusModeler(
    lca_pooled_rml_enum,
    dataout = file.path(out_dir, glue("c{k}_lca_main_adgn2_drpr3.dat")),
    modelout = file.path(out_dir, glue("c{k}_lca_main_adgn2_drpr3.inp")),
    check = TRUE,
    run = TRUE,
    hashfilename = FALSE
  )
})

## Clusters 
output_dir <- here("results", "revision", "cluster")
if (!dir.exists(output_dir)) {
  dir.create(output_dir, recursive = TRUE)
}


lca_pooled_rml_k1_5_cl <- lapply(1:5, function(k) {
  lca_pooled_rml_enum_cl <- mplusObject(
    TITLE = glue("Class {k} Complex LCA"),
    
    VARIABLE = glue(
      "categorical = lcauth thclim rtl pblus hmdl
      tax2 prcng pkwrn adgn drvpr2 opncn;

      usevar =  lcauth thclim rtl pblus hmdl
      tax2 prcng pkwrn adgn drvpr2 opncn;

      classes = c({k});

      idvariable = id;
      cluster = stfips;
     "
    ),
    
    ANALYSIS =
      "type = complex mixture;
      starts = 500 100;
      stiteration = 20;",
    
    SAVEDATA = glue("file = c{k}_lca_complex.txt;
      save = cprob;
      format = free;"),
    
    OUTPUT = "tech10;",
    
    usevariables = colnames(cannabispol_subset),
    rdata = cannabispol_subset
  )
  
  lca_pooled_rml_enum_cl_fit <- mplusModeler(
    lca_pooled_rml_enum_cl,
    dataout = file.path(output_dir, glue("c{k}_lca_complex.dat")),
    modelout = file.path(output_dir, glue("c{k}_lca_complex.inp")),
    check = TRUE,
    run = TRUE,
    hashfilename = FALSE
  )
})

## Collapsed 
output_dir <- here("results", "revision", "collapsed1")
if (!dir.exists(output_dir)) {
  dir.create(output_dir, recursive = TRUE)
}

lca_pooled_rml_k1_5_cl <- lapply(1:5, function(k) {
  lca_pooled_rml_enum_cl <- mplusObject(
    TITLE = glue("Class {k} Collapsed LCA"),
    
    VARIABLE = glue(
      "categorical = lcauth thclim rtl pblus hmdl
      tax3 prcng pkwrn adgn2 drvpr4 opncn;

      usevar =  lcauth thclim rtl pblus hmdl
      tax3 prcng pkwrn adgn2 drvpr4 opncn;

      classes = c({k});

      idvariable = id;
     "
    ),
    
    ANALYSIS =
      "type = mixture;
      starts = 500 100;
      lrtstarts = 0 0 1000 500;
      stiteration = 20;",
    
    SAVEDATA = glue("file = c{k}_lca_collapsed1.txt;
      save = cprob;
      format = free;"),
    
    OUTPUT = "tech10;",
    
    usevariables = colnames(cannabispol_subset),
    rdata = cannabispol_subset
  )
  
  lca_pooled_rml_enum_cl_fit <- mplusModeler(
    lca_pooled_rml_enum_cl,
    dataout = file.path(output_dir, glue("c{k}_lca_collapsed1.dat")),
    modelout = file.path(output_dir, glue("c{k}_lca_collapsed1.inp")),
    check = TRUE,
    run = TRUE,
    hashfilename = FALSE
  )
})

## Collapsed 
output_dir <- here("results", "revision", "collapsed")
if (!dir.exists(output_dir)) {
  dir.create(output_dir, recursive = TRUE)
}

lca_pooled_rml_k1_5_cl <- lapply(1:5, function(k) {
  lca_pooled_rml_enum_cl <- mplusObject(
    TITLE = glue("Class {k} Collapsed LCA"),
    
    VARIABLE = glue(
      "categorical = lcauth2 thclim rtl pblus hmdl
      tax3 prcng pkwrn adgn2 drvpr2 opncn;

      usevar =  lcauth2 thclim rtl pblus hmdl
      tax3 prcng pkwrn adgn2 drvpr2 opncn;

      classes = c({k});

      idvariable = id;
     "
    ),
    
    ANALYSIS =
      "type = mixture;
      starts = 500 100;
      lrtstarts = 0 0 1000 500;
      stiteration = 20;",
    
    SAVEDATA = glue("file = c{k}_lca_collapsed.txt;
      save = cprob;
      format = free;"),
    
    OUTPUT = "tech10;",
    
    usevariables = colnames(cannabispol_subset),
    rdata = cannabispol_subset
  )
  
  lca_pooled_rml_enum_cl_fit <- mplusModeler(
    lca_pooled_rml_enum_cl,
    dataout = file.path(output_dir, glue("c{k}_lca_collapsed.dat")),
    modelout = file.path(output_dir, glue("c{k}_lca_collapsed.inp")),
    check = TRUE,
    run = TRUE,
    hashfilename = FALSE
  )
})




# Collapsed + driving

output_dir <- here("results", "revision", "collapsed2")
if (!dir.exists(output_dir)) {
  dir.create(output_dir, recursive = TRUE)
}

lca_pooled_rml_k1_5 <- lapply(1:5, function(k) {
  lca_pooled_rml_enum <- mplusObject(
    TITLE = glue("Class {k} Collapsed LCA"),
    
    VARIABLE = glue(
      "categorical = lcauth2 thclim rtl pblus hmdl
      tax3 prcng pkwrn adgn2 drvpr4 opncn;

      usevar =  lcauth2 thclim rtl pblus hmdl
      tax3 prcng pkwrn adgn2 drvpr4 opncn;

      classes = c({k});

      idvariable = id;
     "
    ),
    
    ANALYSIS =
      "type = mixture;
      starts = 500 100;
      lrtstarts = 0 0 1000 500;
      stiteration = 20;",
    
    SAVEDATA = glue("file = c{k}_lca_collapsed2.txt;
      save = cprob;
      format = free;"),
    
    OUTPUT = "tech10;",
    
    usevariables = colnames(cannabispol_subset),
    rdata = cannabispol_subset
  )
  
  lca_pooled_rml_enum_fit <- mplusModeler(
    lca_pooled_rml_enum,
    dataout = file.path(output_dir, glue("c{k}_lca_collapsed2.dat")),
    modelout = file.path(output_dir, glue("c{k}_lca_collapsed2.inp")),
    check = TRUE,
    run = TRUE,
    hashfilename = FALSE
  )
})

##########
############## Main analyses
out_dir <- file.path(here("results", "revision", "main"))

# Run models 1-5 classes with all variables 
lca_pooled_rml_k1_6 <- lapply(1:6, function(k) {
  lca_pooled_rml_enum <- mplusObject(
    TITLE = glue("Class {k} Standard LCA"),
    
    VARIABLE = glue(
      "categorical = lcauth thclim rtl pblus hmdl
      tax2 prcng pkwrn adgn drvpr2 opncn;
      
      usevar =  lcauth thclim rtl pblus hmdl
      tax2 prcng pkwrn adgn drvpr2 opncn;
      
      classes = c({k});
      
      idvariable = id;
     " 
    ),
    
    ANALYSIS =
      "type = mixture;
      starts = 500 100;
      lrtstarts = 0 0 1000 500;
      stiteration = 20;",
    
    
    SAVEDATA = glue("file = c{k}_lca_standard.txt;
      save = cprob;
      format = free;"),
    
    OUTPUT = "tech10 tech11 tech14;",
    
    usevariables = colnames(cannabispol_subset),
    rdata = cannabispol_subset
  )
  
  lca_pooled_rml_enum_fit <- mplusModeler(
    lca_pooled_rml_enum,
    dataout = file.path(out_dir, glue("c{k}_lca_standard.dat")),
    modelout = file.path(out_dir, glue("c{k}_lca_standard.inp")),
    check = TRUE,
    run = TRUE,
    hashfilename = FALSE
  )
})


## Clusters 
output_dir <- here("results", "revision", "cluster")
if (!dir.exists(output_dir)) {
  dir.create(output_dir, recursive = TRUE)
}


lca_pooled_rml_k1_5_cl <- lapply(1:5, function(k) {
  lca_pooled_rml_enum_cl <- mplusObject(
    TITLE = glue("Class {k} Complex LCA"),
    
    VARIABLE = glue(
      "categorical = lcauth thclim rtl pblus hmdl
      tax2 prcng pkwrn adgn drvpr2 opncn;

      usevar =  lcauth thclim rtl pblus hmdl
      tax2 prcng pkwrn adgn drvpr2 opncn;

      classes = c({k});

      idvariable = id;
      cluster = stfips;
     "
    ),
    
    ANALYSIS =
      "type = complex mixture;
      starts = 500 100;
      stiteration = 20;",
    
    SAVEDATA = glue("file = c{k}_lca_complex.txt;
      save = cprob;
      format = free;"),
    
    OUTPUT = "tech10;",
    
    usevariables = colnames(cannabispol_subset),
    rdata = cannabispol_subset
  )
  
  lca_pooled_rml_enum_cl_fit <- mplusModeler(
    lca_pooled_rml_enum_cl,
    dataout = file.path(output_dir, glue("c{k}_lca_complex.dat")),
    modelout = file.path(output_dir, glue("c{k}_lca_complex.inp")),
    check = TRUE,
    run = TRUE,
    hashfilename = FALSE
  )
})

## Collapsed 
output_dir <- here("results", "revision", "collapsed")
if (!dir.exists(output_dir)) {
  dir.create(output_dir, recursive = TRUE)
}

lca_pooled_rml_k1_5_cl <- lapply(1:5, function(k) {
  lca_pooled_rml_enum_cl <- mplusObject(
    TITLE = glue("Class {k} Collapsed LCA"),
    
    VARIABLE = glue(
      "categorical = lcauth2 thclim rtl pblus hmdl
      tax3 prcng pkwrn adgn2 drvpr2 opncn;

      usevar =  lcauth2 thclim rtl pblus hmdl
      tax3 prcng pkwrn adgn2 drvpr2 opncn;

      classes = c({k});

      idvariable = id;
     "
    ),
    
    ANALYSIS =
      "type = mixture;
      starts = 500 100;
      lrtstarts = 0 0 1000 500;
      stiteration = 20;",
    
    SAVEDATA = glue("file = c{k}_lca_collapsed.txt;
      save = cprob;
      format = free;"),
    
    OUTPUT = "tech10;",
    
    usevariables = colnames(cannabispol_subset),
    rdata = cannabispol_subset
  )
  
  lca_pooled_rml_enum_cl_fit <- mplusModeler(
    lca_pooled_rml_enum_cl,
    dataout = file.path(output_dir, glue("c{k}_lca_collapsed.dat")),
    modelout = file.path(output_dir, glue("c{k}_lca_collapsed.inp")),
    check = TRUE,
    run = TRUE,
    hashfilename = FALSE
  )
})

# Collapsed + driving

output_dir <- here("results", "revision", "collapsed2")
if (!dir.exists(output_dir)) {
  dir.create(output_dir, recursive = TRUE)
}

lca_pooled_rml_k1_5 <- lapply(1:5, function(k) {
  lca_pooled_rml_enum <- mplusObject(
    TITLE = glue("Class {k} Collapsed LCA"),
    
    VARIABLE = glue(
      "categorical = lcauth2 thclim rtl pblus hmdl
      tax3 prcng pkwrn adgn2 drvpr4 opncn;

      usevar =  lcauth2 thclim rtl pblus hmdl
      tax3 prcng pkwrn adgn2 drvpr4 opncn;

      classes = c({k});

      idvariable = id;
     "
    ),
    
    ANALYSIS =
      "type = mixture;
      starts = 500 100;
      lrtstarts = 0 0 1000 500;
      stiteration = 20;",
    
    SAVEDATA = glue("file = c{k}_lca_collapsed2.txt;
      save = cprob;
      format = free;"),
    
    OUTPUT = "tech10;",
    
    usevariables = colnames(cannabispol_subset),
    rdata = cannabispol_subset
  )
  
  lca_pooled_rml_enum_fit <- mplusModeler(
    lca_pooled_rml_enum,
    dataout = file.path(output_dir, glue("c{k}_lca_collapsed2.dat")),
    modelout = file.path(output_dir, glue("c{k}_lca_collapsed2.inp")),
    check = TRUE,
    run = TRUE,
    hashfilename = FALSE
  )
})


####################
output_dir <- here("results", "revision", "taxcollapsed")
if (!dir.exists(output_dir)) {
  dir.create(output_dir, recursive = TRUE)
}

# Run models 1-5 classes with all variables 
lca_pooled_rml_k1_6 <- lapply(1:6, function(k) {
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
    
    
    SAVEDATA = glue("file = c{k}_lca_taxcollapsed.txt;
      save = cprob;
      format = free;"),
    
    OUTPUT = "tech10 tech11 tech14;",
    
    usevariables = colnames(cannabispol_subset),
    rdata = cannabispol_subset
  )
  
  lca_pooled_rml_enum_fit <- mplusModeler(
    lca_pooled_rml_enum,
    dataout = file.path(output_dir, glue("c{k}_lca_taxcollapsed.dat")),
    modelout = file.path(output_dir, glue("c{k}_lca_taxcollapsed.inp")),
    check = TRUE,
    run = TRUE,
    hashfilename = FALSE
  )
})

# Subsetting only for state-years with RCL 

cannabispol <- read.csv(here("data", "3_analytic", "cannabis_lca_analytic_2013_2024_updated.csv"))

names(cannabispol)

col_names <- c("rml", "mml", "rmlsl", "regag", "lcauth", "edib", "hemp",
               "adgn", "adyth", "pkr", "warnr", "pkwrn", "prcng", "hmdl",
               "thclim", "rtl", "pblus", "mmlhc", "rmlhc", "tax", "tax2", 
               "undrg2", "drvpr2", "opncn", "estlm")

all(col_names %in% colnames(cannabispol))

# Recode variables 

# Taxes 
# 0 - Does not apply or no law   
# 1 - Sales based only  
# 2 - Weight based only 
# 3 - Weight + taxes  
# 4 - Potency based taxes 

# collapse 2-4 
cannabispol <- cannabispol |> 
  mutate(tax3 = recode_values(tax2, c(3, 4) ~ 2, default = tax2)) |> 
  mutate(lcauth2 = recode_values(lcauth, c(2) ~ 1, default = lcauth)) |> 
  mutate(adgn2 = recode_values(adgn, c(2) ~ 1, default = adgn)) |> 
  mutate(drvpr4 = replace_values(drvpr2, 2 ~ 1, 3 ~ 2))

cannabispol |> count(tax2, tax3)
cannabispol |> count(lcauth, lcauth2)
cannabispol |> count(adgn, adgn2)
cannabispol |> count(drvpr2, drvpr4)

col_names2 <- c("rml", "mml", "rmlsl", "regag", "lcauth", "edib", "hemp",
                "adgn", "adyth", "pkr", "warnr", "pkwrn", "prcng", "hmdl",
                "thclim", "rtl", "pblus", "mmlhc", "rmlhc", "tax", "tax2", 
                "tax3", "lcauth2", "adgn2", "drvpr4", "undrg2", 
                "drvpr2", "opncn", "estlm")

#Prepare data for Mplus

#All state-years
cannabispol_subset <- cannabispol[, c("id", "styr" ,"stabbr", "stfips", "year", col_names2)]
cannabispol_subset <- cannabispol_subset %>% arrange(styr)

cannabispol_rclsubset <- subset(cannabispol_subset, rml == 1 )

cannabispol_rclsubset[,col_names2] <- lapply(cannabispol_rclsubset[, col_names2], factor) 


output_dir <- here("results", "revision", "rcl_only")
if (!dir.exists(output_dir)) {
  dir.create(output_dir, recursive = TRUE)
}

lca_pooled_rml_k1_5 <- lapply(1:5, function(k) {
  lca_pooled_rml_enum <- mplusObject(
    TITLE = glue("Class {k} Standard LCA"),
    
    VARIABLE = glue(
      "categorical = lcauth thclim rtl pblus hmdl
      tax2 prcng pkwrn adgn drvpr2 opncn;
      
      usevar =  lcauth thclim rtl pblus hmdl
      tax2 prcng pkwrn adgn drvpr2 opncn;
      
      classes = c({k});
      
      idvariable = id;
     " 
    ),
    
    ANALYSIS =
      "type = mixture;
      starts = 500 100;
      lrtstarts = 0 0 1000 500;
      stiteration = 20;",
    
    
    SAVEDATA = glue("file = c{k}_lca_rcl_only.txt;
      save = cprob;
      format = free;"),
    
    OUTPUT = "tech10 tech11 tech14;",
    
    usevariables = colnames(cannabispol_rclsubset),
    rdata = cannabispol_rclsubset
  )
  
  lca_pooled_rml_enum_fit <- mplusModeler(
    lca_pooled_rml_enum,
    dataout = file.path(output_dir, glue("c{k}_lca_rcl_only.dat")),
    modelout = file.path(output_dir, glue("c{k}_lca_rcl_only.inp")),
    check = TRUE,
    run = TRUE,
    hashfilename = FALSE
  )
})

# Subsetting only for state-years with RCL + collapsing taxes 

output_dir <- here("results", "revision", "rcl_only_tax")
if (!dir.exists(output_dir)) {
  dir.create(output_dir, recursive = TRUE)
}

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
    
    
    SAVEDATA = glue("file = c{k}_lca_rcl_only_tax.txt;
      save = cprob;
      format = free;"),
    
    OUTPUT = "tech10 tech11 tech14;",
    
    usevariables = colnames(cannabispol_rclsubset),
    rdata = cannabispol_rclsubset
  )
  
  lca_pooled_rml_enum_fit <- mplusModeler(
    lca_pooled_rml_enum,
    dataout = file.path(output_dir, glue("c{k}_lca_rcl_only_tax.dat")),
    modelout = file.path(output_dir, glue("c{k}_lca_rcl_only_tax.inp")),
    check = TRUE,
    run = TRUE,
    hashfilename = FALSE
  )
})

# RCL_only collapsed
output_dir <- here("results", "revision", "rcl_only_collapsed")
if (!dir.exists(output_dir)) {
  dir.create(output_dir, recursive = TRUE)
}

lca_pooled_rml_k1_5 <- lapply(1:5, function(k) {
  lca_pooled_rml_enum <- mplusObject(
    TITLE = glue("Class {k} Standard LCA"),
    
    VARIABLE = glue(
      "categorical = lcauth2 thclim rtl pblus hmdl
      tax3 prcng pkwrn adgn2 drvpr2 opncn;

      usevar =  lcauth2 thclim rtl pblus hmdl
      tax3 prcng pkwrn adgn2 drvpr2 opncn;
      
      classes = c({k});
      
      idvariable = id;
     " 
    ),
    
    ANALYSIS =
      "type = mixture;
      starts = 500 100;
      lrtstarts = 0 0 1000 500;
      stiteration = 20;",
    
    
    SAVEDATA = glue("file = c{k}_lca_rcl_only_collapsed.txt;
      save = cprob;
      format = free;"),
    
    OUTPUT = "tech10 tech11 tech14;",
    
    usevariables = colnames(cannabispol_rclsubset),
    rdata = cannabispol_rclsubset
  )
  
  lca_pooled_rml_enum_fit <- mplusModeler(
    lca_pooled_rml_enum,
    dataout = file.path(output_dir, glue("c{k}_lca_rcl_only_collapsed.dat")),
    modelout = file.path(output_dir, glue("c{k}_lca_rcl_only_collapsed.inp")),
    check = TRUE,
    run = TRUE,
    hashfilename = FALSE
  )
})
