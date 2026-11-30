# =============================================================================
# 4-class standard LCA with No RCL fixed as class 3 (Mplus TRAINING option)
# Runs through MplusAutomation and compares the result with the main solution.
# Responds to Reviewer 1, Suggestion 5 (known class for states without RCLs).
# =============================================================================

library(here)
library(MplusAutomation)
library(dplyr)

# ---- Paths -------------------------------------------------------------------
main_dir  <- here("results", "main", "sd")
main_dat  <- file.path(main_dir, "c4_lca_standard.dat")
main_out  <- file.path(main_dir, "c4_lca_standard.out")

kc_dir    <- here("results", "main", "knownclass")
dir.create(kc_dir, showWarnings = FALSE, recursive = TRUE)
kc_dat    <- file.path(kc_dir, "c4_lca_knownclass.dat")
kc_inp    <- file.path(kc_dir, "c4_lca_knownclass.inp")

# ---- 1. Read the data used in the main run ------------------------------------
nms <- c("ID", "styr", "stabbr", "stfips", "year", "rml", "mml", "rmlsl", "regag",
         "lcauth", "edib", "hemp", "adgn", "adyth", "pkr", "warnr", "pkwrn", "prcng",
         "hmdl", "thclim", "rtl", "pblus", "mmlhc", "rmlhc", "tax", "tax2", "undrg2",
         "drvpr2", "drvpr3", "opncn", "opncn2", "estlm")

d <- read.table(main_dat, header = FALSE, col.names = nms, na.strings = ".")

# ---- 2. Training variables: 1 = may belong to the class, 0 = may not ---------
# No RCL state-years (rml == 1) -> class 3 only; RCL state-years -> 1, 2 or 4.
stopifnot(!anyNA(d$rml))                 # training values cannot be missing
print(table(rml = d$rml))                # rml == 1 must be exactly 481
stopifnot(sum(d$rml == 1) == 481)

d <- d |>
  mutate(t3 = as.integer(rml == 1),
         t1 = 1L - t3,
         t2 = 1L - t3,
         t4 = 1L - t3)

# Sanity check against the main run: class 3 there should equal rml == 0
main <- readModels(main_out, what = c("summaries", "savedata", "class_counts"))
main_cls <- main$savedata |> select(ID, C_main = C)
print(table(main_class = main_cls$C_main,
            no_rcl = d$rml[match(main_cls$ID, d$ID)] == 1))

# ---- 3. Write the data file with MplusAutomation ------------------------------
keep <- c("ID", "lcauth", "thclim", "rtl", "pblus", "hmdl", "tax2", "prcng",
          "pkwrn", "adgn", "drvpr2", "opncn", "t1", "t2", "t3", "t4")
prepareMplusData(d[, keep], filename = kc_dat, overwrite = TRUE)

# ---- 4. Write the input file --------------------------------------------------
names_line <- strwrap(paste(keep, collapse = " "), width = 75,
                      initial = "  NAMES = ", prefix = "    ")
names_line[length(names_line)] <- paste0(names_line[length(names_line)], ";")

inp <- c(
  "TITLE:",
  "  Class 4 Standard LCA, No RCL fixed as class 3 (training data)",
  "DATA:",
  "  FILE = \"c4_lca_knownclass.dat\";",
  "VARIABLE:",
  names_line,
  "  MISSING = .;",
  "  CATEGORICAL = lcauth thclim rtl pblus hmdl tax2 prcng",
  "    pkwrn adgn drvpr2 opncn;",
  "  USEVARIABLES = lcauth thclim rtl pblus hmdl tax2 prcng",
  "    pkwrn adgn drvpr2 opncn t1 t2 t3 t4;",
  "  CLASSES = c(4);",
  "  TRAINING = t1 t2 t3 t4;",
  "  IDVARIABLE = ID;",
  "ANALYSIS:",
  "  TYPE = MIXTURE;",
  "  STARTS = 500 100;",
  "  STITERATIONS = 20;",
  "OUTPUT:",
  "  TECH10;",
  "SAVEDATA:",
  "  FILE = c4_lca_knownclass.txt;",
  "  SAVE = CPROB;",
  "  FORMAT = FREE;"
)
writeLines(inp, kc_inp)

# ---- 5. Run Mplus and read the output -----------------------------------------
runModels(kc_dir, filefilter = "c4_lca_knownclass",
          replaceOutfile = "always", showOutput = TRUE)

kc <- readModels(file.path(kc_dir, "c4_lca_knownclass.out"),
                 what = c("summaries", "savedata", "class_counts", "warn_err"))
kc$warnings
kc$errors

# ---- 6. Compare with the main solution ----------------------------------------
# Fit: LL and parameters should match the main run (LL = -1182.280)
bind_rows(main = main$summaries, knownclass = kc$summaries, .id = "model") |>
  select(model, Parameters, LL, BIC, aBIC, Entropy)

# Class sizes: class 3 should be 481
kc$class_counts$mostLikely

# Agreement: classes 1, 2 and 4 may come out in a different order.
# Relabel each known-class class to the main class it overlaps most.
cmp <- kc$savedata |>
  select(ID, C_kc = C) |>
  inner_join(main_cls, by = "ID")

xt <- table(kc = cmp$C_kc, main = cmp$C_main)
print(xt)
relabel <- setNames(as.integer(colnames(xt)[apply(xt, 1, which.max)]), rownames(xt))
cmp$C_kc_matched <- relabel[as.character(cmp$C_kc)]

agree <- mean(cmp$C_kc_matched == cmp$C_main)
kappa <- psych::cohen.kappa(cbind(cmp$C_kc_matched, cmp$C_main))$kappa
cat(sprintf("Agreement = %.1f%%, kappa = %.2f, misclassified = %d\n",
            100 * agree, kappa, sum(cmp$C_kc_matched != cmp$C_main)))
