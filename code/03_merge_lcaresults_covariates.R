# This code creates an analytic file with all state characteristics from 2020 to 2024. 
# Final cleanup and merging of files
# State characteristics are from 2019-2023, cannabis policies from 2020 to 2024.

library(tidyverse)
library(here)
library(haven)
library(lmtp)
library(MplusAutomation)
library(readxl)

# 1. NSDUH Data
# 2. Cannabis regulatory dataset
# 3. Any neighboring state has RCL, and proportion of neighbors with RCL
# 4. Election returns data 2012, 2016, 2020
# 5. ACS 5-year estimates 2012-2023
# 6. Unemployment 2012-2025
# 7. Other policies dataset data 2012-2023
#    7a. RDF data
# 8. Beer tax data
# 9. Add other covariates 
#    9a. Density of social organizations
#    9b. Pct urban population
#    9c. Cannabis outlets
#    9d. Cannabis sales per capita
# 10. Add tobacco tax data

# 1. NSDUH 2010-2011 to 2018-2019

nsduh10_18 <- read.csv(here("data", "2_intermediate", "nsduh_10_18.csv"), row.names = 1)
head(nsduh10_18)
table(nsduh10_18$year)

table(nsduh10_18$stname, nsduh10_18$year)

# NSDUH 2021-2022 to 2022-2023
nsduh21_22 <- read.csv(here("data", "2_intermediate", "nsduh_21_22.csv" ), row.names = 1)
head(nsduh21_22)

table(nsduh21_22$pyearnm)

table(nsduh21_22$stname, nsduh21_22$year)

# 2. Cannabis dataset 2013-2024

cannabisdata <- read.csv(here("data", "3_analytic", "cannabis_lca_analytic_2013_2024_updated.csv"))
names(cannabisdata)

table(cannabisdata$year)

table(cannabisdata$stfips, cannabisdata$year)

cannabisdata_2020_2024 <- subset(cannabisdata, year>2019)


# 3. Any neighboring state has RCL, and proportion of neighbors with RCL
neighbor_rml <- read.csv(here("data", "2_intermediate", "any_pct_neighbor_rml_2013_2024.csv"))
head(neighbor_rml)

neighbor_rml <- subset(neighbor_rml, select = -X)

names(neighbor_rml)[names(neighbor_rml) == "focal_state"] <- "stabbr"
names(neighbor_rml)

table(neighbor_rml$year)

neighbor_rml$pct_neighbors_with_rml <- neighbor_rml$pct_neighbors_with_rml*100

# 4. Election returns data 2012, 2016, 2020
elections <- read.csv(here("data", "2_intermediate", "elections_2012_2020.csv"), row.names = 1)
elections$state <- tools::toTitleCase(tolower(elections$state))
names(elections)[names(elections) == "state_fips"] <- "stfips"
names(elections)[names(elections) == "state"] <- "stname"
head(elections)

elections <- subset(elections, select = c("stfips", "stname", "year", "pct_republican", "pct_democrat"))

table(elections$year)

# 5. ACS 5-year estimates 2012-2023
acs <- read.csv(here("data", "2_intermediate", "acs_2012_2023.csv" ), row.names = 1)

names(acs)[names(acs) == "GEOID"] <- "stfips"
names(acs)[names(acs) == "NAME"] <- "stname"
head(acs)

table(acs$year)

table(acs$stfips, acs$year)

# 6. Unemployment 2012-2025

unemp <- read.csv(here("data", "2_intermediate", "unemp_2012_2023.csv"), row.names = 1)
names(unemp)[names(unemp) == "statefips"] <- "stfips"
names(unemp)[names(unemp) == "Year"] <- "year"
head(unemp)

unemp <- subset(unemp, year<2024)

table(unemp$year)

# 7. Other policies dataset data 2012-2023

otherpolicies <- read.csv(here("data", "2_intermediate", "policydata_2012_2024_can_legalization.csv"), row.names = 1)

otherpolicies2 <- subset(otherpolicies, select = c("stabbr", "stname", 
                                                           "year", "stfips",
                                                           "ExpansionEffectiveDate",
                                                           "medicaidexpansion",
                                                           "abortionban", 
                                                           "ballot", "statefin"))

otherpolicies2 <- subset(otherpolicies2, year<2024)

# 7b. Add RDF data
rainyday_df <- read.csv(here("data", "2_intermediate", "fiscalhealth_rdf_2012_2024.csv"), row.names = 1)

head(rainyday_df)

# Merge rainy day funds with other policies data
otherpolicies_fiscalhealth <- otherpolicies2  |>
  left_join(rainyday_df, by = c("stname", "year"))


# 8. Beer tax 

beertax <- read.csv(here("data", "2_intermediate", "BeerTax2012_2024_can_legalization.csv"))
beertax <- subset(beertax, select = c("Jurisdiction", "Postal.Code", 
                                      "FIPS.Code", "Policies.as.of",
                                      "Specific.Excise.Tax.Per.Gallon.for.5..Alcohol"))

beertax <- beertax |>
  rename(
    stfips = FIPS.Code,
    stname = Jurisdiction,
    stabbr = Postal.Code,
    #  year = Policies.as.of,
    beertax = Specific.Excise.Tax.Per.Gallon.for.5..Alcohol
  )

beertax <- beertax |>
  mutate(year = as.integer(sub(".*/", "", Policies.as.of)))

beertax <- beertax %>% 
  mutate(beertax = str_remove_all(beertax, "[$,]") %>% as.numeric())

head(beertax)

str(beertax)

beertax <- beertax |> select(-Policies.as.of)

table(beertax$year)

beertax <- beertax |>
  filter(stname != "United States")

table(beertax$year)

table(beertax$stfips, beertax$year)

beertax$beertax[beertax$stabbr=="UT" & beertax$year==2019] <- 0.41

beertax2 <- subset(beertax, year<2024)

# 9. Add other covariates 
#    9a. Density of social organizations

socialorgs <- read.csv(here("data", "2_intermediate", "socialorganizations.csv"))

head(socialorgs)

socialorgs <- socialorgs |>
  rename(
    stfips = state,
    stname = NAME,
    #  year = Policies.as.of,
    socialorg = ESTAB
  )

head(socialorgs)

socialorgs <- subset(socialorgs, select = c("stfips", "stname", "year", "socialorg"))

#    9b. Pct urban population
urbanpop_2010_2020 <- read.csv(here("data", "2_intermediate", "urban_pop_2010_2020.csv"))

urbanpop_2010_2020 <- subset(urbanpop_2010_2020, select = -X)

#    9c. Cannabis outlets

weedmaps <- read.csv(here("data", "2_intermediate", "dispensaries_2017_2024.csv"))

head(weedmaps)


weedmaps <- weedmaps |>
  rename(
    stname = state,
    dsprys = ndisp
  )

weedmaps <- subset(weedmaps, select = c("stname", "year", "dsprys"))

table(weedmaps$stname, weedmaps$year)

#Check missing state-year

missingdsp <- weedmaps %>%
  filter(is.na(dsprys)) %>%
  count(stname, year) %>%
  tidyr::pivot_wider(names_from = year,
                     values_from = n,
                     values_fill = 0)

table(weedmaps$stname[is.na(weedmaps$dsprys)], weedmaps$year[is.na(weedmaps$dsprys)])

sum(is.na(weedmaps$dsprys))


weedmaps_wide <- weedmaps %>%
  pivot_wider(
    names_from = year,       # variable to spread into column names
    values_from = dsprys      # variable containing cell values
  )


weedmaps_long <- weedmaps_wide %>%
  pivot_longer(
    cols = starts_with("20"),   # columns to make long
    names_to = "year", 
    values_to = "dsprys"             # new column for the values
  )


table(weedmaps_long$stname[is.na(weedmaps_long$dsprys)], weedmaps_long$year[is.na(weedmaps_long$dsprys)])

weedmaps_long2 <- weedmaps_long  |> 
  arrange(stname, year)  |> 
  group_by(stname) |> 
  mutate(
    var_filled = ifelse(is.na(dsprys) & !is.na(lag(dsprys)), lag(dsprys), dsprys)
  ) |> 
  ungroup()


weedmaps_long2 <- weedmaps_long  |> 
  arrange(stname, year) |> 
  group_by(stname) |> 
  mutate(started = cumsum(!is.na(dsprys)) > 0,          # TRUE once we’ve seen the first non-NA
         var1    = ifelse(started, dsprys, NA_real_)) |> 
  fill(dsprys, .direction = "down") |> 
  select(stname, year, dsprys)  |> 
  ungroup()

#    9d. Cannabis sales per capita

cansales <- read_excel(here("data", "1_raw", "cannabis sales", "cannabissales.xlsx"))

cansales <- cansales |>
  rename(
    stname = State,
    year = Year,
    cansls = Total
  )

head(cansales)


cansales <- subset(cansales, year<2024)
cansales <- subset(cansales, select = c(stname, year, cansls))

# Tobacco taxes
tobacco_2019_2023 <- read.csv(here("data", "2_intermediate", "state_cigarette_tax_long.csv"))

tobacco_2019_2023 <- tobacco_2019_2023 |> 
  rename(
    stname = state,
    stabbr = state_abb 
  )

tobacco_2019_2023 <- subset(tobacco_2019_2023,  select = c(stname, year, stabbr, tax_cents, tax_dollars ))


# Merge all data for year 2019-2023 
acs_2019_2023 <- subset(acs, year>= 2019 & year <2024)
beertax_2019_2023 <- subset(beertax2, year>= 2019 & year <2024)
neighbor_rml_2019_2023 <- subset(neighbor_rml, year>= 2019 & year <2024)
unemp_2019_2023 <- subset(unemp, year>= 2019 & year <2024)
otherpolicies_fiscalhealth_2019_2023 <- subset(otherpolicies_fiscalhealth, year>= 2019 & year <2024)
elections_2016_2020 <- subset(elections, year>=2016)
cansales_2019_2023 <- subset(cansales, year>=2019)
weedmaps_2019_2023 <- subset(weedmaps_long2, year>2018 & year<2024)
socialorgs_2019_2023 <- subset(socialorgs, year>2018 & year<2024)
# Make 2016 data the value for 2019
elections_2016_2020$year[elections_2016_2020$year == 2016] <- 2019

  
str(weedmaps_2019_2023)

weedmaps_2019_2023$year <- as.numeric(weedmaps_2019_2023$year)

covs <-  beertax_2019_2023 |> 
  left_join(acs_2019_2023, by = c("stfips", "stname", "year")) |> 
  left_join(neighbor_rml_2019_2023, by = c('stabbr', "year"))|> 
  left_join(unemp_2019_2023, by = c('stfips', 'year')) |>
  left_join(otherpolicies_fiscalhealth_2019_2023, by = c('stabbr', 'stname', 'stfips', 'year')) |>
  left_join(elections_2016_2020, by = c('stname', 'stfips', 'year'))|> 
  left_join(cansales_2019_2023, by = c("stname", "year")) |> 
  left_join(weedmaps_2019_2023, by = c("stname", "year" )) |> 
  left_join(socialorgs_2019_2023, by = c("stfips", "stname", "year")) |> 
  left_join(urbanpop_2010_2020, by = c("stfips", "stabbr", "stname")) |> 
  left_join(tobacco_2019_2023, by = c("stname", "year", "stabbr"))

sum(is.na(covs$pct_democrat))

sum(is.na(covs$statefin))  

covs <- covs %>%
  arrange(stname, year) %>%
  group_by(stname) %>%
  fill(c("pct_republican", "pct_democrat", "statefin"), .direction = "down") %>%
  ungroup()

sum(is.na(covs$dsprys))

covs <- covs %>%
  select(stname, stabbr, stfips,  year, everything())


#Missing values in cannabis sales data 
covs <- covs |>
  arrange(stname, year) |>
  group_by(stname) |>
  fill(cansls, .direction = "down") |>
  ungroup()

covs$cansls[is.na(covs$cansls)] <- 0
sum(is.na(covs$cansls))

## Replace dispensaries with 0
covs$dsprys[is.na(covs$dsprys)] <- 0
sum(is.na(covs$dsprys))

######### NSDUH 2010-2018
nsduh10_18_subset <- nsduh10_18 %>%
  select("stname", "year", "pyearnm", contains("prev"))

# Add a suffix to differentiate nsduh segments
#vars <-  grep("_prev", names(nsduh10_18_subset), value = TRUE)
#nsduh10_18_subset <- nsduh10_18_subset %>%
#  rename_with(~ paste0(.x, "_1"), all_of(vars))

######### NSDUH 2010-2018
nsduh21_22_subset <- nsduh21_22 %>%
  select("stname", "year", "pyearnm", contains("prev"))

#If I want to append and differentiate the datasets
#vars <-  grep("_prev", names(nsduh21_22_subset), value = TRUE)
#nsduh21_22_subset <- nsduh21_22_subset %>%
#  rename_with(~ paste0(.x, "_2"), all_of(vars))

nsduh_combined <- bind_rows(nsduh10_18_subset, nsduh21_22_subset)

table(nsduh_combined$year)

nsduh_combined$year <- nsduh_combined$year + 2

table(nsduh_combined$year)

nsduh_2019_2023 <- subset(nsduh_combined, year>2018 & year<2024)

table(nsduh_2019_2023$year, nsduh_2019_2023$pyearnm)


df <- covs %>% 
  left_join(nsduh_2019_2023 , by = c('stname', 'year'))


vars <- c("MRJMON_12_plus_prev", "MRJMON_12_17_prev", "MRJMON_18_25_prev",
          "MRJMON_26_plus_prev", "MRJMON_18_plus_prev", "MRJYR_12_plus_prev",
          "MRJYR_12_17_prev", "MRJYR_18_25_prev", "MRJYR_26_plus_prev",
          "MRJYR_18_plus_prev", "pyearnm")

df <- df %>%
  arrange(stname, year) %>%
  group_by(stname) %>%
  fill(all_of(vars), .direction = "down")

names(df)



## Create smoking laws variables 

df <- df %>%
  mutate(
    smokelaws = 0,
    smokelaws = case_when(
      year > 2007 & stname == "Arizona" ~ 1,
      year > 1998 & stname == "California" ~ 1,
      year > 2006 & stname == "Colorado" ~ 1,
      year > 2003 & stname == "Connecticut" ~ 1,
      year > 2002 & stname == "Delaware" ~ 1,
      year > 2006 & stname == "District of Columbia" ~ 1,
      year > 2003 & stname == "Florida" ~ 1,
      year > 2006 & stname == "Hawaii" ~ 1,
      year > 2004 & stname == "Idaho" ~ 1,
      year > 2008 & stname == "Illinois" ~ 1,
      year > 2012 & stname == "Indiana" ~ 1,
      year > 2008 & stname == "Iowa" ~ 1,
      year > 2010 & stname == "Kansas" ~ 1,
      year > 2007 & stname == "Louisiana" ~ 1,
      year > 2004 & stname == "Maine" ~ 1,
      year > 2008 & stname == "Maryland" ~ 1,
      year > 2004 & stname == "Massachusetts" ~ 1,
      year > 2010 & stname == "Michigan" ~ 1,
      year > 2007 & stname == "Minnesota" ~ 1,
      year > 2005 & stname == "Montana" ~ 1,
      year > 2009 & stname == "Nebraska" ~ 1,
      year > 2006 & stname == "Nevada" ~ 1,
      year > 2007 & stname == "New Hampshire" ~ 1,
      year > 2006 & stname == "New Jersey" ~ 1,
      year > 2007 & stname == "New Mexico" ~ 1,
      year > 2003 & stname == "New York" ~ 1,
      year > 2010 & stname == "North Carolina" ~ 1,
      year > 2005 & stname == "North Dakota" ~ 1,
      year > 2006 & stname == "Ohio" ~ 1,
      year > 2009 & stname == "Oregon" ~ 1,
      year > 2008 & stname == "Pennsylvania" ~ 1,
      year > 2005 & stname == "Rhode Island" ~ 1,
      year > 2002 & stname == "South Dakota" ~ 1,
      year > 1995 & stname == "Utah" ~ 1,
      year > 2005 & stname == "Vermont" ~ 1,
      year > 2005 & stname == "Washington" ~ 1,
      year > 2010 & stname == "Wisconsin" ~ 1,
      TRUE ~ smokelaws
    ),
    smokelaws_w = 0,
    smokelaws_w = case_when(
      year > 2007 & stname == "Arizona" ~ 1,
      year > 2016 & stname == "California" ~ 1,
      year > 2019 & stname == "Colorado" ~ 1,
      year > 2021 & stname == "Connecticut" ~ 1,
      year > 2002 & stname == "Delaware" ~ 1,
      year > 2006 & stname == "District of Columbia" ~ 1,
      year > 2003 & stname == "Florida" ~ 1,
      year > 2006 & stname == "Hawaii" ~ 1,
      year > 2008 & stname == "Illinois" ~ 1,
      year > 2012 & stname == "Indiana" ~ 1,
      year > 2008 & stname == "Iowa" ~ 1,
      year > 2010 & stname == "Kansas" ~ 1,
      year > 2007 & stname == "Louisiana" ~ 1,
      year > 2009 & stname == "Maine" ~ 1,
      year > 2008 & stname == "Maryland" ~ 1,
      year > 2012 & stname == "Massachusetts" ~ 1,
      year > 2010 & stname == "Michigan" ~ 1,
      year > 2007 & stname == "Minnesota" ~ 1,
      year > 2005 & stname == "Montana" ~ 1,
      year > 2009 & stname == "Nebraska" ~ 1,
      year > 2006 & stname == "Nevada" ~ 1,
      year > 2006 & stname == "New Jersey" ~ 1,
      year > 2019 & stname == "New Mexico" ~ 1,
      year > 2003 & stname == "New York" ~ 1,
      year > 2005 & stname == "North Dakota" ~ 1,
      year > 2006 & stname == "Ohio" ~ 1,
      year > 2009 & stname == "Oregon" ~ 1,
      year > 2008 & stname == "Pennsylvania" ~ 1,
      year > 2005 & stname == "Rhode Island" ~ 1,
      year > 2002 & stname == "South Dakota" ~ 1,
      year > 2006 & stname == "Utah" ~ 1,
      year > 2009 & stname == "Vermont" ~ 1,
      year > 2005 & stname == "Washington" ~ 1,
      year > 2010 & stname == "Wisconsin" ~ 1,
      TRUE ~ smokelaws_w
    )
  )

#Lag years

df$yearoriginal <- df$year
df$year <-  df$year + 1

table(df$year)

######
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

#standard results 
lca4_sd <-  readModels(here("results", "main", "sd"), quiet = TRUE)


lca4results <-  state |> inner_join(lca4_sd$c4_lca_standard.out$savedata, by = 'ID')

lca4results <- subset(lca4results, select = c("styr", "stname", "stabbr", "stfips", "year", "CPROB1", "CPROB2", "CPROB3", "CPROB4", "C"))

head(lca4results)

#Recoded
lca4results$lawtype_sd[lca4results$C == 3] <- 1 #States without RML
lca4results$lawtype_sd[lca4results$C == 1] <- 2 #Early legalization
lca4results$lawtype_sd[lca4results$C == 2] <- 3 #More regulated than 1
lca4results$lawtype_sd[lca4results$C == 4] <- 4 #More regulated than 2

table(lca4results$C, lca4results$lawtype_sd)

# These columns have missing data
sum(is.na(df$cansls))
sum(is.na(df$dsprys))
sum(is.na(df$beertax))

df$cansls_pc <- (df$cansls/df$totpop)
df$dsprys_pc <- (df$dsprys/df$totpop)*10000
df$socialorg_pc <- (df$socialorg/df$totpop)*10000
df$medhhincp1K <- (df$medhhinc)/1000
df$beertaxp100 <- (df$beertax)*100

# These columns have missing data
sum(is.na(df$cansls_pc))
sum(is.na(df$dsprys_pc))
sum(is.na(df$beertax))
sum(is.na(df$medhhincp1K))

## 

canabis_sales_check <- subset(df, select = c("stabbr", "year", "cansls"))

canabis_sales_check_wide <- canabis_sales_check |>
  pivot_wider(
    names_from = year,
    # variable to spread into column names
    values_from = cansls      # variable containing cell values
  )

dsprys_check <- subset(df, select = c("stabbr", "year", "dsprys"))

dsprys_check_wide <- dsprys_check |>
  pivot_wider(
    names_from = year,
    # variable to spread into column names
    values_from = dsprys      # variable containing cell values
  )

beertax_check <- subset(df, select = c("stabbr", "year", "beertax"))

beertax_check_wide <- beertax_check |>
  pivot_wider(
    names_from = year,
    # variable to spread into column names
    values_from = beertax      # variable containing cell values
  )

df_analytic <- df %>%
  left_join(cannabisdata, by = c("stname", "stabbr", "stfips", "year")) %>%
  left_join(lca4results, by = c("styr", "stname", "stabbr", "stfips", "year"))

#lca is in the year, all outcomes are lagged 1 year

table(df_analytic$year, df_analytic$pyearnm)

write.csv(df_analytic, here("data", "3_analytic", "analytic_allvars_2020_2024.csv"))

write_dta(df_analytic, here("data", "3_analytic", "analytic_allvars_2020_2024.dta"))

table(df_analytic$year)
