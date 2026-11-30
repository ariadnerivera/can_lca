library(tidycensus)
library(tidyverse)
library(purrr)
library(here)
library(tigris)
library(sf)
library(readxl)

#check if a variable is available
vv <- load_variables(2012, "acs5")
v2 <- vv |> filter(grepl(pattern = "Health Insurance Coverage by age", concept, ignore.case = TRUE) &
                     grepl(pattern = "no health insurance coverage", label, ignore.case = TRUE) ) 


medage <- vv |> filter(grepl(pattern = "Median Age", concept, ignore.case = TRUE) )

table(v2$name)


medianage <- get_acs(
  geography = "state",
  variables = "B01002_001",
  year = 2022,
  survey = "acs5"
)


years <-  2012:2023

acs_vars <- c(
  totpop = "B01001_001", males = "B01001_002", females = "B01001_026", 
  nhwhite = "B03002_003", nhblack = "B03002_004", hispanic = "B03002_012", 
  males_18_19 = "B01001_007", males_20 = "B01001_008", males_21 = "B01001_009", 
  males_22_24 = "B01001_010", males_25_29 = "B01001_011", males_30_34 = "B01001_012", 
  males_35_39 = "B01001_013", males_40_44 = "B01001_014", males_45_49 = "B01001_015", 
  males_50_54 = "B01001_016", males_55_59 = "B01001_017", males_60_61 = "B01001_018", 
  males_62_64 = "B01001_019", males_65_66 = "B01001_020", males_67_69 = "B01001_021", 
  males_70_74 = "B01001_022", males_75_79 = "B01001_023", males_80_84 = "B01001_024", 
  males_85_over = "B01001_025", females_18_19 = "B01001_031", females_20 = "B01001_032", 
  females_21 = "B01001_033", females_22_24 = "B01001_034", females_25_29 = "B01001_035", 
  females_30_34 = "B01001_036", females_35_39 = "B01001_037", females_40_44 = "B01001_038", 
  females_45_49 = "B01001_039", females_50_54 = "B01001_040", females_55_59 = "B01001_041", 
  females_60_61 = "B01001_042", females_62_64 = "B01001_043", females_65_66 = "B01001_044", 
  females_67_69 = "B01001_045", females_70_74 = "B01001_046", females_75_79 = "B01001_047",
  females_80_84 = "B01001_048", females_85_over = "B01001_049", medage = "B01002_001",
  gini = "B19083_001", medhhinc = "B19013_001", total_diploma = "B15003_017", 
  total_GED = "B15003_018", total_some_college_under1 = "B15003_019", 
  total_college_no_degree = "B15003_020", total_associates_degree = "B15003_021", 
  total_bachelors_degree = "B15003_022", total_masters_degree = "B15003_023", 
  total_prof_degree = "B15003_024", total_doc_degree = "B15003_025", 
  denom_education = "B15003_001"#, 
  #no_healthins_pop0_18 = "B27010_017", no_healthins_pop19_34 = "B27010_033", 
  #no_healthins_pop35_64 = "B27010_050", no_healthins_pop65plus = "B27010_066"
)


acs_all_years <- map_dfr(years, function(yr) {
  df <- get_acs(
    geography = "state",
    variables = acs_vars,
    survey = "acs5",
    year = yr
  )
  df$year <- yr
  return(df)
})


acs_all_years_wide <- acs_all_years %>%
  select("GEOID", "NAME", "year", "variable", "estimate") %>%
  pivot_wider(names_from = variable, values_from = estimate)

#Create percentage variables 

acs_all_years_wide <- acs_all_years_wide %>%
  mutate(
    pct_male = (males/totpop)*100,
    pct_female = (females/totpop)*100,
    pct_pop_18_34 = ((males_18_19 + males_20 + males_21 + males_22_24 + 
                        males_25_29 + males_30_34 + females_18_19 + 
                        females_20 + females_21 + females_22_24 +
                        females_25_29 + females_30_34)/totpop) * 100,
    pct_pop_35_64 = ((males_35_39 + males_40_44 + males_45_49 + males_50_54 +
                        males_55_59 + males_60_61 + males_62_64 + 
                        females_35_39 + females_40_44 + females_45_49 + 
                        females_50_54 + females_55_59 + females_60_61 + 
                        females_62_64)/totpop) * 100,
    pct_pop_65plus = ((males_65_66 + males_67_69 + males_70_74 + males_75_79 +
                          males_80_84 + males_85_over + females_65_66 + 
                         females_67_69 + females_70_74 + females_75_79 +
                         females_80_84 + females_85_over)/totpop) * 100,
    pct_NH_white = (nhwhite/totpop)*100,
    pct_NH_Black = (nhblack/totpop)*100,
    pct_Hispanic = (hispanic/totpop)*100,
    pct_HSplus = ((total_diploma + total_GED + total_some_college_under1 + 
                    total_college_no_degree + total_associates_degree + 
                    total_bachelors_degree + total_masters_degree + 
                    total_prof_degree)/denom_education)*100
    )
  
acs_all_years_wide <- subset(acs_all_years_wide, NAME!="Puerto Rico")

######## Get area variables 
options(tigris_use_cache = TRUE)

st <- states(year = 2023, cb = TRUE) %>%
  st_drop_geometry() %>% 
  select(GEOID, NAME, ALAND)


acs_all_years_wide2 <- acs_all_years_wide  %>%
  inner_join(st, by = c("GEOID", "NAME")) %>%
  mutate(
    area_km2 = ALAND / 1e6,
    area_mi2 = ALAND / 2.59e6,
    density_km2 = totpop / area_km2,
    density_mi2 = totpop / area_mi2)


write.csv(acs_all_years_wide2, here("data", "2_intermediate", "acs_2012_2023.csv"))


#unemployment rate data: http://data.bls.gov/dataViewer/view/262a1b730e3144a188f70d6868085e3d 

unemp <- read_csv(here("data", "1_raw", "laus_unemp_state.csv"))

unemp$statefips=substr(unemp$`Series ID`,6,7)

names(unemp)

table(unemp$Year)
unemp <- unemp %>% 
  group_by(statefips, Year) %>% 
  summarise(unemprate= mean(Value))

unemp <- subset(unemp, statefips!="72")

write.csv(unemp, here("data", "2_intermediate", "unemp_2012_2025.csv"))


#Pct Urban population 

urbanpop_2010_2020 <- read_excel(here("data", "1_raw", "urbanpop", "State_Urban_Rural_Pop_2020_2010.xlsx"))
names(urbanpop_2010_2020)

# Rename covariates using rename()
urbanpop_2010_2020 <- urbanpop_2010_2020 %>%
  rename(stfips = STATEFP,
         stname = `STATE NAME`, 
         stabbr =`STATE ABBREV`,
         pct_urbanpop_2020 = `2020 PCT URBAN POP`,
         pct_urbanpop_2010 = `2010 PCT URBAN POP` 
         )

urbanpop_2010_2020 <- subset(urbanpop_2010_2020, select = c("stfips", "stabbr", "stname", 
                                      "pct_urbanpop_2020", "pct_urbanpop_2010"))

urbanpop_2010_2020 <- subset(urbanpop_2010_2020, stfips <59)


write.csv(urbanpop_2010_2020, here("data", "2_intermediate", "urban_pop_2010_2020.csv"))
