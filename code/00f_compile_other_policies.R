
# Other policy data
library(dplyr)
library(here)

# Medicaid 

medicaid <- read_csv("Z:/cerdam01labSpace/MAIN DATA FILES/Policy Data/Treatment and Coverage Policy/Longitudinal datasets/Medicaid_Expansion_Longitudinal_Annual_2021.csv")


medicaid$medicaidexpansion <- medicaid$Prop_ExpansionAdopted

medicaid$medicaidexpansion [medicaid$medicaidexpansion <1] <-0
table(medicaid$medicaidexpansion)

#Extend dataset to 2024
medicaid_2021 <- medicaid %>% filter(year == 2021)

# Create duplicates for 2022 and 2023
medicaid_2022 <- medicaid_2021 %>% mutate(year = 2022)
medicaid_2023 <- medicaid_2021 %>% mutate(year = 2023)
medicaid_2024 <- medicaid_2021 %>% mutate(year = 2024)

# Combine the original data with the new rows
medicaid_expansion <- bind_rows(medicaid, medicaid_2022, medicaid_2023, medicaid_2024)



medicaid_filtered <- medicaid_expansion %>% filter(medicaidexpansion == 1)

n_distinct(medicaid_filtered$abbrev)

#https://www.kff.org/status-of-state-medicaid-expansion-decisions/

# Coverage under the Medicaid expansion became effective January 1, 2014 
# in all states that have adopted the Medicaid expansion except for the 
# following: Michigan (4/1/2014), New Hampshire (8/15/2014), 
# Pennsylvania (1/1/2015), Indiana (2/1/2015), Alaska (9/1/2015), 
# Montana (1/1/2016), Louisiana (7/1/2016), Virginia (1/1/2019), 
# Maine (1/10/2019 with coverage retroactive to 7/2/2018), Idaho (1/1/2020), 
# Utah (1/1/2020), Nebraska (10/1/2020), Oklahoma (7/1/2021), 
# Missouri (Processing applications beginning 10/1/2021 with coverage retroactive to 7/1/2021), 
# South Dakota (7/1/2023), and North Carolina (12/1/2023).

#Missouri
#Oklahoma

medicaid_expansion <- medicaid_expansion %>%
  mutate(medicaidexpansion = if_else(abbrev == "OK" & year >= 2022, 1, medicaidexpansion),
         medicaidexpansion = if_else(abbrev == "MO" & year >= 2022, 1, medicaidexpansion),
         ExpansionEffectiveDate = if_else(abbrev == "OK" & year >= 2021, "7/1/2021", ExpansionEffectiveDate),
         ExpansionEffectiveDate = if_else(abbrev == "MO" & year >= 2021, "7/1/2021", ExpansionEffectiveDate))

#North Carolina
#South Dakota

medicaid_expansion <- subset(medicaid_expansion, select =  c("abbrev", "name", 
                                                           "year", "FIPS.Code", 
                                                           "ExpansionEffectiveDate",
                                                           "medicaidexpansion"))


medicaid_expansion <- medicaid_expansion %>%
  arrange(abbrev, year)


names(medicaid_expansion)[names(medicaid_expansion) == "abbrev"] <- "stabbr"
names(medicaid_expansion)[names(medicaid_expansion) == "name"] <- "stname"
names(medicaid_expansion)[names(medicaid_expansion) == "FIPS.Code"] <- "stfips"

head(medicaid_expansion)

table(medicaid_expansion$year)

#Same sex marriage


#Abortion restroctions https://www.guttmacher.org/state-policy/explore/state-policies-abortion-bans

#12 STATES ban abortion as early as 6 weeks, before many people know they are pregnant: GA, ID, IA, KY, LA, MS, ND, OH,
#OK, SC, TN, TX.

#12 states have a total abortion ban.
#Total bans
#Alabama
#Arkansas
#Idaho
#Indiana
#Kentucky
#Lousiana
#Mississippi

#In the first 6 weeks
#South Carolina
#Iowa
#Georgia
#Florida


# Abortion banned 
# https://www.kff.org/womens-health-policy/dashboard/abortion-in-the-u-s-dashboard/

#Alabama June 24,2022
# Alabama	Abortion banned	State abortion ban went into effect June 24, 2022
# Arkansas	Abortion banned	Trigger law went into effect June 24, 2022, after Attorney General certified decision
# Idaho	Abortion banned	State trigger law in effect on August 25, 2022, 30 days after SCOTUS judgement. A judge blocked part of the state's abortion ban on August 24, 2022, ruling that doctors cannot be prosecuted for performing abortions in medical emergencies. 
# Indiana	Abortion banned	The state's abortion ban went into effect on 8/21 after the State Supreme Court certified its 6/30/23 ruling that abortion ban does not violate the state constitution.
# Kentucky	Abortion banned	State trigger law in effect—law had initially gone into effect June 24, 2022 but was temporarily blocked by courts on 6/30/2022. Temporary stay was lifted on 8/1/2022.
# Louisiana	Abortion banned	State trigger law in effect—law had initially gone into effect on 6/24/2022 but was temporarily blocked by courts on 6/27/2022. Temporary stay was lifted on 7/8/2022, and law was temporarily blocked again on 7/12/2022. Trigger ban went into effect once again on 7/29/2022.
# Mississippi	Abortion banned	Trigger law went into effect on July 7, 2022, 10 days after Attorney General certified SCOTUS's decision.
# Oklahoma	Abortion banned	"Trigger law went into effect June 24, 2022.
# South Dakota	Abortion banned	"State trigger law went into effect June 24, 2022.
# Tennessee	Abortion banned	State trigger law in effect as of August 25, 2022, 30 days after SCOTUS judgement.
# Texas	Abortion banned	 State trigger law went into effect on August 25, 2022, 30 days after SCOTUS judgement. The trigger law increases the criminal and civil penalties associated with abortion."
# West Virginia	Abortion banned	"Abortion ban went into effect Sept. 16, 2022. 

policydata <- medicaid_expansion
policydata$abortionban <- 0

states <- c("AL", "AR", "ID", "IN", "KY", "LA", "MS", "OK", "SD", "TN", "TX", "WV") 

policydata <- policydata %>%
  mutate(abortionban= if_else(stabbr %in% states & year >= 2022, 1, abortionban))


table(policydata$abortionban)

# Ballot citizen innitiatives

#https://www.lgbtmap.org/img/maps/citations-direct-citizen-initiative-states.pdf
#https://www.ncsl.org/elections-and-campaigns/initiative-and-referendum-processes

#DC in lgbtmap is listed as ano, but in the ncls is listed as direct, USING ncls

ballotstate <- c("AZ", "AR", "CA", "CO", "DC", "FL", "ID", "IL", "MI", "MO", "MT",
                 "NE", "NV", "ND", "OH", "OK", "OR", "SD", "UT", "WA", "MA")


policydata <- policydata %>%
  mutate(ballot= if_else(stabbr %in% ballotstate, 1, 0))

#state finances
#https://state-local-finance-data.taxpolicycenter.org/pages.cfm
#https://www.census.gov/programs-surveys/gov-finances.html

statefinance <- read_csv(here("data", "1_raw", "statefinances2.csv"), skip = 2)

statefinance <- subset(statefinance, State!="United States")
statefinance <- subset(statefinance, State!="Data may be unavailable for some years")


head(statefinance)

#statefinance <- subset(statefinance, State == "DC")

names(statefinance)[names(statefinance) == "(R01) Total Revenue"] <- "R01.Total.Revenue"
names(statefinance)[names(statefinance) == "(E001) Total Expenditure"] <- "E001.Total.Expenditure"

statefinance$R01.Total.Revenue <- gsub("\\$", "", statefinance$R01.Total.Revenue)
statefinance$E001.Total.Expenditure <- gsub("\\$", "", statefinance$E001.Total.Expenditure)

statefinance$statefin <- as.numeric(statefinance$E001.Total.Expenditure) / as.numeric(statefinance$R01.Total.Revenue)
str(statefinance)
head(statefinance)

names(statefinance)[names(statefinance) == "Year"] <- "year"
names(statefinance)[names(statefinance) == "State"] <- "stname"

statefinance$year <- as.numeric(statefinance$year)


table(statefinance$stname, statefinance$year)

statefinance$stname[statefinance$stname == "DC"] <- "District of Columbia"

statefinance$statefin[statefinance$stname == "District of Columbia"] <-  0


policydata <-  policydata %>% left_join(statefinance, by = c('stname', 'year'))

head(policydata)

table(policydata$year)
n_distinct(policydata$stname)

policydata <- subset(policydata, year >= 2012)

#policydata <- 1


write.csv(policydata, here("data", "2_intermediate", "policydata_2012_2024.csv"))

