library(haven)
library(tidyverse)
library(here)


# Cleans NSDUH data from 2011-2019 and 2021-2022, 2022-2023
# Cleans BRFSS 2016 - 2023


nsduh99_19 <- read_sas("data/1_raw/NSDUH 1999_2019 SAE/NSDUH_99_19_state_saes_final.sas7bdat")

# Relevant variables included by state

# GRSKMRJ: perceptions of great risk from smoking marijuana once a month 
# (available starting in 2015-2016); 
# INCIDENCE: average annual rate of first use of marijuana (available for all years); 
# INCIDENCE was created using the following variables from the analytic file: 
# MRJFLAG (lifetime marijuana use); INTDATE (interview date); IRMJYFU, IRMJMFU, 
# and IRMJDFU (year, month, and date of first marijuana use, respectively); 
# and MJUSENV (never used marijuana).

# MRJMON: marijuana use in the past month (available for all years);
#	MRJYR: marijuana use in the past year (available for 2002-2003 and beyond, 
# but small area estimates were not produced for this outcome in prior years);

#	RISKMJ: perceptions of great risk from smoking marijuana once a month (available for 1999-2000 through 2013-2014); 
#	GRSKMRJ: perceptions of great risk from smoking marijuana once a month (available starting in 2015-2016); 

#	UDPYILAL: substance use disorder in the past year (available starting in 2015 2016);
#	UDPYILL: illicit drug use disorder in the past year (available starting in 2015-2016); and


#	0: persons aged 12 or older,
#	1: persons aged 12 to 17,
#	2: persons aged 18 to 25,
#	3: persons aged 26 or older,
#	4: persons aged 18 or older, and


years <- c("2010-2011 (updated)", "2011-2012", "2012-2013", "2013-2014", 
           "2014-2015", "2015-2016", "2016-2017", "2017-2018", "2018-2019")

nsduh10_19 <- nsduh99_19[nsduh99_19$pyearnm %in% years, ]

outcomes <- c("GRSKMRJ", "INCIDENCE", "MRJMON", "MRJYR", "RISKMJ", "UDPYILAL", "UDPYILL")
df <- nsduh10_19[nsduh10_19$outcome   %in% outcomes, ]

df <- subset(df, area==2)

table(df$area)


#est_total has to be multiplied by 1,000 because is in thousands. 
df$prev <- ((df$est_total*1000)/df$pop)*100


df$var <- paste(df$outcome,"_",df$agegrp)


df$year <- ifelse(df$pyearnm == "2010-2011 (updated)", 2010,
                   ifelse(df$pyearnm == "2011-2012", 2011,
                          ifelse(df$pyearnm == "2012-2013", 2012,
                                 ifelse(df$pyearnm == "2013-2014", 2013,
                                        ifelse(df$pyearnm == "2014-2015", 2014,
                                               ifelse(df$pyearnm == "2015-2016", 2015,
                                                      ifelse(df$pyearnm == "2016-2017", 2016,
                                                             ifelse(df$pyearnm == "2017-2018", 2017, 2018))))))))

table(df$pyearnm, df$year)

df$agegrp2 <- ifelse(df$agegrp == 0, "12_plus",
                  ifelse(df$agegrp == 1 , "12_17",
                         ifelse(df$agegrp == 2, "18_25",
                                ifelse(df$agegrp == 3, "26_plus", "18_plus"))))

table(df$agegrp, df$agegrp2)


df2 <- subset(df,
              select = c("outcome", "stname", "year", "pyearnm",  "agegrp2", "est_total", "pop", "prev"))


df_wide <- pivot_wider(df2,
                       names_from = c(outcome, agegrp2),
                       #names_sep = "_",
                       values_from = c(est_total, pop, prev), 
                       names_glue = "{outcome}_{agegrp2}_{.value}")
names(df_wide)


#check
#df_wide$MRJMON_12_plus_prev_2 <- (df_wide$MRJMON_12_plus_est_total/df_wide$MRJMON_12_plus_pop)
#mean(df_wide$MRJMON_12_plus_prev_2[df_wide$year == 2018])*100000

mean(df_wide$MRJMON_12_plus_prev[df_wide$year == 2018])
sd(df_wide$MRJMON_12_plus_prev[df_wide$year == 2018])

mean(df_wide$MRJMON_18_plus_prev[df_wide$year == 2018])
sd(df_wide$MRJMON_18_plus_prev[df_wide$year == 2018])

mean(df_wide$MRJMON_12_17_prev[df_wide$year == 2018])
sd(df_wide$MRJMON_12_17_prev[df_wide$year == 2018])



write.csv(df_wide, "data/2_intermediate/nsduh_10_18.csv")


########
########## 2021-2022


#Table 2. Marijuana Use in the Past Year: Among People Aged 12 or Older; by Age Group and State, Annual Average Percentages, 2021 and 2022
nsduh21_mrjyr <- read_csv("data/1_raw/2021_2022/2022-nsduh-sae-tables-percent-CSVs/NSDUHsaeExcelTab02-2022.csv", skip = 5)

nsduh21_mrjyr <- nsduh21_mrjyr %>%
  rename(
    MRJYR_12_plus_prev =  "12+ Estimate",
    MRJYR_12_17_prev = "12-17 Estimate",
    MRJYR_18_25_prev = "18-25 Estimate",
    MRJYR_26_plus_prev = "26+ Estimate",
    MRJYR_18_plus_prev = "18+ Estimate",
    stname = State
  )

nsduh21_mrjyr <- subset(nsduh21_mrjyr,
              select = c("stname", "MRJYR_12_plus_prev", "MRJYR_12_17_prev", "MRJYR_18_25_prev", "MRJYR_26_plus_prev", "MRJYR_18_plus_prev"))



#Table 3. Marijuana Use in the Past Month: Among People Aged 12 or Older; by Age Group and State, Annual Average Percentages, 2021 and 2022
nsduh21_mrjmon <- read_csv("data/1_raw/2021_2022/2022-nsduh-sae-tables-percent-CSVs/NSDUHsaeExcelTab03-2022.csv", skip = 5)


nsduh21_mrjmon <- nsduh21_mrjmon %>%
  rename(
    MRJMON_12_plus_prev =  "12+ Estimate",
    MRJMON_12_17_prev = "12-17 Estimate",
    MRJMON_18_25_prev = "18-25 Estimate",
    MRJMON_26_plus_prev = "26+ Estimate",
    MRJMON_18_plus_prev = "18+ Estimate",
    stname = State
  )

nsduh21_mrjmon <- subset(nsduh21_mrjmon,
                        select = c("stname", "MRJMON_12_plus_prev", "MRJMON_12_17_prev", "MRJMON_18_25_prev", "MRJMON_26_plus_prev", "MRJMON_18_plus_prev"))

names(nsduh21_mrjmon)


#Table 4. Perceptions of Great Risk from Smoking Marijuana Once a Month: Among People Aged 12 or Older; by Age Group and State, Annual Average Percentages, 2021 and 2022
nsduh21_grskmrj <- read_csv("data/1_raw/2021_2022/2022-nsduh-sae-tables-percent-CSVs/NSDUHsaeExcelTab04-2022.csv", skip = 4)


nsduh21_grskmrj <- nsduh21_grskmrj %>%
  rename(
    GRSKMRJ_12_plus_prev =  "12+ Estimate",
    GRSKMRJ_12_17_prev = "12-17 Estimate",
    GRSKMRJ_18_25_prev = "18-25 Estimate",
    GRSKMRJ_26_plus_prev = "26+ Estimate",
    GRSKMRJ_18_plus_prev = "18+ Estimate",
    stname = State
  )

nsduh21_grskmrj <- subset(nsduh21_grskmrj,
                         select = c("stname", "GRSKMRJ_12_plus_prev", "GRSKMRJ_12_17_prev", "GRSKMRJ_18_25_prev", "GRSKMRJ_26_plus_prev", "GRSKMRJ_18_plus_prev"))

names(nsduh21_grskmrj)


#Table 5. First Use of Marijuana in the Past Year: Among People Aged 12 or Older at Risk for Initiation of Marijuana Use; by Age Group and State, Annual Average Percentages, 2021 and 2022
nsduh21_incidence <- read_csv("data/1_raw/2021_2022/2022-nsduh-sae-tables-percent-CSVs/NSDUHsaeExcelTab05-2022.csv", skip = 4)


nsduh21_incidence <- nsduh21_incidence %>%
  rename(
    INCIDENCE_12_plus_prev =  "12+ Estimate",
    INCIDENCE_12_17_prev = "12-17 Estimate",
    INCIDENCE_18_25_prev = "18-25 Estimate",
    INCIDENCE_26_plus_prev = "26+ Estimate",
    INCIDENCE_18_plus_prev = "18+ Estimate",
    stname = State
  )

nsduh21_incidence <- subset(nsduh21_incidence,
                          select = c("stname", "INCIDENCE_12_plus_prev", "INCIDENCE_12_17_prev", "INCIDENCE_18_25_prev", "INCIDENCE_26_plus_prev", "INCIDENCE_18_plus_prev"))

names(nsduh21_incidence)


#Table 22. Substance Use Disorder in the Past Year: Among People Aged 12 or Older; by Age Group and State, Annual Average Percentages, 2021 and 2022

nsduh21_UDPYILAL <- read_csv("data/1_raw/2021_2022/2022-nsduh-sae-tables-percent-CSVs/NSDUHsaeExcelTab22-2022.csv", skip = 6)


nsduh21_UDPYILAL <- nsduh21_UDPYILAL %>%
  rename(
    UDPYILAL_12_plus_prev =  "12+ Estimate",
    UDPYILAL_12_17_prev = "12-17 Estimate",
    UDPYILAL_18_25_prev = "18-25 Estimate",
    UDPYILAL_26_plus_prev = "26+ Estimate",
    UDPYILAL_18_plus_prev = "18+ Estimate",
    stname = State
  )


nsduh21_UDPYILAL <- subset(nsduh21_UDPYILAL,
                           select = c("stname", "UDPYILAL_12_plus_prev", "UDPYILAL_12_17_prev", "UDPYILAL_18_25_prev", "UDPYILAL_26_plus_prev", "UDPYILAL_18_plus_prev"))

names(nsduh21_UDPYILAL)


#Table 25. Drug Use Disorder in the Past Year: Among People Aged 12 or Older; by Age Group and State, Annual Average Percentages, 2021 and 2022

nsduh21_UDPYILL <- read_csv("data/1_raw/2021_2022/2022-nsduh-sae-tables-percent-CSVs/NSDUHsaeExcelTab25-2022.csv", skip = 6)


nsduh21_UDPYILL <- nsduh21_UDPYILL %>%
  rename(
    UDPYILL_12_plus_prev =  "12+ Estimate",
    UDPYILL_12_17_prev = "12-17 Estimate",
    UDPYILL_18_25_prev = "18-25 Estimate",
    UDPYILL_26_plus_prev = "26+ Estimate",
    UDPYILL_18_plus_prev = "18+ Estimate",
    stname = State
  )

nsduh21_UDPYILL <- subset(nsduh21_UDPYILL,
                          select = c("stname", "UDPYILL_12_plus_prev", "UDPYILL_12_17_prev", "UDPYILL_18_25_prev", "UDPYILL_26_plus_prev", "UDPYILL_18_plus_prev"))

names(nsduh21_UDPYILL)


nsduh21_clean <- cbind(nsduh21_mrjyr, nsduh21_mrjmon, nsduh21_incidence, nsduh21_grskmrj, nsduh21_UDPYILAL, nsduh21_UDPYILL)
nsduh21_clean$year <- 2021
str(nsduh21_clean)

table(nsduh21_clean$pyearnm)

#remove dupluate stname
nsduh21_clean <- nsduh21_clean[, !duplicated(colnames(nsduh21_clean))]

nsduh21_clean <- nsduh21_clean %>%
  mutate(across(
    all_of(setdiff(names(nsduh21_clean)[sapply(nsduh21_clean, is.character)], "stname")),
    ~ as.numeric(gsub("%", "", .))
  ))


str(nsduh21_clean)

table(nsduh21_clean$stname)
nsduh21_clean$pyearnm   <- "2021-2022"

nsduh21_clean <- subset(nsduh21_clean, stname!="Total U.S." & stname!="Northeast" & stname!="Midwest" & stname!="South" & stname!= "West")

#nsduh21_clean$pyearnm   <- "2021-2022"


########
########## 2022-2023


#Table 2. Marijuana Use in the Past Year: Among People Aged 12 or Older; by Age Group and State, Annual Average Percentages, 2022 and 2023
nsduh22_mrjyr <- read_csv("data/1_raw/2022_2023/2023/2023-nsduh-sae-tables-percents-CSVs/NSDUHsaeExcelTab02-2023.csv", skip = 5)



nsduh22_mrjyr <- nsduh22_mrjyr %>%
  rename(
    MRJYR_12_plus_prev =  "12+ Estimate",
    MRJYR_12_17_prev = "12-17 Estimate",
    MRJYR_18_25_prev = "18-25 Estimate",
    MRJYR_26_plus_prev = "26+ Estimate",
    MRJYR_18_plus_prev = "18+ Estimate",
    stname = State
  )

nsduh22_mrjyr <- subset(nsduh22_mrjyr,
                        select = c("stname", "MRJYR_12_plus_prev", "MRJYR_12_17_prev", "MRJYR_18_25_prev", "MRJYR_26_plus_prev", "MRJYR_18_plus_prev"))



#Table 3. Marijuana Use in the Past Month: Among People Aged 12 or Older; by Age Group and State, Annual Average Percentages, 2022 and 2023
nsduh22_mrjmon <- read_csv("data/1_raw/2022_2023/2023/2023-nsduh-sae-tables-percents-CSVs/NSDUHsaeExcelTab03-2023.csv", skip = 5)


nsduh22_mrjmon <- nsduh22_mrjmon %>%
  rename(
    MRJMON_12_plus_prev =  "12+ Estimate",
    MRJMON_12_17_prev = "12-17 Estimate",
    MRJMON_18_25_prev = "18-25 Estimate",
    MRJMON_26_plus_prev = "26+ Estimate",
    MRJMON_18_plus_prev = "18+ Estimate",
    stname = State
  )

nsduh22_mrjmon <- subset(nsduh22_mrjmon,
                         select = c("stname", "MRJMON_12_plus_prev", "MRJMON_12_17_prev", "MRJMON_18_25_prev", "MRJMON_26_plus_prev", "MRJMON_18_plus_prev"))

names(nsduh22_mrjmon)


#Table 4. Perceptions of Great Risk from Smoking Marijuana Once a Month: Among People Aged 12 or Older; by Age Group and State, Annual Average Percentages, 2022 and 2023
nsduh22_grskmrj <- read_csv("data/1_raw/2022_2023/2023/2023-nsduh-sae-tables-percents-CSVs/NSDUHsaeExcelTab04-2023.csv", skip = 4)


nsduh22_grskmrj <- nsduh22_grskmrj %>%
  rename(
    GRSKMRJ_12_plus_prev =  "12+ Estimate",
    GRSKMRJ_12_17_prev = "12-17 Estimate",
    GRSKMRJ_18_25_prev = "18-25 Estimate",
    GRSKMRJ_26_plus_prev = "26+ Estimate",
    GRSKMRJ_18_plus_prev = "18+ Estimate",
    stname = State
  )

nsduh22_grskmrj <- subset(nsduh22_grskmrj,
                          select = c("stname", "GRSKMRJ_12_plus_prev", "GRSKMRJ_12_17_prev", "GRSKMRJ_18_25_prev", "GRSKMRJ_26_plus_prev", "GRSKMRJ_18_plus_prev"))

names(nsduh22_grskmrj)


#Table 5. First Use of Marijuana in the Past Year: Among People Aged 12 or Older at Risk for Initiation of Marijuana Use; by Age Group and State, Annual Average Percentages, 2022 and 2023
nsduh22_incidence <- read_csv("data/1_raw/2022_2023/2023/2023-nsduh-sae-tables-percents-CSVs/NSDUHsaeExcelTab05-2023.csv", skip = 4)


nsduh22_incidence <- nsduh22_incidence %>%
  rename(
    INCIDENCE_12_plus_prev =  "12+ Estimate",
    INCIDENCE_12_17_prev = "12-17 Estimate",
    INCIDENCE_18_25_prev = "18-25 Estimate",
    INCIDENCE_26_plus_prev = "26+ Estimate",
    INCIDENCE_18_plus_prev = "18+ Estimate",
    stname = State
  )

nsduh22_incidence <- subset(nsduh22_incidence,
                            select = c("stname", "INCIDENCE_12_plus_prev", "INCIDENCE_12_17_prev", "INCIDENCE_18_25_prev", "INCIDENCE_26_plus_prev", "INCIDENCE_18_plus_prev"))

names(nsduh22_incidence)


#Table 24. Substance Use Disorder in the Past Year: Among People Aged 12 or Older; by Age Group and State, Annual Average Percentages, 2022 and 2023

nsduh22_UDPYILAL <- read_csv("data/1_raw/2022_2023/2023/2023-nsduh-sae-tables-percents-CSVs/NSDUHsaeExcelTab24-2023.csv", skip = 6)


nsduh22_UDPYILAL <- nsduh22_UDPYILAL %>%
  rename(
    UDPYILAL_12_plus_prev =  "12+ Estimate",
    UDPYILAL_12_17_prev = "12-17 Estimate",
    UDPYILAL_18_25_prev = "18-25 Estimate",
    UDPYILAL_26_plus_prev = "26+ Estimate",
    UDPYILAL_18_plus_prev = "18+ Estimate",
    stname = State
  )


nsduh22_UDPYILAL <- subset(nsduh22_UDPYILAL,
                           select = c("stname", "UDPYILAL_12_plus_prev", "UDPYILAL_12_17_prev", "UDPYILAL_18_25_prev", "UDPYILAL_26_plus_prev", "UDPYILAL_18_plus_prev"))

names(nsduh22_UDPYILAL)


#Table 25. Drug Use Disorder in the Past Year: Among People Aged 12 or Older; by Age Group and State, Annual Average Percentages, 2022 and 2023

nsduh22_UDPYILL <- read_csv("data/1_raw/2022_2023/2023/2023-nsduh-sae-tables-percents-CSVs/NSDUHsaeExcelTab27-2023.csv", skip = 6)


nsduh22_UDPYILL <- nsduh22_UDPYILL %>%
  rename(
    UDPYILL_12_plus_prev =  "12+ Estimate",
    UDPYILL_12_17_prev = "12-17 Estimate",
    UDPYILL_18_25_prev = "18-25 Estimate",
    UDPYILL_26_plus_prev = "26+ Estimate",
    UDPYILL_18_plus_prev = "18+ Estimate",
    stname = State
  )

nsduh22_UDPYILL <- subset(nsduh22_UDPYILL,
                          select = c("stname", "UDPYILL_12_plus_prev", "UDPYILL_12_17_prev", "UDPYILL_18_25_prev", "UDPYILL_26_plus_prev", "UDPYILL_18_plus_prev"))

names(nsduh22_UDPYILL)


nsduh22_clean <- cbind(nsduh22_mrjyr, nsduh22_mrjmon, nsduh22_incidence, nsduh22_grskmrj, nsduh22_UDPYILAL, nsduh22_UDPYILL)
nsduh22_clean$year <- 2022

str(nsduh22_clean)

#remove dupluate stname
nsduh22_clean <- nsduh22_clean[, !duplicated(colnames(nsduh22_clean))]

nsduh22_clean <- nsduh22_clean %>%
  mutate(across(
    all_of(setdiff(names(nsduh22_clean)[sapply(nsduh22_clean, is.character)], "stname")),
    ~ as.numeric(gsub("%", "", .))
  ))

nsduh22_clean$pyearnm   <- "2022-2023"

str(nsduh22_clean)


nsduh22_clean <- subset(nsduh22_clean, stname!="Total U.S." &  stname!="Northeast" & stname!="Midwest" & stname!="South" & stname!= "West")

nsduh_21_22 <- rbind(nsduh21_clean, nsduh22_clean)

names(nsduh_21_22)

nsduh_21_22 <- nsduh_21_22 %>%
  select(stname, year, pyearnm, everything())


write.csv(nsduh_21_22, "data/2_intermediate/nsduh_21_22.csv")

