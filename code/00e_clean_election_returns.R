#Presidential election returns
library(dplyr)

election <- read_csv(here("data", "1_raw", "1976-2020-president.csv"))
head(election)

election <- subset(election, year>=2012)

names(election)

election2 <- election %>%
  group_by(state_fips, state, year, party_simplified) %>%
  summarize(
    partyvotes_sum = sum(candidatevotes , na.rm = TRUE),
    totalvotes_mean = mean(totalvotes, na.rm = TRUE)
  )

election2

elections_wide <- election2 %>%
  select("state_fips", "state", "year", "party_simplified", 
         "partyvotes_sum", "totalvotes_mean") %>%
  pivot_wider(names_from = party_simplified, values_from = partyvotes_sum)

elections_wide <- elections_wide %>%
  mutate(
    pct_republican = (REPUBLICAN/totalvotes_mean )*100,
    pct_democrat = (DEMOCRAT/totalvotes_mean )*100,
    pct_libertarian = (LIBERTARIAN/totalvotes_mean )*100,
    pct_other = (OTHER /totalvotes_mean )*100)

write.csv(elections_wide, here("data", "2_intermediate", "elections_2012_2020.csv"))
