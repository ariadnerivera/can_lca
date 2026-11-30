# Code to clean data previously scraped from weedmaps
# Questions for Rafa, there seems to be missing states for 2023 and for 2024

library(tidyverse)
library(here)
library(readxl)

# 2017
weedmaps2017 <- read_excel("Z:/cerdam01labSpace/Ariadne/weedmaps/weed_maps_us_pr_170618.xlsx", skip = 2)

weedmaps2017_disp <- subset(weedmaps2017, Country == "United States")

weedmaps2017_disp <- weedmaps2017_disp %>%
  mutate(
    state = recode(
      State,
      "Ak" = "Alaska",
      "AK" = "Alaska",
      "AR" = "Arkansas",
      "Az" = "Arizona",
      "AZ" = "Arizona",
      "ca" = "California",
      "Ca" = "California",
      "CA" = "California",
      "Ca." = "California",
      "CA." = "California",
      "CALIFORNIA" = "California",
      "co" = "Colorado",
      "Co" = "Colorado",
      "CO" = "Colorado",
      "CO." = "Colorado",
      "colorado" = "Colorado",
      "COLORADO" = "Colorado",
      "CT" = "Connecticut",
      "DC" = "District of Columbia",
      "De" = "Delaware",
      "DE" = "Delaware",
      "FL" = "Florida",
      "HI" = "Hawaii",
      "Il" = "Illinois",
      "IL" = "Illinois",
      "LA" = "Louisiana",
      "MA" = "Massachusetts",
      "MD" = "Maryland",
      "ME" = "Maine",
      "Mi" = "Michigan",
      "MI" = "Michigan",
      "MN" = "Minnesota",
      "MS" = "Mississippi",
      "MT" = "Montana",
      "ND" = "North Dakota",
      "NH" = "New Hampshire",
      "NJ" = "New Jersey",
      "NM" = "New Mexico",
      "Nv" = "Nevada",
      "NV" = "Nevada",
      "NY" = "New York",
      "OH" = "Ohio",
      "Or" = "Oregon",
      "OR" = "Oregon",
      "oregon" = "Oregon",
      "PA" = "Pennsylvania",
      "RI" = "Rhode Island",
      "TX" = "Texas",
      "US" = "California",
      "VT" = "Vermont",
      "Wa" = "Washington",
      "WA" = "Washington",
      "WA." = "Washington",
      "WV" = "West Virginia"
    )
  )

table(weedmaps2017_disp$state)

weedmaps2017_disp$business <- weedmaps2017_disp$`Firm name`

duplicates <- weedmaps2017_disp[duplicated(weedmaps2017_disp[, c(
  #"business",
  "City",
  "Address",
  "State",
  "Zipcode"
)]) |
  duplicated(weedmaps2017_disp[, c(
    #"business",
    "City",
    "Address",
    "State",
    "Zipcode"
  )], fromLast = TRUE), ]

weedmaps2017_disp_clean <- weedmaps2017_disp[!(
  duplicated(weedmaps2017_disp[, c("City", "Address", "State", "Zipcode")]) &
    !weedmaps2017_disp$business %in% c("The Farmacy", "Panda Lyon Collective")), ]


weedmaps2017_disp_clean_dplyr <- weedmaps2017_disp %>%
  mutate(
    # Flag duplicates based on City, Address, State, Zipcode
    is_dup = duplicated(across(c(City, Address, State, Zipcode))),
    
    # Flag exceptions (business names to keep even if duplicate)
    is_exception = business %in% c("The Farmacy", "Panda Lyon Collective")
  ) %>%
  # Keep rows that are NOT duplicates OR are in the exception list
  filter(!is_dup | is_exception) %>%
  select(-is_dup, -is_exception) # drop helper columns


weedmaps2017_disp$phonenumber <- weedmaps2017_disp$`Phone number`

weedmaps2017_disp_clean_dplyr$phonenumber <- weedmaps2017_disp_clean_dplyr$`Phone number`

weedmaps2017_disp_clean$phonenumber <- weedmaps2017_disp_clean$`Phone number`

weedmaps2017_disp_clean_dplyr2 <- weedmaps2017_disp_clean_dplyr %>%
  mutate(
    # Flag duplicates based on City, Address, State, Zipcode
    is_dup = duplicated(across(c(City, Address))),
    
    # Flag exceptions (business names to keep even if duplicate)
    is_exception = phonenumber %in% c("559-260-9989", "559-558-0741", 
                                   "760-532-1708", "760-224-4806",
                                   "619 319 1018", "619-504-8052")
    
  ) %>%
  # Keep rows that are NOT duplicates OR are in the exception list
  filter(!is_dup | is_exception) %>%
  select(-is_dup, -is_exception) # drop helper columns

duplicates_dplyr2 <- weedmaps2017_disp_clean_dplyr2[duplicated(weedmaps2017_disp_clean_dplyr2[, c(
  #"business",
  "City",
  "Address"#,
 # "State",
  #"Zipcode"
)]) |
  duplicated(weedmaps2017_disp_clean_dplyr2[, c(
    #"business",
    "City",
    "Address"#,
    #"State",
    #"Zipcode"
  )], fromLast = TRUE), ]

#, 

weedmaps2017_disp_clean$phonenumber <- weedmaps2017_disp_clean$`Phone number`
  
weedmaps2017_disp_clean <- weedmaps2017_disp_clean[!(
  duplicated(weedmaps2017_disp_clean[, c("City", "Address")]) &
    !weedmaps2017_disp_clean$phonenumber %in% c("559-260-9989", "559-558-0741", 
                                          "760-532-1708", "760-224-4806")), ]


weedmaps2017_disp_clean <- weedmaps2017_disp_clean[!(
  duplicated(weedmaps2017_disp_clean[, c("Address", "Zipcode")]) &
    !weedmaps2017_disp_clean$phonenumber %in% c("559-260-9989", "559-558-0741", 
                                                "760-532-1708", "760-224-4806",
                                                "619 319 1018", "619-504-8052")), ]


duplicates3 <- weedmaps2017_disp_clean[duplicated(weedmaps2017_disp_clean[, c(
  #"business",
 # "City",
  "Address"#,
  # "State",
 # "Zipcode"
)]) |
  duplicated(weedmaps2017_disp_clean[, c(
    #"business",
  #  "City",
    "Address"#,
    #"State"#,
 #   "Zipcode"
  )], fromLast = TRUE), ]

#

dispensaries_state_2017 <- weedmaps2017_disp_clean_dplyr2 |>
  count(state, name = "ndisp") |>
  arrange(desc(ndisp))

dispensaries_state_2017$year <- 2017



# 2018

weedmaps2018 <- read_excel("Z:/cerdam01labSpace/Ariadne/weedmaps/weed_maps_us_pr_181015.xlsx")

table(weedmaps2018$state, weedmaps2018$license_type)

# Restrict only to dispensaries & remove Puerto Rico 
weedmaps2018_disp <- subset(weedmaps2018,
                            type_desc == "dispensary")

table(weedmaps2018_disp$state, weedmaps2018_disp$license_type)

weedmaps2018_disp <- weedmaps2018_disp |>
  mutate(
    state = recode(
      state,
      "AK" = "Alaska",
      "Ak" = "Alaska",
      "alaska" = "Alaska",
      "ALASKA" = "Alaska",
      "AR" = "Arkansas",
      "ar" = "Arkansas",
      "AZ" = "Arizona",
      "az" = "Arizona",
      "ca" = "California",
      "Ca" = "California",
      "CA" = "California",
      "CA." =    "California",
      "california" = "California",
      "CALIFORNIA" = "California",
      "co" = "Colorado",
      "Co" = "Colorado",
      "CO" = "Colorado",
      "CO." =    "Colorado",
      "COLORADO" = "Colorado",
      "CT" = "Connecticut",
      "DC" = "District of Columbia",
      "DE" = "Delaware",
      "FL" = "Florida",
      "Hi" = "Hawaii",
      "HI" = "Hawaii",
      "IA" = "Iowa",
      "Il" = "Illinois",
      "IL" = "Illinois",
      "LA" = "Louisiana",
      "MA" = "Massachusetts",
      "MD" = "Maryland",
      "ME" = "Maine",
      "Mi" = "Michigan",
      "MI" = "Michigan",
      "MN" = "Minnesota",
      "montana" = "Montana",
      "MS" = "Mississippi",
      "MT" = "Montana",
      "ND" = "North Dakota",
      "Nv" = "Nevada",
      "NV" = "Nevada",
      "NH" = "New Hampshire",
      "NJ" = "New Jersey",
      "NM" = "New Mexico",
      "NY" = "New York",
      "OH" = "Ohio",
      "OK" = "Oklahoma",
      "Or" = "Oregon",
      "OR" = "Oregon",
      "PA" = "Pennsylvania",
      "RI" = "Rhode Island",
      "TX" = "Texas",
      "USA" = "California", #One dispensary, it is in LA
      "United States" = "California", #One dispensary, it is in LA
      "VA" = "Virginia",
      "VT" = "Vermont",
      "W" =  "Washington",
      "Wa" = "Washington",
      "WA" = "Washington",
      "WA." = "Washington",
      "WV" = "West Virginia"
    )
  )

table(weedmaps2018_disp$state, weedmaps2018_disp$license_type)

duplicates <- weedmaps2018_disp[duplicated(weedmaps2018_disp[, c(#"business", 
  #"city",
  "address",
  #"state",
  "zip_code"
)]) |
  duplicated(weedmaps2018_disp[, c(#"business", 
  #   "city",
    "address",
   # "state",
    "zip_code"
  )], fromLast = TRUE), ]


weedmaps2018_disp_clean <- weedmaps2018_disp[!duplicated(weedmaps2018_disp[, c("address", "state", "zip_code")]), ]


dispensaries_state_2018 <- weedmaps2018_disp_clean |>
  count(state, name = "ndisp") |>
  arrange(desc(ndisp))

dispensaries_state_2018$year <- 2018



# 2019 
weedmaps2019 <- read.csv("Z:/cerdam01labSpace/Ariadne/weedmaps/weed_maps_us_pr_191021.csv")

table(weedmaps2019$state, weedmaps2019$license_type)

# Restrict only to dispensaries & remove Puerto Rico 
weedmaps2019_disp <- subset(weedmaps2019,
                            type_desc == "dispensary" &
                              !tolower(state) %in% tolower(c(
                                "pr", "puerto rico"
                              )))


table(weedmaps2019_disp$state, weedmaps2019_disp$license_type)

weedmaps2019_disp <- weedmaps2019_disp |>
  mutate(state = recode(
    state,
    "Az" = "Arizona",
    "AZ" = "Arizona",
    "ca" = "California",
    "Ca" = "California",
    "CA" = "California",
    "co" = "Colorado",
    "Co" = "Colorado",
    "CO" = "Colorado",
    "CO." = "Colorado",
    "colorado" = "Colorado",
    "GA" = "Georgia",
    "ME" = "Maine",
    "MI" = "Michigan",
    "NJ" = "New Jersey",
    "NM" = "New Mexico",
    "NV" = "Nevada",
    "Ok" = "Oklahoma",
    "OK" = "Oklahoma",
    "PA" = "Pennsylvania",
    "WA" = "Washington"
  ))





table(weedmaps2019_disp$state, weedmaps2019_disp$license_type)

table(weedmaps2019_disp$zip_code[weedmaps2019_disp$state == ""])

# 49274 
# 73045 73064 73075 73099 73107 73119 73120 73122 73127 73141 73160 73401 
# 73505 73557 73651 73860 74003 74006 74074 74105 74145 74361 74637 74902 
# 80133 80202 80204 80232 80303 80524 80540 81147 81301 85027 89704 
# 90247 90502 92054 92404 92627 95062 


weedmaps2019_disp <- weedmaps2019_disp %>%
  mutate(
    zip_chr = str_pad(as.character(zip_code), 5, pad = "0"),
    missing_state = is.na(state) | state == "",
    state = case_when(
      missing_state & str_starts(zip_chr, "49") ~ "Michigan",
      missing_state & str_starts(zip_chr, "73") ~ "Oklahoma",
      missing_state & str_starts(zip_chr, "74") ~ "Oklahoma",
      missing_state & str_starts(zip_chr, "80") ~ "Colorado",
      missing_state & str_starts(zip_chr, "81") ~ "Colorado",
      missing_state & str_starts(zip_chr, "85") ~ "Arizona",
      missing_state & str_starts(zip_chr, "89") ~ "Nevada",
      missing_state & str_starts(zip_chr, "90") ~ "California",
      missing_state & str_starts(zip_chr, "92") ~ "California",
      missing_state & str_starts(zip_chr, "95") ~ "California",
      TRUE ~ state
    )
  ) %>%
  select(-zip_chr, -missing_state)

table(weedmaps2019_disp$state, weedmaps2019_disp$license_type)

table(weedmaps2019_disp$count[weedmaps2019_disp$state == "California"], weedmaps2019_disp$license_type[weedmaps2019_disp$state == "California"])

#inspect obvious duplicates
all_lat_long_duplicates <- weedmaps2019_disp[duplicated(weedmaps2019_disp[, c(#"business", 
                                                                              #"city",
                                                                              "address",
                                                                              "state",
                                                                              "zip_code"
                                                                              )]) |
                                               duplicated(weedmaps2019_disp[, c(#"business", 
                                                                               # "city",
                                                                                "address",
                                                                                "state",
                                                                                "zip_code"
                                                                                )], fromLast = TRUE), ]



weedmaps2019_disp_clean <- weedmaps2019_disp[!duplicated(weedmaps2019_disp[, c("address", "state", "zip_code")]), ]

all_lat_long_duplicates1 <- weedmaps2019_disp_clean[duplicated(weedmaps2019_disp_clean[, c(#"business", 
  #"city",
  "address"#,
  #"state",
  #"zip_code"
)]) |
  duplicated(weedmaps2019_disp_clean[, c(#"business", 
    # "city",
    "address"#,
    #"state",
    #"zip_code"
  )], fromLast = TRUE), ]


#Keep only one obs for these
#"970 Lincoln" 
#"3955 Oneida St"

weedmaps2019_disp_clean <- subset(weedmaps2019_disp_clean, !(
  (address == "970 Lincoln"  & license_type == "recreational") |
    (address == "3955 Oneida St" &
       license_type == "recreational")
))

dispensaries_state_2019 <- weedmaps2019_disp_clean |>
  count(state, name = "ndisp") |>
  arrange(desc(ndisp))

dispensaries_state_2019$year <- 2019

table(weedmaps2019_disp$count)


# 2020
weedmaps2020 <- read.csv("Z:/cerdam01labSpace/Ariadne/weedmaps/weed_maps_us_pr_201204.csv")

table(weedmaps2020$state, weedmaps2020$license_type)

# Restrict only to dispensaries & remove Puerto Rico & British Columbia
weedmaps2020_disp <- subset(weedmaps2020,
                            type_desc == "dispensary" &
                              !tolower(state) %in% tolower(c(
                                "pr", "puerto rico", "british columbia", "bc"
                              )))

table(weedmaps2020_disp$state, weedmaps2020_disp$license_type)


weedmaps2020_disp <- weedmaps2020_disp |>
  mutate(state = recode(
    state,
    "Az" = "Arizona",
    "AZ" = "Arizona",
    "Ca" = "California",
    "CA" = "California",
    "Co" = "Colorado",
    "CO" = "Colorado",
    "GA" = "Georgia",
    "ME" = "Maine",
    "MI" = "Michigan",
    "NJ" = "New Jersey",
    "NM" = "New Mexico",
    "NV" = "Nevada",
    "OK" = "Oklahoma",
    "PA" = "Pennsylvania",
    "WA" = "Washington"
  ))


table(weedmaps2020_disp$state, weedmaps2020_disp$license_type)

table(weedmaps2020_disp$zip_code[weedmaps2020_disp$state == ""])
#73045 73099 73160 73505 73557 73651 74006 74074 74361 80202 80204 80524 80540 

weedmaps2020_disp <- weedmaps2020_disp %>%
  mutate(
    zip_chr  = str_pad(as.character(zip_code), 5, pad = "0"),
    prefix2  = str_sub(zip_chr, 1, 2),
    missing_state = is.na(state) | state == "",
    state = case_when(
      missing_state & prefix2 %in% c("73", "74") ~ "Oklahoma",
      missing_state & prefix2 %in% c("80") ~ "Colorado",
      TRUE ~ state
    )
  ) %>%
  select(-zip_chr, -prefix2, -missing_state)


table(weedmaps2020_disp$state, weedmaps2020_disp$license_type)

#inspect obvious duplicates
all_lat_long_duplicates <- weedmaps2020_disp[duplicated(weedmaps2020_disp[, c("lat", "long_", "address")]) |
                                               duplicated(weedmaps2020_disp[, c("lat", "long_", "address")], fromLast = TRUE), ]


weedmaps2020_disp_clean <- weedmaps2020_disp[!duplicated(weedmaps2020_disp[, c("lat", "long_", "address")]), ]

all_lat_long_duplicates2 <- weedmaps2020_disp_clean[duplicated(weedmaps2020_disp_clean[, c("lat", "long_")]) |
                                               duplicated(weedmaps2020_disp_clean[, c("lat", "long_")], fromLast = TRUE), ]

weedmaps2020_disp_clean <- weedmaps2020_disp_clean[!(
  duplicated(weedmaps2020_disp_clean[, c("lat", "long_")]) &
    !weedmaps2020_disp_clean$lat %in% c(48.84657, 45.66217)  &
    !weedmaps2020_disp_clean$state %in% c("Oklahoma")
), ]

dispensaries_state_2020 <- weedmaps2020_disp_clean |>
  count(state, name = "ndisp") |>
  arrange(desc(ndisp))

dispensaries_state_2020$year <- 2020

# 2021
# Scraped "2021-10-15"

weedmaps2021 <- read_excel("Z:/cerdam01labSpace/Ariadne/weedmaps/weed_maps_us_pr_211015.xlsx")

table(weedmaps2021$state, weedmaps2021$license_type)

# Restrict only to dispensaries & remove Puerto Rico
weedmaps2021_disp <- subset(weedmaps2021,
                            type_desc == "dispensary" &
                              !tolower(state) %in% tolower(c("pr", "puerto rico")))

table(weedmaps2021_disp$state, weedmaps2021_disp$license_type)

weedmaps2021_disp <- weedmaps2021_disp |>
  mutate(state = recode(
    state,
    "Az" = "Arizona",
    "AZ" = "Arizona",
    "Ca" = "California",
    "CA" = "California",
    "Co" = "Colorado",
    "CO" = "Colorado",
    "GA" = "Georgia",
    "ME" = "Maine",
    "MI" = "Michigan",
    "NJ" = "New Jersey",
    "NM" = "New Mexico",
    "NV" = "Nevada",
    "OK" = "Oklahoma",
    "PA" = "Pennsylvania",
    "WA" = "Washington"
  ))

weedmaps2021_disp <- subset(weedmaps2021_disp, state!="BC")

table(weedmaps2021_disp$state)

n_distinct(weedmaps2021_disp$state)

#inspect obvious duplicates
all_lat_long_duplicates <- weedmaps2021_disp[duplicated(weedmaps2021_disp[, c("lat", "long_")]) |
                                          duplicated(weedmaps2021_disp[, c("lat", "long_")], fromLast = TRUE), ]


all_lat_address_long_duplicates <- weedmaps2021_disp[duplicated(weedmaps2021_disp[, c("lat", "long_", "address")]) |
                                               duplicated(weedmaps2021_disp[, c("lat", "long_", "address")], fromLast = TRUE), ]

weedmaps2021_disp_clean <- weedmaps2021_disp[!duplicated(weedmaps2021_disp[, c("lat", "long_", "address")]), ]

all_lat_long_duplicates2 <- weedmaps2021_disp_clean[duplicated(weedmaps2021_disp_clean[, c("lat", "long_")]) |
                                               duplicated(weedmaps2021_disp_clean[, c("lat", "long_")], fromLast = TRUE), ]


#Alaska, Washington, Montana, Oklahoma seem to be different dispensaries in the area

weedmaps2021_disp_clean <- weedmaps2021_disp_clean[!(duplicated(weedmaps2021_disp_clean[, c("lat", "long_")]) &
                                                      !weedmaps2021_disp_clean$state %in% c("Alaska", "Washington", "Montana", "Oklahoma")
                                                    ), ]
all_lat_long_duplicates3 <- weedmaps2021_disp_clean[duplicated(weedmaps2021_disp_clean[, c("lat", "long_")]) |
                                                      duplicated(weedmaps2021_disp_clean[, c("lat", "long_")], fromLast = TRUE), ]



dispensaries_state_2021 <- weedmaps2021_disp_clean |>
  count(state, name = "ndisp") |>
  arrange(desc(ndisp))

dispensaries_state_2021$year <- 2021

# 2022
weedmaps2022 <- read.csv("Z:/cerdam01labSpace/Ariadne/weedmaps/weedmaps_2022.csv")

table(weedmaps2022$state, weedmaps2022$license_type)

# Restrict only to dispensaries & remove Puerto Rico
weedmaps2022_disp <- subset(weedmaps2022,
                            type_desc == "dispensary" &
                              !tolower(state) %in% tolower(c("pr", "puerto rico", "Puerto Ricoi")))

# Make names of states consistent
weedmaps2022_disp$state[weedmaps2022_disp$state == ""] <- "Nevada"

weedmaps2022_disp <- weedmaps2022_disp |>
  mutate(state = recode(
    state,
    "AZ" = "Arizona",
    "CA" = "California",
    "Co" = "Colorado",
    "CO" = "Colorado"
  ))

table(weedmaps2022_disp$state)

n_distinct(weedmaps2022_disp$state)


#inspect obvious duplicates
obvious_duplicates <- weedmaps2022_disp[duplicated(weedmaps2022_disp[, c("lat", "long_", "address", "license_type", "business")]) |
                                          duplicated(weedmaps2022_disp[, c("lat", "long_", "address", "license_type", "business")], fromLast = TRUE), ]

#Remove obvious duplicates that have the same lat, long, address, license_type and name (business)
weedmaps2022_disp_clean <- weedmaps2022_disp[!duplicated(weedmaps2022_disp[, c("lat", "long_", "address", "license_type", "business")]), ]

# Inspect duplicates, based on latitude and longitude only
all_duplicates <- weedmaps2022_disp_clean[duplicated(weedmaps2022_disp_clean[, c("lat", "long_")]) |
                                            duplicated(weedmaps2022_disp_clean[, c("lat", "long_")], fromLast = TRUE), ]

### There are still 59 flagged obs with duplicates, the duplicates seem to be the same dispensary based on the address

# Remove duplicates based on latitude,longitude and address
weedmaps2022_disp_clean <- weedmaps2022_disp_clean[!duplicated(weedmaps2022_disp_clean[, c("lat", "long_", "address")]), ]


all_duplicates2 <- weedmaps2022_disp_clean[duplicated(weedmaps2022_disp_clean[, c("lat", "long_")]) |
                                             duplicated(weedmaps2022_disp_clean[, c("lat", "long_")], fromLast = TRUE), ]

## Still 11 observations that are some sort of duplicates, the address seem to be different, but similar, and this is true for all that are in the same city
weedmaps2022_disp_clean <- weedmaps2022_disp_clean[!duplicated(weedmaps2022_disp_clean[, c("lat", "long_", "city")]), ]

# Check if there are remaining duplicates based on lat, long and address.
all_duplicates3 <- weedmaps2022_disp_clean[duplicated(weedmaps2022_disp_clean[, c("lat", "long_", "address")]) |
                                             duplicated(weedmaps2022_disp_clean[, c("lat", "long_", "address")], fromLast = TRUE), ]

dispensaries_state_2022 <- weedmaps2022_disp |>
  count(state, name = "ndisp") |>
  arrange(desc(ndisp))

dispensaries_state_2022$year <- 2022

# 2023
weedmaps2023 <- read.csv("Z:/cerdam01labSpace/Ariadne/weedmaps/weedmaps_2023.csv")

table(weedmaps2023$state, weedmaps2023$license_type)

# Restrict only to dispensaries
weedmaps2023_disp <- subset(weedmaps2023, type_desc == "dispensary")


# Make names of states consisten
weedmaps2023_disp$state[weedmaps2023_disp$city == ""] <- "Nevada"
table(weedmaps2023_disp$state, weedmaps2023_disp$license_type)


weedmaps2023_disp <- weedmaps2023_disp |>
  mutate(
    state = recode(
      state,
      "AZ" = "Arizona",
      "CA" = "California",
      "Co" = "Colorado",
      "CO" = "Colorado",
      "VT" = "Vermont"
    )
  )

table(weedmaps2023_disp$state)


weedmaps2023_disp$state[weedmaps2023_disp$state == ""] <- "Nevada"

n_distinct(weedmaps2023_disp$state)

# Missign Washington, Virginia, West Virginia, New Hampshire,
# "Washington"    "West Virginia" "Virginia"      "Tennessee"

#inspect obvious duplicates
obvious_duplicates <- weedmaps2023_disp[duplicated(weedmaps2023_disp[, c("lat", "long_", "address", "license_type", "business")]) |
                                          duplicated(weedmaps2023_disp[, c("lat", "long_", "address", "license_type", "business")], fromLast = TRUE), ]



#Remove obvious duplicates that have the same lat, long, address, license_type and name (business)
weedmaps2023_disp_clean <- weedmaps2023_disp[!duplicated(weedmaps2023_disp[, c("lat", "long_", "address", "license_type", "business")]), ]

# Inspect duplicates, based on latitude and longitude only
all_duplicates <- weedmaps2023_disp_clean[duplicated(weedmaps2023_disp_clean[, c("lat", "long_")]) |
                                            duplicated(weedmaps2023_disp_clean[, c("lat", "long_")], fromLast = TRUE), ]

### There are still 59 flagged obs with duplicates, the duplicates seem to be the same dispensary based on the address

# Remove duplicates based on latitude,longitude and address
weedmaps2023_disp_clean <- weedmaps2023_disp_clean[!duplicated(weedmaps2023_disp_clean[, c("lat", "long_", "address")]), ]


all_duplicates2 <- weedmaps2023_disp_clean[duplicated(weedmaps2023_disp_clean[, c("lat", "long_")]) |
                                             duplicated(weedmaps2023_disp_clean[, c("lat", "long_")], fromLast = TRUE), ]

## Still 11 observations that are some sort of duplicates, the address seem to be different, but similar, and this is true for all that are in the same city

#weedmaps2023_disp_clean <- weedmaps2023_disp_clean[!duplicated(weedmaps2023_disp_clean[, c("lat", "long_", "city")]), ]

weedmaps2023_disp_clean <- weedmaps2023_disp_clean[(!duplicated(weedmaps2023_disp_clean[, c("lat", "long_", "city")]) &
                                                      weedmaps2023_disp_clean$state != "Vermont"), ]


# Check if there are remaining duplicates based on lat, long and address.
all_duplicates3 <- weedmaps2023_disp_clean[duplicated(weedmaps2023_disp_clean[, c("lat", "long_", "city")]) |
                                             duplicated(weedmaps2023_disp_clean[, c("lat", "long_", "city")], fromLast = TRUE), ]

dispensaries_state_2023 <- weedmaps2023_disp_clean |>
  count(state, name = "ndisp") |>
  arrange(desc(ndisp))

dispensaries_state_2023$year <- 2023

# 2024
weedmaps2024 <- read.csv("Z:/cerdam01labSpace/Ariadne/weedmaps/weedmaps_2024.csv")

table(weedmaps2024$state, weedmaps2024$license_type)

# Restrict only to dispensaries

table(weedmaps2024$retailer_services)
weedmaps2024_disp <- subset(weedmaps2024, retailer_services == "['storefront', 'pickup']")


# Make names of states consisten
weedmaps2024_disp$state[weedmaps2024_disp$state == ""] <- "Nevada"

table(weedmaps2024_disp$state, weedmaps2024_disp$license_type)


weedmaps2024_disp <- weedmaps2024_disp |>
  mutate(state = recode(
    state,
    "AZ" = "Arizona",
    #"CA" = "California",
    "Co" = "Colorado",
    "CO" = "Colorado"#,
    #"VT" = "Vermont"
  ))

table(weedmaps2024_disp$state)

n_distinct(weedmaps2024_disp$state)


#inspect obvious duplicates
obvious_duplicates <- weedmaps2024_disp[duplicated(weedmaps2024_disp[, c("latitude", "longitude", "address", "license_type", "name")]) |
                                          duplicated(weedmaps2024_disp[, c("latitude", "longitude", "address", "license_type", "name")], fromLast = TRUE), ]


#Remove obvious duplicates that have the same lat, long, address, license_type and name (business)
weedmaps2024_disp_clean <- weedmaps2024_disp[!duplicated(weedmaps2024_disp[, c("latitude", "longitude", "address", "license_type", "name")]), ]

# Inspect duplicates, based on latitude and longitude only
all_duplicates <- weedmaps2024_disp_clean[duplicated(weedmaps2024_disp_clean[, c("latitude", "longitude")]) |
                                            duplicated(weedmaps2024_disp_clean[, c("latitude", "longitude")], fromLast = TRUE), ]

### There are still 59 flagged obs with duplicates, the duplicates seem to be the same dispensary based on the address

# Remove duplicates based on latitude,longitude and address
weedmaps2024_disp_clean <- weedmaps2024_disp_clean[!duplicated(weedmaps2024_disp_clean[, c("latitude", "longitude", "address")]), ]


all_duplicates2 <- weedmaps2024_disp_clean[duplicated(weedmaps2024_disp_clean[, c("latitude", "longitude")]) |
                                             duplicated(weedmaps2024_disp_clean[, c("latitude", "longitude")], fromLast = TRUE), ]

## Still 11 observations that are some sort of duplicates, the address seem to be different, but similar, and this is true for all that are in the same city

#weedmaps2024_disp_clean <- weedmaps2024_disp_clean[!duplicated(weedmaps2024_disp_clean[, c("lat", "long_", "city")]), ]

weedmaps2024_disp_clean <- weedmaps2024_disp_clean[!duplicated(weedmaps2024_disp_clean[, c("latitude", "longitude", "phone_number")]), ]


# Check if there are remaining duplicates based on lat, long and address.
all_duplicates3 <- weedmaps2024_disp_clean[duplicated(weedmaps2024_disp_clean[, c("latitude", "longitude", "city")]) |
                                             duplicated(weedmaps2024_disp_clean[, c("latitude", "longitude", "city")], fromLast = TRUE), ]

#There are 6 dispensaries with same lat/long and city, but differentinformation so keeping them seaprate

dispensaries_state_2024 <- weedmaps2024_disp |>
  count(state, name = "ndisp") |>
  arrange(desc(ndisp))

dispensaries_state_2024$year <- 2024


dispensaries <- rbind(dispensaries_state_2017, dispensaries_state_2018,
                      dispensaries_state_2019, dispensaries_state_2020,
                      dispensaries_state_2021, dispensaries_state_2022,
                      dispensaries_state_2023, dispensaries_state_2024)


dispensaries_wide <- dispensaries %>%
  pivot_wider(
    names_from = year,     # column that will become new column names
    values_from = ndisp    # column that will fill the cell values
  )

ggplot(dispensaries, aes(x = year, y = ndisp, group = state, color = factor(state))) +
  geom_line() +
  geom_point() +
  labs(
    x = "Year",
    y = "Dispensaries (n)",
    color = "state"
  ) +
  theme_minimal()

write.csv(dispensaries, here("data", "2_intermediate", "dispensaries_2017_2024.csv"))


