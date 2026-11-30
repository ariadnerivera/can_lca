library(httr)
library(jsonlite)
library(dplyr)


#https://www.census.gov/data/developers/data-sets/cbp-zbp/cbp-api.html

#code corresponding to Religious, Grantmaking, Civic, Professional, and Similar Organizations
naics_code <- "813"
years <- 2018:2023

social_organizations <- lapply(years, function(yr) {
  cbp_url <- paste0("https://api.census.gov/data/", yr, "/cbp")
  
  params <- list(get       = "EMP,ESTAB,NAICS2017_LABEL,NAME",
                 `for`     = "state",
                 NAICS2017 = naics_code)
  
  resp <- GET(cbp_url, query = params)
  stop_for_status(resp)
  
  raw_tbl <- fromJSON(content(resp, "text", encoding = "UTF-8"))
  df      <- as.data.frame(raw_tbl[-1, ], stringsAsFactors = FALSE)
  names(df) <- raw_tbl[1, ]
  
  df$year <- yr
  df
})


cbp_2018_2023 <- bind_rows(social_organizations)

cbp_2018_2023_state <- subset(cbp_2018_2023, state < 60)

n_distinct(cbp_2018_2023_state$state)


write_csv(cbp_2018_2023_state, here("data", "2_intermediate", "socialorganizations.csv"))




