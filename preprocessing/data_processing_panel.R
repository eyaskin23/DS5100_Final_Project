library(tidyverse)
library(readr)
library(tidyr)
library(stringr)

setwd("~/Desktop/Northeastern Classes - Programming/DS 5110/Project/Project Data")

rates <- read_csv("rates.csv")
opioid <- read_csv("County Opioid Dispensing Rates.csv")
socioeconomic_county <- read_csv("socioeconomic_county.csv")

ses <- socioeconomic_county %>%
  mutate(county_fips = str_pad(as.character(GEOID), 5, pad = "0"),
         pov_rate = pov_belowE / pov_univE,
         unemp_rate = unemployedE / labor_forceE,
         snap_share = snap_householdsE / total_householdsE,
         renter_share = renter_occE / occupied_housingE) %>%
  select(year, county_fips, med_hh_incE, per_capE, median_ageE, popE,
         pov_rate, unemp_rate, snap_share, renter_share)

write_csv(ses, "ses.csv")

crosswalk <- socioeconomic_county %>%
  distinct(GEOID, NAME) %>%
  transmute(county_fips = str_pad(as.character(GEOID), 5, pad = "0"),
            county_name = NAME)

dispensing <- opioid %>%
  transmute(
    year = Year,
    county_name = paste(COUNTY_NAME, STATE_NAME, sep = ", "),
    state = STATE_ABBREV,
    dispensing_rate = suppressWarnings(as.numeric(`Opioid Dispensing Rate`)),  # "Data unavailable" -> NA
    dispensing_bin = `Opioid Dispensing Rate (per 100 persons)`
  ) %>%
  left_join(crosswalk, by = "county_name")


classes <- rates %>%
  filter(!is.na(county_fips)) %>%
  mutate(county_fips = str_pad(as.character(county_fips), 5, pad = "0"),
         class = case_when(str_detect(Gnrc_Name, "^Buprenorphine") ~ "buprenorphine",
                           Gnrc_Name == "Methadone Hcl" ~ "methadone",
                           Gnrc_Name == "Naloxone Hcl" ~ "naloxone")) %>%
  filter(!is.na(class)) %>%
  group_by(year, county_fips, class) %>%
  summarise(across(c(total_claims, total_30day_fills, total_day_supply, total_cost), sum),
            .groups = "drop")

panel <- dispensing %>%
  select(year, county_fips, state, dispensing_rate) %>%
  crossing(class = c("buprenorphine", "methadone", "naloxone")) %>%
  left_join(classes, by = c("year", "county_fips", "class")) %>%
  left_join(ses, by = c("year", "county_fips")) %>%
  mutate(present = as.integer(!is.na(total_claims)),
         claims_per_100k = total_claims / popE * 100000,
         cost_per_claim  = total_cost / total_claims)

write_csv(panel, "panel.csv")
