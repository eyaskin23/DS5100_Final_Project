library(dplyr)
library(stringr)
library(readr)
library(tigris)
library(sf)
library(tidygeocoder)
library(tidyr)
library(tidycensus)
library(purrr)

# setwd("~/Desktop/Northeastern Classes - Programming/DS 5110/Project/Project Data/Medicare Part D for Naloxone:Buprenorphine:Methadone Rates")
setwd("~/Desktop/Northeastern Classes - Programming/DS 5110/Project/Project Data")
options(tigris_use_cache = TRUE)

dt_2019 <- read_csv("Medicare_Part_D_Prescribers_by_Provider_and_Drug_2019.csv")
dt_2020 <- read_csv("Medicare_Part_D_Prescribers_by_Provider_and_Drug_2020.csv")
dt_2021 <- read_csv("Medicare_Part_D_Prescribers_by_Provider_and_Drug_2021.csv")
dt_2022 <- read_csv("Medicare_Part_D_Prescribers_by_Provider_and_Drug_2022.csv")
dt_2023 <- read_csv("Medicare_Part_D_Prescribers_by_Provider_and_Drug_2023.csv")
dt_2024 <- read_csv("Medicare_Part_D_Prescribers_by_Provider_and_Drug_2024.csv")

nal_bup_all <- bind_rows(
  "2019" = dt_2019,
  "2020" = dt_2020,
  "2021" = dt_2021,
  "2022" = dt_2022,
  "2023" = dt_2023,
  "2024" = dt_2024,
  .id = "year"
) %>%
  mutate(year = as.integer(year))

# write_csv(nal_bup_all, "nal_bup_all.csv")

m_2019 <- read_csv("methadone_2019.csv")
m_2020 <- read_csv("methadone_2020.csv")
m_2021 <- read_csv("methadone_2021.csv")
m_2022 <- read_csv("methadone_2022.csv")
m_2023 <- read_csv("methadone_2023.csv")
m_2024 <- read_csv("methadone_2024.csv")

meth_all <- bind_rows(
  "2019" = m_2019,
  "2020" = m_2020,
  "2021" = m_2021,
  "2022" = m_2022,
  "2023" = m_2023,
  "2024" = m_2024,
  .id = "year"
) %>%
  mutate(year = as.integer(year))

# write_csv(meth_all, "meth_all.csv")

# nal_bup_all <- read_csv("~/Desktop/Northeastern Classes - Programming/DS 5110/Project/Project Data/nal_bup_all.csv")

meth_nal_bup_all <- rbind(meth_all, nal_bup_all)
# write_csv(meth_nal_bup_all, "meth__nal_bup_all.csv")

# Add county and zip code to methadone, naloxone, nuprenephrine dataset
npis <- read_csv("npi_lookup.csv") %>%
  select(Prscrbr_NPI, zip5) %>%
  distinct(Prscrbr_NPI, .keep_all = TRUE)

zip_county <- read_csv("zip_lookup.csv", , col_types = cols(.default = "c")) %>%
  filter(nchar(geoid) >= 4) %>%
  mutate(
    zip = str_pad(zip, width = 5, side = "left", pad = "0"),
    geoid = str_pad(geoid, width = 5, side = "left", pad = "0"),
    tot_ratio = as.numeric(tot_ratio)
  ) %>%
  group_by(zip) %>%
  slice_max(tot_ratio, n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  transmute(zip5 = zip, county_fips = geoid, zip_county_ratio = tot_ratio)

main <- meth_nal_bup_all %>%
  left_join(npis, by = "Prscrbr_NPI") %>%
  left_join(zip_county, by = "zip5") %>%
  mutate(
    # does the county's state agree with the prescriber's state?
    county_state_match = substr(county_fips, 1, 2) == Prscrbr_State_FIPS
  )


# nchar(zip_county$zip5) |> table() # should all be 5
# nchar(zip_county$county_fips) |> table() # should all be 5
# sum(is.na(main$county_fips)) 
# 
# mean(is.na(main$zip5)) # share with no ZIP
# mean(is.na(main$county_fips)) # share with no county
# mean(!main$county_state_match, na.rm = TRUE) # share where the states disagree

counties <- map_dfr(2019:2024, function(y) {
  get_acs(
    geography = "county",
    variables = "B01003_001",   # total population
    year = y,
    survey = "acs5"
  ) %>%
    mutate(year = y)
}) %>%
  select(GEOID, year, county_name = NAME, population = estimate)

main <- main %>%
  left_join(counties, by = c("county_fips" = "GEOID", "year" = "year"))

main <- main %>%
  separate_wider_delim(
    cols = county_name,
    delim = ", ",
    names = c("county", "state_name"),
    cols_remove = FALSE
  )

# write_csv(main, "main.csv")

rates <- main %>%
  group_by(year, Gnrc_Name, county_fips) %>%
  summarize(
    # sums
    total_claims = sum(Tot_Clms, na.rm = TRUE),
    total_30day_fills = sum(Tot_30day_Fills, na.rm = TRUE),
    total_day_supply = sum(Tot_Day_Suply, na.rm = TRUE),
    total_cost = sum(Tot_Drug_Cst, na.rm = TRUE),
    
    # county-level identifiers 
    county_name = first(county_name),
    county = first(county),
    state_name = first(state_name),
    population = first(population),
    Prscrbr_State_Abrvtn = first(Prscrbr_State_Abrvtn),
    Prscrbr_State_FIPS = first(Prscrbr_State_FIPS),
    
    # zip5 varies within a county, so collapse it
    n_zips = n_distinct(zip5),
    zip = paste(sort(unique(zip5)), collapse = ", "),
    
    .groups = "drop"
  ) %>%
  mutate(
    claims_per_100k = total_claims / population * 100000,
    fills_per_100k = total_30day_fills / population * 100000,
    day_supply_per_100k = total_day_supply / population * 100000,
    cost_per_100k = total_cost / population * 100000,
    cost_per_claim = total_cost / total_claims,
    cost_per_fill = total_cost / total_30day_fills,
    cost_per_day = total_cost / total_day_supply
  )

# write_csv(rates, "rates.csv")

# colSums(is.na(rates))
