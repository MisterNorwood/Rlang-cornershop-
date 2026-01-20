library(tidyverse)

stores_sf <- read_csv("data/skepy_raw.csv")

stores_clean <- stores_sf %>%
  filter(!is.na(addr.city) | !is.na(addr.place)) %>%
  mutate(city = coalesce(addr.city, addr.place)) %>%
  select(osm_id = osm_id, brand, city)

write_csv(stores_clean, "data/all_chains_clean.csv")
