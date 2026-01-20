library(tidyverse)

stores <- read_tsv("data/sklepy_raw.csv")
names(stores)

stores_clean <- stores %>%
  mutate(
    city = case_when(
      !is.na(`addr:city`)  ~ `addr:city`,
      !is.na(`addr:place`) ~ `addr:place`,
      TRUE                 ~ NA_character_
    )
  ) %>%
  filter(!is.na(city)) %>%
  select(osm_id = `@id`, brand, city)

write_csv(stores_clean, "data/all_chains_clean.csv")


teryt <- read_delim(
  "data/SIMC_Statystyczny.csv",
  delim = ";",
  locale = locale(decimal_mark = ",")
) %>%
  select(WOJ, POW, GMI, RODZ_GMI, NAZWA, SYMSTAT) %>%  
  mutate(
    city_clean = str_trim(NAZWA)
  )

pop <- read_delim(
  "data/ludn_raw.csv",  
  delim = ";",
  locale = locale(decimal_mark = ",")
) %>%
  rename(
    code = Kod,
    name = Nazwa,
    density = `ludność na 1 km2;2024;[osoba]`  
  ) %>%
  mutate(
    density = as.numeric(density),
    name_clean = str_replace_all(name, "[-\\(].*","") %>% str_trim()
  )
pop_clean <- pop %>%
  group_by(name_clean) %>%
  summarise(
    density = mean(density, na.rm = TRUE),
    .groups = "drop"
  )
cities_master <- teryt %>%
  left_join(pop_clean, by = c("city_clean" = "name_clean"))
cities_master <- cities_master %>%
  filter(!is.na(density))  
write_csv(cities_master, "data/cities_master.csv")

