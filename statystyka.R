# Analiza rozmieszczenia sklepów Żabka, Dino i Lewiatan w Polsce
# z uwzględnieniem gęstości zaludnienia

library(tidyverse)
library(ggplot2)
library(scales)

# 1. Wczytanie danych
stores_clean <- read_csv("data/all_chains_clean.csv") %>%
  mutate(city_clean = str_trim(city))

cities_master <- read_csv("data/miasta_master.csv") %>%
  mutate(
    city_clean = str_trim(city_clean),
    density = as.numeric(density)  # gęstość zaludnienia
  )

# -----------------------------
# 2. Agregacja liczby sklepów
# -----------------------------
shops_city_brand <- stores_clean %>%
  count(city_clean, brand, name = "shop_count")

shops_wide <- shops_city_brand %>%
  pivot_wider(
    names_from = brand,
    values_from = shop_count,
    values_fill = 0
  ) %>%
  mutate(total_shops = rowSums(across(c(Dino, Lewiatan, Żabka))))

# 3. Połączenie z gęstością
shops_density <- shops_wide %>%
  left_join(
    cities_master %>% select(city_clean, density),
    by = "city_clean"
  )

# 4. Przygotowanie danych do wykresów
shops_long <- shops_density %>%
  pivot_longer(
    cols = c(Dino, Lewiatan, Żabka),
    names_to = "brand",
    values_to = "shop_count"
  ) %>%
  mutate(
    density_bin = cut(
      density,
      breaks = c(0, 50, 100, 200, 500, 1000, Inf),
      labels = c("<50", "50-100", "100-200", "200-500", "500-1000", ">1000")
    )
  )

# 5. Top 100 miast według liczby sklepów
top_100_cities <- shops_density %>%
  slice_max(total_shops, n = 100) %>%  # wybór top 100 miast
  select(city_clean, total_shops, Dino, Lewiatan, Żabka, density)

top_100_long <- top_100_cities %>%
  pivot_longer(
    cols = c(Dino, Lewiatan, Żabka),
    names_to = "brand",
    values_to = "shop_count"
  ) %>%
  # kolumna do porządku w heatmap: brakujące density na -Inf
  mutate(density_for_order = if_else(is.na(density), -Inf, density))

# 6. Wykresy słupkowe dla Top 100 miast

# Liczba sklepów według miasta i marki
ggplot(top_100_long, aes(x = reorder(city_clean, total_shops), y = shop_count, fill = brand)) +
  geom_col() +
  coord_flip() +
  labs(
    x = "Miasto",
    y = "Liczba sklepów",
    fill = "Marka",
    title = "Top 100 miast według liczby sklepów"
  )

# Udział procentowy marek w Top 100 miast
ggplot(top_100_long, aes(x = reorder(city_clean, total_shops), y = shop_count, fill = brand)) +
  geom_col(position = "fill") +
  coord_flip() +
  scale_y_continuous(labels = percent_format()) +
  labs(
    x = "Miasto",
    y = "Udział sklepów (%)",
    fill = "Marka",
    title = "Udział marek w Top 100 miast"
  )

# 7. Liczba sklepów vs gęstość zaludnienia
ggplot(shops_long, aes(x = density, y = shop_count, color = brand)) +
  geom_point(alpha = 0.6) +
  geom_smooth(method = "loess", se = FALSE) +
  scale_x_log10() +
  labs(
    x = "Gęstość zaludnienia (osób/km², logarytm)",
    y = "Liczba sklepów",
    color = "Marka",
    title = "Obecność marek w zależności od gęstości zaludnienia miasta"
  )

# 8. Rozkład liczby sklepów według binów gęstości
ggplot(shops_long, aes(x = density_bin, y = shop_count, fill = brand)) +
  geom_boxplot() +
  labs(
    x = "Gęstość zaludnienia (osób/km²)",
    y = "Liczba sklepów",
    fill = "Marka",
    title = "Rozkład liczby sklepów według gęstości zaludnienia"
  ) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# 9. Heatmap dla Top 100 miast
ggplot(top_100_long, aes(x = brand, y = reorder(city_clean, density_for_order), fill = shop_count)) +
  geom_tile() +
  labs(
    x = "Marka",
    y = "Miasto",
    fill = "Liczba sklepów",
    title = "Top 100 miast: rozmieszczenie marek względem gęstości zaludnienia"
  ) +
  theme_minimal()
