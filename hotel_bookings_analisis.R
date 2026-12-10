# M2.859 - Visualización de datos (PEC 3)
# Script de análisis visual ampliado sobre hotel_bookings.csv
# Basado en el script inicial de la asignatura (hotel_bookings.R)

library(tidyverse)
library(lubridate)

# 1. Carga y depuración reproducible (119.390 -> 117.395)
hotels_raw <- readr::read_csv("hotel_bookings.csv", show_col_types = FALSE)

hotels <- hotels_raw %>%
  mutate(
    children = replace_na(children, 0),
    stays = stays_in_weekend_nights + stays_in_week_nights,
    guests = adults + children + babies,
    country = case_when(
      country == "CN" ~ "CHN",
      country == "TMP" ~ "TLS",
      country == "NULL" ~ NA_character_,
      TRUE ~ country
    ),
    origin = case_when(
      is.na(country) ~ "Sin país",
      country == "PRT" ~ "Portugal (PRT)",
      TRUE ~ "Internacional"
    )
  ) %>%
  filter(
    adults < 5,
    children < 5,
    babies < 5,
    adr > 0,
    adr < 1000,
    stays > 0,
    guests > 0
  )

# 2. Resumen global por hotel
resumen_hotel <- hotels %>%
  group_by(hotel) %>%
  summarise(
    n = n(),
    cancel_rate = round(mean(is_canceled) * 100, 2),
    adr_mean = round(mean(adr), 2),
    adr_median = round(median(adr), 2),
    lead_mean = round(mean(lead_time), 1),
    stays_mean = round(mean(stays), 2)
  )

# 3. Desagregación de la paradoja Non Refund x Portugal x Segmento
paradoja_non_refund <- hotels %>%
  filter(deposit_type == "Non Refund") %>%
  group_by(origin, market_segment) %>%
  summarise(
    n = n(),
    canceled = sum(is_canceled),
    cancel_rate = round(mean(is_canceled) * 100, 2),
    lead_mean = round(mean(lead_time), 1),
    .groups = "drop"
  ) %>%
  arrange(desc(n))

# 4. Curva real de antelación (aislando No Deposit)
curva_lead_time <- hotels %>%
  filter(deposit_type == "No Deposit", origin != "Sin país") %>%
  mutate(
    lead_bin = cut(
      lead_time,
      breaks = c(-1, 7, 30, 90, 180, 365, Inf),
      labels = c("0-7d", "8-30d", "31-90d", "91-180d", "181-365d", ">365d")
    )
  ) %>%
  group_by(origin, lead_bin) %>%
  summarise(n = n(), cancel_rate = round(mean(is_canceled) * 100, 2), .groups = "drop")

# 5. Señales de compromiso (peticiones especiales y huésped repetidor)
compromiso_sr <- hotels %>%
  group_by(total_of_special_requests) %>%
  summarise(n = n(), cancel_rate = round(mean(is_canceled) * 100, 2))

compromiso_rep <- hotels %>%
  group_by(is_repeated_guest) %>%
  summarise(n = n(), cancel_rate = round(mean(is_canceled) * 100, 2))
