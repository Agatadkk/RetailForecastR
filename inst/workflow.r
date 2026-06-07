#### WORKFLOW - RetailForecastR #####

source("R/retail_analytics_functions.R")

TRAIN_PATH <- "inst/extdata/train.csv"
STORES_PATH <- "inst/extdata/stores.csv"
HOLIDAYS_PATH <- "inst/extdata/holidays_events.csv"

#1.Wczytanie danych

df_raw <- load_sales_data(
  train_path = TRAIN_PATH,
  stores_path = STORES_PATH,
  holidays_path = HOLIDAYS_PATH
)

#2.Walidacja

raport_walidacji <- validate_sales_ts(df_raw)

#3.Czyszczenie danych

df_clean <- clean_sales_ts(
  df = df_raw,
  sort = TRUE,
  aggregate_to = NULL,
  fill_method = "linear"
)

#4.Metryki biznesowe

wyniki_metryk <- compute_sales_metrics(
  df = df_clean,
  group_by_vars = c("store_nbr", "family"),
  ma_window = 7
)

head(wyniki_metryk$metryki_agregowane)

#5.Wizualizacje

wykresy <- plot_sales_trends(
  df = df_clean,
  save_plots = TRUE,
  output_dir = "wykresy/"
)

print(wykresy$trend)

#6.Analiza filtrowana

wyniki_quito <- sales_ts_logic(
  df = df_clean,
  city = "Quito",
  date_from = "2015-01-01",
  date_to = "2017-12-31"
)

#7.Podsumowanie biznesowe

podsumowanie <- create_management_summary(
  df = df_clean,
  ostatni_okres_dni = 30
)

podsumowanie$najlepszy_sklep
podsumowanie$najszybciej_rosnaca_kategoria

#8.Prognozowanie

prognoza <- create_prognosis(
  df = df_clean,
  store_nbr_filter = 1,
  family_filter = "GROCERY I",
  h = 60,
  use_prophet = TRUE
)

print(prognoza$wykres_prognoza)

head(prognoza$prognoza_arima)
