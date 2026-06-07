# RetailForecastR
# Projekt końcowy R
#
# Autorki:
# Valentina Tortosa
# Ala Sabała
# Agata Delibes-Kozicka

#' @import dplyr
#' @import tidyr
#' @import ggplot2
#' @import lubridate
#' @importFrom magrittr %>%
NULL

######### DANE I PRZYGOTOWANIE ########

#' Wczytaj dane sprzedażowe
#'
#' @description Wczytuje i łączy dane sprzedażowe.
#'
#' @param train_path Plik train.csv
#' @param stores_path Plik stores.csv
#' @param holidays_path Plik holidays_events.csv
#'
#' @return Połączona ramka danych.
#'
#' @export

load_sales_data <- function(
    train_path,
    stores_path,
    holidays_path
) {

train <- readr::read_csv(train_path, show_col_types = FALSE) %>%
  mutate(date = as.Date(date))

stores <- readr::read_csv(stores_path, show_col_types = FALSE)

holidays <- readr::read_csv(holidays_path, show_col_types = FALSE) %>%
  mutate(date = as.Date(date)) %>%
  filter(transferred == FALSE) %>%
  mutate(is_holiday = 1) %>%
  select(date, is_holiday) %>%
  distinct(date, .keep_all = TRUE)

df <- train %>%
  left_join(stores, by = "store_nbr") %>%
  left_join(holidays, by = "date") %>%
  mutate(is_holiday = replace_na(is_holiday, 0))

df
}
#' Walidacja danych sprzedażowych
#'
#' @param df Dane sprzedażowe.
#'
#' @return Raport walidacji.
#'
#' @export


validate_sales_ts <- function(df) {

  report <- list()

  missing_vals <- df %>%
    summarise(across(everything(), ~sum(is.na(.)))) %>%
    pivot_longer(
      everything(),
      names_to = "kolumna",
      values_to = "liczba_NA"
    ) %>%
    filter(liczba_NA > 0)

  report$missing_values <- missing_vals

  duplicates <- df %>%
    group_by(date, store_nbr, family) %>%
    filter(n() > 1) %>%
    ungroup()

  report$duplicates_count <- nrow(duplicates)

  invalid_dates <- df %>%
    filter(date < as.Date("2000-01-01") | date > Sys.Date())

  report$invalid_dates <- nrow(invalid_dates)

  negative_sales <- df %>%
    filter(sales < 0)

  report$negative_sales_count <- nrow(negative_sales)

  q3 <- quantile(df$sales, 0.75, na.rm = TRUE)
  iqr_val <- IQR(df$sales, na.rm = TRUE)

  outliers <- df %>%
    filter(sales > q3 + 3 * iqr_val)

  report$outliers_count <- nrow(outliers)

  date_diffs <- df %>%
    select(date, store_nbr, family) %>%
    arrange(store_nbr, family, date) %>%
    group_by(store_nbr, family) %>%
    mutate(diff_days = as.numeric(date - lag(date))) %>%
    filter(!is.na(diff_days) & diff_days != 1) %>%
    ungroup()

  report$date_gaps <- nrow(date_diffs)

  report$summary <- tibble(
    sprawdzenie = c(
      "Brakujące wartości",
      "Duplikaty",
      "Nieprawidłowe daty",
      "Ujemna sprzedaż",
      "Outliers",
      "Luki w datach"
    ),
    wynik = c(
      ifelse(nrow(missing_vals) == 0, "OK", "PROBLEM"),
      ifelse(report$duplicates_count == 0, "OK", "PROBLEM"),
      ifelse(report$invalid_dates == 0, "OK", "PROBLEM"),
      ifelse(report$negative_sales_count == 0, "OK", "UWAGA"),
      ifelse(report$outliers_count < 100, "OK", "UWAGA"),
      ifelse(report$date_gaps == 0, "OK", "UWAGA")
    )
  )

  report
}
#' Czyszczenie danych sprzedażowych
#'
#' @param df Dane sprzedażowe.
#' @param sort Czy sortować dane.
#' @param aggregate_to Agregacja danych.
#' @param fill_method Metoda uzupełniania braków.
#'
#' @return Wyczyszczone dane.
#'
#' @export
clean_sales_ts <- function(
    df,
    sort = TRUE,
    aggregate_to = NULL,
    fill_method = "linear"
) {


  df <- df %>%
    group_by(
      date,
      store_nbr,
      family,
      city,
      state,
      type,
      cluster,
      is_holiday
    ) %>%
    summarise(
      sales = sum(sales, na.rm = TRUE),
      onpromotion = sum(onpromotion, na.rm = TRUE),
      .groups = "drop"
    )

  if (fill_method == "linear") {

    df <- df %>%
      group_by(store_nbr, family) %>%
      arrange(date) %>%
      mutate(sales = zoo::na.approx(sales, na.rm = FALSE)) %>%
      mutate(sales = replace_na(sales, 0)) %>%
      ungroup()

  } else if (fill_method == "zero") {

    df <- df %>%
      mutate(sales = replace_na(sales, 0))

  } else if (fill_method == "forward") {

    df <- df %>%
      group_by(store_nbr, family) %>%
      arrange(date) %>%
      mutate(sales = zoo::na.locf(sales, na.rm = FALSE)) %>%
      mutate(sales = replace_na(sales, 0)) %>%
      ungroup()
  }

  if (sort) {
    df <- df %>%
      arrange(store_nbr, family, date)
  }

  if (!is.null(aggregate_to)) {

    if (aggregate_to == "week") {

      df <- df %>%
        mutate(date = floor_date(date, "week")) %>%
        group_by(date, store_nbr, family, city, state, type, cluster) %>%
        summarise(
          sales = sum(sales, na.rm = TRUE),
          onpromotion = sum(onpromotion, na.rm = TRUE),
          is_holiday = max(is_holiday, na.rm = TRUE),
          .groups = "drop"
        )

    } else if (aggregate_to == "month") {

      df <- df %>%
        mutate(date = floor_date(date, "month")) %>%
        group_by(date, store_nbr, family, city, state, type, cluster) %>%
        summarise(
          sales = sum(sales, na.rm = TRUE),
          onpromotion = sum(onpromotion, na.rm = TRUE),
          is_holiday = max(is_holiday, na.rm = TRUE),
          .groups = "drop"
        )
    }
  }

  df
}

######### ANALIZA I METRYKI ########

#' Obliczanie metryk sprzedażowych
#'
#' @param df Dane sprzedażowe.
#' @param group_by_vars Zmienne grupujące.
#' @param ma_window Okno średniej kroczącej.
#'
#' @return Metryki sprzedaży.
#'
#' @export

compute_sales_metrics <- function(
    df,
    group_by_vars = c("store_nbr", "family"),
    ma_window = 7
) {

  metrics_agg <- df %>%
    group_by(across(all_of(group_by_vars))) %>%
    summarise(
      sprzedaz_calkowita = sum(sales, na.rm = TRUE),
      sprzedaz_srednia = mean(sales, na.rm = TRUE),
      sprzedaz_mediana = median(sales, na.rm = TRUE),
      sprzedaz_max = max(sales, na.rm = TRUE),
      sprzedaz_min = min(sales, na.rm = TRUE),

      zmiennosc_cv = ifelse(
        mean(sales, na.rm = TRUE) > 0,
        (sd(sales, na.rm = TRUE) / mean(sales, na.rm = TRUE)) * 100,
        NA
      ),

      udzial_promocji_pct = mean(onpromotion > 0, na.rm = TRUE) * 100,

      sprzedaz_z_promocja = mean(
        sales[onpromotion > 0],
        na.rm = TRUE
      ),

      sprzedaz_bez_promocji = mean(
        sales[onpromotion == 0],
        na.rm = TRUE
      ),

      efekt_promocji_pct = (
        (
          mean(sales[onpromotion > 0], na.rm = TRUE) /
            mean(sales[onpromotion == 0], na.rm = TRUE)
        ) - 1
      ) * 100,

      udzial_swiat_pct = mean(is_holiday, na.rm = TRUE) * 100,

      sprzedaz_swieta = mean(
        sales[is_holiday == 1],
        na.rm = TRUE
      ),

      sprzedaz_robocze = mean(
        sales[is_holiday == 0],
        na.rm = TRUE
      ),

      trend_ostatni_miesiac = {
        n <- n()

        if (n >= 60) {
          ostatnie_30 <- tail(sales, 30)
          poprzednie_30 <- sales[(n - 59):(n - 30)]

          (
            mean(ostatnie_30, na.rm = TRUE) /
              mean(poprzednie_30, na.rm = TRUE) - 1
          ) * 100

        } else {
          NA_real_
        }
      },

      n_obserwacji = n(),
      data_poczatek = min(date, na.rm = TRUE),
      data_koniec = max(date, na.rm = TRUE),

      .groups = "drop"

    )

  metrics_ts <- df %>%
    arrange(across(all_of(c(group_by_vars, "date")))) %>%
    group_by(across(all_of(group_by_vars))) %>%
    mutate(
      srednia_kroczaca = zoo::rollmean(
        sales,
        k = ma_window,
        fill = NA,
        align = "right"
      ),

      zmiana_do_poprzedniego = (
        sales / lag(sales) - 1
      ) * 100,

      sprzedaz_narastajaco = cumsum(sales)

    ) %>%
    ungroup()

  list(
    metryki_agregowane = metrics_agg,
    szereg_z_metrykami = metrics_ts
  )
}
  #' Wizualizacja trendów sprzedaży
  #'
  #' @description
  #' Tworzy wykresy sprzedaży i porównania wybranych kategorii.
  #'
  #' @param df Dane sprzedażowe.
  #' @param store_filter Filtr sklepu.
  #' @param family_filter Filtr kategorii.
  #' @param save_plots Czy zapisać wykresy.
  #' @param output_dir Folder zapisu wykresów.
  #'
  #' @return Lista wykresów.
  #'
  #' @export
  plot_sales_trends <- function(
    df,
    store_filter = NULL,
    family_filter = NULL,
    save_plots = FALSE,
    output_dir = "wykresy/"
  ) {

    df_plot <- df

    if (!is.null(store_filter)) {
      df_plot <- df_plot %>%
        filter(store_nbr %in% store_filter)
    }

    if (!is.null(family_filter)) {
      df_plot <- df_plot %>%
        filter(family %in% family_filter)
    }

    df_daily <- df_plot %>%
      group_by(date) %>%
      summarise(
        sales = sum(sales, na.rm = TRUE),
        .groups = "drop"
      )

    plots <- list()

    plots$trend <- ggplot(df_daily, aes(x = date, y = sales)) +
      geom_line(
        color = "#2C7BB6",
        linewidth = 0.6,
        alpha = 0.8
      ) +
      geom_smooth(
        method = "loess",
        color = "#D7191C",
        se = TRUE,
        span = 0.3,
        linewidth = 1.2
      ) +
      scale_y_continuous(labels = scales::comma) +
      scale_x_date(
        date_labels = "%b %Y",
        date_breaks = "3 months"
      ) +
      labs(
        title = "Trend sprzedaży w czasie",
        subtitle = "Sprzedaż i trend LOESS",
        x = "Data",
        y = "Sprzedaż",
        caption = "Kaggle Store Sales Dataset"
      ) +
      theme_minimal(base_size = 12) +
      theme(
        axis.text.x = element_text(angle = 45, hjust = 1),
        plot.title = element_text(face = "bold"),
        panel.grid.minor = element_blank()
      )

    df_family <- df_plot %>%
      group_by(family) %>%
      summarise(
        sprzedaz_total = sum(sales, na.rm = TRUE),
        .groups = "drop"
      ) %>%
      arrange(desc(sprzedaz_total)) %>%
      slice_head(n = 10) %>%
      mutate(family = reorder(family, sprzedaz_total))

    plots$top_categories <- ggplot(
      df_family,
      aes(x = family, y = sprzedaz_total, fill = sprzedaz_total)
    ) +
      geom_col(show.legend = FALSE) +
      scale_fill_gradient(
        low = "#AED6F1",
        high = "#1A5276"
      ) +
      scale_y_continuous(labels = scales::comma) +
      coord_flip() +
      labs(
        title = "Top 10 kategorii produktów",
        x = "Kategoria",
        y = "Łączna sprzedaż"
      ) +
      theme_minimal(base_size = 12) +
      theme(
        plot.title = element_text(face = "bold")
      )

    df_promo <- df_plot %>%
      mutate(
        promocja = ifelse(
          onpromotion > 0,
          "Z promocją",
          "Bez promocji"
        )
      )

    plots$promotion_effect <- ggplot(
      df_promo,
      aes(x = log1p(sales), fill = promocja)
    ) +
      geom_density(alpha = 0.5) +
      scale_fill_manual(
        values = c(
          "Z promocją" = "#E74C3C",
          "Bez promocji" = "#3498DB"
        )
      ) +
      labs(
        title = "Sprzedaż z promocją i bez promocji",
        x = "Sprzedaż (log1p)",
        y = "Gęstość",
        fill = "Typ dnia"
      ) +
      theme_minimal(base_size = 12) +
      theme(
        plot.title = element_text(face = "bold")
      )

    df_monthly <- df_plot %>%
      mutate(
        miesiac = month(date, label = TRUE, abbr = FALSE),
        rok = factor(year(date))
      ) %>%
      group_by(miesiac, rok) %>%
      summarise(
        sales = mean(sales, na.rm = TRUE),
        .groups = "drop"
      )

    plots$seasonality <- ggplot(
      df_monthly,
      aes(
        x = miesiac,
        y = sales,
        color = rok,
        group = rok
      )
    ) +
      geom_line(linewidth = 1) +
      geom_point(size = 2) +
      scale_y_continuous(labels = scales::comma) +
      scale_color_brewer(palette = "Set2") +
      labs(
        title = "Sezonowość sprzedaży",
        x = "Miesiąc",
        y = "Średnia sprzedaż",
        color = "Rok"
      ) +
      theme_minimal(base_size = 12) +
      theme(
        axis.text.x = element_text(angle = 45, hjust = 1),
        plot.title = element_text(face = "bold")
      )

    if (save_plots) {

      if (!dir.exists(output_dir)) {
        dir.create(output_dir, recursive = TRUE)
      }

      for (name in names(plots)) {

        filepath <- file.path(
          output_dir,
          paste0(name, ".png")
        )

        ggsave(
          filepath,
          plot = plots[[name]],
          width = 10,
          height = 6,
          dpi = 150
        )
      }

    }

    plots
  }

  ########## ANALIZA BIZNESOWA #########

  #' Analiza danych z filtrowaniem
  #'
  #' @description
  #' Filtruje dane i oblicza metryki oraz wykresy dla wybranego zakresu.
  #'
  #' @param df Dane sprzedażowe.
  #' @param city Miasto.
  #' @param state Stan.
  #' @param store_type Typ sklepu.
  #' @param date_from Data początkowa.
  #' @param date_to Data końcowa.
  #' @param ... Dodatkowe parametry dla compute_sales_metrics().
  #'
  #' @return Lista wyników analizy.
  #'
  #' @export

  sales_ts_logic <- function(
    df,
    city = NULL,
    state = NULL,
    store_type = NULL,
    date_from = NULL,
    date_to = NULL,
    ...
  ) {

    df_filtered <- df

    if (!is.null(city)) {
      df_filtered <- df_filtered %>%
        filter(.data$city %in% city)
    }

    if (!is.null(state)) {
      df_filtered <- df_filtered %>%
        filter(.data$state %in% state)
    }

    if (!is.null(store_type)) {
      df_filtered <- df_filtered %>%
        filter(.data$type %in% store_type)
    }

    if (!is.null(date_from)) {
      df_filtered <- df_filtered %>%
        filter(date >= as.Date(date_from))
    }

    if (!is.null(date_to)) {
      df_filtered <- df_filtered %>%
        filter(date <= as.Date(date_to))
    }

    if (nrow(df_filtered) == 0) {
      stop("Po zastosowaniu filtrów nie pozostały żadne dane.")
    }

    metryki <- compute_sales_metrics(
      df_filtered,
      ...
    )

    wykresy <- plot_sales_trends(
      df_filtered
    )

    list(
      dane_przefiltrowane = df_filtered,
      metryki = metryki,
      wykresy = wykresy,
      parametry_filtrowania = list(
        city = city,
        state = state,
        store_type = store_type,
        date_from = date_from,
        date_to = date_to
      )
    )
  }
  #' Podsumowanie biznesowe
  #'
  #' @description
  #' Tworzy podsumowanie najważniejszych wyników sprzedażowych.
  #'
  #' @param df Dane sprzedażowe.
  #' @param ostatni_okres_dni Liczba dni analizowanego okresu.
  #'
  #' @return Lista z wynikami analizy.
  #'
  #' @export
  create_management_summary <- function(
    df,
    ostatni_okres_dni = 30
  ) {

    max_date <- max(df$date, na.rm = TRUE)

    date_ostatni_start <- max_date - days(ostatni_okres_dni)

    date_poprzedni_start <- max_date -
      days(2 * ostatni_okres_dni)

    df_ostatni <- df %>%
      filter(date > date_ostatni_start)

    df_poprzedni <- df %>%
      filter(
        date > date_poprzedni_start &
          date <= date_ostatni_start
      )

    summary_list <- list()

    sklepy_ranking <- df_ostatni %>%
      group_by(
        store_nbr,
        city,
        state,
        type
      ) %>%
      summarise(
        sprzedaz_total = sum(
          sales,
          na.rm = TRUE
        ),
        .groups = "drop"
      ) %>%
      arrange(desc(sprzedaz_total))

    summary_list$najlepszy_sklep <-
      sklepy_ranking %>%
      slice(1)

    summary_list$najgorszy_sklep <-
      sklepy_ranking %>%
      slice(n())

    sprzedaz_ostatni <- df_ostatni %>%
      group_by(family) %>%
      summarise(
        s_ost = sum(sales, na.rm = TRUE),
        .groups = "drop"
      )

    sprzedaz_poprzedni <- df_poprzedni %>%
      group_by(family) %>%
      summarise(
        s_pop = sum(sales, na.rm = TRUE),
        .groups = "drop"
      )

    wzrost_kategorii <- sprzedaz_ostatni %>%
      left_join(
        sprzedaz_poprzedni,
        by = "family"
      ) %>%
      mutate(
        s_pop = replace_na(s_pop, 0),

        zmiana_pct = ifelse(
          s_pop > 0,
          ((s_ost / s_pop) - 1) * 100,
          NA
        )

      ) %>%
      filter(!is.na(zmiana_pct)) %>%
      arrange(desc(zmiana_pct))
    summary_list$najszybciej_rosnaca_kategoria <- wzrost_kategorii %>%
      filter(zmiana_pct > 0) %>%
      slice(1)

    summary_list$najwiekszy_spadek_kategoria <- wzrost_kategorii %>%
      filter(zmiana_pct < 0) %>%
      arrange(zmiana_pct) %>%
      slice(1)

    summary_list$srednia_ostatni_okres <- df_ostatni %>%
      summarise(
        srednia_dzienna = mean(sales, na.rm = TRUE),
        suma_total = sum(sales, na.rm = TRUE),
        n_dni = n_distinct(date)
      )

    summary_list$efekt_promocji_ostatni <- df_ostatni %>%
      mutate(
        typ = ifelse(
          onpromotion > 0,
          "z_promocja",
          "bez_promocji"
        )
      ) %>%
      group_by(typ) %>%
      summarise(
        srednia_sprzedaz = mean(sales, na.rm = TRUE),
        .groups = "drop"
      )

    sklepy_wzrost <- df_ostatni %>%
      group_by(store_nbr) %>%
      summarise(
        s_ost = sum(sales, na.rm = TRUE),
        .groups = "drop"
      ) %>%
      left_join(
        df_poprzedni %>%
          group_by(store_nbr) %>%
          summarise(
            s_pop = sum(sales, na.rm = TRUE),
            .groups = "drop"
          ),
        by = "store_nbr"
      ) %>%
      mutate(
        wzrost_pct = ifelse(
          s_pop > 0,
          ((s_ost / s_pop) - 1) * 100,
          NA
        )
      ) %>%
      filter(!is.na(wzrost_pct)) %>%
      arrange(desc(wzrost_pct)) %>%
      slice_head(n = 5)

    summary_list$top5_sklepy_wzrost <- sklepy_wzrost

    return(summary_list)
  }

  ###### PROGNOZOWANIE #######

  #' Prognozowanie sprzedaży
  #'
  #' @description
  #' Tworzy prognozy sprzedaży metodą ARIMA i Prophet.
  #'
  #' @param df Dane sprzedażowe.
  #' @param store_nbr_filter Numer sklepu.
  #' @param family_filter Kategoria produktów.
  #' @param h Horyzont prognozy.
  #' @param use_prophet Czy używać modelu Prophet.
  #'
  #' @return Wyniki prognozowania.
  #'
  #' @export

  create_prognosis <- function(df, store_nbr_filter = 1, family_filter = "GROCERY I",
                              h = 30, use_prophet = FALSE) {

  df_ts <- df %>%
    filter(store_nbr == store_nbr_filter & family == family_filter) %>%
    arrange(date) %>%
    select(date, sales)

  if (nrow(df_ts) < 100) {
    stop("Za mało danych do prognozowania (minimum 100 obserwacji).")
  }

  sales_ts <- ts(df_ts$sales, frequency = 7)  # Sezonowość tygodniowa


  arima_model <- forecast::auto.arima(
    sales_ts,
    seasonal = TRUE,        # Modeluj sezonowość
    stepwise = TRUE,        # Szybsze dopasowanie (stepwise selection)
    approximation = TRUE,   # Szybsze obliczenia dla dużych zbiorów
    trace = FALSE           # Nie wyświetlaj wszystkich testowanych modeli
  )


  arima_forecast <- forecast::forecast(arima_model, h = h)

  future_dates <- seq(max(df_ts$date) + 1, by = "day", length.out = h)

  df_arima <- tibble(
    date      = future_dates,
    progn_arima = as.numeric(arima_forecast$mean),        # Wartość prognozowana
    arima_lo95  = as.numeric(arima_forecast$lower[, 2]),  # Dolna granica 95% CI
    arima_hi95  = as.numeric(arima_forecast$upper[, 2])   # Górna granica 95% CI
  ) %>%
    mutate(progn_arima = pmax(0, progn_arima))  # Sprzedaż nie może być ujemna

  df_prophet_result <- NULL

  if (use_prophet) {
    if (!requireNamespace("prophet", quietly = TRUE)) {
      use_prophet <- FALSE
    }
  }

  if (use_prophet) {

    df_prophet_input <- df_ts %>%
      rename(ds = date, y = sales)

    prophet_model <- prophet::prophet(
      df_prophet_input,
      yearly.seasonality = TRUE,
      weekly.seasonality = TRUE,
      daily.seasonality  = FALSE,
      seasonality.mode   = "multiplicative",  # Sezonowość multiplikatywna (lepiej dla sprzedaży)
      verbose = FALSE
    )

    future_df <- prophet::make_future_dataframe(
      prophet_model,
      periods = h,        # Liczba dni do prognozowania
      freq = "day"
    )

    prophet_forecast <- predict(prophet_model, future_df)

    df_prophet_result <- prophet_forecast %>%
      filter(as.Date(ds) > max(df_ts$date)) %>%
      select(
        date      = ds,
        progn_prophet = yhat,      # Prognoza
        prophet_lo95  = yhat_lower, # Dolna granica 95% CI
        prophet_hi95  = yhat_upper  # Górna granica 95% CI
      ) %>%
      mutate(
        date = as.Date(date),
        progn_prophet = pmax(0, progn_prophet)  # Nie pozwalamy na ujemne wartości
      )

  }


  df_hist <- df_ts %>%
    filter(date > max(date) - 90)

  df_prognoza <- df_arima

  if (!is.null(df_prophet_result)) {
    df_prognoza <- df_arima %>%
      left_join(df_prophet_result, by = "date")
  }

  p_prognoza <- ggplot() +
    geom_line(data = df_hist, aes(x = date, y = sales, color = "Dane historyczne"),
              linewidth = 0.8) +

    geom_ribbon(data = df_prognoza,
                aes(x = date, ymin = arima_lo95, ymax = arima_hi95),
                fill = "#E74C3C", alpha = 0.2) +
    geom_line(data = df_prognoza,
              aes(x = date, y = progn_arima, color = "ARIMA"),
              linewidth = 1.2, linetype = "dashed") +

    scale_color_manual(
      values = c("Dane historyczne" = "#2C3E50",
                 "ARIMA" = "#E74C3C",
                 "Prophet" = "#27AE60"),
      name = "Seria"
    ) +
    scale_y_continuous(labels = scales::comma) +
    labs(
      title = sprintf("Prognoza sprzedaży: Sklep %d | Kategoria: %s",
                      store_nbr_filter, family_filter),
      subtitle = sprintf("Horyzont prognozy: %d dni | Szare pasmo = 95%% przedział ufności", h),
      x = "Data",
      y = "Sprzedaż"
    ) +
    theme_minimal(base_size = 12) +
    theme(
      plot.title = element_text(face = "bold"),
      legend.position = "bottom"
    )

  if (!is.null(df_prophet_result)) {
    p_prognoza <- p_prognoza +
      geom_ribbon(data = df_prognoza,
                  aes(x = date, ymin = prophet_lo95, ymax = prophet_hi95),
                  fill = "#27AE60", alpha = 0.2) +
      geom_line(data = df_prognoza,
                aes(x = date, y = progn_prophet, color = "Prophet"),
                linewidth = 1.2, linetype = "dotdash")
  }

  p_prognoza <- p_prognoza +
    geom_vline(xintercept = as.numeric(max(df_ts$date)),
               linetype = "solid", color = "gray50", linewidth = 0.8) +
    annotate("text", x = max(df_ts$date), y = max(df_hist$sales) * 0.9,
             label = "Koniec danych →", hjust = -0.1, size = 3.5, color = "gray40")


  return(list(
    dane_historyczne  = df_ts,
    prognoza_arima    = df_arima,
    prognoza_prophet  = df_prophet_result,
    model_arima       = arima_model,
    wykres_prognoza   = p_prognoza
  ))
}
