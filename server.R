#install.packages(c("shiny", "ggplot2", "dplyr", "DT", "tidyr", "reshape2", "sf", "rnaturalearth", "rnaturalearthdata"))54
library(shiny)
library(ggplot2)
library(dplyr)
library(DT)
library(tidyr)
library(reshape2)
library(sf)
library(rnaturalearth)
library(rnaturalearthdata)

# Wczytanie i przygotowanie danych (wykonywane raz przy starcie)
df <- read.csv("Air_Quality_Data_with_state.csv")
df$date <- as.Date(df$date)
df$AQI_Category <- factor(df$AQI_Category, 
                          levels = c("Good", "Moderate", "Unhealthy for Sensitive Groups", 
                                     "Unhealthy", "Very Unhealthy", "Hazardous"))

# Pobranie geometrii stanów USA
states_sf <- ne_download(scale = 110, type = "states", category = "cultural", returnclass = "sf")
usa_states_geom <- states_sf %>% filter(admin == "United States of America")

#--------------------------------------------------------------

# --- MODEL ARTIFACTS (loaded once at startup) ---
# NOTE: Update these paths to match your saved artifacts folders
model_paths <- list(
  "Drzewo regresyjne (rpart)" = file.path("models", "rpart_aqi_tomorrow_grid_2023plus"),
  "Las losowy (ranger)"       = file.path("models", "ranger_aqi_tomorrow_grid_2023plus")
)

load_model_artifacts <- function(model_dir) {
  # Read artifacts needed for plotting/metrics
  list(
    tuning   = readRDS(file.path(model_dir, "tuning_results.rds")),
    best     = readRDS(file.path(model_dir, "best_tune.rds")),
    metrics  = readRDS(file.path(model_dir, "holdout_metrics.rds")),
    preds    = readRDS(file.path(model_dir, "holdout_predictions.rds")),
    varimp   = readRDS(file.path(model_dir, "varimp_importance.rds"))
  )
}

#-------------------------------------------------------------



server <- function(input, output, session) {
  
    
  
  # Aktualizacja listy stanów w UI
  updateSelectInput(session, "state_input", 
                    choices = c("Wszystkie", sort(unique(df$state))), 
                    selected = "Wszystkie")
  
  # Reaktywny zbiór danych przefiltrowany przez użytkownika
  filtered_data <- reactive({
    req(input$date_range)
    
    data <- df %>%
      filter(date >= input$date_range[1] & date <= input$date_range[2])
    
    if (input$state_input != "Wszystkie") {
      data <- data %>% filter(state == input$state_input)
    }
    
    data %>%
      mutate(
        AQI_Category = factor(
          AQI_Category,
          levels = c(
            "Good",
            "Moderate",
            "Unhealthy for Sensitive Groups",
            "Unhealthy",
            "Very Unhealthy",
            "Hazardous"
          ),
          labels = c(
            "Dobra",
            "Umiarkowana",
            "Niezdrowa dla wrażliwych",
            "Niezdrowa",
            "Bardzo niezdrowa",
            "Niebezpieczna"
          )
        )
      )
  })
  
  label_map <- c(
    pm25 = "PM2.5",
    pm10 = "PM10",
    o3 = "O₃",
    no2 = "NO₂",
    so2 = "SO₂",
    co = "CO",
    aqi = "AQI",
    temperature_c = "Temperatura (°C)",
    humidity_percent = "Wilgotność (%)"
  )
  
  
  # --- WYKRES ANALIZY AQI (Kategorie) ---
  output$aqi_bar_freq <- renderPlot({
    ggplot(filtered_data(), aes(x = AQI_Category, fill = AQI_Category)) +
      geom_bar() + 
      scale_fill_viridis_d(option = "viridis", guide = "none") +
      labs(title = paste("Liczba dni w poszczególnych kategoriach AQI -", input$state_input),
           x = "Kategoria AQI", y = "Liczba wystąpień") + 
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
  })

    # --- WYKRES TRENDU (Dzienny/Miesięczny) ---
  output$pollutant_trend_time <- renderPlot({
    data <- filtered_data()
    
    if (input$trend_freq == "monthly") {
      df_plot <- data %>%
        mutate(plot_date = as.Date(paste(year, month, "01", sep="-"))) %>%
        group_by(plot_date) %>%
        summarise(mean_val = mean(.data[[input$pollutant_input]], na.rm = TRUE))
      title_suffix <- "(Średnie miesięczne)"
    } else {
      df_plot <- data %>%
        group_by(date) %>%
        summarise(mean_val = mean(.data[[input$pollutant_input]], na.rm = TRUE)) %>%
        rename(plot_date = date)
      title_suffix <- "(Dane dzienne)"
    }
    
    ggplot(df_plot, aes(x = plot_date, y = mean_val)) +
      geom_line(color = "steelblue", size = 1) +
      {if(input$trend_freq == "monthly") geom_point(color = "steelblue")} +
      labs(title = paste("Trend parametru:", toupper(input$pollutant_input), title_suffix), 
           x = "Data", y = "Wartość") +
      theme_minimal()
  })
  # --- MAPA CIEPLNA ---
output$pollutant_heatmap_year <- renderPlot({
    data <- filtered_data()
    
    if (input$trend_freq == "monthly") {
      # Widok: Miesiąc vs Rok
      df_m <- data %>%
        group_by(year, month) %>%
        summarise(v = mean(.data[[input$pollutant_input]], na.rm = TRUE), .groups = 'drop')
      title_suffix <- "(Średnie miesięczne)"
      
      p <- ggplot(df_m, aes(x = factor(month, labels = c("Sty", "Lut", "Mar", "Kwi", "Maj", "Cze", 
                                                         "Lip", "Sie", "Wrz", "Paź", "Lis", "Gru")), y = factor(year), fill = v)) +
        geom_tile(color = "white") +
        labs(x = "Miesiąc", y = "Rok")
      
    } else {
      # Widok: Dzień Roku vs Rok
      df_m <- data %>%
        group_by(year, day_of_year) %>%
        summarise(v = mean(.data[[input$pollutant_input]], na.rm = TRUE), .groups = 'drop')
      title_suffix <- "(Dane dzienne)"
      
      p <- ggplot(df_m, aes(x = day_of_year, y = factor(year), fill = v)) +
        geom_tile() + # Brak białych obramowań przy widoku dziennym dla czytelności
        labs(x = "Dzień roku", y = "Rok")
    }
    
    p + scale_fill_gradientn(colors = c("#009E73", "#F0E442", "#D55E00", "#990000"), name = "Średnia") +
        labs(title = paste("Mapa ciepla - ", title_suffix)) +
        theme_minimal()
  })
  
  # --- ANALIZA POGODY I KORELACJI ---
  output$temp_pollutant_scatter <- renderPlot({
    y_var <- input$pollutant_input
    
    ggplot(filtered_data(), aes(x = temperature_c, y = .data[[y_var]])) +
      geom_point(alpha = 0.2, color = "orange", shape = ".") + 
      geom_smooth(method = "lm", color = "red") +
      labs(
        title = paste("Zależność", label_map[[y_var]], "od temperatury"),
        x = label_map[["temperature_c"]],
        y = label_map[[y_var]]
      ) + 
      theme_minimal()
  })
  
  output$pollutant_season <- renderPlot({
    y_var <- if (input$pollutant_input == "pm25") "o3" else input$pollutant_input
    
    ggplot(filtered_data(), aes(x = pm25, y = .data[[y_var]], color = season)) +
      geom_point(alpha = 0.2, shape = ".") +
      geom_smooth(method = "lm", color = "black") +
      facet_wrap(~season, labeller = as_labeller(c(
        "Winter" = "Zima",
        "Spring" = "Wiosna",
        "Summer" = "Lato",
        "Fall"   = "Jesień"
      ))) +
      labs(
        title = paste(label_map[["pm25"]], "vs", label_map[[y_var]], "wg pory roku"),
        x = label_map[["pm25"]],
        y = label_map[[y_var]]
      ) +
      theme_light() +
      theme(legend.position = "none")
  })

  
  # --- MACIERZ KORELACJI ---
  output$corr_matrix <- renderPlot({
    num_cols <- filtered_data() %>% 
      select(pm25, pm10, o3, no2, so2, co, aqi, temperature_c, humidity_percent)
    cor_matrix <- cor(num_cols, use = "complete.obs")
    melted_cor <- melt(cor_matrix)
    label_map <- c(
      pm25 = "PM2.5",
      pm10 = "PM10",
      o3 = "O₃",
      no2 = "NO₂",
      so2 = "SO₂",
      co = "CO",
      aqi = "AQI",
      temperature_c = "Temperatura (°C)",
      humidity_percent = "Wilgotność (%)"
    )
    ggplot(melted_cor, aes(Var1, Var2, fill = value)) +
      geom_tile() + 
      scale_fill_gradient2(low = "blue", high = "red", mid = "white", midpoint = 0) +
      scale_x_discrete(labels = label_map) +
      scale_y_discrete(labels = label_map) +
      labs(title = "Macierz korelacji parametrów", x = NULL, y = NULL) +
      theme_minimal() + 
      theme(axis.text.x = element_text(angle = 45, hjust = 1, size = 12), axis.text.y = element_text(size = 12))
  })
  
  # --- WEEKEND ---
  output$weekend_plot <- renderPlot({
    data <- filtered_data() %>%
      mutate(Typ_Dnia = ifelse(is_weekend == 1, "Weekend", "Dzień roboczy"))
    
    ggplot(data, aes(x = Typ_Dnia, y = .data[[input$pollutant_input]], fill = Typ_Dnia)) +
      geom_boxplot(outlier.alpha = 0.3, width = 0.6) +
      scale_fill_manual(values = c("Dzień roboczy" = "#3498db", "Weekend" = "#e74c3c")) +
      labs(title = paste("Zróżnicowanie poziomu", toupper(input$pollutant_input), "w zależności od typu dnia"),
           x = "", y = "Wartość parametru") +
      theme_minimal() +
      theme(legend.position = "none", text = element_text(size = 14))
  })
  
  # --- TEST STATYSTYCZNY ---
  output$stat_test_result <- renderUI({
    data <- filtered_data()
    group1 <- data %>% filter(is_weekend == 0) %>% pull(input$pollutant_input)
    group2 <- data %>% filter(is_weekend == 1) %>% pull(input$pollutant_input)
    
    test <- wilcox.test(group1, group2)
    p_val <- test$p.value
    
    res_text <- if(p_val < 0.05) {
      paste("<span style='color:green; font-weight:bold;'>ISTOTNA RÓŻNICA</span> (p =", round(p_val, 5), ")")
    } else {
      paste("<span style='color:red; font-weight:bold;'>BRAK ISTOTNEJ RÓŻNICY</span> (p =", round(p_val, 5), ")")
    }
    
    HTML(paste0(
      "<h4>Wyniki analizy statystycznej:</h4>",
      "Hipoteza: Czy jakość powietrza różni się w weekendy?<br>",
      "", res_text, "<br><br>",
      "Średnia (Dni robocze): <b>", round(mean(group1, na.rm=T), 2), "</b> | ",
      "Średnia (Weekend): <b>", round(mean(group2, na.rm=T), 2), "</b>"
    ))
  })
  
  # --- MAPA STANÓW ---
  output$usa_state_map <- renderPlot({
    state_summary <- df %>%
      filter(date >= input$date_range[1] & date <= input$date_range[2]) %>%
      group_by(state) %>%
      summarise(mean_val = mean(.data[[input$pollutant_input]], na.rm = TRUE))
    
    usa_map_data <- usa_states_geom %>%
      left_join(state_summary, by = c("name" = "state")) %>%
      filter(!name %in% c("Alaska", "Hawaii"))
    
    ggplot(data = usa_map_data) +
      geom_sf(aes(fill = mean_val), color = "white") +
      scale_fill_viridis_c(option = "plasma", name = "Średnia") +
      labs(title = paste("Geograficzny rozkład:", toupper(input$pollutant_input))) +
      theme_minimal()
  })
  
  # --- TABELA PODSUMOWUJĄCA ---
  output$summary_table <- renderDT({
    filtered_data() %>%
      group_by(state) %>%
      summarise(
        Srednia = round(mean(.data[[input$pollutant_input]], na.rm = TRUE), 2),
        Min = min(.data[[input$pollutant_input]], na.rm = TRUE),
        Max = max(.data[[input$pollutant_input]], na.rm = TRUE),
        Liczba_Pomiarow = n()
      ) %>%
      arrange(desc(Srednia))
  })
  
  #-------------------------------------------------------------
  # -----------------------------
  # MODELING TAB (California only)
  # -----------------------------
  
  output$model_state_note <- renderText({
    "Uwaga: modele w tej zakładce zostały wytrenowane wyłącznie dla stanu California."
  })
  
  # Load artifacts reactively (reads RDS per model selection)
  model_art <- reactive({
    req(input$model_choice)
    model_dir <- model_paths[[input$model_choice]]
    req(!is.null(model_dir))
    req(dir.exists(model_dir))
    load_model_artifacts(model_dir)
  })
  
  
  # Filter predictions by date range + city
  model_pred_filtered <- reactive({
    art <- model_art()
    pred_tbl <- art$preds
    
    # Filter by date range
    if (!is.null(input$model_date_range) && length(input$model_date_range) == 2) {
      pred_tbl <- pred_tbl %>%
        filter(date >= input$model_date_range[1] & date <= input$model_date_range[2])
    }
    
    
    pred_tbl
  })
  
  # Metrics table (CV best + holdout)
  output$model_metrics <- renderDT({
    art <- model_art()
    
    # Best CV row (based on RMSE)
    best_row <- art$tuning %>%
      arrange(RMSE) %>%
      slice(1)
    
    hold <- art$metrics
    
    tbl <- tibble::tibble(
      "Model" = input$model_choice,
      "RMSE (CV)" = round(best_row$RMSE, 3),
      "MAE (CV)" = round(best_row$MAE, 3),
      "R^2 (CV)" = round(best_row$Rsquared, 4),
      "RMSE (test)" = round(hold[["RMSE"]], 3),
      "MAE (test)" = round(hold[["MAE"]], 3),
      "R^2 (test)" = round(hold[["Rsquared"]], 4)
    )
    
    DT::datatable(tbl, options = list(dom = "t", pageLength = 5), rownames = FALSE)
  })
  
  # Common theme for plots
  theme_pl <- theme_bw() +
    theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 14))
  
  # Single main plot (selected by input$model_plot_choice)
  output$model_plot_main <- renderPlot({
    req(input$model_plot_choice)
    
    art <- model_art()
    
    # 1) Tuning plot
    if (input$model_plot_choice == "tuning") {
      tuning <- art$tuning
      best <- art$best
      
      if ("cp" %in% names(tuning)) {
        best_x <- best$cp
        ggplot(tuning, aes(x = cp, y = RMSE)) +
          geom_line(color = "steelblue", linewidth = 1) +
          geom_point(color = "steelblue4", size = 2) +
          geom_vline(xintercept = best_x, linetype = "dashed", color = "firebrick", linewidth = 1) +
          labs(
            title = "Strojenie modelu: RMSE w funkcji cp",
            subtitle = paste0("Najlepsze cp = ", signif(best_x, 4)),
            x = "cp",
            y = "RMSE (walidacja krocząca)"
          ) +
          theme_pl
      } else if ("mtry" %in% names(tuning)) {
        best_x <- best$mtry
        ggplot(tuning, aes(x = mtry, y = RMSE)) +
          geom_line(color = "steelblue", linewidth = 1) +
          geom_point(color = "steelblue4", size = 2) +
          geom_vline(xintercept = best_x, linetype = "dashed", color = "firebrick", linewidth = 1) +
          labs(
            title = "Strojenie modelu: RMSE w funkcji mtry",
            subtitle = paste0("Najlepsze mtry = ", best_x),
            x = "mtry",
            y = "RMSE (walidacja krocząca)"
          ) +
          theme_pl
      } else {
        ggplot() + theme_void() + labs(title = "Brak danych do wykresu strojenia") + theme_pl
      }
      
      # 2) Feature importance
    } else if (input$model_plot_choice == "varimp") {
      top_n <- ifelse(is.null(input$model_top_n), 20, input$model_top_n)
      vi <- art$varimp
      
      if (!all(c("feature", "Overall") %in% names(vi))) {
        stop("varimp_importance.rds must contain columns: feature, Overall")
      }
      
      vi %>%
        slice_head(n = top_n) %>%
        ggplot(aes(x = reorder(feature, Overall), y = Overall)) +
        geom_col(fill = "darkseagreen3", color = "darkseagreen4") +
        coord_flip() +
        labs(
          title = paste0("Ważność cech (Top ", top_n, ")"),
          x = NULL,
          y = "Ważność (skalowana)"
        ) +
        theme_pl
      
      # 3) Predicted vs actual over time (overall mean)
    } else if (input$model_plot_choice == "time_overall") {
      pred_tbl <- model_pred_filtered()
      
      pred_tbl %>%
        group_by(date) %>%
        summarise(y_true = mean(y_true), y_pred = mean(y_pred), .groups = "drop") %>%
        tidyr::pivot_longer(cols = c(y_true, y_pred), names_to = "series", values_to = "value") %>%
        mutate(series = dplyr::recode(series, y_true = "Rzeczywiste", y_pred = "Prognoza")) %>%
        ggplot(aes(x = date, y = value, color = series)) +
        geom_line(linewidth = 1) +
        labs(
          title = "Zbiór testowy: prognoza vs rzeczywiste (średnia dzienna)",
          x = "Data",
          y = "AQI",
          color = "Seria"
        ) +
        theme_pl
      
     
      # 5) Scatter plot
    } else if (input$model_plot_choice == "scatter") {
      pred_tbl <- model_pred_filtered()
      
      ggplot(pred_tbl, aes(x = y_true, y = y_pred)) +
        geom_point(alpha = 0.25, color = "royalblue3") +
        geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "firebrick", linewidth = 1) +
        labs(
          title = "Zbiór testowy: prognoza vs rzeczywiste",
          x = "Wartość rzeczywista (y)",
          y = "Wartość prognozowana (ŷ)"
        ) +
        theme_pl
      
      # 6) Residuals histogram
    } else if (input$model_plot_choice == "resid_hist") {
      pred_tbl <- model_pred_filtered() %>%
        mutate(resid = y_true - y_pred)
      
      ggplot(pred_tbl, aes(x = resid)) +
        geom_histogram(bins = 40, fill = "goldenrod2", color = "goldenrod4") +
        labs(
          title = "Zbiór testowy: rozkład reszt",
          x = "Reszta (y - ŷ)",
          y = "Liczba obserwacji"
        ) +
        theme_pl
      
      # 7) Residuals over time
    } else if (input$model_plot_choice == "resid_time") {
      pred_tbl <- model_pred_filtered() %>%
        mutate(resid = y_true - y_pred)
      
      pred_tbl %>%
        group_by(date) %>%
        summarise(resid = mean(resid), .groups = "drop") %>%
        ggplot(aes(x = date, y = resid)) +
        geom_line(color = "purple4", linewidth = 1) +
        geom_hline(yintercept = 0, linetype = "dashed", color = "firebrick", linewidth = 1) +
        labs(
          title = "Zbiór testowy: średnia reszta w czasie",
          x = "Data",
          y = "Średnia reszta (y - ŷ)"
        ) +
        theme_pl
    }
  })
  
  #-------------------------------------------------------------
  
  
}