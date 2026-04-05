library(shiny)
library(DT)
library(ggplot2)

ui <- fluidPage(
  titlePanel("Air Quality Analytics Dashboard"),
  
  sidebarLayout(
    sidebarPanel(
      # Global filters (hidden in "Modelowanie")
      conditionalPanel(
        condition = "input.tab_panel != 'Modelowanie'",
        
        selectInput("state_input", "1. Wybierz Stan:", choices = "Wszystkie"),
        
        selectInput("pollutant_input", "2. Wybierz parametr:", 
                    choices = c("AQI" = "aqi", "PM2.5" = "pm25", "PM10" = "pm10", 
                                "Ozon (O3)" = "o3", "NO2" = "no2", "SO2" = "so2", "CO" = "co"),
                    selected = "aqi"),
        
        dateRangeInput("date_range", "3. Zakres dat:", 
                       start = "2019-01-01", end = "2025-12-31"),
        
        conditionalPanel(
          condition = "input.tab_panel == 'Trendy'",
          radioButtons("trend_freq", "4. Rozdzielczość trendu:",
                       choices = c("Dzienny" = "daily", "Miesięczny" = "monthly"),
                       selected = "monthly")  
        )
      ),
      
      #-------------------------------------------------------------------------
      conditionalPanel(
        condition = "input.tab_panel == 'Modelowanie'",
        hr(),
        selectInput("model_choice", "Model:", 
                    choices = c("Drzewo regresyjne (rpart)", "Las losowy (ranger)"),
                    selected = "Drzewo regresyjne (rpart)"),
        conditionalPanel(
          condition = "input.model_plot_choice == 'time_city'",
        ),
        dateRangeInput("model_date_range", "Zakres dat (test):",
                       start = "2025-06-01", end = "2025-07-31"),
        sliderInput("model_top_n", "Top N cech (ważność):", min = 5, max = 30, value = 20, step = 1),
        
        selectInput(
          "model_plot_choice",
          "Wykres:",
          choices = c(
            "Strojenie hiperparametru" = "tuning",
            "Ważność cech" = "varimp",
            "Prognoza vs rzeczywiste (średnia dzienna)" = "time_overall",
            "Prognoza vs rzeczywiste (rozrzut)" = "scatter",
            "Rozkład reszt" = "resid_hist",
            "Reszty w czasie" = "resid_time"
          ),
          selected = "tuning"
        )
      )
      #-------------------------------------------------------------------------
    ),
    
    mainPanel(
      tabsetPanel(id = "tab_panel",
                  # Zakładka 1: Tylko podsumowanie tabelaryczne
                  tabPanel("Przegląd", 
                           br(),
                           h4("Podsumowanie statystyczne dla miast"),
                           DTOutput("summary_table")),
                  
                  # Zakładka 2: Nowa zakładka dedykowana AQI
                  tabPanel("Analiza AQI", 
                           br(),
                           plotOutput("aqi_bar_freq")),
                  
                  # Zakładka 3: Trendy (z opcją dzienną/miesięczną)
                  tabPanel("Trendy", 
                           br(),
                           plotOutput("pollutant_trend_time"),
                           br(),
                           plotOutput("pollutant_heatmap_year")),
                  
                  tabPanel("Weekend vs Robocze", 
                           br(), 
                           plotOutput("weekend_plot"),
                           br(),
                           htmlOutput("stat_test_result")),
                  
                  tabPanel("Korelacja",
                           br(),
                           plotOutput("corr_matrix", height = "500px")),
                  
                  # Zakładka 4: Analiza korelacji i pogody
                  tabPanel("Analiza i Pogoda", 
                           br(),
                           fluidRow(
                             column(6, plotOutput("temp_pollutant_scatter")),
                             column(6, plotOutput("pollutant_season"))
                           )),
                  
                  # Zakładka 5: Mapa statyczna
                  tabPanel("Mapa Stanów", 
                           br(),
                           plotOutput("usa_state_map", height = 600)),
                  
                  #-----------------------------------------------------------------------
                  tabPanel("Modelowanie",
                           br(),
                           h5(textOutput("model_state_note")),
                           h4("Metryki modelu"),
                           DTOutput("model_metrics"),
                           br(),
                           plotOutput("model_plot_main")
                  )
                  #-----------------------------------------------------------------------
      )
    )
  )
)
