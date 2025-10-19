library(shiny)
library(tidyverse)
library(lubridate)
library(scales)
library(viridis)
library(janitor)

# UI
ui <- fluidPage(
  tags$head(
    tags$style(HTML("
            .checkbox-inline {
                margin-right: 15px;
                margin-bottom: 10px;
                min-width: 200px;
            }
            .checkbox-inline+.checkbox-inline {
                margin-left: 0;
            }
        "))
  ),
  titlePanel("Analiza ruchu rowerowego w Gdańsku"),
  
  tabsetPanel(
    # Zadanie 1
    tabPanel("Zadanie 1: Liczba dni pomiarowych",
             plotOutput("wykres1", height = "600px")
    ),
    
    # Zadanie 2
    tabPanel("Zadanie 2: Rozkład przejazdów",
             selectInput("stacja2", "Wybierz stację:", choices = NULL),
             plotOutput("wykres2", height = "600px")
    ),
    
    # Zadanie 3
    tabPanel("Zadanie 3: Porównanie punktów",
             plotOutput("wykres3", height = "600px")
    ),
    
    # Zadanie 4
    tabPanel("Zadanie 4: Analiza czasowa",
             selectInput("stacja4", "Wybierz stację:", choices = NULL),
             plotOutput("wykres4a", height = "400px"),
             plotOutput("wykres4b", height = "400px")
    ),
    
    # Zadanie 5
    tabPanel("Zadanie 5: Heatmapa przejazdów",
             plotOutput("wykres5", height = "600px")
    ),
    
    # Zadanie 6
    tabPanel("Zadanie 6: Analiza temperatury",
             selectInput("stacja6", "Wybierz stację:", choices = NULL),
             plotOutput("wykres6", height = "600px")
    ),
    
    # Zadanie 7
    tabPanel("Zadanie 7: Porównanie stacji",
             fluidRow(
               column(12,
                      h4("Wybierz stacje do porównania:"),
                      checkboxGroupInput("wybrane_stacje", 
                                         label = NULL,
                                         choices = NULL,
                                         inline = TRUE)
               )
             ),
             plotOutput("wykres7", height = "600px")
    )
  )
)

# Server
server <- function(input, output, session) {
  # Wczytanie danych
  dane_czyste <- reactive({
    load("C:/Users/Kamil_Laskowski/Downloads/przejazdy.RData")
    przejazdy %>%
      mutate(
        data = as.Date(Data),
        miesiac = month(data, label = TRUE),
        dzien_tyg = wday(data, label = TRUE, week_start = 1),
        rok = year(data),
        typ_dnia = ifelse(wday(data, week_start = 1) %in% c(6,7), "Weekend", "Dzień powszedni")
      )
  })
  
  # Aktualizacja wyboru stacji
  observe({
    stacje <- unique(dane_czyste()$Stacja)
    updateSelectInput(session, "stacja2", choices = stacje)
    updateSelectInput(session, "stacja4", choices = stacje)
    updateSelectInput(session, "stacja6", choices = stacje)
    updateCheckboxGroupInput(session, 
                             "wybrane_stacje", 
                             choices = stacje,
                             inline = TRUE)
  })
  
  # Wykres 1
  output$wykres1 <- renderPlot({
    dane_czyste() %>%
      group_by(Stacja) %>%
      summarise(liczba_dni_pomiarowych = n_distinct(data)) %>%
      ggplot(aes(x = reorder(Stacja, liczba_dni_pomiarowych), y = liczba_dni_pomiarowych)) +
      geom_col(fill = "steelblue") +
      coord_flip() +
      labs(title = "Liczba dni pomiarowych w punktach",
           x = "Stacja pomiarowa",
           y = "Liczba dni z pomiarami") +
      theme_minimal()
  })
  
  # Wykres 2
  output$wykres2 <- renderPlot({
    req(input$stacja2)
    dane_czyste() %>%
      filter(Stacja == input$stacja2) %>%
      ggplot(aes(x = Licznik)) +
      geom_histogram(bins = 50, fill = "darkgreen", alpha = 0.7) +
      labs(title = paste("Rozkład liczby przejazdów -", input$stacja2),
           x = "Liczba przejazdów",
           y = "Częstość") +
      theme_minimal()
  })
  
  # Wykres 3
  output$wykres3 <- renderPlot({
    dane_czyste() %>%
      ggplot(aes(x = reorder(Stacja, Licznik, FUN = median), y = Licznik)) +
      geom_boxplot(fill = "lightblue", alpha = 0.7) +
      coord_flip() +
      labs(title = "Rozkład liczby przejazdów w punktach pomiarowych",
           x = "Stacja",
           y = "Liczba przejazdów") +
      theme_minimal()
  })
  
  # Wykresy 4
  output$wykres4a <- renderPlot({
    req(input$stacja4)
    dane_czyste() %>%
      filter(Stacja == input$stacja4) %>%
      ggplot(aes(x = miesiac, y = Licznik)) +
      geom_boxplot(fill = "orange", alpha = 0.7) +
      labs(title = paste("Rozkład przejazdów wg miesięcy -", input$stacja4),
           x = "Miesiąc",
           y = "Liczba przejazdów") +
      theme_minimal()
  })
  
  output$wykres4b <- renderPlot({
    req(input$stacja4)
    dane_czyste() %>%
      filter(Stacja == input$stacja4) %>%
      ggplot(aes(x = dzien_tyg, y = Licznik, fill = typ_dnia)) +
      geom_boxplot(alpha = 0.7) +
      labs(title = paste("Rozkład przejazdów wg dni tygodnia -", input$stacja4),
           x = "Dzień tygodnia",
           y = "Liczba przejazdów") +
      scale_fill_brewer(palette = "Set2") +
      theme_minimal()
  })
  
  # Wykres 5
  output$wykres5 <- renderPlot({
    dane_czyste() %>%
      group_by(Stacja, dzien_tyg) %>%
      summarise(srednia_przejazdow = mean(Licznik, na.rm = TRUE)) %>%
      ggplot(aes(x = dzien_tyg, y = reorder(Stacja, srednia_przejazdow), 
                 fill = srednia_przejazdow)) +
      geom_tile() +
      scale_fill_viridis(
        trans = "log",
        option = "plasma",
        labels = scales::comma
      ) +
      labs(title = "Średnia liczba przejazdów według dni tygodnia i stacji",
           x = "Dzień tygodnia",
           y = "Stacja",
           fill = "Średnia liczba\nprzejazdów\n(skala log)") +
      theme_minimal()
  })
  
  # Wykres 6
  output$wykres6 <- renderPlot({
    req(input$stacja6)
    dane_czyste() %>%
      filter(Stacja == input$stacja6) %>%
      group_by(miesiac) %>%
      summarise(
        srednia_przejazdow = mean(Licznik),
        srednia_temperatura = mean(Temperatura)
      ) %>%
      ggplot() +
      geom_col(aes(x = miesiac, y = srednia_przejazdow), 
               fill = "lightblue", alpha = 0.7) +
      geom_line(aes(x = miesiac, y = srednia_temperatura * 50), 
                color = "red", size = 1, group = 1) +
      scale_y_continuous(
        name = "Średnia liczba przejazdów",
        sec.axis = sec_axis(~./50, name = "Średnia temperatura [°C]")
      ) +
      labs(title = paste("Średnia temperatura i liczba przejazdów -", input$stacja6),
           x = "Miesiąc") +
      theme_minimal()
  })
  
  # Wykres 7
  output$wykres7 <- renderPlot({
    req(input$wybrane_stacje)
    
    # Obliczenie średniej temperatury dla całego miasta (wszystkich stacji)
    srednia_temp_miasto <- dane_czyste() %>%
      group_by(miesiac) %>%
      summarise(srednia_temperatura = mean(Temperatura, na.rm = TRUE))
    
    # Wykres dla wybranych stacji
    dane_czyste() %>%
      filter(Stacja %in% input$wybrane_stacje) %>%
      group_by(Stacja, miesiac) %>%
      summarise(
        srednia_przejazdow = mean(Licznik)
      ) %>%
      ggplot() +
      # Słupki dla wybranych stacji
      geom_col(aes(x = miesiac, y = srednia_przejazdow, fill = Stacja), 
               position = "dodge") +
      # Linia średniej temperatury dla całego miasta
      geom_line(data = srednia_temp_miasto,
                aes(x = miesiac, y = srednia_temperatura * 50), 
                color = "red", size = 1, group = 1) +
      scale_y_continuous(
        name = "Średnia liczba przejazdów",
        sec.axis = sec_axis(~./50, name = "Średnia temperatura [°C]")
      ) +
      labs(title = "Porównanie stacji: średnia temperatura i liczba przejazdów",
           subtitle = "Czerwona linia: średnia temperatura dla całego miasta",
           x = "Miesiąc") +
      theme_minimal()
  })
}

# Uruchomienie aplikacji
shinyApp(ui = ui, server = server)

