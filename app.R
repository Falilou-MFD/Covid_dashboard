#
# This is a Shiny web application. You can run the application by clicking
# the 'Run App' button above.
#
# Find out more about building applications with Shiny here:
#
#    https://shiny.posit.co/
#

library(shiny)
library(shinydashboard)
library(dplyr)
library(tidyr)
library(ggplot2)
library(plotly)
library(leaflet)
library(sf)
library(rnaturalearth)
library(rnaturalearthdata)
library(DT)

# Charger les données
setwd("C:/Users/user/Downloads/DIT/L1S2/Langage_R/scripts_s2/Covid")
datacovid <- read.table("covid_data.csv", sep = ";", dec = ".", header = T)

# Prétraitement des données
covid_data <- datacovid %>%
  select(
    continent,
    location,
    date,
    total_cases,
    new_cases,
    total_deaths,
    new_deaths,
    population,
    aged_65_older,
    extreme_poverty,
    cardiovasc_death_rate,
    diabetes_prevalence
  ) %>%
  drop_na() %>%
  mutate(
    date = as.Date(date, format = "%d/%m/%Y"),
    across(c(total_cases, new_cases, total_deaths, new_deaths, population, aged_65_older, extreme_poverty, cardiovasc_death_rate, diabetes_prevalence), as.numeric)
  )

# Agrégation des données par continent pour obtenir les cas totaux et décès totaux
data_aggregated <- covid_data %>%
  group_by(continent, date) %>%
  summarise(
    total_cases = sum(total_cases, na.rm = TRUE),
    total_deaths = sum(total_deaths, na.rm = TRUE)
  )


# Charger les données géographiques
world <- ne_countries(scale = "medium", returnclass = "sf")

# Agrégation des données par continent pour obtenir les cas totaux et décès totaux
data_aggregated <- covid_data %>%
  group_by(location, continent) %>%
  arrange(date) %>%  # On s'assure que les données sont triées par date
  mutate(
    new_cases = total_cases - lag(total_cases, default = 0),  # Différence par rapport au jour précédent
    new_deaths = total_deaths - lag(total_deaths, default = 0)  # Idem pour les décès
  ) %>%
  ungroup()


# Interface Utilisateur
ui <- dashboardPage(
  skin = "red",
  dashboardHeader(title = "Tableau de bord COVID-19"),
  dashboardSidebar(
    sidebarMenu(
      menuItem("Visualisation", tabName = "visualisation", icon = icon("chart-line")),
      menuItem("Tableau des Données", tabName = "tableau", icon = icon("table")),
      menuItem("Carte par Pays", tabName = "carte_pays", icon = icon("globe-americas")),
      menuItem("Carte par Continent", tabName = "carte_continent", icon = icon("globe-asia")),
      menuItem("Visualisations Interactives", tabName = "interactive", icon = icon("cogs")),
      selectInput("continent", "Choisir le Continent:", choices = c("Tous", unique(covid_data$continent))),
      selectInput("location", "Choisir le Lieu:", choices = NULL),
      dateRangeInput("dateRange", "Choisir une période:",
                     start = min(covid_data$date),
                     end = max(covid_data$date),
                     min = min(covid_data$date),
                     max = max(covid_data$date)),
      selectInput("variable", "Sélectionnez la variable à afficher :",
                  choices = c("Nouveaux cas" = "new_cases",
                              "Nouveaux décès" = "new_deaths",
                              "Cas totaux" = "total_cases",
                              "Décès totaux" = "total_deaths",
                              "Population" = "population",
                              "Âge de 65 ans et plus" = "aged_65_older",
                              "Pauvreté extrême" = "extreme_poverty",
                              "Taux de mortalité cardiovasculaire" = "cardiovasc_death_rate",
                              "Prévalence du diabète" = "diabetes_prevalence"))
    )
  ),
  dashboardBody(
    tabItems(
      tabItem(tabName = "visualisation",
              fluidRow(
                box(plotlyOutput("trendPlot"), width = 12)
              ),
              fluidRow(
                box(plotlyOutput("scatterPlot"), width = 6),
                box(plotlyOutput("boxPlot"), width = 6)
              ),
              fluidRow(
                box( plotOutput("faceting_continent")),
                box( plotOutput("faceting_continent1"))
              )
      ),
      tabItem(tabName = "tableau",
              fluidRow(
                box(DT::dataTableOutput("dataTable"), width = 12)
              )
      ),
      tabItem(tabName = "carte_pays",
              fluidRow(
                box(plotlyOutput("worldMap"), width = 12)
              )
      ),
      tabItem(tabName = "carte_continent",
              fluidRow(
                box(plotlyOutput("continentMap"), width = 12)
              )
      ),
      tabItem(tabName = "interactive",
              fluidRow(
                box(plotlyOutput("interactivePlot1"), width = 6),
                box(plotlyOutput("interactivePlot2"), width = 6)
              ),
              fluidRow(
                box(plotlyOutput("interactivePlot3"), width = 12)
              )
      )
    )
  )
)

#Logique Serveur
server <- function(input, output, session) {
  
  
  observe({
    if (input$continent == "Tous") {
      choices <- unique(covid_data$location)
    } else {
      choices <- unique(covid_data %>% filter(continent == input$continent) %>% pull(location))
    }
    updateSelectInput(session, "location", choices = choices)
  })
  
  
  filtered_data <- reactive({
    req(input$location)
    data <- covid_data
    if (input$continent != "Tous") {
      data <- data %>% filter(continent == input$continent)
    }
    data %>%
      filter(location == input$location,
             date >= input$dateRange[1],
             date <= input$dateRange[2])
  })
  
  # Trend Plot
  output$trendPlot <- renderPlotly({
    req(filtered_data())
    p <- ggplot(filtered_data(), aes(x = date, y = get(input$variable))) +
      geom_line() +
      labs(title = paste("Tendance de", input$variable, "à", input$location),
           x = "Date", y = input$variable) +
      theme_minimal()
    ggplotly(p)
  })
  
  # Scatter Plot
  output$scatterPlot <- renderPlotly({
    req(filtered_data())
    p <- ggplot(filtered_data(), aes(x = total_cases, y = get(input$variable))) +
      geom_point(aes(color = new_cases),size = 1) +
      labs(title = paste("Diagramme de dispersion des cas totaux vs", input$variable, "à", input$location),
           x = "Cas totaux", y = input$variable) +
      theme_minimal()
    ggplotly(p)
  })
  
  # Box Plot
  output$boxPlot <- renderPlotly({
    req(filtered_data())
    p <- ggplot(filtered_data(), aes(x = continent, y = get(input$variable), color = location)) +
      geom_boxplot() +
      labs(title = paste("Boxplot de", input$variable, "par continent à", input$location),
           x = "Continent", y = input$variable) +
      theme_minimal()
    ggplotly(p)
  })
  
  # Graphique avec faceting par continent
  output$faceting_continent <- renderPlot({
    ggplot(data_aggregated, aes(x = date)) +
      geom_line(aes(y = new_cases, color = "New  Cases"), size = 1) +
      facet_wrap(~ continent, scales = "free_y") +  # Faceting par continent avec échelles différentes
      labs(
        title = "Comparaison des continents : Nouveaux cas en fonction de la date",
        x = "Date",
        y = "Nouveaux cas",
        color = "Légende"
      ) +
      theme_minimal() +
      theme(legend.position = "bottom")
  })
  
  # Graphique avec faceting par continent
  output$faceting_continent1 <- renderPlot({
    ggplot(data_aggregated, aes(x = date)) +
      geom_line(aes(y = new_deaths, color = "New Deaths"), size = 1) +
      facet_wrap(~ continent, scales = "free_y") +  # Faceting par continent avec échelles différentes
      labs(
        title = "Comparaison des continents : Nouveaux décès en fonction de la date",
        x = "Date",
        y = "Nnouveaux décès",
        color = "Légende"
      ) +
      theme_minimal() +
      theme(legend.position = "bottom")
  })
  
  # Data Table
  output$dataTable <- DT::renderDataTable({
    DT::datatable(filtered_data(), options = list(pageLength = 10))
  })
  
  
  # Carte pour les pays   
  output$worldMap <- renderPlotly({
    covid_map <- covid_data %>%
      group_by(location, continent) %>%
      summarise(
        total_cases = max(total_cases, na.rm = TRUE),
        total_deaths = max(total_deaths, na.rm = TRUE),
        new_cases = sum(new_cases, na.rm = TRUE),
        new_deaths = sum(new_deaths, na.rm = TRUE),
        population = first(population),
        .groups = 'drop'
      )
    
    p <- plot_geo(covid_map) %>%
      add_trace(
        z = ~total_cases,
        color = ~total_cases,
        colors = 'Blues',
        text = ~paste("<b>Pays:</b> ", location, 
                      "<br><b>Continent:</b> ", continent,
                      "<br><b>Population:</b> ", format(population, big.mark = " "),
                      "<br><b>Cas totaux:</b> ", format(total_cases, big.mark = " "),
                      "<br><b>Décès totaux:</b> ", format(total_deaths, big.mark = " "),
                      "<br><b>Nouveaux cas:</b> ", format(new_cases, big.mark = " "),
                      "<br><b>Nouveaux décès:</b> ", format(new_deaths, big.mark = " ")),
        hoverinfo = 'text',
        locations = ~location,
        locationmode = 'country names'
      ) %>%
      colorbar(title = "Cas totaux") %>%
      layout(
        title = "Distribution Mondiale de la COVID-19",
        geo = list(
          showframe = FALSE, 
          showcoastlines = TRUE,
          projection = list(type = 'natural earth')
        ),
        width = 1200,  
        height = 800  
      )
    
    return(p)
  })
  
  # Carte pour les continents  
  output$continentMap <- renderPlotly({
    covid_map_continent <- covid_data %>%
      group_by(continent) %>%
      summarise(
        total_cases = sum(total_cases, na.rm = TRUE),
        total_deaths = sum(total_deaths, na.rm = TRUE),
        new_cases = sum(new_cases, na.rm = TRUE),
        new_deaths = sum(new_deaths, na.rm = TRUE),
        population = sum(population, na.rm = TRUE),
        .groups = 'drop'
      )
    
    
    continent_centroids <- data.frame(
      continent = c("Africa", "Asia", "Europe", "North America", "South America", "Oceania"),
      lat = c(0, 34, 54, 40, -15, -27),
      lon = c(20, 100, 15, -100, -60, 133)
    )
    
    
    covid_map_continent <- left_join(covid_map_continent, continent_centroids, by = "continent")
    
    p <- plot_geo(covid_map_continent) %>%
      add_trace(
        type = 'choropleth',
        locations = ~continent,
        z = ~total_cases,
        colors = 'Blues',
        text = ~paste("<b>Continent:</b> ", continent),
        hoverinfo = 'text',
        locationmode = 'continent names'
      ) %>%
      add_trace(
        type = 'scattergeo',
        lat = ~lat,
        lon = ~lon,
        mode = 'markers',
        marker = list(size = 10, color = 'red'),
        text = ~paste("<b>Continent:</b> ", continent,
                      "<br><b>Population:</b> ", format(population, big.mark = " "),
                      "<br><b>Cas totaux:</b> ", format(total_cases, big.mark = " "),
                      "<br><b>Décès totaux:</b> ", format(total_deaths, big.mark = " "),
                      "<br><b>Nouveaux cas:</b> ", format(new_cases, big.mark = " "),
                      "<br><b>Nouveaux décès:</b> ", format(new_deaths, big.mark = " ")),
        hoverinfo = 'text'
      ) %>%
      colorbar(title = "Cas totaux") %>%
      layout(
        title = "Distribution de la COVID-19 par Continent",
        geo = list(
          showframe = FALSE, 
          showcoastlines = TRUE,
          projection = list(type = 'natural earth')
        ),
        width = 1200,  
        height = 800   
      )
    
    return(p)
  })
  
  # Interactive Plot 1: Deaths vs Cardiovascular Death Rate
  output$interactivePlot1 <- renderPlotly({
    req(filtered_data())
    p <- ggplot(filtered_data(), aes(x = cardiovasc_death_rate, y = new_deaths)) +
      geom_point(aes(color = date)) +
      geom_smooth(method = "lm", se = FALSE) +
      labs(title = "Nouveaux décès vs Taux de mortalité cardiovasculaire",
           x = "Taux de mortalité cardiovasculaire", y = "Nouveaux décès") +
      theme_minimal()
    ggplotly(p)
  })
  
  # Interactive Plot 2: Deaths vs Diabetes Prevalence
  output$interactivePlot2 <- renderPlotly({
    req(filtered_data())
    p <- ggplot(filtered_data(), aes(x = diabetes_prevalence, y = new_deaths)) +
      geom_point(aes(color = date)) +
      geom_smooth(method = "lm", se = FALSE) +
      labs(title = "Nouveaux décès vs Prévalence du diabète",
           x = "Prévalence du diabète", y = "Nouveaux décès") +
      theme_minimal()
    ggplotly(p)
  })
  
  # Interactive Plot 3: Total Deaths by Country Over Time
  output$interactivePlot3 <- renderPlotly({
    req(filtered_data())
    p <- ggplot(filtered_data(), aes(x = date, y = total_deaths, color = location)) +
      geom_line() +
      labs(title = "Total des décès par pays au fil du temps",
           x = "Date", y = "Total des décès") +
      theme_minimal()
    ggplotly(p)
  })
  
}

# Run the application
shinyApp(ui = ui, server = server)
