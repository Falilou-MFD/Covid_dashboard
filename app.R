# =============================================================================
# Tableau de bord COVID-19 — version 2
# Application Shiny de visualisation interactive des données COVID-19
# =============================================================================

library(shiny)
library(shinydashboard)
library(dplyr)
library(tidyr)
library(ggplot2)
library(plotly)
library(DT)

# Dossier de l'application (permet de lancer l'app depuis n'importe où)
app_dir <- tryCatch({
  d <- shiny::getShinyOption("appDir")
  if (is.null(d) || !nzchar(d)) getwd() else d
}, error = function(e) getwd())
if (!file.exists(file.path(app_dir, "R", "data.R"))) app_dir <- getwd()

source(file.path(app_dir, "R", "data.R"), encoding = "UTF-8")

# Chargement et préparation des données
covid_data <- load_covid_data(find_data_file(app_dir))

# Libellés des variables proposées à l'utilisateur
variable_choices <- c(
  "Nouveaux cas" = "new_cases",
  "Nouveaux décès" = "new_deaths",
  "Cas totaux" = "total_cases",
  "Décès totaux" = "total_deaths",
  "Population" = "population",
  "Part des 65 ans et plus (%)" = "aged_65_older",
  "Pauvreté extrême (%)" = "extreme_poverty",
  "Mortalité cardiovasculaire (pour 100 000)" = "cardiovasc_death_rate",
  "Prévalence du diabète (%)" = "diabetes_prevalence"
)

var_label <- function(v) {
  lbl <- names(variable_choices)[match(v, variable_choices)]
  ifelse(is.na(lbl), v, lbl)
}

# Palette et thème graphique
couleur_primaire <- "#c0392b"
couleur_sombre <- "#2c3e50"
theme_dashboard <- function(base_size = 12) {
  theme_minimal(base_size = base_size) +
    theme(
      plot.title = element_text(face = "bold", colour = couleur_sombre),
      plot.subtitle = element_text(colour = "#7f8c8d"),
      panel.grid.minor = element_blank()
    )
}

# Fond de carte commun aux deux cartes
map_geo <- list(
  showframe = FALSE,
  showcoastlines = TRUE,
  showland = TRUE,
  landcolor = "#f5f5f5",
  showcountries = TRUE,
  countrycolor = "#cccccc",
  projection = list(type = "natural earth")
)

# Traduction française des contrôles DataTables (fonctionne hors ligne)
dt_french <- list(
  processing = "Traitement en cours...",
  search = "Rechercher :",
  lengthMenu = "Afficher _MENU_ entrées",
  info = "Affichage de _START_ à _END_ sur _TOTAL_ entrées",
  infoEmpty = "Affichage de 0 à 0 sur 0 entrée",
  infoFiltered = "(filtré à partir de _MAX_ entrées totales)",
  loadingRecords = "Chargement en cours...",
  zeroRecords = "Aucun élément à afficher",
  emptyTable = "Aucune donnée disponible",
  paginate = list(first = "Premier", previous = "Précédent", `next` = "Suivant", last = "Dernier")
)

# =============================================================================
# Interface utilisateur
# =============================================================================
ui <- dashboardPage(
  skin = "red",
  dashboardHeader(title = "COVID-19 | Tableau de bord", titleWidth = 300),
  dashboardSidebar(
    width = 300,
    sidebarMenu(
      id = "menu",
      menuItem("Vue d'ensemble", tabName = "visualisation", icon = icon("chart-line")),
      menuItem("Tableau des données", tabName = "tableau", icon = icon("table")),
      menuItem("Carte par pays", tabName = "carte_pays", icon = icon("globe-americas")),
      menuItem("Carte par continent", tabName = "carte_continent", icon = icon("globe-asia")),
      menuItem("Analyses croisées", tabName = "interactive", icon = icon("cogs"))
    ),
    selectInput("continent", "Continent :",
                choices = c("Tous", sort(unique(covid_data$continent))),
                selected = "Tous"),
    selectInput("location", "Pays :", choices = NULL),
    dateRangeInput("dateRange", "Période :",
                   start = min(covid_data$date),
                   end = max(covid_data$date),
                   min = min(covid_data$date),
                   max = max(covid_data$date),
                   format = "dd/mm/yyyy", language = "fr", separator = " au "),
    selectInput("variable", "Variable à afficher :",
                choices = variable_choices, selected = "new_cases"),
    helpText("Les filtres s'appliquent aux graphiques, au tableau et aux cartes.",
             class = "sidebar-note")
  ),
  dashboardBody(
    tags$head(tags$style(HTML(sprintf("
      .small-box h3 { font-size: 24px; }
      .sidebar-note { color: #b8c7ce; padding: 0 15px; font-size: 12px; }
      .box-title { font-weight: 600; }
      .content-wrapper { background-color: #f4f6f9; }
      .box { border-top-color: %s; }
      .box.box-solid.box-danger { border: 1px solid %s; }
    ", couleur_primaire, couleur_primaire)))),
    tabItems(
      # ------------------------------------------------------------------ #
      tabItem(
        tabName = "visualisation",
        fluidRow(
          valueBoxOutput("kpi_cases", width = 3),
          valueBoxOutput("kpi_deaths", width = 3),
          valueBoxOutput("kpi_newcases", width = 3),
          valueBoxOutput("kpi_cfr", width = 3)
        ),
        fluidRow(
          box(
            title = "Évolution de la variable sélectionnée", status = "danger",
            solidHeader = TRUE, width = 12,
            checkboxInput("smooth", "Lisser sur 7 jours (moyenne mobile)", value = FALSE),
            plotlyOutput("trendPlot", height = "420px")
          )
        ),
        fluidRow(
          box(title = "Relation avec les cas totaux", width = 6,
              plotlyOutput("scatterPlot", height = "340px")),
          box(title = "Répartition par continent (une valeur par pays)", width = 6,
              plotlyOutput("boxPlot", height = "340px"))
        ),
        fluidRow(
          box(title = "Nouveaux cas par continent", width = 6,
              plotOutput("faceting_continent", height = 320)),
          box(title = "Nouveaux décès par continent", width = 6,
              plotOutput("faceting_continent1", height = 320))
        )
      ),
      # ------------------------------------------------------------------ #
      tabItem(
        tabName = "tableau",
        fluidRow(
          box(title = "Données du pays et de la période sélectionnés", status = "danger",
              solidHeader = TRUE, width = 12,
              DTOutput("dataTable"))
        )
      ),
      # ------------------------------------------------------------------ #
      tabItem(
        tabName = "carte_pays",
        fluidRow(
          box(title = "Carte mondiale — cas cumulés par pays", status = "danger",
              solidHeader = TRUE, width = 12,
              plotlyOutput("worldMap", height = "620px"))
        )
      ),
      # ------------------------------------------------------------------ #
      tabItem(
        tabName = "carte_continent",
        fluidRow(
          box(title = "Carte des continents — cas cumulés", status = "danger",
              solidHeader = TRUE, width = 12,
              plotlyOutput("continentMap", height = "620px"))
        )
      ),
      # ------------------------------------------------------------------ #
      tabItem(
        tabName = "interactive",
        fluidRow(
          box(title = "Décès pour 100 000 habitants vs mortalité cardiovasculaire",
              width = 6, plotlyOutput("interactivePlot1", height = "380px")),
          box(title = "Décès pour 100 000 habitants vs prévalence du diabète",
              width = 6, plotlyOutput("interactivePlot2", height = "380px"))
        ),
        fluidRow(
          box(title = "Évolution des décès pour 100 000 habitants", width = 12,
              plotlyOutput("interactivePlot3", height = "340px"))
        )
      )
    )
  )
)

# =============================================================================
# Logique serveur
# =============================================================================
server <- function(input, output, session) {

  # --- Mise à jour dynamique de la liste des pays selon le continent ---------
  observeEvent(input$continent, {
    choices <- if (identical(input$continent, "Tous")) {
      sort(unique(covid_data$location))
    } else {
      sort(unique(covid_data$location[covid_data$continent == input$continent]))
    }
    current <- isolate(input$location)
    selected <- if (!is.null(current) && current %in% choices) {
      current
    } else if (identical(input$continent, "Tous") && "Senegal" %in% choices) {
      "Senegal"
    } else {
      choices[1]
    }
    updateSelectInput(session, "location", choices = choices, selected = selected)
  })

  # --- Données réactives ------------------------------------------------------

  # Pays sélectionné sur la période sélectionnée (séries journalières)
  filtered_data <- reactive({
    req(input$location, input$dateRange)
    d <- covid_data %>%
      filter(
        location == input$location,
        date >= input$dateRange[1],
        date <= input$dateRange[2]
      )
    req(nrow(d) > 0)
    d
  })

  # Résumé par pays sur la période (tous continents)
  country_period_all <- reactive({
    req(input$dateRange)
    covid_data %>%
      filter(date >= input$dateRange[1], date <= input$dateRange[2]) %>%
      summarise_countries()
  })

  # Résumé par pays sur la période, filtré par le continent choisi
  country_period <- reactive({
    d <- country_period_all()
    if (!identical(input$continent, "Tous")) {
      d <- d %>% filter(continent == input$continent)
    }
    req(nrow(d) > 0)
    d
  })

  # Agrégation journalière par continent (période sélectionnée)
  continent_daily <- reactive({
    req(input$dateRange)
    covid_data %>%
      filter(date >= input$dateRange[1], date <= input$dateRange[2]) %>%
      group_by(continent, date) %>%
      summarise(
        new_cases = sum(new_cases, na.rm = TRUE),
        new_deaths = sum(new_deaths, na.rm = TRUE),
        total_cases = sum(total_cases, na.rm = TRUE),
        total_deaths = sum(total_deaths, na.rm = TRUE),
        .groups = "drop"
      )
  })

  # --- Indicateurs clés (KPI) -------------------------------------------------
  output$kpi_cases <- renderValueBox({
    d <- filtered_data()
    valueBox(
      value = fmt_num(d$total_cases[nrow(d)]),
      subtitle = paste0("Cas cumulés — ", input$location),
      icon = icon("virus"), color = "red"
    )
  })

  output$kpi_deaths <- renderValueBox({
    d <- filtered_data()
    valueBox(
      value = fmt_num(d$total_deaths[nrow(d)]),
      subtitle = paste0("Décès cumulés — ", input$location),
      icon = icon("skull"), color = "maroon"
    )
  })

  output$kpi_newcases <- renderValueBox({
    d <- filtered_data()
    valueBox(
      value = fmt_num(sum(d$new_cases, na.rm = TRUE)),
      subtitle = paste0("Nouveaux cas (", format(min(d$date), "%d/%m/%Y"),
                        " → ", format(max(d$date), "%d/%m/%Y"), ")"),
      icon = icon("chart-line"), color = "orange"
    )
  })

  output$kpi_cfr <- renderValueBox({
    d <- filtered_data()
    cas <- d$total_cases[nrow(d)]
    deces <- d$total_deaths[nrow(d)]
    cfr <- ifelse(cas > 0, deces / cas * 100, NA_real_)
    valueBox(
      value = paste0(fmt_num(cfr, 2), " %"),
      subtitle = "Taux de létalité (décès / cas)",
      icon = icon("heartbeat"), color = "purple"
    )
  })

  # --- Évolution temporelle ----------------------------------------------------
  output$trendPlot <- renderPlotly({
    d <- filtered_data()
    v <- input$variable
    d$y <- d[[v]]
    smooth_ok <- isTRUE(input$smooth) && v %in% c("new_cases", "new_deaths")
    if (smooth_ok) d$y <- rolling_mean(d$y, 7)

    p <- ggplot(d, aes(x = date, y = y)) +
      geom_line(colour = couleur_primaire, linewidth = 0.7, na.rm = TRUE) +
      scale_x_date(date_breaks = "3 months", date_labels = "%b %Y") +
      scale_y_continuous(labels = function(x) format(x, big.mark = " ", scientific = FALSE, trim = TRUE)) +
      labs(
        title = paste0(var_label(v), " — ", input$location),
        subtitle = if (smooth_ok) {
          "Moyenne mobile sur 7 jours"
        } else {
          paste0("Période : ", format(min(d$date), "%d/%m/%Y"), " au ", format(max(d$date), "%d/%m/%Y"))
        },
        x = NULL, y = var_label(v)
      ) +
      theme_dashboard(12)

    ggplotly(p, dynamicTicks = TRUE) %>%
      layout(hovermode = "x unified")
  })

  # --- Nuage de points cas totaux vs variable ----------------------------------
  output$scatterPlot <- renderPlotly({
    d <- filtered_data()
    v <- input$variable
    d$hover <- paste0(
      "<b>", format(d$date, "%d/%m/%Y"), "</b>",
      "<br>Cas totaux : ", fmt_num(d$total_cases),
      "<br>", var_label(v), " : ", fmt_num(d[[v]], 2)
    )

    p <- ggplot(d, aes(x = total_cases, y = .data[[v]], colour = date, text = hover)) +
      geom_point(size = 1.8, alpha = 0.85) +
      scale_colour_gradient(
        low = "#f39c12", high = "#6c3483",
        labels = function(x) format(as.Date(x, origin = "1970-01-01"), "%d/%m/%Y")
      ) +
      scale_x_continuous(labels = function(x) format(x, big.mark = " ", scientific = FALSE)) +
      labs(
        title = paste0("Cas totaux vs ", var_label(v), " — ", input$location),
        x = "Cas totaux", y = var_label(v), colour = "Date"
      ) +
      theme_dashboard(12)

    ggplotly(p, tooltip = "text")
  })

  # --- Boîtes à moustaches par continent ---------------------------------------
  output$boxPlot <- renderPlotly({
    d <- country_period()
    v <- input$variable

    p <- ggplot(d, aes(x = continent, y = .data[[v]], fill = continent)) +
      geom_boxplot(alpha = 0.75, outlier.size = 0.9) +
      labs(
        title = paste0(var_label(v), " par continent"),
        subtitle = "Une valeur par pays sur la période sélectionnée",
        x = NULL, y = var_label(v)
      ) +
      theme_dashboard(12) +
      theme(axis.text.x = element_text(angle = 20, hjust = 1),
            legend.position = "none")

    ggplotly(p)
  })

  # --- Facettes par continent : nouveaux cas -----------------------------------
  output$faceting_continent <- renderPlot({
    d <- continent_daily()
    ggplot(d, aes(x = date, y = new_cases)) +
      geom_line(colour = couleur_primaire, linewidth = 0.5) +
      facet_wrap(~ continent, scales = "free_y") +
      scale_x_date(date_breaks = "6 months", date_labels = "%b %Y") +
      labs(title = "Nouveaux cas par continent", x = NULL, y = "Nouveaux cas") +
      theme_dashboard(11) +
      theme(axis.text.x = element_text(angle = 30, hjust = 1))
  })

  # --- Facettes par continent : nouveaux décès ---------------------------------
  output$faceting_continent1 <- renderPlot({
    d <- continent_daily()
    ggplot(d, aes(x = date, y = new_deaths)) +
      geom_line(colour = couleur_sombre, linewidth = 0.5) +
      facet_wrap(~ continent, scales = "free_y") +
      scale_x_date(date_breaks = "6 months", date_labels = "%b %Y") +
      labs(title = "Nouveaux décès par continent", x = NULL, y = "Nouveaux décès") +
      theme_dashboard(11) +
      theme(axis.text.x = element_text(angle = 30, hjust = 1))
  })

  # --- Tableau des données -----------------------------------------------------
  output$dataTable <- renderDT({
    d <- filtered_data() %>%
      mutate(
        cardiovasc_death_rate = round(cardiovasc_death_rate, 1),
        diabetes_prevalence = round(diabetes_prevalence, 2),
        extreme_poverty = round(extreme_poverty, 2)
      ) %>%
      select(
        date, location, continent, total_cases, new_cases, total_deaths, new_deaths,
        population, aged_65_older, extreme_poverty, cardiovasc_death_rate,
        diabetes_prevalence
      )

    DT::datatable(
      d,
      rownames = FALSE,
      colnames = c(
        "Date", "Pays", "Continent", "Cas totaux", "Nouveaux cas",
        "Décès totaux", "Nouveaux décès", "Population", "65 ans + (%)",
        "Pauvreté extrême (%)", "Mortalité cardio. (pour 100 000)",
        "Diabète (%)"
      ),
      options = list(
        pageLength = 10,
        scrollX = TRUE,
        order = list(list(0, "desc")),
        language = dt_french
      )
    ) %>%
      DT::formatDate(columns = "date", method = "toLocaleDateString", params = list("fr-FR"))
  })

  # --- Carte mondiale par pays -------------------------------------------------
  output$worldMap <- renderPlotly({
    d <- country_period()
    d$hover <- paste0(
      "<b>", d$location, "</b> (", d$continent, ")",
      "<br>Population : ", fmt_num(d$population),
      "<br>Cas totaux (fin de période) : ", fmt_num(d$total_cases),
      "<br>Décès totaux (fin de période) : ", fmt_num(d$total_deaths),
      "<br>Nouveaux cas (période) : ", fmt_num(d$new_cases),
      "<br>Nouveaux décès (période) : ", fmt_num(d$new_deaths),
      "<br>Taux de létalité : ", fmt_num(d$cfr, 2), " %"
    )

    plot_geo() %>%
      add_trace(
        data = d,
        type = "choropleth",
        locations = ~iso_code,
        locationmode = "ISO-3",
        z = ~total_cases,
        colors = "Reds",
        text = ~hover,
        hoverinfo = "text",
        marker = list(line = list(color = "white", width = 0.4))
      ) %>%
      colorbar(title = "Cas totaux") %>%
      layout(
        title = list(
          text = paste0(
            "Cas cumulés par pays — ",
            format(input$dateRange[1], "%d/%m/%Y"), " au ",
            format(input$dateRange[2], "%d/%m/%Y")
          ),
          x = 0.02
        ),
        geo = map_geo,
        margin = list(l = 0, r = 0, t = 50, b = 0)
      )
  })

  # --- Carte par continent -----------------------------------------------------
  output$continentMap <- renderPlotly({
    pays <- country_period_all()

    # Agrégats par continent sur la période (chaque pays est compté une fois)
    agg <- pays %>%
      group_by(continent) %>%
      summarise(
        n_pays = n(),
        total_cases = sum(total_cases, na.rm = TRUE),
        total_deaths = sum(total_deaths, na.rm = TRUE),
        new_cases = sum(new_cases, na.rm = TRUE),
        new_deaths = sum(new_deaths, na.rm = TRUE),
        population = sum(population, na.rm = TRUE),
        .groups = "drop"
      ) %>%
      mutate(
        cfr = ifelse(total_cases > 0, total_deaths / total_cases * 100, NA_real_),
        hover = paste0(
          "<b>", continent, "</b> (", n_pays, " pays)",
          "<br>Population : ", fmt_num(population),
          "<br>Cas totaux : ", fmt_num(total_cases),
          "<br>Décès totaux : ", fmt_num(total_deaths),
          "<br>Nouveaux cas (période) : ", fmt_num(new_cases),
          "<br>Nouveaux décès (période) : ", fmt_num(new_deaths),
          "<br>Taux de létalité : ", fmt_num(cfr, 2), " %"
        )
      )

    # Plotly ne gère pas de choroplèthe par nom de continent : on colorie
    # chaque pays avec les totaux de son continent (codes ISO-3 fiables).
    d <- pays %>%
      select(iso_code, continent) %>%
      left_join(agg, by = "continent")

    plot_geo() %>%
      add_trace(
        data = d,
        type = "choropleth",
        locations = ~iso_code,
        locationmode = "ISO-3",
        z = ~total_cases,
        colors = "Reds",
        text = ~hover,
        hoverinfo = "text",
        marker = list(line = list(color = "white", width = 0.4))
      ) %>%
      colorbar(title = "Cas totaux") %>%
      layout(
        title = list(
          text = paste0(
            "Cas cumulés par continent — ",
            format(input$dateRange[1], "%d/%m/%Y"), " au ",
            format(input$dateRange[2], "%d/%m/%Y")
          ),
          x = 0.02
        ),
        geo = map_geo,
        margin = list(l = 0, r = 0, t = 50, b = 0)
      )
  })

  # --- Analyses croisées : nuages de points par pays ---------------------------
  make_risk_plot <- function(d, xvar, xlab, titre) {
    d$hover <- paste0(
      "<b>", d$location, "</b> (", d$continent, ")",
      "<br>", xlab, " : ", fmt_num(d[[xvar]], 2),
      "<br>Décès pour 100 000 hab. : ", fmt_num(d$deaths_per_100k, 1),
      "<br>Population : ", fmt_num(d$population)
    )

    p <- ggplot(d, aes(x = .data[[xvar]], y = deaths_per_100k, colour = continent)) +
      geom_point(aes(size = population, text = hover), alpha = 0.75) +
      scale_size_continuous(range = c(1.5, 10), guide = "none") +
      labs(title = titre, x = xlab, y = "Décès pour 100 000 habitants",
           colour = "Continent") +
      theme_dashboard(12)

    if (nrow(d) >= 3 && length(unique(stats::na.omit(d[[xvar]]))) > 1) {
      p <- p + geom_smooth(method = "lm", formula = y ~ x, se = FALSE,
                           colour = couleur_sombre, linewidth = 0.8)
    }
    ggplotly(p, tooltip = "text")
  }

  output$interactivePlot1 <- renderPlotly({
    make_risk_plot(
      country_period(), "cardiovasc_death_rate",
      "Mortalité cardiovasculaire (pour 100 000)",
      "Décès pour 100 000 habitants vs mortalité cardiovasculaire"
    )
  })

  output$interactivePlot2 <- renderPlotly({
    make_risk_plot(
      country_period(), "diabetes_prevalence",
      "Prévalence du diabète (%)",
      "Décès pour 100 000 habitants vs prévalence du diabète"
    )
  })

  # --- Évolution des décès pour 100 000 habitants (pays sélectionné) -----------
  output$interactivePlot3 <- renderPlotly({
    d <- filtered_data() %>%
      mutate(deaths_per_100k = per100k(total_deaths, population))
    d$hover <- paste0(
      "<b>", format(d$date, "%d/%m/%Y"), "</b>",
      "<br>Décès pour 100 000 hab. : ", fmt_num(d$deaths_per_100k, 1),
      "<br>Décès cumulés : ", fmt_num(d$total_deaths)
    )

    # plot_ly est utilisé ici car ggplotly découpe les lignes en segments
    # lorsqu'un aesthetic "text" est mappé sur geom_line.
    plot_ly(
      d,
      x = ~date, y = ~deaths_per_100k,
      type = "scatter", mode = "lines",
      line = list(color = couleur_primaire, width = 2),
      text = ~hover, hoverinfo = "text"
    ) %>%
      layout(
        title = list(
          text = paste0("Décès cumulés pour 100 000 habitants — ", input$location),
          x = 0.02
        ),
        xaxis = list(title = ""),
        yaxis = list(title = "Décès pour 100 000 habitants"),
        margin = list(t = 60)
      )
  })
}

# Lancement de l'application
shinyApp(ui = ui, server = server)
