# app.R
# Shiny application for interactive analysis of the CIA Factbook 2020 data

library(shiny)
library(ggplot2)
library(plotly)
library(dplyr)
library(countrycode)
library(maps)
library(viridis)
library(DT)
library(jsonlite)

# --- Load data and remove BOM ---
raw_lines <- readLines("data_cia2.json", encoding = "UTF-8", warn = FALSE)
raw_lines[1] <- sub("\ufeff", "", raw_lines[1])
json_text <- paste(raw_lines, collapse = "\n")
cia_raw <- fromJSON(json_text, flatten = TRUE)

# --- Rename columns ---
cia <- cia_raw %>%
  rename(
    country                 = country,
    continent               = continent,
    expenditure             = expenditure,
    youth_unempl_rate       = youth_unempl_rate,
    net_migr_rate           = net_migr_rate,
    pop_growth_rate         = pop_growth_rate,
    electricity_fossil_fuel = electricity_fossil_fuel,
    life_expectancy         = life_expectancy,
    population              = population,
    area                    = area,
    iso3                    = ISO3
  )

# --- Prepare world map and filter problematic regions ---
problematic <- c(
  "Ascension Island", "Azores", "Barbuda", "Bonaire",
  "Canary Islands", "Chagos Archipelago", "Grenadines",
  "Heard Island", "Kosovo", "Madeira Island",
  "Micronesia", "Saba", "Saint Martin", "Siachen Glacier",
  "Sint Eustatius", "Virgin Islands"
)
world_map <- map_data("world") %>%
  filter(!region %in% problematic) %>%
  mutate(
    iso3 = countrycode(region, "country.name", "iso3c")
  )

# --- UI ---
ui <- fluidPage(
  titlePanel("AKSTA Statistical Computing: Analysis of World Indicators 2020"),
  p("Interactive visualization of various world indicators from the CIA Factbook 2020."),
  tabsetPanel(
    tabPanel("Univariate analysis",
             sidebarLayout(
               sidebarPanel(
                 selectInput(
                   "var_uni", "Variable:",
                   choices = c(
                     "Expenditure (% of GDP)"               = "expenditure",
                     "Youth Unemployment Rate (%)"         = "youth_unempl_rate",
                     "Net Migration Rate (‰)"              = "net_migr_rate",
                     "Population Growth (%)"               = "pop_growth_rate",
                     "Electricity from Fossil Fuels"       = "electricity_fossil_fuel",
                     "Life Expectancy (years)"             = "life_expectancy"
                   )
                 ),
                 actionButton("view_raw", "Show raw data")
               ),
               mainPanel(
                 tabsetPanel(
                   tabPanel("Map", plotlyOutput("map_plot")),
                   tabPanel("Global analysis",
                            plotlyOutput("boxplot_global"),
                            plotlyOutput("hist_density_global")
                   ),
                   tabPanel("Analysis per continent",
                            plotlyOutput("boxplot_cont"),
                            plotlyOutput("hist_density_cont")
                   )
                 )
               )
             )
    ),
    tabPanel("Multivariate analysis",
             sidebarLayout(
               sidebarPanel(
                 selectInput(
                   "x_var", "X-Axis:",
                   choices = names(cia)[grepl("rate|expenditure|life_expectancy", names(cia))]
                 ),
                 selectInput(
                   "y_var", "Y-Axis:",
                   choices = names(cia)[grepl("rate|expenditure|life_expectancy", names(cia))],
                   selected = "life_expectancy"
                 ),
                 selectInput(
                   "size_var", "Dot size after:",
                   choices = c("Population" = "population", "Area" = "area")
                 )
               ),
               mainPanel(plotlyOutput("scatter_plot"))
             )
    )
  )
)

# --- Server ---
server <- function(input, output, session) {
  
  # Reaactive Univariate-Data
  uni_data <- reactive({
    cia %>%
      select(country, continent, iso3, value = .data[[input$var_uni]])
  })
  
  # Map-Plot
  output$map_plot <- renderPlotly({
    plot_data <- world_map %>%
      left_join(uni_data(), by = "iso3")
    
    p <- ggplot(plot_data,
                aes(
                  x     = long, y       = lat, group = group,
                  fill  = value,
                  text  = paste0(country, ": ", round(value, 2))
                )
    ) +
      geom_polygon(color = "white") +
      scale_fill_viridis_c(na.value = "grey90") +
      coord_quickmap() +
      theme_minimal()
    
    ggplotly(p, tooltip = "text") %>%
      layout(
        xaxis = list(constrain = "domain"),
        yaxis = list(scaleanchor = "x", scaleratio = 1)
      )
  })
  
  # Raw-Modal
  observeEvent(input$view_raw, {
    showModal(modalDialog(
      DTOutput("raw_table"), size = "l", easyClose = TRUE
    ))
  })
  output$raw_table <- renderDT({
    uni_data() %>%
      arrange(desc(value)) %>%
      slice_head(n = 15) %>%
      rename(Land = country, Kontinent = continent, Wert = value)
  })
  
  # Global Boxplot
  output$boxplot_global <- renderPlotly({
    p <- ggplot(cia, aes(x = "Global", y = .data[[input$var_uni]])) +
      geom_boxplot(na.rm = TRUE) +
      labs(x = NULL, y = NULL) +
      theme_minimal()
    ggplotly(p)
  })
  
  # Global Histogram + Density
  output$hist_density_global <- renderPlotly({
    p <- ggplot(cia, aes(x = .data[[input$var_uni]])) +
      geom_histogram(aes(y = ..density..), bins = 30, alpha = 0.6, na.rm = TRUE) +
      geom_density(na.rm = TRUE) +
      theme_minimal()
    ggplotly(p)
  })
  
  
  # Continent-Boxplot
  output$boxplot_cont <- renderPlotly({
    df <- cia %>% filter(!is.na(continent))
    p <- ggplot(df,                                   # ← use df, not cia
                aes(x = continent,
                    y = .data[[input$var_uni]],
                    fill = continent)) +
      geom_boxplot(na.rm = TRUE) +
      theme_minimal()
    ggplotly(p)
  })
  
  
  
  # Continent-Density
  output$hist_density_cont <- renderPlotly({
    p <- ggplot(cia, aes(x = .data[[input$var_uni]], color = continent, group = continent)) +
      geom_density(na.rm = TRUE) +
      theme_minimal()
    ggplotly(p)
  })
  
  # Multivariate Scatterplot
  output$scatter_plot <- renderPlotly({
    p <- ggplot(cia,
                aes(
                  x     = .data[[input$x_var]],
                  y     = .data[[input$y_var]],
                  color = continent,
                  size  = .data[[input$size_var]]
                )
    ) +
      geom_point(alpha = 0.7, na.rm = TRUE) 
    
    # LOESS smoothing without size and with explicit formula
    p <- p +
      geom_smooth(
        data        = cia %>% filter(
          !is.na(.data[[input$x_var]]),
          !is.na(.data[[input$y_var]])
        ),
        aes(
          x      = .data[[input$x_var]],
          y      = .data[[input$y_var]],
          group  = continent,
          color  = continent
        ),
        method      = "loess",
        formula     = y ~ x,
        se          = FALSE,
        inherit.aes = FALSE,
        show.legend = FALSE,
        na.rm       = TRUE
      ) +
      theme_minimal()
    
    ggplotly(p) %>%
      layout(
        yaxis = list(scaleanchor = "x", scaleratio = 1)
      )
  })
  
}

# --- Start App ---
shinyApp(ui, server)
