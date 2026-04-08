install.packages(c(
  "shiny",
  "shinydashboard",
  "tidyverse",
  "plotly",
  "DT",
  "leaflet"
))

library(shiny)
library(shinydashboard)
library(tidyverse)
library(plotly)
library(DT)
library(leaflet)

data <- read.csv("C:/Users/Lenovo/Downloads/HDI.csv")

data_long <- data %>%
  pivot_longer(cols = starts_with("hdi_"),
               names_to = "Year",
               values_to = "HDI") %>%
  mutate(Year = as.numeric(gsub("hdi_", "", Year))) %>%
  na.omit()

latest_data <- data_long %>%
  filter(Year == max(Year))


# UI
ui <- dashboardPage(
  skin = "black",
  dashboardHeader(title = "🌍 HDI Insight Studio"),
  dashboardSidebar(
    sidebarMenu(
      menuItem("Overview", tabName = "overview", icon = icon("chart-pie")),
      menuItem("Trends", tabName = "trends", icon = icon("chart-line")),
      menuItem("Comparison", tabName = "compare", icon = icon("balance-scale")),
      menuItem("Distribution", tabName = "dist", icon = icon("chart-bar")),   # NEW
      menuItem("Relationship", tabName = "scatter", icon = icon("project-diagram")), # NEW
      menuItem("Global Map", tabName = "map", icon = icon("globe"))
    ),
    br(),
    selectInput("region", "🌎 Region:",
                choices = unique(data_long$region)),
    selectInput("country", "🏳 Country:",
                choices = unique(data_long$country)),
    sliderInput("year", "📅 Year Range:",
                min = min(data_long$Year),
                max = max(data_long$Year),
                value = c(2000, 2021))
  ),
  dashboardBody(
    tags$head(tags$style(HTML("
      .content-wrapper, .right-side {
        background-color: #111827;
      }
      .box {
        border-radius: 12px;
        box-shadow: 0px 4px 12px rgba(0,0,0,0.5);
      }
      .small-box {
        border-radius: 12px;
      }
    "))),
    tabItems(
      tabItem(tabName = "overview",
              fluidRow(
                valueBoxOutput("avg_hdi"),
                valueBoxOutput("top_country"),
                valueBoxOutput("countries")
              ),
              fluidRow(
                box(width = 8, title = "📈 HDI Trend", status = "primary",
                    solidHeader = TRUE, plotlyOutput("trendPlot")),
                box(width = 4, title = "🌍 Region Share", status = "warning",
                    solidHeader = TRUE, plotlyOutput("piePlot"))
              )
      ),
      tabItem(tabName = "trends",
              box(width = 12, title = "📊 Country Trend",
                  status = "info", solidHeader = TRUE,
                  plotlyOutput("trendPlot2"))
      ),
      tabItem(tabName = "compare",
              box(width = 12, title = "🏆 Country Comparison",
                  status = "success", solidHeader = TRUE,
                  plotlyOutput("barPlot"))
      ),
      tabItem(tabName = "dist",
              box(width = 12, title = "📦 HDI Distribution",
                  status = "warning", solidHeader = TRUE,
                  plotlyOutput("histPlot"))
      ),
      tabItem(tabName = "scatter",
              box(width = 12, title = "🔗 HDI vs Rank",
                  status = "primary", solidHeader = TRUE,
                  plotlyOutput("scatterPlot"))
      ),
      tabItem(tabName = "map",
              box(width = 12, title = "🌍 Global HDI Map",
                  status = "danger", solidHeader = TRUE,
                  leafletOutput("mapPlot", height = 500))
      )
    )
  )
)

# SERVER
server <- function(input, output) {
  filtered_data <- reactive({
    data_long %>%
      filter(region == input$region,
             Year >= input$year[1],
             Year <= input$year[2])
  })
  output$avg_hdi <- renderValueBox({
    valueBox(
      round(mean(filtered_data()$HDI), 3),
      "Average HDI",
      icon = icon("chart-area"),
      color = "yellow"
    )
  })
  output$top_country <- renderValueBox({
    df <- filtered_data() %>%
      group_by(country) %>%
      summarise(avg = mean(HDI)) %>%
      arrange(desc(avg))
    valueBox(
      df$country[1],
      "Top Performer",
      icon = icon("medal"),
      color = "teal"
    )
  })
  output$countries <- renderValueBox({
    valueBox(
      length(unique(filtered_data()$country)),
      "Countries Covered",
      icon = icon("flag"),
      color = "maroon"
    )
  })
  output$trendPlot <- renderPlotly({
    plot_ly(filtered_data(),
            x = ~Year,
            y = ~HDI,
            type = 'scatter',
            mode = 'lines',
            line = list(color = "#00FFFF"))
  })
  output$piePlot <- renderPlotly({
    df <- filtered_data() %>%
      group_by(region) %>%
      summarise(avg = mean(HDI))
    plot_ly(df, labels = ~region, values = ~avg,
            type = 'pie',
            marker = list(colors = c("#FF5733", "#33FF57", "#3357FF")))
  })
  output$trendPlot2 <- renderPlotly({
    df <- data_long %>%
      filter(country == input$country)
    plot_ly(df,
            x = ~Year,
            y = ~HDI,
            type = 'scatter',
            mode = 'lines+markers',
            marker = list(color = "#FFD700"))
  })
  output$barPlot <- renderPlotly({
    df <- filtered_data() %>%
      group_by(country) %>%
      summarise(avg = mean(HDI))
    plot_ly(df,
            x = ~country,
            y = ~avg,
            type = 'bar',
            marker = list(color = "#FF8C00"))
  })
  output$histPlot <- renderPlotly({
    plot_ly(filtered_data(),
            x = ~HDI,
            type = "histogram",
            marker = list(color = "#00BFFF"))
  })
  output$scatterPlot <- renderPlotly({
    plot_ly(data,
            x = ~hdi_2021,
            y = ~hdi_rank_2021,
            type = "scatter",
            mode = "markers",
            marker = list(color = "#FF69B4"),
            text = ~country)
  })
  output$mapPlot <- renderLeaflet({
    leaflet(latest_data) %>%
      addProviderTiles("CartoDB.DarkMatter") %>%
      addCircleMarkers(
        lng = runif(nrow(latest_data), -180, 180),
        lat = runif(nrow(latest_data), -60, 80),
        radius = ~HDI * 10,
        color = "#00FFCC",
        popup = ~paste("<b>", country, "</b><br>HDI:", HDI)
      )
  })
}

shinyApp(ui, server)