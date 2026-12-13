library(shiny)
library(shinydashboard)
library(ggplot2)
library(DT)

# LOAD DATA
accident_data <- read.csv("data/rta_cleaned.csv", stringsAsFactors = FALSE)
severity_data <- read.csv("output/severity_summary.csv")
weather_data <- read.csv("output/weather_summary.csv")
road_data <- read.csv("output/road_surface_summary.csv")
day_data <- read.csv("output/day_of_week_summary.csv")
cause_data <- read.csv("output/accident_cause_summary.csv")
model_data <- read.csv("output/model_comparison.csv")
significance_data <- read.csv("output/logistic_significance_test.csv")

ui <- dashboardPage(
  dashboardHeader(title = "Transport Analytics System"),

  dashboardSidebar(
    sidebarMenu(
      menuItem("Overview", tabName = "overview", icon = icon("dashboard")),
      menuItem("Explore Data", tabName = "explore", icon = icon("table")),
      menuItem("Accident Analysis", tabName = "analysis", icon = icon("chart-bar")),
      menuItem("Predictive Model", tabName = "models", icon = icon("brain")),
      menuItem("Forecast", tabName = "forecast", icon = icon("chart-line"))
    )
  ),

  dashboardBody(
    tabItems(
      tabItem(
        tabName = "overview",
        h2("Road Traffic Accident Analytics Dashboard"),
        p("PC25 Industry Analytics and Predictive Dashboard"),
        fluidRow(
          valueBoxOutput("records_box"),
          valueBoxOutput("features_box"),
          valueBoxOutput("severe_box")
        ),
        box(
          title = "Accident Severity Distribution",
          width = 12,
          plotOutput("severity_plot", height = 350)
        )
      ),

      tabItem(
        tabName = "explore",
        h2("Explore Accident Dataset"),
        box(
          title = "Dataset Explorer",
          width = 12,
          selectInput(
            "severity_filter",
            "Accident Severity",
            choices = c("All", sort(unique(accident_data$Accident_severity)))
          ),
          DTOutput("data_table")
        )
      ),

      tabItem(
        tabName = "analysis",
        h2("Accident Analysis"),
        fluidRow(
          box(title = "Weather Conditions", width = 6,
              plotOutput("weather_plot", height = 300)),
          box(title = "Road Surface Conditions", width = 6,
              plotOutput("road_plot", height = 300))
        ),
        fluidRow(
          box(title = "Accidents by Day", width = 6,
              plotOutput("day_plot", height = 300)),
          box(title = "Recorded Accident Causes", width = 6,
              plotOutput("cause_plot", height = 300))
        )
      ),

      tabItem(
        tabName = "models",
        h2("Predictive Model Evaluation"),
        box(title = "Model Comparison", width = 12,
            DTOutput("model_table")),
        box(title = "Logistic Regression Significance", width = 12,
            p("Significance threshold: 0.05"),
            DTOutput("significance_table"))
      ),

      tabItem(
        tabName = "forecast",
        h2("Time-Series Forecast"),
        box(
          title = "Forecast Validation Status",
          width = 12,
          status = "warning",
          p("Forecast is pending a validated monthly or quarterly dataset."),
          p("The current dataset does not contain a complete accident date or month field."),
          tableOutput("forecast_status")
        )
      )
    )
  )
)

server <- function(input, output, session) {

  filtered_data <- reactive({
    d <- accident_data
    if (input$severity_filter != "All") {
      d <- d[d$Accident_severity == input$severity_filter, ]
    }
    d
  })

  output$records_box <- renderValueBox({
    valueBox(format(nrow(accident_data), big.mark = ","),
             "Accident Records", icon = icon("car"), color = "blue")
  })

  output$features_box <- renderValueBox({
    valueBox(ncol(accident_data), "Dataset Features",
             icon = icon("table"), color = "green")
  })

  output$severe_box <- renderValueBox({
    severe <- sum(accident_data$Accident_severity != "Slight Injury")
    valueBox(format(severe, big.mark = ","),
             "Severe Accident Records",
             icon = icon("exclamation-triangle"), color = "red")
  })

  output$severity_plot <- renderPlot({
    ggplot(severity_data,
           aes(x = Accident_Severity, y = Frequency,
               fill = Accident_Severity)) +
      geom_col() +
      labs(x = "Accident Severity", y = "Records") +
      theme_minimal() +
      theme(legend.position = "none")
  })

  output$data_table <- renderDT({
    datatable(filtered_data(), filter = "top",
              options = list(pageLength = 10, scrollX = TRUE))
  })

  output$weather_plot <- renderPlot({
    ggplot(weather_data,
           aes(x = reorder(Weather_Condition, Frequency), y = Frequency)) +
      geom_col(fill = "steelblue") +
      coord_flip() +
      labs(x = "Weather", y = "Accidents") +
      theme_minimal()
  })

  output$road_plot <- renderPlot({
    ggplot(road_data,
           aes(x = reorder(Road_Condition, Frequency), y = Frequency)) +
      geom_col(fill = "darkgreen") +
      coord_flip() +
      labs(x = "Road Surface", y = "Accidents") +
      theme_minimal()
  })

  output$day_plot <- renderPlot({
    ggplot(day_data,
           aes(x = Day_of_Week, y = Frequency)) +
      geom_col(fill = "orange") +
      labs(x = "Day", y = "Accidents") +
      theme_minimal()
  })

  output$cause_plot <- renderPlot({
    ggplot(cause_data,
           aes(x = reorder(Accident_Cause, Frequency), y = Frequency)) +
      geom_col(fill = "firebrick") +
      coord_flip() +
      labs(x = "Recorded Cause", y = "Accidents") +
      theme_minimal()
  })

  output$model_table <- renderDT({
    datatable(model_data, options = list(pageLength = 10, scrollX = TRUE))
  })

  output$significance_table <- renderDT({
    datatable(significance_data,
              options = list(pageLength = 15, scrollX = TRUE))
  })

  output$forecast_status <- renderTable({
    data.frame(
      Item = c("Current Dataset", "Dataset Rows",
               "Monthly Data", "Forecast Status"),
      Result = c("Addis Ababa Road Traffic Accident Dataset",
                 nrow(accident_data),
                 "Not yet validated",
                 "Pending additional time-series dataset")
    )
  })
}

shinyApp(ui = ui, server = server)
