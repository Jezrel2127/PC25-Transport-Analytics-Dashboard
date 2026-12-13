
library(shiny)
library(shinydashboard)
library(ggplot2)
library(DT)

# Load cleaned dataset
load_accident_data <- function() {
  read.csv(
    "data/rta_cleaned.csv",
    stringsAsFactors = FALSE
  )
}

# User Interface
ui <- dashboardPage(
  dashboardHeader(title = "Road Traffic Accident Analysis"),

  dashboardSidebar(
    sidebarMenu(
      menuItem("Overview", tabName = "overview", icon = icon("dashboard")),
      menuItem("Explore Data", tabName = "explore", icon = icon("table")),
      menuItem("Model Results", tabName = "models", icon = icon("brain")),
      menuItem("Forecast", tabName = "forecast", icon = icon("chart-line"))
    )
  ),

  dashboardBody(
    tabItems(

      # OVERVIEW
      tabItem(
        tabName = "overview",
        h2("Road Traffic Accident Analysis System"),
        p("PC25 Industry Analytics and Predictive Dashboard"),

        fluidRow(
          valueBoxOutput("total_records"),
          valueBoxOutput("total_features")
        ),

        h3("Accident Severity Distribution"),
        plotOutput("severity_plot")
      ),

      # EXPLORE DATA
      tabItem(
        tabName = "explore",
        h2("Explore Dataset"),
        DTOutput("data_table")
      ),

      # MODEL RESULTS
      tabItem(
        tabName = "models",
        h2("Model Results"),
        p("Model evaluation results will be displayed after validation."),
        tableOutput("model_table")
      ),

      # FORECAST
      tabItem(
        tabName = "forecast",
        h2("Time-Series Forecast"),
        p("Forecast results will be displayed after time-series validation."),
        tableOutput("forecast_table")
      )
    )
  )
)

# Server
server <- function(input, output, session) {

  accident_data <- reactive({
    load_accident_data()
  })

  output$total_records <- renderValueBox({
    valueBox(
      format(nrow(accident_data()), big.mark = ","),
      "Accident Records",
      icon = icon("car-crash"),
      color = "blue"
    )
  })

  output$total_features <- renderValueBox({
    valueBox(
      ncol(accident_data()),
      "Dataset Features",
      icon = icon("table"),
      color = "green"
    )
  })

  output$severity_plot <- renderPlot({

    d <- accident_data()

    validate(
      need(
        "Accident_severity" %in% names(d),
        "Accident_severity column is missing."
      )
    )

    ggplot(
      d,
      aes(x = Accident_severity, fill = Accident_severity)
    ) +
      geom_bar() +
      labs(
        title = "Accident Severity Distribution",
        x = "Accident Severity",
        y = "Number of Records",
        caption = "Source: Cleaned Addis Ababa Road Traffic Accident Dataset"
      ) +
      theme_minimal() +
      theme(legend.position = "none")
  })

  output$data_table <- renderDT({

    datatable(
      accident_data(),
      options = list(
        pageLength = 10,
        scrollX = TRUE
      ),
      filter = "top"
    )
  })

  output$model_table <- renderTable({

    data.frame(
      Model = c(
        "Logistic Regression",
        "Multiple Linear Regression",
        "Holt-Winters"
      ),
      Status = c(
        "Pending validation",
        "Pending validation",
        "Pending validation"
      ),
      Result = c(
        "Not yet verified",
        "Not yet verified",
        "Not yet verified"
      )
    )
  })

  output$forecast_table <- renderTable({

    data.frame(
      Item = c(
        "Total Accident Records",
        "Dataset Coverage",
        "Monthly Observations",
        "Forecast Status"
      ),
      Result = c(
        "12,316",
        "2017-2020",
        "Not yet established",
        "Pending validation"
      )
    )
  })
}

shinyApp(ui = ui, server = server)
