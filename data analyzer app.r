install.packages(c("shiny", "ggplot2", "dplyr", "readr", "DT"))
library(shiny)
library(ggplot2)
library(dplyr)
library(DT)
library(readr)

ui <- fluidPage(
  titlePanel("R Data Analysis Web App"),
  
  sidebarLayout(
    sidebarPanel(
      fileInput("file", "Upload CSV File", accept = ".csv"),
      selectInput("analysis", "Select Analysis",
                  choices = c("Summary", "Plot", "Correlation")),
      uiOutput("column_ui")
    ),
    
    mainPanel(
      tableOutput("summary"),
      plotOutput("plot"),
      tableOutput("correlation")
    )
  )
)

server <- function(input, output, session) {
  
  data <- reactive({
    req(input$file)
    read.csv(input$file$datapath)
  })
  
  output$column_ui <- renderUI({
    req(data())
    numeric_cols <- names(data())[sapply(data(), is.numeric)]
    selectInput("column", "Select Column", choices = numeric_cols)
  })
  
  output$summary <- renderTable({
    req(data())
    if(input$analysis == "Summary") {
      summary(data())
    }
  })
  
  output$plot <- renderPlot({
    req(data(), input$column)
    if(input$analysis == "Plot") {
      ggplot(data(), aes_string(x = input$column)) + 
        geom_histogram(binwidth = 1, fill = "skyblue", color = "black")
    }
  })
  
  output$correlation <- renderTable({
    req(data())
    if(input$analysis == "Correlation") {
      round(cor(data()[sapply(data(), is.numeric)]), 2)
    }
  })
}

shinyApp(ui = ui, server = server)
