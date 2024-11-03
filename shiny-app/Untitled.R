# This is a Shiny web application.
# Household Income vs. Educational Attainment of Householder, by Year (2012-2023)

library(shiny)
library(bslib)
library(shinythemes)
library(tidyverse)
library(DT)

# Import data
load("data/income.RData")

# Define degree choices and available years
degree_choices <- dataframe_hinc |>
  filter(!characteristic %in% c("All households", "Total (25 years or older)")) |>
  pull(characteristic) |>
  unique()

year_choices <- dataframe_hinc |>
  pull(year) |>
  unique() |>
  sort()

# Create the UI
ui <- fluidPage(
  titlePanel("Median Household Income vs Educational Degree"),
  
  tabPanel(
    title = "Income Plot",
    
    sidebarLayout(
      sidebarPanel(
        selectizeInput(inputId = "selected_degree",
                       label = "Select Educational Degree(s):",
                       choices = degree_choices,
                       multiple = TRUE,
                       selected = NULL),
        
        selectInput(inputId = "selected_year",
                    label = "Select Year:",
                    choices = year_choices,
                    selected = 2023)
      ),
      
      mainPanel(
        plotOutput("income_plot", brush = "plot_brush"),
        dataTableOutput("brushed_data")
      )
    )
  )
)

# Create the server logic
server <- function(input, output) {
  
  reactive_data <- reactive({
    dataframe_hinc |>
      filter(
        year == input |> pluck("selected_year"),
        characteristic %in% (input |> pluck("selected_degree"))
      )
  })
  
  output$income_plot <- renderPlot({
    ggplot(reactive_data(), aes(x = characteristic, y = median_income, color = characteristic)) +
      geom_point(size = 3) +  # Scatter plot with points
      labs(
        title = paste("Median Income by Educational Degree in", input |> pluck("selected_year")),
        x = "Educational Degree",
        y = "Median Income"
      ) +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
  })
  
  # Data table output for brushed points
  output$brushed_data <- renderDataTable({
    brushedPoints(reactive_data(), input |> pluck("plot_brush"))
  })
}

# Run the application
shinyApp(ui = ui, server = server)
