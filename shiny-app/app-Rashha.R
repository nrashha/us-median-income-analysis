# This is a Shiny web application. 
# Household Income vs. Educational Attainment of Householder, by Year (2012-2023)

library(shiny)
library(bslib)
library(shinythemes)
library(tidyverse)
library(DT)

# Import data
load("data/income.RData")


filtered_data <- dataframe_hinc %>%
  filter(characteristic %in% c("High School", "Associate Degree", "Bachelor's Degree", 
                               "Master's Degree", "Doctorate", "Professional Degree"),
         hinc_year >= 2012, hinc_year <= 2023)

# Create the UI
ui <- fluidPage(
  titlePanel("Median Income vs Educational Degree"),
  
  sidebarLayout(
    sidebarPanel(
      selectInput(inputId = "selected_year",
                  label = "Choose Year:",
                  choices = unique(filtered_data$year),
                  selected = 2023)
    ),
    
    mainPanel(
      plotOutput("income_plot")
    )
  )
)

# Create the server logic
server <- function(input, output) {
  
  # Create a reactive plot based on the selected year
  output$income_plot <- renderPlot({
    # Filter data for the selected year
    year_data <- filtered_data %>%
      filter(year == input$selected_year)
    
    # Create the plot
    ggplot(year_data, aes(x = characteristic, y = median_income, fill = characteristic)) +
      geom_bar(stat = "identity") +
      labs(title = paste("Median Income by Educational Degree in", input$selected_year),
           x = "Educational Degree",
           y = "Median Income") +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1)) # Tilt labels for readability
  })
}

# Run the application
shinyApp(ui = ui, server = server)