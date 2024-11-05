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
  filter(!characteristic %in% c("All Households", "All households", "....Total, 25 years and over", 
                                "Bachelor's degree or more")) |>
  pull(characteristic) |>
  unique()

education_choices <- unique(dataframe_hinc$characteristic)

education_choices_labels <- c("All Education Levels" = "All Education Levels",
                              "Less than 9th Grade" = education_choices[3],
                              "9th to 12 Grade (No Diploma)" = 
                                education_choices[4],
                              "High School Graduate\n(includes equivalency)" = 
                                education_choices[5],
                              "Some College, No Degree" = education_choices[6],
                              "Associate Degree" = education_choices[7],
                              "Bachelor's Degree" = education_choices[9],
                              "Master's Degree" = education_choices[10],
                              "Professional Degree" = education_choices[11],
                              "Doctorate Degree" = education_choices[12])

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
        selectInput (inputId = "selected_degree",
                    label = "Select Educational Degree(s):",
                    choices = education_choices_labels,
                    multiple = TRUE,
                    selectize = TRUE,
                    selected = education_choices_labels), 
        
        # Dropdown for selecting a single year
        selectInput(inputId = "selected_year",
                    label = "Select Year:",
                    choices = year_choices,
                    selected = 2023)  # Default to 2023
      ),
      
      mainPanel(
        plotOutput("income_plot"),
        dataTableOutput("income_table")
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
    ggplot(reactive_data(), aes(x = characteristic, y = median_income, fill = characteristic)) +
      geom_bar(stat = "identity") +
      labs(
        title = paste("Median Income by Educational Degree in", 
                      input |> 
                        pluck("selected_year")),
        x = "Educational Degree",
        y = "Median Income"
      ) +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
  })
  
  output$income_table <- renderDataTable({
    dataframe_hinc |>
        filter(
          characteristic %in% (input |> pluck("selected_degree"))
        ) |>
      arrange(year, desc(median_income)) |>
      select(Year = year, 'Degree of Householder' = characteristic, `Median Income, in Dollars` = median_income)
  }, options = list(
    pageLength = 9,  # Default number of entries to show
    lengthMenu = c(9, 18, 50, 100, "All")  # Dropdown options for number of entries
  ))
}

# Run the application
shinyApp(ui = ui, server = server)
