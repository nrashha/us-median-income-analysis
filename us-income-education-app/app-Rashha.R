# This is a Shiny web application.
# Household Income vs. Educational Attainment of Householder, by Year (2012-2023)

library(shiny)
library(bslib)
library(shinythemes)
library(tidyverse)
library(DT)
library(plotly)

# Import data
load("data/income.RData")

dataframe_hinc <- dataframe_hinc |>
  mutate(characteristic = recode(characteristic,
                                 "....Total, 25 years and over" = "Total",
                                 "Less than 9th grade" = "<9th Grade",
                                 "9th to 12th grade, no diploma" = "9-12th (No Diploma)",
                                 "High school graduate (includes equivalency)" = "High School Graduate",
                                 "Some college, no degree" = "Some College (No Degree)",
                                 "Associate degree" = "Associate Degree",
                                 "Bachelor's degree or more" = "Bachelor's Degree or More",
                                 "..Bachelor's degree" = "Bachelor's Degree",
                                 "..Master's degree" = "Master's Degree",
                                 "..Professional degree" = "Professional Degree",
                                 "..Doctorate degree" = "Doctorate Degree"),
characteristic = factor(characteristic, levels = c(
    "Total", "<9th Grade", "9-12th (No Diploma)", 
    "High School Graduate", "Some College (No Degree)", 
    "Associate Degree", "Bachelor's Degree or More", 
    "Bachelor's Degree", "Master's Degree", 
    "Professional Degree", "Doctorate Degree"
  ))
  )

# Define degree choices and available years
degree_choices <- dataframe_hinc |>
  filter(!characteristic %in% c("All Households", "All households", "Total", 
                                "Bachelor's degree or more", NA)) |>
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
        selectInput (inputId = "selected_degree",
                    label = "Select Educational Degree(s):",
                    choices = degree_choices,
                    multiple = TRUE,
                    selectize = TRUE,
                    selected = degree_choices), 
        
        # Dropdown for selecting a single year
        selectInput(inputId = "selected_year",
                    label = "Select Year:",
                    choices = year_choices,
                    selected = 2023),
        width = 3,
        
        numericInput(inputId = "plot_width", label = "Plot Width (pixels):", value = 1050),
        numericInput(inputId = "plot_height", label = "Plot Height (pixels):", value = 550)
      ),
      
      mainPanel(
        uiOutput("dynamic_plot"),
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
  
  output$dynamic_plot <- renderUI({
    plotOutput("inc_plot", width = paste0(input$plot_width, "px"), height = paste0(input$plot_height, "px"))
  })
  
  output$inc_plot <- renderPlot({
    ggplot(reactive_data(), aes(x = characteristic, y = median_income, fill = characteristic)) +
      geom_bar(stat = "identity") +
      labs(
        title = paste("Median Income of Householder by Educational Degree in", 
                      input |> 
                        pluck("selected_year")),
        x = "Educational Degree",
        y = "Median Income, in USD",
        fill = "Educational Degree"
      ) +
      theme_minimal() +
      theme(plot.title = element_text(size = 20, face = "bold", hjust = 0.5, color = "#654321"),
            axis.title.x = element_text(size = 15, face = "bold", margin = margin(t = 15)),
            axis.title.y = element_text(size = 15, face = "bold", margin = margin(r = 18)),
            axis.text.x = element_text(size = 13, angle = 45, hjust = 1),
            axis.text.y = element_text(size = 12),
            legend.title = element_text(size = 14, face = "bold", color = "#654321"),  
            legend.text = element_text(size = 12, color = "#654321"),                    
            legend.background = element_rect(fill = "white", color = "#654321"),           
            legend.key = element_rect(fill = "white", color = NA)           
            )
    })
  
  output$income_table <- renderDataTable({
    dataframe_hinc |>
        filter(
          year == input$selected_year,
          characteristic %in% (input |> pluck("selected_degree"))
        ) |>
      arrange(year, desc(median_income)) |>
      select(Year = year, 'Degree of Householder' = characteristic, `Median Income, in Dollars` = median_income)
  }, options = list(
    pageLength = 5,  # Default number of entries to show
    lengthMenu = c(5, 9, 18, 50, 100, "All")  # Dropdown options for number of entries
  ))
}

# Run the application
shinyApp(ui = ui, server = server)
