# This is a Shiny web application.
# Median Household Income vs. Highest Educational Attainment of Householder, by Year (2012-2023)


# load packages 
library(shiny)
library(tidyverse)
library(scales)

# import data
load("data/income.RData")

# filtering out degree choices that are not needed for app 
# defining necessary year choices for the app 
degree_choices <- dataframe_hinc |>
  pull(characteristic) |>
  unique()

year_choices <- dataframe_hinc |>
  pull(year) |>
  unique() |>
  sort()

# UI begins here 
# UI Code
ui <- fluidPage(
  titlePanel("Median Household Income vs Educational Degree (2012-2023)"),
  
  tabPanel(
    title = "Income Plot",
    
    sidebarLayout(
      sidebarPanel(
        conditionalPanel(
          condition = "!input.show_all_degrees",
          selectInput(inputId = "selected_degree",
                      label = "Select Educational Degree(s):",
                      choices = degree_choices,
                      multiple = TRUE,
                      selectize = TRUE, 
                      selected = c("<9th Grade", "High School Graduate", 
                                   "Bachelor's Degree", "Master's Degree"))
        ),
        checkboxInput(inputId = "show_all_degrees", label = "Show All Degrees", value = FALSE),
        conditionalPanel(
          condition = "!input.show_all_years",
          selectInput(inputId = "selected_year",
                      label = "Select Year:",
                      choices = year_choices,
                      selected = "2022")
        ),
        checkboxInput(inputId = "show_all_years", label = "Show All Years", value = FALSE),
        
        # Sliders for adjustable plot dimensions
        sliderInput(inputId = "plot_width", label = "Plot Width (within %):", min = 50, max = 110, value = 110),
        sliderInput(inputId = "plot_height", label = "Plot Height (pixels):", min = 400, max = 800, value = 550),
        width = 3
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
    if (input$show_all_years && input$show_all_degrees) {
      dataframe_hinc |>
        filter(characteristic %in% degree_choices)
    } else if (input$show_all_years) {
      dataframe_hinc |>
        filter(characteristic %in% input$selected_degree)
    } else if (input$show_all_degrees) {
      dataframe_hinc |>
        filter(year == input$selected_year, characteristic %in% degree_choices)
    } else {
      dataframe_hinc |>
        filter(
          year == input$selected_year,
          characteristic %in% input$selected_degree
        )
    }
  })
  
  output$dynamic_plot <- renderUI({
    plotOutput("inc_plot", width = paste0(input$plot_width, "%"), height = paste0(input$plot_height, "px"))
  })
  
  output$inc_plot <- renderPlot({
    ggplot(reactive_data(), aes(x = characteristic, y = median_income, 
                                fill = if (input$show_all_years) as.factor(year) else characteristic)) +
      geom_bar(stat = "identity", position = if (input$show_all_years) "dodge" else "stack") +
      labs(
        title = if (input$show_all_years) "Median Income of Householder by Educational Degree (2012–2023)" 
        else paste("Median Income of Householder by Educational Degree in", input$selected_year),
        x = "Educational Degree",
        y = "Median Income in USD",
        fill = if (input$show_all_years) "Year" else "Educational Degree"
      ) +
      {if (!input$show_all_years) scale_fill_manual(values = c(
        "<9th Grade" = "#F8766D",
        "9-12th (No Diploma)" = "#D29200",
        "High School Graduate" = "#93AA01",
        "Some College (No Degree)" = "#00BA39",
        "Associate Degree" = "#07C2A0",
        "Bachelor's Degree" = "#02B9E3",
        "Master's Degree" = "#609CFF",
        "Professional Degree" = "#DB73FB",
        "Doctorate Degree" = "#FF61C3"
      ))} +
      scale_y_continuous(labels = scales::comma) + 
      theme_minimal() +
      theme(
        #comment here for rel()
        plot.title = element_text(size = rel(1.6), face = "bold", hjust = 0.5, color = "#654321"),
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
    filter_data <- if (input$show_all_years && input$show_all_degrees) {
      dataframe_hinc |>
        filter(characteristic %in% degree_choices)
    } else if (input$show_all_years) {
      dataframe_hinc |>
        filter(characteristic %in% input$selected_degree)
    } else if (input$show_all_degrees) {
      dataframe_hinc |>
        filter(year == input$selected_year, characteristic %in% degree_choices)
    } else {
      dataframe_hinc |>
        filter(
          year == input$selected_year,
          characteristic %in% input$selected_degree
        )
    }
    
    filter_data |>
      arrange(year, desc(median_income)) |>
      select(
        Year = year, 
        'Degree of Householder' = characteristic, 
        `Median Income, in Dollars` = median_income
      )
  }, options = list(
    pageLength = 5,
    lengthMenu = c(5, 9, 18, 50, 100)
  ))
}
# Run the application
shinyApp(ui = ui, server = server)
