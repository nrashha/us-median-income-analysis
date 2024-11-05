# =============================================================================
# This Shiny app explores household income
# Tab (Deshan): 
# =============================================================================

library(shiny)
library(ggplot2)
library(scales)
library(plotly)

#' Load `characteristic`, `year`, `total`, `median_income`, `mean_income`, 
#' `standard_median_error`, `standard_mean_error`, and $5,000 buckets ranging
#' from `under_5_000` to `x200_000_and_over` tibble objects and the tibble 
#' objects between typically of the format `x###_###_to_###_###` with the 
#' hundred thousands and tens of thousands place not being specified if not 
#' relevant to that bucket.
load("data/income.RData")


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

percentage_of_householders <- c(1, total)

# =============================================================================
# User interface
# =============================================================================

ui <- 
  navbarPage(
    title = "Households",
    
    tabPanel(
      title = "Level of Education over Time",
      # Sidebar panel with drop-down menu of education levels
      sidebarLayout(
        sidebarPanel(
          selectInput(inputId = "education",
                      label = h2("Education Level of Householder Count over 
                                 Time"),
                      choices = education_choices_labels),
          helpText("Tip: Hover over any point to check the education level,
                   number of people of that education level, and which year"),
        # checkboxGroupInput(inputId = "percentage",
        #                    label = "% of Population",
        #                    choices = percentage_of_householders)
        # ),
        mainPanel(plotlyOutput(outputId = "education_level_lineplot"))
      )
    )
  )


# =============================================================================
# Server
# =============================================================================
server <- function(input, output){
  
  output$education_level_lineplot <-
    renderPlotly({
      # Pulling respective label for variable using a dictionary
      y_label <-
        names(education_choices_labels)[education_choices_labels == input$education]

      #' Using ggplotly to create interactive plot.
      #' I use conditional statements to construct the plot for 
      #' "All Education Levels" and individual Education levels
      ggplotly(ggplot({if (input$education != "All Education Levels")
        dataframe_hinc |> filter(characteristic == input$education)
        else dataframe_hinc |>
          filter(!characteristic %in% c("Bachelor's degree or more",
                                     "....Total, 25 years and over")) |>
          filter(!characteristic %in% "All Households") |>
          filter(!characteristic %in% "All households")},
        aes(x = year, 
            y = total,
            group = characteristic,   #' Grouping by characteristic so that
                                      #' "All Education Levels" plot separate
                                      #' lines for each Education Level
            color = characteristic
            )) +
        geom_line() + 
        geom_point() +
        scale_x_continuous(breaks = breaks_pretty()) +
        #' Manually colored by characteristic as dynamic implementation via
        #' color_label similar to y_label is not compatible with shinyApp.
        {if (input$education != "All Education Levels")
        scale_color_manual(
          values = c("Less than 9th grade" = "#DB73FB", 
                     "9th to 12th grade, no diploma" = "#07C2A0", 
                     "High school graduate (includes equivalency)" = "#609CFF",
                     "Associate degree" = "#FF61C3", 
                     "Some college, no degree" = "#02B9E3",
                     "..Bachelor's degree" = "#F8766D", 
                     "..Master's degree" = "#93AA01", 
                     "..Professional degree" = "#00BA39", 
                     "..Doctorate degree" = "#D29200")
        )} +
        # Using `str_glue()` to have plot accurate titles
        labs(y = str_glue("Count of {y_label}"),
             x = "Year",
             title = str_glue("Count of {y_label}\nHouseholders from 2012 to 2023")) +
        theme_classic() +
        theme(text = element_text(size = 10),
              plot.title = element_text(hjust = 0.5, size = 15, face = "bold"),
              axis.title.x = element_text(size = 10, face = "bold"),
              axis.title.y = element_text(size = 10, face = "bold"),
              # Added a lot of header margin due to clipping of text with plot
              plot.margin = margin(55, 15, 15, 15)) +
        guides(color = FALSE, group = FALSE),
        tooltip = c("year", "total", "characteristic"))
    })
}

# =============================================================================
# Build app
# =============================================================================
shinyApp(ui = ui, server = server)