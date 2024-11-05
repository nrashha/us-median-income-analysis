library(shiny)
library(tidyverse)
library(DT)
library(shinythemes)
library(scales)
library(plotly)


# =============================================================================
# Loading Data
# =============================================================================

#' Load `characteristic`, `year`, `total`, `median_income`, `mean_income`, 
#' `standard_median_error`, `standard_mean_error`, and $5,000 buckets ranging
#' from `under_5_000` to `x200_000_and_over` tibble objects and the tibble 
#' objects between typically of the format `x###_###_to_###_###` with the 
#' hundred thousands and tens of thousands place not being specified if not 
#' relevant to that bucket.
load("data/income.RData")

# Load WIDE version of median and mean household income data
load("data/summary_wide.RData")

# Load LONG version of median and mean household income data
load("data/summary_long.RData")



# =============================================================================
# Creating global variables for button options
# =============================================================================

# Used to identify unique education levels
education_choices <- unique(dataframe_hinc$characteristic)

# Dictionary of user friendly labels for each education level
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

# For Tab 3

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

degree_choices <- dataframe_hinc |>
  filter(!characteristic %in% c("All Households", "All households", ".Total (25+ years)", 
                                "Bachelor's Degree or more")) |>
  pull(characteristic) |>
  unique()

# For Median vs. Degree Tab

year_choices <- dataframe_hinc |>
  pull(year) |>
  unique() |>
  sort()

# Used for Median vs. Mean tab
income_type_values <- c(
  "Median Household Income" = "median",
  "Mean Household Income" = "mean",
  "Show Both" = "both"
)

# =============================================================================
# User interface
# =============================================================================

ui <- fluidPage(
  theme = shinytheme("united"),
  # Overarching title for the app
  titlePanel("Changes in Income based on Education Level in the US"),
  
  # Database citation
  p(tags$div(
    HTML(paste("Data is sourced by ",
               tags$a(href = "https://www.census.gov/programs-surveys/cps.html", "U.S. Census Bureau"),
               sep = ""))
  )),
  
  navbarPage(
    "Select a Tab:",
    
    # Tab 1: Median vs. Mean Household Income (MARIA)
    tabPanel(
      title = "Household Income Comparison (2012-2023)",
      # Learned about helpText from:
      # https://shiny.posit.co/r/reference/shiny/0.11.1/helptext
      # Layout to choose income type
      sidebarLayout(
        sidebarPanel(
          radioButtons(
            inputId = "display_option",
            label = "Select Household Income Option:",
            choices = income_type_values,
            selected = "both"
          ),
          helpText("Tip: Use the brush tool to select and highlight specific points on the plot. 
               The table below will display data for the selected range."),
          width = 3
        ),
        
        # Learned about brushOpts + usage from:
        # https://shiny.posit.co/r/reference/shiny/0.13.0/brushopts
        # and https://mastering-shiny.org/action-graphics.html
        # and https://shiny.posit.co/r/reference/shiny/0.14/plotoutput
        # Plot and table for mean vs. median
        mainPanel(
          plotOutput(
            outputId = "income_plot",
            brush = brushOpts(
              id = "plot_brush",
              resetOnNew = TRUE
            )
          ),
          dataTableOutput(outputId = "selected_points"),
          width = 9
        )
      )
    ),
    
    # Tab 2: Education (DESHAN)
    tabPanel(
      title = "Count of Householders by Education Level (2012-2023)",
      # Sidebar panel with drop-down menu of education levels
      sidebarLayout(
        sidebarPanel(
          selectInput(inputId = "education",
                      label = "Education Level of Householder Count over 
                                 Time",
                      choices = education_choices_labels),
          helpText("Tip: Hover over any point to check the education level,
                   number of people of that education level, and which year"),
          width = 3
        ),
        mainPanel(plotlyOutput(outputId = "education_level_lineplot"))
      )
    ),
    
    # Tab 3: Median Income by Educational Degree (Rashha)
    tabPanel(
      title = "Median Income of Householder by Educational Degree",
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
)
  

# =============================================================================
# Server
# =============================================================================
server <- function(input, output){
  
  
  # TAB 1: MEAN VS. MEDIAN HOUSEHOLD INCOME (MARIA)
  # reactive filtering based on button input
  filtered_data <- reactive({
    # Filter for only both mean and median income types
    data <- summary2 |> 
      filter(income_type %in% c("mean_inc", "median_inc"))
    
    # Further filter based on user input (mean vs. median vs. both)
    # Referenced:
    # https://stackoverflow.com/questions/45816510/use-
    # dplyr-conditional-filter-in-reactive-function-in-shiny
    if (input$display_option == "mean") {
      data |> filter(income_type == "mean_inc")
    } else if (input$display_option == "median") {
      data |> filter(income_type == "median_inc")
    } else {
      data  # Return both if option both is selected
    }
  })
  
  # plot for median and mean household incomes
  output$income_plot <- renderPlot({
    # Line graph for median and mean household income 
    ggplot(filtered_data(), aes(x = year, y = value,
                                color = income_type, 
                                group = income_type)) +
      geom_line(linewidth = 1.2) +
      geom_point(size = 3) +
      scale_color_manual(
         values = c("mean_inc" = "#FF6B6B", "median_inc" = "#4ECDC4"),
         labels = c("mean_inc" = "Mean Income", "median_inc" = "Median Income")
       ) +
      labs(
        x = "Year",
        y = "Income",
        color = "Income Type",
        # change plot title based on user's selection
        # Referenced: https://dplyr.tidyverse.org/reference/case_when.html
        title = case_when(
          input$display_option == "both" ~ "Mean vs. Median Household Income in the US",
          input$display_option == "mean" ~ "Mean Household Income in the US",
          input$display_option == "median" ~ "Median Household Income in the US"
        )
      ) +
      # styling plot
      theme(
        plot.title = element_text(hjust = 0.5, size = 25, face = "bold"),
        axis.title.x = element_text(size = 20, face = "bold"),
        axis.title.y = element_text(size = 20, face = "bold"),
        axis.text = element_text(size = 12),
        legend.title = element_text(size = 14, face = "bold"),
        legend.text = element_text(size = 12),
        legend.position = if (input$display_option == "both") "bottom" 
                          else "none",
        panel.grid.major = element_line(color = "grey80", linetype = "dotted")
      ) +
      # Change y-axis scale to represent dollars 
      scale_y_continuous(labels = scales::dollar_format())
  })
  
  # Display detailed summary table information using dataTable() 
  # Referenced: https://shiny.posit.co/r/reference/shiny/0.14/plotoutput ex.
  # Referenced Prof. Bailey's demo project for dataTable usage
  output$selected_points <-
    renderDataTable({
      # Get the years using brushedPoints() and the filtered_data
      brushed_years <-
        brushedPoints(filtered_data(),
                      input$plot_brush,
                      xvar = "year",
                      yvar = "value")$year
  
      if (length(brushed_years) > 0) {
          summary_stats |>
          filter(year %in% brushed_years) |>
          datatable(
            colnames = c("Year",
                         "Median Income ($)",
                         "Change in Median ($)",
                         "Mean Income ($)",
                         "Change in Mean ($)"),
            rownames = FALSE
          )
      } else {
        NULL  # Return NULL if no points are selected using brush
      }
    })
  

  # TAB 2: EDUCATION (DESHAN)
  output$education_level_lineplot <- renderPlotly({
    # Pulling respective label for variable using a dictionary
    y_label <-
      names(education_choices_labels)[education_choices_labels == input$education]
    
    #' Using ggplotly to create interactive plot.
    #' I use conditional statements to construct the plot for 
    #' "All Education Levels" and individual Education levels
    ggplotly(ggplot({if (input$education != "All Education Levels")
      dataframe_hinc |> filter(characteristic == input$education)
      else dataframe_hinc |>
        filter(! characteristic == c("All households",
                                     "....Total, 25 years and over")) |>
        filter(characteristic != "All Households") |>
        filter(characteristic != "Bachelor's degree or more")},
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
        theme(plot.title = element_text(hjust = 0.5, size = 12),
              axis.title.x = element_text(size = 10),
              axis.title.y = element_text(size = 10),
              # Added a lot of header margin due to clipping of text with plot
              plot.margin = margin(40, 15, 15, 15)) +
        guides(color = FALSE, group = FALSE),
      tooltip = c("year", "total", "characteristic"))
  })

  # TAB 3: Median Income by Degree (Rashha) 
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
        y = "Median Income",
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


# =============================================================================
# Build app
# =============================================================================
shinyApp(ui = ui, server = server)