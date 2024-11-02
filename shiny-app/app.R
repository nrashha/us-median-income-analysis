library(shiny)
library(tidyverse)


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
load("data/summary_stats.RData")

# Load LONG version of median and mean household income data
load("data/summary2.RData")



# =============================================================================
# Creating global variables for button options
# =============================================================================

education_choices <- unique(dataframe_hinc$characteristic)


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
    
    # Tab 1: Median vs. Mean Household Income
    tabPanel(
      title = "Household Income Comparison (2012-2023)",
      
      # Layout to choose income type
      sidebarLayout(
        sidebarPanel(
          radioButtons(
            inputId = "display_option",
            label = "Select Display Option:",
            choices = income_type_values,
            selected = "both"
          ),
          helpText("Tip: Use the brush tool to select and highlight specific points on the plot. 
               The table below will display data for the selected range."),
          width = 3
        ),
        
        # Plot and table for mean vs. median
        mainPanel(
          plotOutput(
            outputId = "income_plot",
            brush = brushOpts(
              id = "plot_brush",
              resetOnNew = TRUE
            )
          ),
          tableOutput(outputId = "selected_points"),
          width = 9
        )
      )
    ),
    
    # Tab 2: Education
    tabPanel(
      title = "Education Level over Time",
      
      # Sidebar panel with drop-down menu of education levels
      sidebarLayout(
        sidebarPanel(
          selectInput(
            inputId = "education",
            label = "Education Level of Householder Count over Time",
            choices = education_choices
          )
        ),
        
        mainPanel(
          plotOutput(outputId = "education_level_lineplot")
        )
      )
    )
  )
)

# =============================================================================
# Server
# =============================================================================
server <- function(input, output){
  
  
  # TAB 1: MEAN VS. MEDIAN HOUSEHOLD INCOME
  # reactive filtering based on button input
  filtered_data <- reactive({
    # Filter for only both mean and median income types
    data <- summary2 |> 
      filter(income_type %in% c("mean_inc", "median_inc"))
    
    # Further filter based on user input (mean vs. median vs. both)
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
      geom_line(size = 1.2) +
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
        legend.position = if (input$display_option == "both") "bottom" else "none",
        panel.background = element_rect(fill = "white"),
        panel.grid.major = element_line(color = "grey80", linetype = "dotted"),
        panel.grid.minor = element_blank(),
        plot.margin = margin(15, 15, 15, 15)
      ) +
      # change y-axis scale to represent dollars 
      scale_y_continuous(labels = scales::dollar_format())
  })
  
  output$selected_points <- renderTable({
    # Get the years from the brushed area using the filtered_data
    brushed_years <- brushedPoints(filtered_data(), 
                                   input$plot_brush,
                                   xvar = "year",
                                   yvar = "value")$year
    
    if (length(brushed_years) > 0) {
      summary_stats |>
        filter(year %in% brushed_years) |>
        select(
          year,
          median_inc,
          change_median_income,
          mean_inc,
          change_mean_income
        ) |>
        # rename column names
        rename(
          "Year" = year,
          "Median Income ($)" = median_inc,
          "Change in Median ($)" = change_median_income,
          "Mean Income ($)" = mean_inc,
          "Change in Mean ($)" = change_mean_income
        )
    } else {
      NULL  # Return NULL if no points are selected using brush
    }
  }) 

  
  
  # TAB 2: EDUCATION
  output$education_level_lineplot <-
    renderPlot({
      y_label <-
        names(education_choices)[education_choices == input$education]
      # names(price_buckets)[price_buckets == input$bucket]
      
      ggplot(dataframe_hinc |>
               filter(characteristic == input$education)) +
        geom_line(aes(x = year, y = total)) +
        labs(y = y_label,
             x = "Year") +
        theme_classic() +
        theme(text = element_text(size = 20))
    })
}

# =============================================================================
# Build app
# =============================================================================
shinyApp(ui = ui, server = server)