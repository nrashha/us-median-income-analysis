

library(shiny)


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


education_choices <- unique(dataframe_hinc$characteristic)


# =============================================================================
# User interface
# =============================================================================

ui <- 
  navbarPage(
    title = "XXXXX",
    
    tabPanel(
      title = "Education Level over Time",
      # Sidebar panel with drop-down menu of education levels
      sidebarLayout(
        sidebarPanel(
          selectInput(inputId = "education",
                      label = h2("Education Level of Householder Count over 
                                 Time"),
                      choices = education_choices)
        ),
        mainPanel(plotOutput(outputId = "education_level_lineplot"))
      )
    )
  )


# =============================================================================
# Server
# =============================================================================
server <- function(input, output){
  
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