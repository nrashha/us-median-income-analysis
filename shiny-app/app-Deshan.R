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

price_buckets <-
  c("Under $5,000" = "under_5_000",
    "$5,000 to $9,999" = "x5_000_to_9_999",
    "$10,000 to $14,999" = "x10_000_to_14_999",
    "$15,000 to $19,999" = "x15_000_to_19_999",
    "$20,000 to $24,999" = "x20_000_to_24_999",
    "$25,000 to $29,999" = "x25_000_to_29_999",
    "$30,000 to $34,999" = "x30_000_to_34_999",
    "$35,000 to $39,999" = "x35_000_to_39_999",
    "$40,000 to $44,999" = "x40_000_to_44_999",
    "$45,000 to $49,999" = "x45_000_to_49_999",
    "$50,000 to $54,999" = "x50_000_to_54_999",
    "$55,000 to $59,999" = "x55_000_to_59_999",
    "$60,000 to $64,999" = "x60_000_to_64_999",
    "$65,000 to $69,999" = "x65_000_to_69_999",
    "$70,000 to $74,999" = "x70_000_to_74_999",
    "$75,000 to $79,999" = "x75_000_to_79_999",
    "$80,000 to $84,999" = "x80_000_to_84_999",
    "$85,000 to $89,999" = "x85_000_to_89_999",
    "$90,000 to $94,999" = "x90_000_to_94_999",
    "$95,000 to $99,999" = "x95_000_to_99_999",
    "$200,000 and over" = "x200_000_and_over")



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


# education_color_df <- data.frame(characteristic = education_choices,
#                                  colors = c("NA", "NA", "#DB73FB", "#07C2A0", 
#                                  "#609CFF", "#FF61C3", "#02B9E3", "NA",
#                                  "#F8766D", "#93AA01", "#00BA39", "#D29200", 
#                                  "NA"))
# 
# dataframe_hinc_colored <-
#   dataframe_hinc |> 
#   left_join(education_color_df, join_by(characteristic))

# =============================================================================
# User interface
# =============================================================================

ui <- 
  navbarPage(
    title = "Households",
    
    # Tab 1: Dataset info -----------------------------------------------------
    # Makes use of tags to add static content. For details see the following:
    # https://shiny.posit.co/r/getstarted/build-an-app/customizing-ui/interface.html
    # tabPanel(
    #   title = "About the data",
    #   h3("Source"),
    #   p("The data for this app were downloaded from the",
    #     a(href = "https://aijobs.net/salaries/download/", 
    #       "ai-jobs.net Salaries Project"),
    #     "on 09/30/2024"),
    #   h3("Description"),
    #   p("As part of the project, individuals anonymously report details of 
    #     their data science position, including the year for which they are 
    #     reporting their salary, their primary", strong("country of residence"),
    #     ", their", strong("experience level"), "(entry-level/junior through 
    #     executive-level/director), their", strong("employment type"), "(e.g., 
    #     full-time, part-time), their", strong("job title"), ", annual", 
    #     strong("salary"), " (in chosen currency), the degree to which", 
    #     strong("remote"), "work is allowed, and their company's", 
    #     strong("size"), "and ", strong("location"), 
    #     "(country of main office).")
    # ),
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
        ),
        mainPanel(plotlyOutput(outputId = "education_level_lineplot"))
      )
    )
    
    # Tab 2: Plot salary comparison boxplots for user-selected variables ------
    # tabPanel(
    #   title = "Salary comparisons",
    #   # Lab 7 3.1 Create a sibebar layout. 
    #   # - Add a sidebar panel with drop-down menu
    #   # - Add a plot output to main panel
    #   sidebarLayout(
    #     sidebarPanel(
    #       selectInput(inputId = "bucket",
    #                   label = h2("Bucket of Household Income based on Education
    #                              Level"),
    #                   choices = price_buckets)
    #     ),
    #     mainPanel(plotOutput(outputId = "education_level_lineplot"))
    #   )
    # ),
    
    # Tab 3: Filter job titles by salary range and experience using DT --------
    # tabPanel(
    #   title = "Job possibilites",
    #   sidebarLayout(
    #     sidebarPanel(
    #       h3("Choose criteria to filter job listings"),
    #       br(),
    #       # Slider bar: Salary range
    #       sliderInput(inputId = "salary_range",
    #                   label = "Salary range (in USD)",
    #                   min = 0,
    #                   # Round max salary up to nearest 100K
    #                   max = round(max(salaries$salary_usd) + 50000, -5),
    #                   value = c(50000, 150000),
    #                   pre = "$"),
    #       # Radio buttons: 
    #       radioButtons(inputId = "experience_choice",
    #                    label = "Experience level",
    #                    choices = experience_choices),
    #       # LAB 7 Part 3.2: Add a checkbox group input for `employment_type`
    #       checkboxGroupInput(inputId = "employment_type",
    #                          label = "Experience level",
    #                          choices = experience_choices)
    #     ),
    #     mainPanel(dataTableOutput(outputId = "salary_table"))
    #   )
    # ),
    # 
    # # Tab 4: Summarize salary data within user-selected countries using kable--
    # tabPanel(
    #   title = "Country-level data (with kable)",
    #   sidebarLayout(
    #     sidebarPanel(
    #       selectInput(inputId = "country_choices",
    #                   label = "Which countries would you like to display?",
    #                   choices = country_choices,
    #                   selected = "United States",
    #                   multiple = TRUE)
    #     ),
    #     mainPanel(tableOutput(outputId = "country_kable"))
    #   )
    # ),
    # 
    # # Tab 5: Summarize salary data within user-selected countries using gt ----
    # tabPanel(
    #   title = "Country-level data (with gt)",
    #   sidebarLayout(
    #     sidebarPanel(
    #       selectInput(inputId = "country_choices",
    #                   label = "Which countries would you like to display?",
    #                   choices = country_choices,
    #                   selected = "United States",
    #                   multiple = TRUE)
    #     ),
    #     mainPanel(gt_output(outputId = "country_gt"))
    #   )
    # )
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
        theme(text = element_text(size = 10),
              plot.title = element_text(hjust = 0.5, size = 15, face = "bold"),
              axis.title.x = element_text(size = 10, face = "bold"),
              axis.title.y = element_text(size = 10, face = "bold"),
              # Added a lot of header margin due to clipping of text with plot
              plot.margin = margin(55, 15, 15, 15)) +
        guides(color = FALSE, group = FALSE),
        tooltip = c("year", "total", "characteristic"))
    })
  
  
  # Tab 2: Exploring salaries by job characteristics --------------------------
  # output$salary_boxplot <-
  #   renderPlot({
  #     # Match input choice var to corresponding choice name for custom label
  #     y_label <- 
  #       names(comparison_choices)[comparison_choices == input$comparison]
  #     
  #     
  #     # Must call y variable differently because it's a quoted string 
  #     ggplot(salaries, aes(x = salary_usd, y = .data[[input$comparison]])) +
  #       geom_jitter(alpha = 0.2, height = 0.15, color = "purple") +
  #       geom_boxplot(width = 0.5, linewidth = 1, fill = NA) +
  #       scale_x_continuous(labels = label_currency()) +
  #       labs(y = y_label,
  #            x = "Salary (USD)") +
  #       theme_classic() + 
  #       theme(text = element_text(size = 20))
  #   })
  # 
  # # Tab 3: Filter jobs based on user input and display with datatable() -------
  # salary_table_df <-
  #   reactive({
  #     salaries |> 
  #       select(experience_level, 
  #              employment_type, 
  #              remote_ratio, 
  #              job_title,
  #              salary_usd) |> 
  #       filter(
  #         # Only include salaries within user-specified range
  #         between(salary_usd, input$salary_range[1], input$salary_range[2]),
  #         experience_level == input$experience_choice
  #         # LAB 7 3.2: Add filter based on `employment_type` checkbox input
  #         
  #       ) 
  #   })
  # 
  # output$salary_table <-
  #   renderDataTable({ 
  #     salary_table_df() |> 
  #       arrange(desc(salary_usd)) |> 
  #       datatable(colnames = c("Experience", 
  #                              "Position type", 
  #                              "Remote", 
  #                              "Title", 
  #                              "Salary (USD)"),
  #                 rownames = FALSE)
  #   })
  # 
  # 
  # # Tab 4: Show country-level salary data in kable table ----------------------
  # country_kable_df <- reactive({
  #   country_summaries |> 
  #     filter(company_country %in% input$country_choices)
  # })
  # 
  # # Use kable in Shiny based on following source: 
  # # https://rdrr.io/cran/kableExtra/f/vignettes/use_kable_in_shiny.Rmd
  # output$country_kable <- function() {
  #   country_kable_df() |> 
  #     kable(col.names = c("Country",
  #                         "Currency",
  #                         "Count",
  #                         "Minimum",
  #                         "Median", 
  #                         "Max"),
  #           format.args = list(scientific = FALSE, big.mark = ",")) |> 
  #     kable_styling(bootstrap_options = c("hover"), html_font = "Georgia") |> 
  #     add_header_above(header = c(" " = 3, "Summary Statistics" = 3), 
  #                      bold = TRUE)
  # }
  # 
  # # Tab 5: Show country-level salary data (with gt) ---------------------------
  # country_gt_df <- reactive({
  #   country_summaries |> 
  #     filter(company_country %in% input$country_choices)
  # })
  # 
  # # Use gt in Shiny based on following source: 
  # # https://gt.rstudio.com/reference/gt_output.html
  # output$country_gt <- render_gt(
  #   country_gt_df() |> 
  #     gt() |> 
  #     cols_label_with(everything(), str_to_title) |> 
  #     cols_label(n = markdown("*Count*")) |> 
  #     fmt_currency(c(min, median, max), decimals = 0) |> 
  #     fmt_number(n, decimals = 0) |> 
  #     data_color(columns = min:max,
  #                rows = c(currency == "USD (all combined)"),
  #                method = "numeric", palette = "viridis") |>
  #     opt_interactive(use_compact_mode = TRUE,
  #                     use_highlight = TRUE,
  #                     use_page_size_select = TRUE)
  # )
}

# =============================================================================
# Build app
# =============================================================================
shinyApp(ui = ui, server = server)