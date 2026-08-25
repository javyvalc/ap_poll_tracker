library(shiny)
library(tidyverse)
library(plotly)

app_data <- read_rds("pre-season_ap_ranking_data.rds")

ui <- fluidPage(
    titlePanel("AP Pollster Ranking Data"),
    sidebarLayout(
        sidebarPanel(
            selectInput(
              inputId = "ap_pollster_selection",
              label = "Choose an AP Pollster",
              choices = sort(unique(app_data$pollster))
            )
        ),
        mainPanel(
           plotlyOutput("top_25_boxplot"),
           plotlyOutput("ap_pollster_variance"),
           tableOutput("ap_pollster_table")
        )
    )
)

server <- function(input, output) {
    output$top_25_boxplot <- renderPlotly({
      ap_poll_combined_plotly <- app_data |>
        filter(pollster != "Overall") |>
        filter(ap_overall_rank <= 25) |>
        ggplot(aes(x = forcats::fct_reorder(votes, ap_overall_rank), y = rank, color = votes)) +
        geom_boxplot() +
        theme_minimal() +
        theme(
          legend.position = "none",
          axis.text.x = element_text(angle = 45, hjust = 1)
        ) +
        labs(
          x = "AP Overall Top 25 Teams",
          y = "AP Pollsters Rankings",
        )
      ap_poll_combined_plotly
    })
    output$ap_pollster_variance <- renderPlotly({
      pollster_variance_from_ap_overall_plot <- app_data |>
        ggplot(aes(
          x = forcats::fct_reorder(pollster, total_variance_from_ap_overall),
          y = variance_from_ap_overall,
          fill = votes
        )) +
        geom_col() +
        theme_minimal() +
        theme(
          legend.position = "none",
          axis.text.x = element_text(angle = 45, hjust = 1)
        ) +
        labs(
          x = "AP Pollsters",
          y = "Variance from AP Overall"
        )
      pollster_variance_from_ap_overall_plot
    })
    output$ap_pollster_table <- renderTable({
      app_data |>
        filter(pollster == input$ap_pollster_selection)
    })
}

shinyApp(ui = ui, server = server)
