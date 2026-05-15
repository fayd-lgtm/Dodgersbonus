library(shiny)
library(bslib)
library(querychat)
library(DT)
library(tidyverse)
library(ellmer)
library(RSQLite)
library(plotly)
install.packages("rsconnect")
install.packages("plotly")

dodgers_2024 <- read_csv("dodgers_2024_lineup_vs_mlb_average_long.csv")
dodgers_2025 <- read_csv("dodgers_2025_lineup_vs_mlb_average_long.csv")

dodgers <- bind_rows(dodgers_2024, dodgers_2025)

chat <- chat_openai(
  model = "gpt-4o-mini",
  api_key = Sys.getenv("OPENAI_API_KEY")
)

qc <- QueryChat$new(
  dodgers,
  "dodgers",
  greeting = "Ask me questions about the Dodgers 2024 and 2025 lineup compared to MLB average.",
  client = chat
)

ui <- page_sidebar(
  title = "Dodgers 2024 and 2025 Lineup vs MLB Average",
  
  sidebar = sidebar(
    h4("Ask questions about the Dodgers data"),
    p("Examples:"),
    tags$ul(
      tags$li("Who had the highest OPS in 2024?"),
      tags$li("Who had the highest AVG in 2025?"),
      tags$li("Compare Dodgers hitters to MLB average.")
    )
  ),
  
  layout_columns(
    col_widths = c(6, 6),
    
    card(
      card_header("Dodgers Data"),
      DTOutput("table")
    ),
    
    card(
      card_header("Ask the Data"),
      qc$ui()
    ),
    
    card(
      full_screen = TRUE,
      card_header("Dodgers vs MLB Average Plot"),
      plotlyOutput("dodgers_plot", height = "500px")
    )
  )
)

server <- function(input, output, session) {
  
  qc_vals <- qc$server()
  
  output$table <- renderDT({
    datatable(qc_vals$df())
  })
  
  output$dodgers_plot <- renderPlotly({
    
    plot_data <- dodgers %>%
      filter(metric %in% c("AVG", "OBP", "SLG", "OPS")) %>%
      filter(!is.na(value))
    
    p <- ggplot(
      plot_data,
      aes(
        x = player_label,
        y = value,
        fill = group,
        text = paste(
          "Season:", season,
          "<br>Player:", player_label,
          "<br>Metric:", metric,
          "<br>Group:", group,
          "<br>Value:", value_label
        )
      )
    ) +
      geom_col(position = "dodge") +
      facet_grid(season ~ metric, scales = "free_y") +
      labs(
        x = "Player",
        y = "Value",
        title = "Dodgers Lineup vs MLB Average"
      ) +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
    
    ggplotly(p, tooltip = "text")
  })
}

shinyApp(ui, server)