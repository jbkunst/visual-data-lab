# From the repository root: source("vdltheme/examples/preview-highcharts.R")
library(shiny)
library(bslib)
library(highcharter)

source("vdltheme/R/theme.R", local = TRUE)

# Edit these values to try different axis lines and ticks in the second chart.
axis_marks <- list(lineWidth = 1, tickWidth = 1, tickLength = 5, tickPosition = "outside")

example_chart <- function(theme) {
  highchart() |>
    hc_add_theme(theme) |>
    hc_xAxis(min = 0, max = 10, tickInterval = 2, title = list(text = "X")) |>
    hc_yAxis(min = 0, max = 10, tickInterval = 2, title = list(text = "Y")) |>
    hc_legend(enabled = FALSE) |>
    hc_add_series(name = "Example", data = c(2, 3, 2, 4, 5, 4, 6, 7, 6, 8, 9))
}

ui <- page_fluid(
  theme = theme_vdl(),
  layout_columns(
    card(card_header("VDL default"), highchartOutput("default")),
    card(card_header("Matching axis ticks"), highchartOutput("adjusted"))
  )
)

server <- function(input, output, session) {
  output$default <- renderHighchart(example_chart(highcharter_theme_vdl()))
  output$adjusted <- renderHighchart(example_chart(
    highcharter_theme_vdl(xAxis = axis_marks, yAxis = axis_marks)
  ))
}

runApp(shinyApp(ui, server), port = 7327, launch.browser = interactive())
