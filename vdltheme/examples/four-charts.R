library(shiny)
library(bslib)
library(highcharter)

source("vdltheme/R/theme.R", local = TRUE)
ticks <- list(lineWidth = 1, tickWidth = 1, tickLength = 5, tickPosition = "outside")
types <- c(line = "Line", scatter = "Scatter", column = "Columns", bar = "Horizontal bars")
values <- c(2, 5, 3, 8, 6)

ui <- page_fluid(
  theme = theme_vdl(),
  checkboxInput("match", "Match X and Y ticks", TRUE),
  layout_columns(
    col_widths = c(6, 6, 6, 6),
    !!!lapply(names(types), function(type) {
      card(card_header(types[[type]]), highchartOutput(type, height = "250px"))
    })
  )
)

server <- function(input, output, session) {
  theme <- reactive({
    if (input$match) highcharter_theme_vdl(xAxis = ticks, yAxis = ticks)
    else highcharter_theme_vdl()
  })
  for (id in names(types)) local({
    type <- id
    output[[type]] <- renderHighchart({
      chart <- highchart() |>
        hc_add_theme(theme()) |>
        hc_add_series(type = type, name = "Value", data = values) |>
        hc_yAxis(min = 0, max = 10, tickInterval = 2, title = list(text = "Value")) |>
        hc_legend(enabled = FALSE)
      if (type %in% c("column", "bar")) {
        chart |> hc_xAxis(categories = LETTERS[seq_along(values)])
      } else {
        chart |> hc_xAxis(min = 0, max = 4, tickInterval = 1)
      }
    })
  })
}

runApp(shinyApp(ui, server), port = getOption("vdl.preview.port"), launch.browser = interactive())
