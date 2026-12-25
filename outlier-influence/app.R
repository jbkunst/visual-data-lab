# packages ----------------------------------------------------------------
library(shiny)
library(bslib)
library(highcharter)
library(vdltheme)
library(markdown)

# theme -------------------------------------------------------------------
apptheme <- theme_vdl()
sidebar <- purrr::partial(bslib::sidebar, width = 300)
card <- purrr::partial(
  bslib::card, full_screen = TRUE,
  wrapper = purrr::partial(bslib::card_body, padding = 0)
)
colors <- bs_get_variables(apptheme, c("primary", "secondary", "orange", "success"))
axis_marks <- list(lineWidth = 1, tickWidth = 1, tickLength = 5, tickPosition = "outside")
options(highcharter.theme = highcharter_theme_vdl(xAxis = axis_marks, yAxis = axis_marks))

# data and models ---------------------------------------------------------

models <- c(ols = "Least squares", tree = "Regression tree", mean5 = "5-NN mean",
            huber = "Huber regression", forest = "Random forest", median5 = "5-NN median")
families <- list(regression = c("ols", "huber"), tree = "tree",
                 forest = "forest", knn = c("mean5", "median5"))
titles <- c(regression = "Regression", tree = "Regression tree",
            forest = "Random forest", knn = "Nearest neighbors")
grid <- round(seq(0, 10, length.out = 121), 4)
drag_handler <- htmlwidgets::JS(paste(readLines("drag.js"), collapse = "\n"))

draw_sample <- function(n, pattern) {
  x <- round(runif(n, 0, 10), 4)
  signal <- switch(pattern,
    Linear = 2 + 0.6 * x,
    Curved = 2 + 0.24 * (x - 5)^2,
    "S-shaped" = 5 + 3 * sin(pi * (x - 5) / 10)
  )
  # Bounded, centered noise keeps ordinary observations inside the displayed axes.
  data.frame(x, y = round(signal + runif(n, -1, 1), 4))
}

predict_models <- function(train, x, pattern) {
  # Both regression fits use the same degree. A cubic can bend across an inflection.
  form <- switch(pattern, Linear = y ~ x, Curved = y ~ x + I(x^2),
                 "S-shaped" = y ~ poly(x, 3))
  at <- data.frame(x = x)
  tree <- rpart::rpart(y ~ x, train, control = rpart::rpart.control(
    maxdepth = 3, minsplit = 6, xval = 0))
  # Keep forest randomness reproducible without changing the simulation RNG.
  forest <- withr::with_seed(42, randomForest::randomForest(
    y ~ x, train, ntree = 64, nodesize = 4))
  neighbors <- vapply(x, function(query) {
    train$y[order(abs(train$x - query))[1:5]]
  }, numeric(5))

  cbind(ols = predict(lm(form, train), at), tree = predict(tree, at),
        mean5 = colMeans(neighbors), huber = predict(MASS::rlm(form, train, maxit = 100), at),
        forest = predict(forest, at), median5 = apply(neighbors, 2, median))
}

# ui ----------------------------------------------------------------------
ui <- page_fillable(
  theme = apptheme, padding = 0,
  tags$style(".moving-point .highcharts-point { cursor: grab; touch-action: none; }"),
  layout_sidebar(
    fillable = TRUE, padding = "0.75rem",
    sidebar = sidebar(
      title = "Outlier Influence",
      radioButtons("pattern", tags$small("Data pattern"), c("Linear", "Curved", "S-shaped")),
      actionButton("new_sample", "New sample"),
      actionButton("randomize", "Randomize point"),
      tags$small("Drag the orange point. Release to refit all six models."),
      accordion(
        open = FALSE,
        accordion_panel("How it works", tags$small(htmltools::includeMarkdown("readme.md")))
      ),
      tags$small(htmltools::includeMarkdown("credits.md"))
    ),
    layout_columns(
      col_widths = rep(6, 4), row_heights = c(1, 1), gap = "0.75rem",
      !!!lapply(names(families), function(id) {
        card(card_header(titles[[id]]), highchartOutput(id, height = "100%"))
      })
    )
  )
)

# server ------------------------------------------------------------------
server <- function(input, output, session) {
  train <- reactive({
    input$new_sample
    pattern <- req(input$pattern)
    draw_sample(42, pattern)
  })
  point <- reactiveVal(data.frame(x = 8, y = 2))
  observeEvent(input$drag_position, {
    p <- input$drag_position
    point(data.frame(x = p$x, y = p$y))
  })
  observeEvent(input$randomize, {
    p <- round(data.frame(x = runif(1, 0, 10), y = runif(1, 0, 10)), 4)
    point(p)
    for (id in names(families)) {
      highchartProxy(id, session) |>
        hcpxy_update_point(series_id = "movable", point_index = 0, x = p$x, y = p$y)
    }
  })

  current <- reactive(predict_models(rbind(train(), point()), grid, input$pattern))
  coordinates <- function(y) data.frame(x = grid, y = round(y, 4))

  for (family in names(families)) local({
    id <- family
    members <- families[[id]]
    output[[id]] <- renderHighchart({
      chart <- highchart() |>
        hc_chart(animation = list(duration = 100), events = list(load = drag_handler)) |>
        hc_plotOptions(series = list(states = list(inactive = list(opacity = 1))),
                       # Only predictions share the same X grid across panels.
                       scatter = list(enableMouseTracking = FALSE),
                       line = list(marker = list(enabled = FALSE))) |>
        hc_legend(enabled = TRUE) |>
        hc_connect("outlier-fits", sync = "hover") |>
        hc_tooltip(shared = TRUE, valueDecimals = 2, headerFormat = "<b>X = {point.x:.2f}</b><br/>") |>
        hc_xAxis(min = 0, max = 10, tickInterval = 2) |>
        hc_yAxis(min = 0, max = 10, tickInterval = 2, title = list(text = "")) |>
        hc_add_series(type = "scatter", id = "sample", name = "Training sample",
                      data = list_parse(isolate(train())), color = colors[["secondary"]],
                      marker = list(radius = 2.5), showInLegend = FALSE)

      for (i in seq_along(members)) {
        model <- members[[i]]
        color <- colors[[c("primary", "success")[[i]]]]
        chart <- chart |>
          hc_add_series(type = "line", id = model, name = models[[model]], color = color,
                        data = list_parse(coordinates(isolate(current())[, model])))
      }
      chart |>
        hc_add_series(type = "scatter", id = "movable", name = "Movable point", className = "moving-point",
                      data = list_parse(isolate(point())), color = colors[["orange"]],
                      showInLegend = FALSE, zIndex = 5,
                      marker = list(symbol = "circle", radius = 7, lineWidth = 1, lineColor = colors[["secondary"]]))
    })

    # Update the sample only when it changes. The fit update below redraws the panel.
    observeEvent(train(), {
      highchartProxy(id, session) |>
        hcpxy_set_data("scatter", train(), mapping = hcaes(x = x, y = y), id = "sample",
                       redraw = FALSE, animation = list(duration = 100))
    }, ignoreInit = TRUE, priority = 1)

    observeEvent(current(), {
      proxy <- highchartProxy(id, session)
      for (model in members) {
        hcpxy_set_data(proxy, "line", coordinates(current()[, model]),
                       mapping = hcaes(x = x, y = y), id = model,
                       redraw = model == tail(members, 1), animation = list(duration = 100))
      }
    }, ignoreInit = TRUE)
  })
}

shinyApp(ui, server)
