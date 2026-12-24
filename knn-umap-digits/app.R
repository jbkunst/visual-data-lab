# packages and fixed training map ------------------------------------------
library(shiny)
library(bslib)
library(highcharter)
library(vdltheme)
source("neighbors.R", local = TRUE)

datasets <- list(mnist = readRDS("data/digits.rds"), fashion = readRDS("data/fashion.rds"))
datasets$mnist$class_names <- setNames(as.character(0:9), as.character(0:9))
models <- list(mnist = uwot::load_uwot("data/umap.uwot"), fashion = uwot::load_uwot("data/fashion.uwot"))
class_colors <- setNames(viridisLite::viridis(10, end = 0.92), as.character(0:9))
apptheme <- theme_vdl()
options(highcharter.theme = highcharter_theme_vdl())
# Highcharts retains the old plot image when its URL becomes empty. A valid
# transparent image clears the visible background through the supported API.
empty_background <- paste0("data:image/png;base64,",
  base64enc::base64encode(png::writePNG(array(0, c(1, 1, 4)))))
card <- purrr::partial(bslib::card, full_screen = TRUE,
  wrapper = purrr::partial(bslib::card_body, padding = 0))

# ui ----------------------------------------------------------------------
ui <- page_fillable(
  title = "Image Neighbors & UMAP", theme = apptheme, padding = 0,
  tags$head(includeCSS("www/app.css"), includeScript("www/drawing.js")),
  layout_sidebar(
    padding = 0, gap = 0, fillable = TRUE,
    sidebar = sidebar(
      width = 285, title = "Image Neighbors & UMAP",
      tags$p(class = "small text-muted", "What changes from 784 pixels to two coordinates?"),
      selectInput("dataset", "Images", choices = c("MNIST (digits)" = "mnist", "Fashion-MNIST (clothing)" = "fashion")),
      tags$canvas(id = "digit-canvas", width = 28, height = 28,
        tabindex = 0, `aria-label` = "Draw an image on a 28 by 28 pixel canvas"),
      tags$small("28 × 28 pixels · used exactly as painted"),
      conditionalPanel("input.dataset === 'fashion'",
        tags$small(class = "text-muted", "Try Example or click a clothing image on the map.")),
      radioButtons("tool", NULL, c("Draw" = "draw", "Erase" = "erase"), inline = TRUE),
      div(class = "btn-group btn-group-sm w-100", role = "group", `aria-label` = "Drawing actions",
        actionButton("clear", "Clear", class = "btn-outline-secondary"),
        actionButton("example", "Example", class = "btn-outline-primary"),
        actionButton("predict", "Predict", class = "btn-primary")),
      tags$small(id = "drawing-status", class = "text-muted", "Draw or load a test image."),
      div(
        sliderInput("k", "Neighbors (k)", min = 1, max = 30, value = 10, step = 1, ticks = FALSE),
        # sliderInput does not expose arbitrary tick values. Static labels keep
        # all integer k values available, without changing the slider plugin.
        div(class = "k-ticks small text-muted", `aria-hidden` = "true",
          lapply(c(1, 5, 10, 15, 20, 25, 30), function(k) {
            span(style = sprintf("left: %.3f%%", 100 * (k - 1) / 29), k)
          }))
      ),
      tags$small(class = "text-muted", "8,000 training images · 2,000 held out. UMAP stays fixed."),
      accordion(open = FALSE,
        accordion_panel("How it works", tags$small(includeMarkdown("readme.md"))),
        accordion_panel("Resources", tags$small(includeMarkdown("resources.md")))),
      tags$small(includeMarkdown("credits.md"))
    ),
    layout_sidebar(
      padding = "0.75rem", gap = 0, border = FALSE, fillable = TRUE,
      sidebar = sidebar(
        title = "Inspect neighbors", position = "right", width = 285,
        uiOutput("comparison"),
        accordion(open = FALSE,
          accordion_panel("Test set reference", uiOutput("test_reference"))),
        uiOutput("inspected_image"),
        radioButtons("neighbor_space", NULL,
          choices = c("784D" = "pixels", "UMAP 2D" = "map"), inline = TRUE),
        tags$small(class = "text-muted", "Click a thumbnail to inspect it. Click a map point to load it on the left."),
        div(class = "neighbor-key small",
          span(class = "shared", "○ Shared"), span(class = "lost", "□ Lost"), span(class = "new", "△ New")),
        uiOutput("neighbor_list")
      ),
      layout_columns(
        col_widths = 12, row_heights = list("280px", 1), gap = "0.75rem",
        card(card_header("Votes in each space"), highchartOutput("votes", height = "100%")),
        card(card_header(class = "d-flex align-items-center justify-content-between flex-wrap gap-2",
            div("Fixed UMAP map", span(class = "ms-2", uiOutput("query_caption", inline = TRUE))),
            checkboxInput("regions", "Show prediction zones", TRUE)),
          highchartOutput("map", height = "100%"))
      )
    )
  )
)

# server ------------------------------------------------------------------
server <- function(input, output, session) {
  active <- reactive({ req(input$dataset %in% names(datasets)); datasets[[input$dataset]] })
  class_names <- reactive(active()$class_names)
  query <- reactiveVal(NULL)
  inspected <- reactiveVal(NULL)
  # A dataset switch starts a fresh query; results and drawings never carry
  # labels or coordinates from the previous experiment into the new map.
  observeEvent(input$dataset, {
    query(NULL)
    inspected(NULL)
    session$sendCustomMessage("reset-drawing", if (input$dataset == "fashion")
      "Load an example or click a clothing image." else "Draw or load a test image.")
  }, priority = 100)

  # Capture a prediction snapshot. Changing k never transforms the image again.
  observeEvent(input$drawing, {
    pixels <- as.numeric(input$drawing)
    if (length(pixels) != 784L || any(!is.finite(pixels)) || any(pixels < 0 | pixels > 1)) {
      showNotification("The image must contain 784 pixel values between 0 and 1.", type = "error")
      return()
    }
    if (max(pixels) == 0) {
      showNotification("Draw an image or load a test example first.")
      return()
    }
    current <- query()
    if (!is.null(current) && isTRUE(all.equal(pixels, current$pixels, tolerance = 1e-12))) return()
    withProgress(message = "Finding neighbors", value = 0.3, {
      set.seed(active()$seed)
      xy <- unname(uwot::umap_transform(matrix(pixels, nrow = 1), models[[input$dataset]],
        n_threads = 1, n_sgd_threads = 1, verbose = FALSE))
      nn <- pixel_neighbors(active()$train, pixels, active()$max_k, active()$squared_norm)
      nn2 <- pixel_neighbors(active()$xy, as.numeric(xy), active()$max_k)
      query(list(pixels = pixels, xy = as.numeric(xy), nn = nn, nn2 = nn2,
        truth = NULL, test_id = NULL))
      inspected(nn$id[1])
    })
  })

  observeEvent(input$clear, { query(NULL); inspected(NULL) })
  observeEvent(input$example, {
    id <- sample.int(nrow(active()$test), 1)
    pixels <- active()$test[id, ]
    nn <- pixel_neighbors(active()$train, pixels, active()$max_k, active()$squared_norm)
    nn2 <- pixel_neighbors(active()$xy, active()$test_xy[id, ], active()$max_k)
    query(list(pixels = pixels, xy = active()$test_xy[id, ], nn = nn, nn2 = nn2,
      truth = active()$test_label[id], test_id = id))
    inspected(nn$id[1])
    session$sendCustomMessage("load-digit", list(pixels = unname(pixels),
      caption = "Held-out image loaded and predicted."))
  })
  load_training_image <- function(id) {
    req(length(id) == 1L, is.finite(id), id >= 1L, id <= nrow(active()$train))
    pixels <- active()$train[id, ]
    # A selected training image is an existing map point, not a held-out test.
    # Leave it out of both candidate sets so it cannot be its own neighbor.
    nn <- pixel_neighbors(active()$train, pixels, active()$max_k, active()$squared_norm, exclude = id)
    nn2 <- pixel_neighbors(active()$xy, active()$xy[id, ], active()$max_k, exclude = id)
    query(list(pixels = pixels, xy = active()$xy[id, ], nn = nn, nn2 = nn2,
      truth = active()$label[id], test_id = NULL, training_id = id))
    inspected(id)
    session$sendCustomMessage("load-digit", list(pixels = unname(pixels),
      caption = "Training image loaded · self excluded from neighbors."))
  }
  observeEvent(input$map_digit, load_training_image(as.integer(input$map_digit)))
  # Plot clicks provide native axis coordinates with both WebGL and SVG.
  # Select the closest training image in 2D, without relying on Boost's
  # temporary point objects to carry application metadata.
  observeEvent(input$map_position, {
    position <- as.numeric(input$map_position)
    req(length(position) == 2L, all(is.finite(position)))
    load_training_image(pixel_neighbors(active()$xy, position, 1L)$id)
  })
  observeEvent(input$inspect, {
    id <- as.integer(input$inspect)
    if (length(id) == 1L && is.finite(id) && id >= 1L && id <= nrow(active()$train)) inspected(id)
  })

  comparison <- reactive({
    q <- query(); req(q)
    a <- head(q$nn$id, input$k); b <- head(q$nn2$id, input$k)
    list(a = a, b = b, shared = intersect(a, b), lost = setdiff(a, b), new = setdiff(b, a),
      vote = neighbor_vote(a, active()$label), vote2 = neighbor_vote(b, active()$label))
  })

  output$query_caption <- renderUI({
    q <- query()
    if (is.null(q)) return(tags$small(class = "text-muted", "Training images only"))
    tags$small(class = "text-muted", if (is.null(q$truth)) "◆ Your drawing" else
      paste(if (is.null(q$training_id)) "◆ Test image · true label" else "◆ Training image · label", class_names()[q$truth]))
  })

  output$votes <- renderHighchart({
    q <- query()
    chart <- highchart() |>
      hc_chart(type = "column", animation = FALSE, spacing = c(8, 12, 4, 12)) |>
      hc_xAxis(categories = unname(class_names()), title = list(text = NULL),
        labels = list(style = list(fontSize = "10px"), autoRotation = list(-45))) |>
      hc_yAxis(min = 0, max = 100, startOnTick = FALSE, endOnTick = FALSE,
        tickPositions = c(0, 50, 100), title = list(text = "Vote share"), labels = list(format = "{value}%")) |>
      hc_tooltip(pointFormat = "<b>{point.y:.0f}%</b> of neighbors", shared = FALSE) |>
      hc_plotOptions(column = list(borderWidth = 0, grouping = TRUE), series = list(animation = FALSE)) |>
      hc_legend(enabled = TRUE) |> hc_credits(enabled = FALSE)
    if (is.null(q)) return(chart |> hc_subtitle(text = "Draw or load an image to compare votes"))
    result <- comparison()
    vote_points <- function(votes, opacity) lapply(seq_len(10), function(i) {
      list(y = 100 * votes[i] / input$k, color = highcharter::hex_to_rgba(class_colors[i], opacity))
    })
    chart |>
      hc_subtitle(text = paste0("784D predicts ", class_names()[result$vote$label], " | 2D predicts ", class_names()[result$vote2$label])) |>
      hc_add_series(name = "784D", color = "#343a40", data = vote_points(result$vote$votes, 1)) |>
      hc_add_series(name = "2D", color = "#adb5bd", data = vote_points(result$vote2$votes, 0.45))
  })

  # Native Highcharts plotBackgroundImage draws a small raster under interactive
  # points. Neighbor IDs on this fixed grid were precomputed during preparation.
  region_image <- reactive({
    if (!isTRUE(input$regions)) return(NULL)
    label <- predict_neighbors(active()$grid_nn, active()$label, input$k)
    colors <- t(grDevices::col2rgb(class_colors[label])) / 255
    colors <- 0.12 * colors + 0.88
    size <- active()$grid_size
    raster <- array(0, c(size, size, 3))
    for (channel in 1:3) {
      raster[, , channel] <- t(matrix(colors[, channel], size, size))[
        size:1, , drop = FALSE]
    }
    paste0("data:image/png;base64,", base64enc::base64encode(png::writePNG(raster)))
  })

  output$map <- renderHighchart({
    chart <- highchart() |>
      hc_chart(type = "scatter", animation = FALSE, plotBackgroundImage = isolate(region_image()),
        events = list(click = JS("function(event){if(event.xAxis && event.yAxis) Shiny.setInputValue('map_position',[event.xAxis[0].value,event.yAxis[0].value],{priority:'event'});}"))) |>
      hc_boost(enabled = TRUE, useGPUTranslations = TRUE, seriesThreshold = 50) |>
      hc_xAxis(visible = FALSE, lineWidth = 0, min = active()$xlim[1], max = active()$xlim[2], startOnTick = FALSE,
        endOnTick = FALSE, title = list(text = ""), labels = list(enabled = FALSE), gridLineWidth = 0, tickLength = 0) |>
      hc_yAxis(visible = FALSE, lineWidth = 0, min = active()$ylim[1], max = active()$ylim[2], startOnTick = FALSE,
        endOnTick = FALSE, title = list(text = ""), labels = list(enabled = FALSE), gridLineWidth = 0, tickLength = 0) |>
      hc_plotOptions(scatter = list(turboThreshold = 0,
        marker = list(radius = 2.1, symbol = "circle")),
        series = list(animation = FALSE, events = list(click = JS(
          "function(event){const p=event.point,id=p.options.digitId ?? this.options.digitIds?.[p.index]; if(id) Shiny.setInputValue('map_digit',id,{priority:'event'});}")))) |>
      hc_tooltip(useHTML = TRUE, formatter = JS(
        "function(){return this.point.options.caption || this.series.name;}")) |>
      hc_legend(enabled = TRUE, itemDistance = 8, itemStyle = list(fontSize = "10px")) |> hc_credits(enabled = FALSE)
    for (label in as.character(0:9)) {
      ids <- which(active()$label == label)
      # Round presentation only. Exact coordinates remain in active()$xy for kNN.
      # Boost accepts numeric pairs; IDs live once per series, in matching order.
      points <- round(active()$xy[ids, , drop = FALSE], 3)
      chart <- chart |> hc_add_series(id = paste0("digit-", label), name = unname(class_names()[label]),
        color = class_colors[[label]], data = points, digitIds = unname(ids), boostThreshold = 1)
    }
    for (name in c("Shared", "Lost", "New", "Query", "Inspected", "Hovered")) {
      chart <- chart |> hc_add_series(id = tolower(name), name = name, type = "scatter",
        data = list(), boostThreshold = 0, showInLegend = FALSE, zIndex = 5,
        marker = list(radius = 6, lineWidth = 2, fillColor = "transparent", lineColor = "#212529"))
    }
    chart
  })

  observe({
    background <- region_image()
    highchartProxy("map", session) |>
      hcpxy_update(chart = list(plotBackgroundImage = if (is.null(background)) empty_background else background))
  })
  observe({
    q <- query()
    result <- if (is.null(q)) NULL else comparison()
    proxy <- highchartProxy("map", session)
    for (status in c("shared", "lost", "new")) {
      ids <- if (is.null(result)) integer() else result[[status]]
      symbol <- switch(status, shared = "circle", lost = "square", new = "triangle")
      border <- switch(status, shared = "#212529", lost = "#d55e00", new = "#0072b2")
      points <- lapply(ids, function(i) list(x = round(active()$xy[i, 1], 3), y = round(active()$xy[i, 2], 3),
        digitId = i, caption = paste0(status, " · ", class_names()[active()$label[i]]),
        marker = list(symbol = symbol, lineColor = border, fillColor = class_colors[[active()$label[i]]])))
      hcpxy_update_series(proxy, id = status, data = points)
    }
    point <- if (is.null(q)) list() else list(list(x = round(q$xy[1], 3), y = round(q$xy[2], 3),
      caption = "◆ Query image", marker = list(symbol = "diamond", radius = 10,
        fillColor = "#ffffff", lineColor = "#111111", lineWidth = 3)))
    hcpxy_update_series(proxy, id = "query", data = point)
  })
  observe({
    id <- inspected()
    point <- if (is.null(id)) list() else list(list(x = round(active()$xy[id, 1], 3), y = round(active()$xy[id, 2], 3),
      caption = paste("Selected ·", class_names()[active()$label[id]]), digitId = id,
      marker = list(symbol = "circle", radius = 10, fillColor = "transparent", lineWidth = 3)))
    highchartProxy("map", session) |> hcpxy_update_series(id = "inspected", data = point)
  })

  output$neighbor_list <- renderUI({
    q <- query()
    if (is.null(q)) return(tags$p(class = "text-muted small", "Your nearest training images will appear here."))
    result <- comparison()
    nn <- if (input$neighbor_space == "pixels") q$nn else q$nn2
    ids <- head(nn$id, input$k)
    tagList(lapply(seq_along(ids), function(rank) {
      id <- ids[rank]
      status <- if (id %in% result$shared) "shared" else if (id %in% result$lost) "lost" else "new"
      tags$button(type = "button", class = paste("neighbor-row", status),
        `data-digit-id` = id, `data-space` = input$neighbor_space,
        `data-x` = round(active()$xy[id, 1], 3), `data-y` = round(active()$xy[id, 2], 3),
        `aria-label` = paste("Inspect neighbor", rank, class_names()[active()$label[id]]),
        tags$img(src = digit_uri(active()$train[id, ]), alt = class_names()[active()$label[id]]),
        div(span(class = "neighbor-title", paste0("#", rank, " · ", class_names()[active()$label[id]])),
          tags$small(sprintf("Distance %.3f", nn$distance[rank])),
          tags$small(class = "text-capitalize", status)))
    }))
  })

  output$inspected_image <- renderUI({
    id <- inspected()
    if (is.null(id)) return(div(class = "inspection-empty small text-muted", "Select an image to inspect it."))
    q <- query()
    ranks <- if (is.null(q)) "" else paste0(
      "Rank: 784D ", match(id, head(q$nn$id, input$k), nomatch = 0L),
      " · 2D ", match(id, head(q$nn2$id, input$k), nomatch = 0L), " (0 = outside k)")
    div(class = "inspection",
      tags$img(src = digit_uri(active()$train[id, ]), alt = paste("Selected", class_names()[active()$label[id]])),
      div(tags$strong(class_names()[active()$label[id]]), tags$small(paste("Training image", id)),
        tags$small(ranks)))
  })

  # Reference values use held-out queries against training neighbors only.
  test_summary <- reactive({
    k <- input$k
    a <- active()$test_nn[, seq_len(k), drop = FALSE]
    b <- active()$test_nn2[, seq_len(k), drop = FALSE]
    overlap <- mean(vapply(seq_len(nrow(a)), function(i) length(intersect(a[i, ], b[i, ])) / k, numeric(1)))
    pred <- predict_neighbors(a, active()$label, k)
    pred2 <- predict_neighbors(b, active()$label, k)
    list(overlap = overlap, accuracy = mean(pred == active()$test_label),
      accuracy2 = mean(pred2 == active()$test_label), agreement = mean(pred == pred2))
  })
  output$comparison <- renderUI({
    q <- query()
    if (is.null(q)) return(tags$p(class = "small text-muted", "Predict an image to compare its neighbors."))
      result <- comparison()
      shared <- length(result$shared)
      div(class = "comparison-summary",
        tags$small("Neighbors kept in 2D"),
        tags$strong(class = "overlap-value", sprintf("%d of %d · %.0f%%", shared, input$k, 100 * shared / input$k)),
        tags$small(class = "text-muted", "Counts images found in both neighbor lists."),
        tags$small(if (result$vote$label == result$vote2$label)
          paste("Both spaces predict", class_names()[result$vote$label]) else
          paste0("Prediction changes: ", class_names()[result$vote$label], " (784D) → ", class_names()[result$vote2$label], " (2D)")),
        if (!is.null(q$truth)) tags$small(paste(
          if (is.null(q$training_id)) "True test label:" else "Training label:", class_names()[q$truth])))
  })
  output$test_reference <- renderUI({
    reference <- test_summary()
    div(class = "small",
      tags$p("2,000 held-out images"),
      tags$p(sprintf("Accuracy: 784D %.1f%% / 2D %.1f%%", 100 * reference$accuracy, 100 * reference$accuracy2)),
      tags$p(sprintf("Mean neighbors kept: %.1f%%", 100 * reference$overlap)),
      tags$p(sprintf("Same prediction: %.1f%%", 100 * reference$agreement)))
  })
}

shinyApp(ui, server)
