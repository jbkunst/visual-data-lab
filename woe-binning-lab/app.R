# packages ----------------------------------------------------------------
library(shiny)
library(bslib)
library(highcharter)
library(markdown)
library(vdltheme)

source("binning.R", local = TRUE)
load("credit_data.rda")
names(credit_data) <- tolower(names(credit_data))
credit_data <- credit_data[!is.na(credit_data$status), ]
bad <- credit_data$status == "bad"
set.seed(2026)
training <- rep(FALSE, length(bad))
for (rows in split(seq_along(bad), bad)) {
  training[sample(rows, floor(0.75 * length(rows)))] <- TRUE
}

variable_labels <- c(
  seniority = "Seniority", amount = "Loan amount", income = "Income",
  assets = "Assets", price = "Price", expenses = "Expenses",
  time = "Loan term", age = "Age", debt = "Debt"
)
choices <- setNames(names(variable_labels), variable_labels)
initial_profiles <- lapply(credit_data[names(variable_labels)], function(x) {
  bin_profile(x, bad, training, quantile_cuts(x[training], 5L))
})

woe_points <- function(data) {
  lapply(seq_len(nrow(data)), function(i) {
    list(
      y = data$woe[[i]],
      color = if (data$woe[[i]] >= 0) danger_color else primary_color,
      custom = list(
        good = data$good[[i]], bad = data$bad[[i]],
        default_rate = 100 * data$default_rate[[i]],
        population_share = 100 * data$population_share[[i]]
      )
    )
  })
}

iv_points <- function(data) {
  points <- lapply(seq_len(nrow(data)), function(i) {
    list(
      name = data$bin[[i]], y = data$bin_iv[[i]],
      color = if (data$woe[[i]] >= 0) danger_color else primary_color
    )
  })
  c(points, list(list(name = "Total IV", isSum = TRUE, color = "#34495e")))
}

# theme -------------------------------------------------------------------
apptheme <- theme_vdl()
primary_color <- unname(bs_get_variables(apptheme, "primary"))
danger_color <- unname(bs_get_variables(apptheme, "danger"))
card <- purrr::partial(
  card, full_screen = TRUE,
  wrapper = purrr::partial(card_body, padding = 0)
)
options(highcharter.theme = highcharter_theme_vdl())

# ui ----------------------------------------------------------------------
ui <- page_fillable(
  title = "WoE Binning Lab", theme = apptheme, padding = "0.75rem",
  tags$style(HTML("
    .woe-workspace { display: grid; grid-template-columns: minmax(0, 4fr) minmax(220px, 1fr);
      gap: .75rem; height: 100%; min-height: 0; }
    .woe-editor { display: grid; grid-template-rows: auto minmax(220px, 1fr) minmax(220px, 1fr);
      gap: .75rem; min-width: 0; min-height: 0; }
    .woe-controls { display: flex; align-items: end; flex-wrap: wrap; gap: .6rem; }
    .woe-controls .form-group { margin-bottom: 0; }
    #cut_editor { display: block; width: min(22rem, 78vw); }
    .woe-score { overflow-y: auto; }
    .woe-score .card-body { display: block; }
    @media (max-width: 850px), (max-height: 630px) {
      .woe-workspace { height: auto; } .woe-editor { grid-template-rows: auto 300px 300px; }
    }
    @media (max-width: 850px) { .woe-workspace { grid-template-columns: 1fr; } }
  ")),
  div(class = "woe-workspace",
    div(class = "woe-editor",
      bslib::card(card_header("WoE Binning Lab"),
        card_body(
          div(class = "woe-controls",
            selectInput("variable", "Edit variable", choices, width = "11rem"),
            uiOutput("cut_editor"),
            actionButton("apply", "Apply cuts", class = "btn-primary")
          ),
          tags$details(tags$summary("Suggest cut points"),
            div(class = "woe-controls",
              selectInput("method", "Method", c("Quantiles" = "quantile", "Decision tree" = "tree",
                "Chi-square merging" = "chimerge"), width = "12rem"),
              numericInput("max_bins", "Maximum bins", 5, min = 2, max = 12, width = "8rem"),
              conditionalPanel("input.method !== 'quantile'",
                div(class = "woe-controls",
                  numericInput("min_share", "Minimum share", 0.05, min = 0.01, max = 0.20,
                    step = 0.01, width = "8rem"),
                  numericInput("stop_limit", "Stop threshold", 0.1, min = 0.01, max = 0.5,
                    step = 0.01, width = "8rem"))),
              actionButton("suggest", "Suggest")
            )
          )
        )),
      card(card_header("Clients and default rate · training sample"),
        highchartOutput("profile_plot", height = "100%")),
      layout_columns(col_widths = c(6, 6), gap = "0.75rem",
        card(card_header("Weight of evidence"), highchartOutput("woe_plot", height = "100%")),
        card(card_header(uiOutput("iv_title")), highchartOutput("iv_plot", height = "100%")))
    ),
    bslib::card(class = "woe-score", card_header("Scorecard"),
      card_body(
        checkboxGroupInput("included", "Included variables", choices, selected = "seniority"),
        uiOutput("performance"),
        accordion(open = FALSE, accordion_panel("How it works", includeMarkdown("readme.md"))),
        tags$small(includeMarkdown("credits.md"))
      ))
  )
)

server <- function(input, output, session) {
  profiles <- reactiveValues()
  for (key in names(initial_profiles)) profiles[[key]] <- initial_profiles[[key]]
  profile <- reactive(profiles[[req(input$variable)]])
  cut_id <- reactive(paste0("cuts_", req(input$variable)))

  output$cut_editor <- renderUI({
    textInput(cut_id(), "Cut points (comma-separated)",
      paste(profile()$cuts, collapse = ", "), width = "100%")
  })

  observeEvent(input$apply, {
    key <- req(input$variable)
    text <- input[[cut_id()]]
    if (is.null(text)) return()
    tryCatch({
      cuts <- parse_cuts(text, credit_data[[key]][training])
      profiles[[key]] <- bin_profile(credit_data[[key]], bad, training, cuts)
    }, error = function(e) showNotification(conditionMessage(e), type = "error"))
  })

  observeEvent(input$suggest, {
    key <- req(input$variable)
    n <- input$max_bins
    if (is.null(n) || !is.finite(n) || n != floor(n) || n < 2 || n > 12) {
      showNotification("Choose 2 to 12 bins.", type = "error")
      return()
    }
    tryCatch({
      if (input$method == "quantile") {
        cuts <- quantile_cuts(credit_data[[key]][training], n)
      } else {
        share <- input$min_share
        limit <- input$stop_limit
        if (!is.finite(share) || share < 0.01 || share > 0.20 ||
            !is.finite(limit) || limit < 0.01 || limit > 0.5) stop("Check the share and stopping threshold.")
        # With one predictor, NULL selects one core even when webR cannot detect CPUs.
        bins <- scorecard::woebin(as.data.frame(credit_data[training, c("status", key)]),
          y = "status", x = key, positive = "bad", method = input$method, no_cores = NULL,
          bin_num_limit = n, count_distr_limit = share, stop_limit = limit, print_step = 0L)
        breaks <- suppressWarnings(as.numeric(bins[[key]]$breaks))
        cuts <- sort(unique(breaks[is.finite(breaks)]))
      }
      updateTextInput(session, cut_id(), value = paste(cuts, collapse = ", "))
    }, error = function(e) showNotification(conditionMessage(e), type = "error"))
  })

  selected_profiles <- reactive(lapply(setNames(input$included, input$included), function(key) profiles[[key]]))
  metrics <- reactive(score_metrics(selected_profiles(), bad, training))
  output$performance <- renderUI({
    current <- metrics()
    selected <- selected_profiles()
    key <- req(input$variable)
    with_variable <- key %in% names(selected)
    if (with_variable) selected[[key]] <- NULL else selected[[key]] <- profile()
    alternative <- score_metrics(selected, bad, training)
    delta <- if (with_variable) current["gini"] - alternative["gini"] else alternative["gini"] - current["gini"]
    tagList(
      tags$h6("Holdout performance"),
      tags$table(class = "table table-sm", tags$tbody(
        tags$tr(tags$th("AUC"), tags$td(sprintf("%.3f", current["auc"]))),
        tags$tr(tags$th("Gini"), tags$td(sprintf("%.1f%%", 100 * current["gini"]))),
        tags$tr(tags$th("KS"), tags$td(sprintf("%.1f%%", 100 * current["ks"]))))),
      tags$p(sprintf("%s · %+.1f pp Gini %s", variable_labels[[key]], 100 * delta,
        if (with_variable) "vs. leaving it out" else "if added")),
      tags$small(sprintf("%s training / %s holdout clients", sum(training), sum(!training)))
    )
  })

  output$profile_plot <- renderHighchart({
    data <- profile()$values
    highchart() |>
      hc_connect("risk-bins", sync = "hover") |>
      hc_chart(type = "column") |>
      hc_xAxis(categories = data$bin, title = list(text = variable_labels[[input$variable]])) |>
      hc_yAxis(
        list(title = list(text = "Clients"), min = 0),
        list(
          title = list(text = "Default rate"), min = 0, max = 100,
          opposite = TRUE, labels = list(format = "{value:.0f}%")
        )
      ) |>
      hc_tooltip(shared = TRUE) |>
      hc_plotOptions(
        column = list(stacking = "normal", borderWidth = 0),
        series = list(animation = list(duration = 300))
      ) |>
      hc_add_series(id = "good", name = "Good", data = data$good, color = primary_color) |>
      hc_add_series(id = "bad", name = "Bad", data = data$bad, color = danger_color) |>
      hc_add_series(
        id = "default_rate", name = "Default rate", type = "spline",
        data = 100 * data$default_rate, yAxis = 1, color = "#34495e",
        lineWidth = 3, marker = list(enabled = TRUE, symbol = "circle", radius = 3),
        tooltip = list(valueDecimals = 1, valueSuffix = "%")
      )
  })

  output$woe_plot <- renderHighchart({
    data <- profile()$values
    highchart() |>
      hc_connect("risk-bins", sync = "hover") |>
      hc_chart(type = "column") |>
      hc_xAxis(categories = data$bin) |>
      hc_yAxis(
        title = list(text = "log(bad share / good share)"),
        plotLines = list(list(value = 0, color = "#dee2e6", width = 1, zIndex = 3))
      ) |>
      hc_legend(enabled = FALSE) |>
      hc_tooltip(pointFormat = paste0(
        "WoE: <b>{point.y:.3f}</b><br/>",
        "Default rate: {point.custom.default_rate:.1f}%<br/>",
        "Portfolio: {point.custom.population_share:.1f}%<br/>",
        "Good: {point.custom.good}<br/>Bad: {point.custom.bad}"
      )) |>
      hc_plotOptions(column = list(borderWidth = 0, animation = list(duration = 300))) |>
      hc_add_series(id = "woe", name = "WoE", data = woe_points(data))
  })

  output$iv_title <- renderUI({
    tags$div(
      class = "d-flex flex-wrap gap-2 align-items-center",
      tags$span("Information Value decomposition"),
      tags$small(
        sprintf("IV · %.3f · %s", profile()$total_iv, paste(nrow(profile()$values), "bins")),
        class = "text-muted fw-normal"
      )
    )
  })

  output$iv_plot <- renderHighchart({
    data <- profile()$values
    highchart() |>
      hc_connect("risk-bins", sync = "hover") |>
      hc_chart(type = "waterfall") |>
      hc_xAxis(type = "category") |>
      hc_yAxis(title = list(text = "Information Value"), min = 0) |>
      hc_legend(enabled = FALSE) |>
      hc_tooltip(pointFormat = "IV contribution: <b>{point.y:.3f}</b>") |>
      hc_plotOptions(waterfall = list(
        borderWidth = 0, animation = list(duration = 300),
        dataLabels = list(
          enabled = TRUE, inside = FALSE, style = list(
            color = "#495057", fontWeight = "normal", textOutline = "none"
          ), format = "{point.y:.3f}"
        )
      )) |>
      hc_add_series(id = "iv", name = "IV contribution", data = iv_points(data))
  })
}

shinyApp(ui, server)
