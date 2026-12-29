# kinryuka -- interactive front end
#
# CRAN policy notes, please keep when editing this file:
#   * Nothing is written to the user's home file space, to getwd() or to the
#     package directory. Cached objects go to kinryuka::kinryuka_cache_dir(),
#     which lives inside tempdir() and is created only when something is
#     actually cached. Downloads are written to the temporary path that shiny
#     hands to downloadHandler at the moment of the download.
#   * Nothing is assigned into .GlobalEnv. All state lives in the
#     reactiveValues object `state` below, which belongs to the session.

library(shiny)

ANALYSIS_VARS <- c(
  "rice_yield", "road_density", "poverty_rate",
  "clean_water", "stunting", "market_access"
)

ui <- fluidPage(
  titlePanel("kinryuka - Food Security Index workbench"),
  sidebarLayout(
    sidebarPanel(
      width = 3,
      helpText(
        "The app starts from a simulated district table. Upload a CSV with",
        "your own columns to replace it. Nothing is saved outside this",
        "session's temporary directory."
      ),
      fileInput("csv", "Upload a CSV file", accept = c(".csv", "text/csv")),
      actionButton("reset", "Back to simulated data"),
      tags$hr(),
      uiOutput("outcome_ui"),
      uiOutput("predictors_ui"),
      uiOutput("group_ui"),
      tags$hr(),
      sliderInput("bw", "GWCCA bandwidth (neighbours)",
                  min = 5, max = 100, value = 30, step = 5),
      selectInput("kernel", "GWCCA kernel",
                  choices = c("bisquare", "gaussian")),
      tags$hr(),
      downloadButton("download", "Download current table (CSV)")
    ),
    mainPanel(
      width = 9,
      tabsetPanel(
        tabPanel("Data", tableOutput("head"), verbatimTextOutput("dims")),
        tabPanel("Collinearity",
                 h4("Variance inflation factors"), tableOutput("vif"),
                 h4("Exact linear aliases"), verbatimTextOutput("alias_keep"),
                 tableOutput("alias_report")),
        tabPanel("Composite index",
                 verbatimTextOutput("pc1_var"), tableOutput("pc1_weights")),
        tabPanel("PCR and ridge",
                 verbatimTextOutput("pcr_summary"), tableOutput("pcr_coef")),
        tabPanel("Cluster factuality",
                 tableOutput("cf_tests"), tableOutput("cf_summary")),
        tabPanel("Factor analysis",
                 verbatimTextOutput("fa_msg"), tableOutput("fa_loadings")),
        tabPanel("GWCCA",
                 verbatimTextOutput("gwcca_msg"), plotOutput("gwcca_plot"))
      )
    )
  )
)

server <- function(input, output, session) {

  # All mutable state of the session lives here. Never use <<- into the
  # global environment or assign(envir = .GlobalEnv): CRAN policy forbids it
  # and it would also leak state between concurrent sessions.
  state <- reactiveValues(
    data = kinryuka::simulate_ikp(n = 150, seed = 42),
    source = "simulated"
  )

  observeEvent(input$csv, {
    req(input$csv)
    # input$csv$datapath is a temporary file created by shiny for this upload.
    df <- try(utils::read.csv(input$csv$datapath, stringsAsFactors = FALSE),
              silent = TRUE)
    if (inherits(df, "try-error") || !nrow(df)) {
      showNotification("That file could not be read as a CSV.", type = "error")
      return(NULL)
    }
    state$data <- df
    state$source <- input$csv$name
  })

  observeEvent(input$reset, {
    state$data <- kinryuka::simulate_ikp(n = 150, seed = 42)
    state$source <- "simulated"
  })

  numeric_cols <- reactive({
    df <- state$data
    names(df)[vapply(df, is.numeric, logical(1))]
  })

  output$outcome_ui <- renderUI({
    cols <- numeric_cols()
    selectInput("y", "Outcome",
                choices = cols,
                selected = if ("ikp" %in% cols) "ikp" else cols[1])
  })

  output$predictors_ui <- renderUI({
    cols <- setdiff(numeric_cols(), input$y)
    selectInput("x", "Predictors", choices = cols,
                selected = intersect(ANALYSIS_VARS, cols),
                multiple = TRUE)
  })

  output$group_ui <- renderUI({
    df <- state$data
    cols <- names(df)[vapply(df, function(v) is.character(v) || is.factor(v),
                             logical(1))]
    selectInput("groups", "Grouping columns", choices = cols,
                selected = utils::head(cols, 1), multiple = TRUE)
  })

  output$head <- renderTable(utils::head(state$data, 10))

  output$dims <- renderPrint({
    cat("Source:", state$source, "\n")
    cat("Rows:", nrow(state$data), " Columns:", ncol(state$data), "\n")
    cat("Cache directory for this session:",
        kinryuka::kinryuka_cache_dir(), "\n")
  })

  output$vif <- renderTable({
    req(input$x)
    kinryuka::compute_vif(state$data, input$x)
  })

  alias <- reactive({
    req(input$x)
    kinryuka::detect_exact_aliases(state$data, input$x)
  })

  output$alias_keep <- renderPrint({
    a <- alias()
    cat("Kept:", paste(a$keep, collapse = ", "), "\n")
    cat("Dropped:", if (length(a$drop)) paste(a$drop, collapse = ", ") else "none", "\n")
  })

  output$alias_report <- renderTable(alias()$report)

  pc1 <- reactive({
    req(input$x, input$y)
    kinryuka::pc1_index(state$data[, input$x, drop = FALSE],
                         orient_with = state$data[[input$y]])
  })

  output$pc1_var <- renderPrint({
    v <- pc1()$var_explained
    cat("Variance explained by the first component:",
        if (is.na(v)) "not available" else sprintf("%.1f%%", 100 * v), "\n")
  })

  output$pc1_weights <- renderTable({
    w <- pc1()$weights
    req(!is.null(w))
    data.frame(variable = names(w), weight = round(as.numeric(w), 3))
  })

  pcr <- reactive({
    req(input$x, input$y)
    kinryuka::run_pcr_ridge(state$data, y = input$y, x = input$x)
  })

  output$pcr_summary <- renderPrint({
    f <- pcr()
    if (!isTRUE(f$ok)) {
      cat(f$message, "\n")
      return(invisible(NULL))
    }
    cat("Observations:", f$n, " Predictors:", f$p, "\n")
    cat("Components retained:", f$k_best,
        sprintf("(%.1f%% of predictor variance)", 100 * f$var_explained), "\n")
    cat(sprintf("PCR R-squared: %.3f\n", f$r_squared_pcr))
    if (!is.null(f$ridge)) {
      cat(sprintf("Ridge R-squared: %.3f at lambda = %.4f\n",
                  f$ridge$r_squared, f$ridge$lambda))
    } else {
      cat("Ridge benchmark unavailable (package 'glmnet' is not installed).\n")
    }
  })

  output$pcr_coef <- renderTable({
    f <- pcr()
    req(isTRUE(f$ok))
    f$coefficients
  })

  cf <- reactive({
    req(input$y, input$groups)
    try(kinryuka::cluster_factuality(state$data, y = input$y,
                                      groups = input$groups),
        silent = TRUE)
  })

  output$cf_tests <- renderTable({
    res <- cf()
    req(!inherits(res, "try-error"))
    res$tests
  })

  output$cf_summary <- renderTable({
    res <- cf()
    req(!inherits(res, "try-error"))
    res$summary
  })

  fa <- reactive({
    req(input$x)
    kinryuka::run_factor_analysis(state$data, input$x, nfactors = 2)
  })

  output$fa_msg <- renderPrint({
    res <- fa()
    if (isTRUE(res$ok)) {
      cat("Factors extracted:", res$nfactors_used,
          "from", res$n_vars, "variables\n")
    } else {
      cat(res$message, "\n")
    }
  })

  output$fa_loadings <- renderTable({
    res <- fa()
    req(isTRUE(res$ok))
    res$loadings
  })

  gwcca <- reactive({
    df <- state$data
    req(all(c("lon", "lat") %in% names(df)), length(input$x) >= 2)
    half <- max(1L, floor(length(input$x) / 2))
    kinryuka::gwcca_local(
      x = df[, input$x[seq_len(half)], drop = FALSE],
      y = df[, input$x[-seq_len(half)], drop = FALSE],
      coords = df[, c("lon", "lat")],
      bw = input$bw,
      kernel = input$kernel
    )
  })

  output$gwcca_msg <- renderPrint({
    df <- state$data
    if (!all(c("lon", "lat") %in% names(df))) {
      cat("GWCCA needs numeric 'lon' and 'lat' columns in the data.\n")
      return(invisible(NULL))
    }
    if (length(input$x) < 2) {
      cat("Select at least two predictors so they can be split into two blocks.\n")
      return(invisible(NULL))
    }
    r <- gwcca()$cancor1
    cat(sprintf("Local canonical correlation: median %.3f, range %.3f to %.3f\n",
                stats::median(r, na.rm = TRUE),
                min(r, na.rm = TRUE), max(r, na.rm = TRUE)))
  })

  output$gwcca_plot <- renderPlot({
    df <- state$data
    req(all(c("lon", "lat") %in% names(df)), length(input$x) >= 2)
    r <- gwcca()$cancor1
    graphics::plot(df$lon, df$lat, pch = 19,
                   cex = 0.6 + 1.6 * (r - min(r, na.rm = TRUE)) /
                     diff(range(r, na.rm = TRUE)),
                   xlab = "Longitude", ylab = "Latitude",
                   main = "Local canonical correlation (larger point = stronger)")
  })

  output$download <- downloadHandler(
    filename = function() {
      paste0("kinryuka-table-", format(Sys.Date(), "%Y%m%d"), ".csv")
    },
    content = function(file) {
      # `file` is a temporary path supplied by shiny, not a path chosen here.
      utils::write.csv(state$data, file, row.names = FALSE)
    }
  )
}

shinyApp(ui = ui, server = server)
