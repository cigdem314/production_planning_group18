# =====================================================================
# Module: Learning Curve (Nahmias, Chapter 1)  --  Assignment 1
#
# Model:  Y(u) = a * u^(-b)       Y(u) = hours needed for unit u
#                                 a    = hours for the first unit
#         b = -ln(L) / ln(2)      L    = learning rate: every time the
#                                        cumulative output doubles, the
#                                        time per unit becomes L times
#                                        the old value
#
# Estimation: ln Y(u) = ln a - b ln u  is a straight line, so a and b
# are found with a least-squares regression of ln(hours) on ln(unit).
#
# The page opens with a built-in data set (30 units), so the results
# are shown at once. The user can also upload an Excel / CSV file or
# enter a and L by hand.
#
# Packages: shiny, readxl (Excel upload). All helpers start with lc_.
# =====================================================================


# ---------------------------------------------------------------------
# 1) DATA AND SMALL TOOLS
# ---------------------------------------------------------------------

# Built-in sample: hours needed for units 1-30 of a new product
lc_sample_data <- function() {
  data.frame(
    Unit = 1:30,
    Hours = c(98.7, 77.3, 71.6, 61.9, 63.3, 57.7, 52.9, 52.1, 51.7, 51.9,
              44.9, 46.4, 44.5, 42.4, 43.2, 41.6, 41.5, 38.8, 38.8, 38.6,
              37.5, 37.0, 35.6, 36.1, 35.7, 35.0, 34.6, 34.9, 33.2, 34.2),
    check.names = FALSE)
}
lc_sample_name <- "Built-in sample data (hours for units 1-30)"

lc_fmt <- function(x, k = 2) {
  ifelse(is.na(x), "", formatC(x, format = "f", digits = k, big.mark = ""))
}

# Text or number column -> numbers ("12,5" is read as 12.5)
lc_as_num <- function(x) {
  if (is.numeric(x)) return(as.numeric(x))
  suppressWarnings(as.numeric(gsub(",", ".", trimws(as.character(x)))))
}

# Columns with at least 3 numbers
lc_numeric_cols <- function(df) {
  names(df)[vapply(df, function(x) sum(!is.na(lc_as_num(x))) >= 3, logical(1))]
}

# CSV with comma, semicolon or tab separators
lc_read_csv <- function(path) {
  first <- readLines(path, n = 1, warn = FALSE)
  counts <- c("," = lengths(regmatches(first, gregexpr(",", first))),
              ";" = lengths(regmatches(first, gregexpr(";", first))),
              "\t" = lengths(regmatches(first, gregexpr("\t", first))))
  sep <- names(counts)[which.max(counts)]
  dec <- if (sep == ";") "," else "."
  read.csv(path, sep = sep, dec = dec, check.names = FALSE, stringsAsFactors = FALSE)
}

# Least-squares fit of ln(hours) = ln(a) - b ln(unit)
lc_fit <- function(u, y) {
  m <- lm(log(y) ~ log(u))
  b <- -unname(coef(m)[2])
  list(a = exp(unname(coef(m)[1])), b = b, L = 2^(-b),
       r2 = summary(m)$r.squared)
}

lc_curve <- function(u, a, b) a * u^(-b)

# Small result card
lc_card <- function(title, value, note = NULL) {
  tags$div(style = paste("display: inline-block; vertical-align: top; min-width: 150px;",
                         "margin: 0 10px 10px 0; padding: 8px 12px; background: #f4f6f8;",
                         "border-left: 4px solid #2F6FB0; border-radius: 3px;"),
    tags$div(style = "font-size: 12px; color: #555;", title),
    tags$div(style = "font-size: 22px; font-weight: bold;", value),
    if (!is.null(note)) tags$div(style = "font-size: 11px; color: #777;", note))
}


# ---------------------------------------------------------------------
# 2) USER INTERFACE
# ---------------------------------------------------------------------

learning_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(width = 4,
      h4("1. Data"),
      radioButtons(ns("source"), "Data source",
                   c("Built-in sample data (30 units)" = "sample",
                     "Upload my own Excel / CSV file" = "upload")),
      conditionalPanel("input.source == 'upload'", ns = ns,
        fileInput(ns("file"), "Upload an Excel (.xlsx, .xls) or CSV (.csv) file",
                  accept = c(".xlsx", ".xls", ".csv", ".txt")),
        uiOutput(ns("sheet_ui")),
        selectInput(ns("ucol"), "Unit number column", choices = NULL),
        selectInput(ns("ycol"), "Time (or cost) per unit column", choices = NULL),
        helpText("Each row is one unit: its number (1, 2, 3, ...) and the hours it took.",
                 "Choose '(row number)' if the file has no unit column.")),
      hr(),
      h4("2. Learning curve parameters"),
      radioButtons(ns("mode"), NULL,
                   c("Estimate a and L from the data (log-log regression)" = "fit",
                     "Enter a and L manually" = "manual")),
      conditionalPanel("input.mode == 'manual'", ns = ns,
        numericInput(ns("a"), "a = hours for the first unit", 100, min = 0.001),
        sliderInput(ns("L"), "Learning rate L", 0.60, 0.99, 0.80, step = 0.01)),
      hr(),
      h4("3. Forecast"),
      numericInput(ns("upto"), "Forecast hours up to unit", 60, min = 2, step = 1),
      numericInput(ns("from"), "Total hours for units from", 31, min = 1, step = 1),
      numericInput(ns("to"), "to", 60, min = 1, step = 1)
    ),
    mainPanel(width = 8,
      h4(textOutput(ns("title"))),
      uiOutput(ns("cards")),
      uiOutput(ns("explain")),
      fluidRow(
        column(6, plotOutput(ns("plot_curve"), height = "330px")),
        column(6, plotOutput(ns("plot_log"), height = "330px"))),
      h5(strong("Fit on the data")),
      uiOutput(ns("errors")),
      tableOutput(ns("fit_table")),
      h5(strong("Forecast for the next units")),
      uiOutput(ns("block")),
      tableOutput(ns("fc_table"))
    )
  )
}


# ---------------------------------------------------------------------
# 3) SERVER
# ---------------------------------------------------------------------

learning_server <- function(id) {
  moduleServer(id, function(input, output, session) {

    use_sample <- reactive(is.null(input$source) || input$source == "sample")

    file_ext <- reactive({
      req(!use_sample(), input$file)
      tolower(tools::file_ext(input$file$name))
    })
    sheets <- reactive({
      if (file_ext() %in% c("xlsx", "xls")) readxl::excel_sheets(input$file$datapath) else NULL
    })
    output$sheet_ui <- renderUI({
      req(!use_sample(), input$file, !is.null(sheets()))
      selectInput(session$ns("sheet"), "Excel sheet", sheets())
    })

    table_in <- reactive({
      if (use_sample()) return(lc_sample_data())
      validate(need(input$file, "Upload an Excel or CSV file, or choose the built-in sample data."))
      df <- if (file_ext() %in% c("xlsx", "xls")) {
        sh <- if (!is.null(input$sheet) && input$sheet %in% sheets()) input$sheet else sheets()[1]
        tryCatch(as.data.frame(readxl::read_excel(input$file$datapath, sheet = sh)),
                 error = function(e) NULL)
      } else tryCatch(lc_read_csv(input$file$datapath), error = function(e) NULL)
      validate(need(!is.null(df) && nrow(df) > 0, "The file could not be read."))
      df
    })

    # Guess the unit and time columns from the names
    observeEvent(table_in(), {
      cols <- lc_numeric_cols(table_in())
      lc <- tolower(cols)
      u_guess <- cols[grepl("^(unit|units|u|no|number|unit number|period|n)$", lc)]
      y_guess <- cols[grepl("hour|time|cost|minute|labor|labour", lc)]
      u_sel <- if (length(u_guess)) u_guess[1] else "(row number)"
      y_sel <- if (length(y_guess)) y_guess[1] else setdiff(cols, u_sel)[1]
      updateSelectInput(session, "ucol", choices = c("(row number)", cols), selected = u_sel)
      updateSelectInput(session, "ycol", choices = cols, selected = y_sel)
    })

    # Clean data: unit number and hours, positive values only
    dat <- reactive({
      df <- table_in()
      if (use_sample()) return(data.frame(u = df$Unit, y = df$Hours))
      req(input$ycol, input$ycol %in% names(df))
      y <- lc_as_num(df[[input$ycol]])
      u <- if (is.null(input$ucol) || input$ucol == "(row number)" || !(input$ucol %in% names(df)))
             seq_along(y) else lc_as_num(df[[input$ucol]])
      ok <- !is.na(u) & !is.na(y) & u > 0 & y > 0
      validate(need(sum(ok) >= 3, "At least 3 units with positive unit numbers and times are needed."))
      data.frame(u = u[ok], y = y[ok])
    })

    # Parameters used everywhere: fitted from the data or typed in
    par_lc <- reactive({
      d <- dat()
      f <- lc_fit(d$u, d$y)
      if (identical(input$mode, "manual")) {
        a <- if (is.null(input$a) || is.na(input$a) || input$a <= 0) f$a else input$a
        L <- input$L
        list(a = a, L = L, b = -log(L) / log(2), r2 = NA, fit = f, manual = TRUE)
      } else c(f, list(fit = f, manual = FALSE))
    })

    output$title <- renderText({
      if (use_sample()) lc_sample_name
      else paste0("File: ", if (is.null(input$file)) "" else input$file$name,
                  if (!is.null(input$ycol)) paste0("  -  ", input$ycol) else "")
    })

    output$cards <- renderUI({
      p <- par_lc(); d <- dat()
      src <- if (p$manual) "entered manually" else "estimated from the data"
      tagList(
        lc_card("Learning rate L", paste0(lc_fmt(100 * p$L, 1), "%"), src),
        lc_card("a (first unit)", paste(lc_fmt(p$a, 2), "h"), src),
        lc_card("b = -ln(L) / ln(2)", lc_fmt(p$b, 4)),
        if (!p$manual) lc_card("R-squared (log-log)", lc_fmt(p$r2, 4), paste(nrow(d), "units"))
        else lc_card("Fitted L (for comparison)", paste0(lc_fmt(100 * p$fit$L, 1), "%"),
                     paste("a =", lc_fmt(p$fit$a, 2), "h")))
    })

    output$explain <- renderUI({
      p <- par_lc()
      tags$p(style = "color: #333;",
        paste0("Y(u) = ", lc_fmt(p$a, 2), " u^(-", lc_fmt(p$b, 4), "). ",
               "Each time the cumulative number of units doubles, the time per unit drops to ",
               lc_fmt(100 * p$L, 1), "% of its previous value (a ", lc_fmt(100 * (1 - p$L), 1),
               "% reduction). For example, unit 2 takes ", lc_fmt(lc_curve(2, p$a, p$b), 2),
               " h, unit 4 takes ", lc_fmt(lc_curve(4, p$a, p$b), 2),
               " h and unit 8 takes ", lc_fmt(lc_curve(8, p$a, p$b), 2), " h."))
    })

    upto <- reactive({
      d <- dat()
      max(2, round(if (is.null(input$upto) || is.na(input$upto)) max(d$u) + 30 else input$upto))
    })

    output$plot_curve <- renderPlot({
      d <- dat(); p <- par_lc()
      uu <- seq(1, max(upto(), max(d$u)), length.out = 400)
      par(mar = c(4, 4, 2, 1))
      plot(d$u, d$y, pch = 19, col = "grey30", xlim = c(1, max(uu)),
           ylim = c(0, max(d$y, p$a) * 1.05), xlab = "Unit number u",
           ylab = "Hours per unit", main = "Learning curve")
      lines(uu[uu <= max(d$u)], lc_curve(uu[uu <= max(d$u)], p$a, p$b), col = "#2F6FB0", lwd = 2)
      if (max(uu) > max(d$u))
        lines(uu[uu >= max(d$u)], lc_curve(uu[uu >= max(d$u)], p$a, p$b), col = "#C0392B", lwd = 2, lty = 2)
      legend("topright", c("Data", "Curve on the data", "Forecast"), bty = "n",
             pch = c(19, NA, NA), lty = c(NA, 1, 2), col = c("grey30", "#2F6FB0", "#C0392B"), lwd = 2)
    })

    output$plot_log <- renderPlot({
      d <- dat(); p <- par_lc()
      par(mar = c(4, 4, 2, 1))
      plot(log(d$u), log(d$y), pch = 19, col = "grey30", xlab = "ln(u)", ylab = "ln(hours)",
           main = "Log-log plot: a straight line")
      abline(a = log(p$a), b = -p$b, col = "#2F6FB0", lwd = 2)
      legend("bottomleft", bty = "n", lty = 1, col = "#2F6FB0", lwd = 2,
             paste0("ln Y = ", lc_fmt(log(p$a), 3), " - ", lc_fmt(p$b, 4), " ln u"))
    })

    fit_df <- reactive({
      d <- dat(); p <- par_lc()
      f <- lc_curve(d$u, p$a, p$b)
      data.frame(u = d$u, y = d$y, f = f, e = f - d$y)
    })

    output$errors <- renderUI({
      x <- fit_df()
      tagList(
        lc_card("MAD", lc_fmt(mean(abs(x$e)), 3), "mean |error|"),
        lc_card("MSE", lc_fmt(mean(x$e^2), 3), "mean error^2"),
        lc_card("MAPE", paste0(lc_fmt(100 * mean(abs(x$e / x$y)), 2), "%"), "mean |error / actual|"))
    })

    output$fit_table <- renderTable({
      x <- fit_df()
      data.frame("Unit" = x$u, "Actual hours" = lc_fmt(x$y, 2),
                 "Curve Y(u)" = lc_fmt(x$f, 2), "Error = Y(u) - actual" = lc_fmt(x$e, 2),
                 check.names = FALSE)
    })

    output$fc_table <- renderTable({
      d <- dat(); p <- par_lc()
      last <- max(d$u)
      validate(need(upto() > last, paste0("Set 'Forecast hours up to unit' above ", last, ".")))
      u <- (last + 1):upto()
      y <- lc_curve(u, p$a, p$b)
      cum <- sum(lc_curve(seq_len(last), p$a, p$b)) + cumsum(y)
      data.frame("Unit" = u, "Hours for this unit" = lc_fmt(y, 2),
                 "Total hours, units 1 to u" = lc_fmt(cum, 1),
                 "Average hours per unit" = lc_fmt(cum / u, 2), check.names = FALSE)
    })

    # Total hours for a block of units (e.g. a new order)
    output$block <- renderUI({
      p <- par_lc()
      from <- input$from; to <- input$to
      req(!is.null(from), !is.null(to), !is.na(from), !is.na(to), from >= 1, to >= from)
      from <- round(from); to <- round(to)
      tot <- sum(lc_curve(from:to, p$a, p$b))
      lc_card(paste0("Total hours, units ", from, "-", to), lc_fmt(tot, 1),
              paste0(to - from + 1, " units, average ", lc_fmt(tot / (to - from + 1), 2), " h"))
    })
  })
}
