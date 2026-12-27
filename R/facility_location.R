# =====================================================================
#  FACILITY LOCATION MODULE  (Assignment 4 - part 2)
#  File: R/facility_location.R
#
#  Part 1 - calculation functions (plain R, no Shiny)
#  Part 2 - UI function     : facility_location_ui(id)
#  Part 3 - server function : facility_location_server(id)
#
#  Tabs:
#   1. Weighted factor rating   -> loc_weighted_factor()
#   2. Break-even               -> loc_envelope(), loc_crossovers()
#   3. Load-distance & centre of gravity -> loc_dist(), loc_gravity()
#   4. Single new facility      -> loc_median_rule() (rectilinear minisum)
#                                  loc_weiszfeld()    (Euclidean minisum)
#
#  All helper names start with "loc_" (no clashes with other modules).
# =====================================================================

# ---------------------------------------------------------------------
# PART 1A - reading the text boxes (same idea as in the layout module)
# ---------------------------------------------------------------------
loc_split_lines <- function(txt) {
  lines <- trimws(unlist(strsplit(as.character(txt), "\r?\n")))
  lines <- lines[nzchar(lines)]
  lapply(lines, function(l) trimws(strsplit(paste0(l, ","), "[,;\t]")[[1]]))
}

loc_num <- function(s) if (!nzchar(s)) NA_real_ else suppressWarnings(as.numeric(s))

# Table: first column = name, then numeric columns called `cols`
loc_parse_table <- function(txt, what, cols) {
  rows <- loc_split_lines(txt)
  if (length(rows) < 2) stop(sprintf("%s: type a header row and at least one data row.", what))
  k <- length(cols) + 1
  len <- vapply(rows, length, 1L)
  if (any(len != k)) {
    bad <- which(len != k)[1]
    stop(sprintf("%s: line %d has %d values, expected %d (%s).", what, bad, len[bad], k,
                 paste(c("Name", cols), collapse = ", ")))
  }
  df <- data.frame(Name = vapply(rows[-1], function(r) r[1], ""), stringsAsFactors = FALSE)
  for (j in seq_along(cols)) {
    v <- vapply(rows[-1], function(r) loc_num(r[j + 1]), 0)
    if (anyNA(v)) stop(sprintf("%s: missing or non-numeric value in column '%s' (row %d).", what, cols[j], which(is.na(v))[1]))
    df[[cols[j]]] <- v
  }
  if (anyDuplicated(df$Name)) stop(sprintf("%s: the names must be different (duplicate: '%s').", what, df$Name[anyDuplicated(df$Name)]))
  df
}

# Factor table: Factor, Weight, Site 1, Site 2, ...
loc_parse_factors <- function(txt) {
  rows <- loc_split_lines(txt)
  if (length(rows) < 2) stop("Factor table: type a header row and at least one factor.")
  k <- length(rows[[1]])
  if (k < 3) stop("Factor table: the header needs 'Factor, Weight' and at least one site name.")
  len <- vapply(rows, length, 1L)
  if (any(len != k)) {
    bad <- which(len != k)[1]
    stop(sprintf("Factor table: line %d has %d values but the header has %d.", bad, len[bad], k))
  }
  sites <- rows[[1]][-(1:2)]
  if (anyDuplicated(sites)) stop("Factor table: the site names must be different.")
  factors <- vapply(rows[-1], function(r) r[1], "")
  col <- function(j) vapply(rows[-1], function(r) loc_num(r[j]), 0)
  w <- col(2)
  S <- do.call(cbind, lapply(3:k, col))
  if (anyNA(w)) stop(sprintf("Factor table: the weight of factor '%s' is missing or not a number.", factors[which(is.na(w))[1]]))
  if (anyNA(S)) {
    p <- which(is.na(S), arr.ind = TRUE)[1, ]
    stop(sprintf("Factor table: the score of factor '%s' for site '%s' is missing or not a number.", factors[p[1]], sites[p[2]]))
  }
  if (any(w < 0)) stop("Factor table: weights cannot be negative.")
  colnames(S) <- sites; rownames(S) <- factors
  list(factors = factors, w = w, S = S, sites = sites)
}

loc_fmt <- function(x, d = 2, fixed = FALSE) {
  vapply(x, function(v) {
    if (is.na(v)) return("")
    if (!fixed && abs(v - round(v)) < 1e-9) formatC(round(v), format = "f", digits = 0, big.mark = ",")
    else formatC(v, format = "f", digits = d, big.mark = ",")
  }, character(1))
}

loc_html_table <- function(df, cell_bg = NULL, bold_rows = integer(0), left_cols = 1) {
  df <- as.data.frame(lapply(df, as.character), stringsAsFactors = FALSE, check.names = FALSE)
  head <- tags$tr(lapply(seq_along(df), function(j) tags$th(names(df)[j])))
  body <- lapply(seq_len(nrow(df)), function(i) {
    tags$tr(lapply(seq_along(df), function(j) {
      st <- if (!(j %in% left_cols)) "text-align:right;" else ""
      if (!is.null(cell_bg) && !is.na(cell_bg[i, j])) st <- paste0(st, "background:", cell_bg[i, j], ";")
      if (i %in% bold_rows) st <- paste0(st, "font-weight:bold;")
      tags$td(style = st, df[i, j])
    }))
  })
  div(style = "overflow-x:auto;",
      tags$table(class = "table table-bordered table-condensed", style = "width:auto;",
                 tags$thead(head), tags$tbody(body)))
}

loc_try <- function(expr) {
  tryCatch(expr, error = function(e) shiny::validate(shiny::need(FALSE, conditionMessage(e))))
}

# ---------------------------------------------------------------------
# PART 1B - weighted factor rating
#   weighted score of a site = sum over factors of weight x score
# ---------------------------------------------------------------------
loc_weighted_factor <- function(f) {
  WS <- f$S * f$w                  # weight x score, factor by factor
  total <- colSums(WS)
  list(WS = WS, total = total, rank = rank(-total, ties.method = "min"))
}

# ---------------------------------------------------------------------
# PART 1C - locational break-even
#   TC_j(Q) = F_j + v_j * Q
# ---------------------------------------------------------------------

# volume where two sites cost the same (NA if the lines are parallel)
loc_crossovers <- function(site, F, v) {
  out <- NULL
  for (i in 1:(length(site) - 1)) for (j in (i + 1):length(site)) {
    q <- if (abs(v[i] - v[j]) < 1e-12) NA_real_ else (F[j] - F[i]) / (v[i] - v[j])
    lowF <- if (F[i] <= F[j]) i else j; highF <- if (lowF == i) j else i
    note <- if (is.na(q)) "parallel lines: one site is always cheaper"
            else if (q <= 0) sprintf("no crossover for positive volumes (%s is always cheaper)",
                                     site[if (v[i] < v[j]) i else j])
            else sprintf("below it %s is cheaper, above it %s is cheaper", site[lowF], site[highF])
    out <- rbind(out, data.frame(Site1 = site[i], Site2 = site[j],
                                 Q = if (!is.na(q) && q > 0) q else NA_real_, Note = note,
                                 stringsAsFactors = FALSE))
  }
  out
}

# cheapest site for every volume: list of segments (from, to, site)
loc_envelope <- function(F, v) {
  cur <- order(F, v)[1]; q <- 0
  segs <- list()
  repeat {
    cand <- which(v < v[cur] - 1e-12)
    if (length(cand) == 0) { segs[[length(segs) + 1]] <- c(q, Inf, cur); break }
    qs <- (F[cand] - F[cur]) / (v[cur] - v[cand])
    ok <- qs > q + 1e-9
    if (!any(ok)) { segs[[length(segs) + 1]] <- c(q, Inf, cur); break }
    cand <- cand[ok]; qs <- qs[ok]
    qmin <- min(qs)
    nxt <- cand[qs <= qmin + 1e-9]
    nxt <- nxt[which.min(v[nxt])]
    segs[[length(segs) + 1]] <- c(q, qmin, cur)
    q <- qmin; cur <- nxt
  }
  data.frame(from = vapply(segs, `[`, 0, 1), to = vapply(segs, `[`, 0, 2), site = vapply(segs, `[`, 0, 3))
}

# ---------------------------------------------------------------------
# PART 1D - distances, load-distance score, centre of gravity
# ---------------------------------------------------------------------
loc_dist <- function(x1, y1, x2, y2, type) {
  if (type == "rect") abs(x1 - x2) + abs(y1 - y2) else sqrt((x1 - x2)^2 + (y1 - y2)^2)
}

# centre of gravity = load-weighted average of the coordinates
loc_gravity <- function(x, y, w) c(x = sum(w * x) / sum(w), y = sum(w * y) / sum(w))

# load-distance table: one row per candidate, one column per existing point
loc_ld_table <- function(cand, pts, type) {
  M <- matrix(0, nrow(cand), nrow(pts))
  for (i in seq_len(nrow(cand))) {
    M[i, ] <- pts$Load * loc_dist(cand$x[i], cand$y[i], pts$x, pts$y, type)
  }
  M
}

# ---------------------------------------------------------------------
# PART 1E - single new facility
# ---------------------------------------------------------------------

# Rectilinear minisum: weighted median of ONE coordinate.
# Sort by coordinate, add up the weights, first coordinate whose cumulative
# weight reaches W/2 is optimal (exactly W/2 -> a whole interval is optimal).
loc_median_rule <- function(coord, w, labels) {
  o <- order(coord, seq_along(coord))
  cs <- cumsum(w[o]); half <- sum(w) / 2
  k <- which(cs >= half - 1e-9)[1]
  tie <- abs(cs[k] - half) < 1e-9 && k < length(o)
  lo <- coord[o][k]
  hi <- if (tie) coord[o][k + 1] else lo
  list(tab = data.frame(Name = labels[o], Coord = coord[o], Weight = w[o], Cum = cs, stringsAsFactors = FALSE),
       half = half, k = k, lo = lo, hi = hi, interval = hi > lo + 1e-12)
}

loc_total_distance <- function(x, y, pts, type) {
  sum(pts$Weight * loc_dist(x, y, pts$x, pts$y, type))
}

# Euclidean minisum: Weiszfeld iterations started at the gravity solution
#   x_new = sum(a_i g_i) / sum(g_i),  g_i = w_i / d_i
loc_weiszfeld <- function(pts, tol = 1e-4, max_iter = 500) {
  g0 <- loc_gravity(pts$x, pts$y, pts$Weight)
  x <- g0[["x"]]; y <- g0[["y"]]
  hist <- data.frame(k = 0, x = x, y = y, f = loc_total_distance(x, y, pts, "euc"), change = NA_real_)
  for (k in seq_len(max_iter)) {
    d <- pmax(sqrt((x - pts$x)^2 + (y - pts$y)^2), 1e-9)   # guard: iterate on an existing point
    g <- pts$Weight / d
    xn <- sum(pts$x * g) / sum(g); yn <- sum(pts$y * g) / sum(g)
    ch <- max(abs(xn - x), abs(yn - y))
    x <- xn; y <- yn
    hist <- rbind(hist, data.frame(k = k, x = x, y = y, f = loc_total_distance(x, y, pts, "euc"), change = ch))
    if (ch < tol) break
  }
  list(hist = hist, x = x, y = y, converged = ch < tol)
}

# =====================================================================
# PART 2 - USER INTERFACE
# =====================================================================

LOC_EX_FACTORS <- paste(
  "Factor,Weight,The Neighborhood,Sesame Street,Ronald's Playhouse",
  "Material supply,0.1,5,9,8",
  "Quality of life,0.2,9,8,4",
  "Mild climate,0.3,10,6,8",
  "Labor skills,0.4,3,4,7", sep = "\n")

LOC_EX_COSTS <- paste("Site,Fixed cost per year,Variable cost per unit",
                      "Akron,30000,75", "Bowling Green,60000,45", "Chicago,110000,25", sep = "\n")

LOC_EX_CITIES <- paste("Point,x,y,Load",
                       "Cincinnati,11,6,15", "Dayton,6,10,20", "Cleveland,14,12,30",
                       "Toledo,9,12,25", "Lima,13,8,40", sep = "\n")

LOC_EX_CANDS <- paste("Site,x,y", "Site 1,10,8", "Site 2,12,10", "Site 3,9,9", sep = "\n")

LOC_EX_SCHOOLS <- paste("School,x,y,Weight",
                        "Business,5,13,31", "Education,8,18,28", "Engineering,0,0,19",
                        "Humanities,6,3,53", "Law,14,20,32", "Science,10,12,41", sep = "\n")

loc_input_help <- function() helpText(
  "One row per line. Separate values with commas, semicolons or tabs (you can paste from Excel).",
  "Use a dot for decimals. The first row is the header.")

facility_location_ui <- function(id) {
  ns <- NS(id)
  tagList(
    h3("Facility Location"),
    tabsetPanel(
      # ---------------- 1. weighted factor ----------------
      tabPanel("Weighted factor rating", br(),
        fluidRow(
          column(5,
            textAreaInput(ns("wf_tab"), "Factors, weights and the score of every candidate site",
                          value = LOC_EX_FACTORS, rows = 7, width = "100%"),
            helpText("Header: Factor, Weight, then one column per site. Weighted score of a site = sum of weight \u00d7 score."),
            loc_input_help()),
          column(7,
            uiOutput(ns("wf_summary")),
            uiOutput(ns("wf_table")),
            plotOutput(ns("wf_plot"), height = "280px"))
        )),
      # ---------------- 2. break-even ----------------
      tabPanel("Break-even", br(),
        fluidRow(
          column(5,
            textAreaInput(ns("be_tab"), "Fixed and variable cost of each site",
                          value = LOC_EX_COSTS, rows = 5, width = "100%"),
            numericInput(ns("be_vol"), "Expected volume (units per year)", value = 2000, min = 0),
            numericInput(ns("be_price"), "Selling price per unit (optional, only for the profit)", value = 120, min = 0),
            numericInput(ns("be_max"), "Plot up to volume (leave empty = automatic)", value = NA, min = 1),
            helpText("Total cost of a site = fixed cost + variable cost \u00d7 volume."),
            loc_input_help()),
          column(7,
            uiOutput(ns("be_summary")),
            plotOutput(ns("be_plot"), height = "340px"),
            h4("Total cost at the expected volume"), uiOutput(ns("be_at_vol")),
            h4("Cheapest site for each volume range"), uiOutput(ns("be_ranges")),
            h4("Crossover volumes (every pair of sites)"), uiOutput(ns("be_cross")))
        )),
      # ---------------- 3. load-distance & centre of gravity ----------------
      tabPanel("Load-distance & centre of gravity", br(),
        fluidRow(
          column(4,
            textAreaInput(ns("ld_pts"), "Existing points and their loads",
                          value = LOC_EX_CITIES, rows = 7, width = "100%"),
            radioButtons(ns("ld_type"), "Distance",
                         choices = c("Rectilinear" = "rect", "Euclidean" = "euc")),
            radioButtons(ns("ld_cand_src"), "Candidate sites",
                         choices = c("The existing points themselves" = "same", "My own list" = "own")),
            conditionalPanel(
              condition = sprintf("input['%s'] == 'own'", ns("ld_cand_src")),
              textAreaInput(ns("ld_cands"), "Candidate sites (Name, x, y)",
                            value = LOC_EX_CANDS, rows = 5, width = "100%")),
            loc_input_help()),
          column(8,
            uiOutput(ns("ld_summary")),
            uiOutput(ns("ld_table")),
            h4("Centre of gravity"), uiOutput(ns("ld_cg")),
            plotOutput(ns("ld_plot"), height = "340px"))
        )),
      # ---------------- 4. single new facility ----------------
      tabPanel("Single new facility", br(),
        fluidRow(
          column(4,
            textAreaInput(ns("sf_pts"), "Existing facilities and weights",
                          value = LOC_EX_SCHOOLS, rows = 8, width = "100%"),
            helpText("Weight = trips, loads, people ... between the new facility and the existing one."),
            loc_input_help()),
          column(8,
            uiOutput(ns("sf_summary")),
            h4("Solutions compared"), uiOutput(ns("sf_compare")),
            h4("Rectilinear minisum: weighted median rule"),
            fluidRow(column(6, uiOutput(ns("sf_x"))), column(6, uiOutput(ns("sf_y")))),
            h4("Euclidean minisum: Weiszfeld iterations (start = centre of gravity)"),
            uiOutput(ns("sf_iter")),
            plotOutput(ns("sf_plot"), height = "340px"))
        ))
    )
  )
}

# =====================================================================
# PART 3 - SERVER
# =====================================================================
facility_location_server <- function(id) {
  moduleServer(id, function(input, output, session) {

    GREEN <- "#c8e6c9"; ORANGE <- "#ffcc80"

    # ================= 1. WEIGHTED FACTOR RATING =================
    wf <- reactive({
      f <- loc_try(loc_parse_factors(input$wf_tab))
      c(f, loc_weighted_factor(f))
    })

    output$wf_summary <- renderUI({
      r <- wf(); best <- which.max(r$total)
      o <- order(-r$total)
      sw <- sum(r$w)
      note <- if (abs(sw - 1) > 1e-6 && abs(sw - 100) > 1e-6)
        sprintf(" (The weights add up to %s, not 1 or 100. The ranking is still valid.)", loc_fmt(sw)) else ""
      adv <- NULL
      if (length(o) >= 2) {
        sec <- o[2]; gap <- r$total[best] - r$total[sec]
        rel <- if (r$total[best] != 0) 100 * gap / abs(r$total[best]) else 0
        diffc <- r$WS[, best] - r$WS[, sec]
        lead_f <- r$factors[which.max(diffc)]; lag_f <- r$factors[which.min(diffc)]
        adv <- c(
          if (gap < 1e-9) sprintf("%s and %s are tied: use a tie-breaker that is not in the table (risk, future growth, ...).", r$sites[best], r$sites[sec])
          else sprintf("%s leads %s by %s points (%.1f%%).%s", r$sites[best], r$sites[sec], loc_fmt(gap), rel,
                       if (rel < 5) " This is a close call: a small change in one score or weight could change the ranking, so check the scores again."
                       else " The lead is clear."),
          if (gap >= 1e-9) sprintf("Its biggest advantage over %s is '%s'; its weakest point against %s is '%s'.",
                                   r$sites[sec], lead_f, r$sites[sec], lag_f),
          if (r$w[which.max(r$w)] > 0.5 * sum(r$w)) sprintf("Factor '%s' has more than half of the total weight, so it decides almost everything. Is that what you want?", r$factors[which.max(r$w)]))
      }
      tagList(
        tags$p(strong(sprintf("Best site: %s (weighted score %s). ", r$sites[best], loc_fmt(r$total[best]))),
               "Ranking: ", paste(sprintf("%d. %s (%s)", seq_along(o), r$sites[o], loc_fmt(r$total[o])), collapse = "; "),
               ".", note),
        if (!is.null(adv)) ux_box("good", "What this means", ux_bullets(adv)))
    })

    output$wf_table <- renderUI({
      r <- wf(); ns_ <- length(r$sites); nf <- length(r$factors)
      body <- matrix(loc_fmt(r$WS, fixed = TRUE), nf, ns_)
      df <- data.frame(Factor = c(r$factors, "Weighted score", "Rank"),
                       Weight = c(loc_fmt(r$w), loc_fmt(sum(r$w)), ""),
                       rbind(body, loc_fmt(r$total, fixed = TRUE), as.character(r$rank)),
                       check.names = FALSE, stringsAsFactors = FALSE)
      names(df)[3:(2 + ns_)] <- r$sites
      bg <- matrix(NA_character_, nf + 2, 2 + ns_)
      bg[, 2 + which.max(r$total)] <- GREEN
      tagList(helpText("Each cell = weight \u00d7 score of the factor."), loc_html_table(df, bg, bold_rows = c(nf + 1, nf + 2)))
    })

    output$wf_plot <- renderPlot({
      r <- wf()
      col <- ifelse(seq_along(r$total) == which.max(r$total), "#43a047", "#90a4ae")
      bp <- barplot(r$total, names.arg = r$sites, col = col, ylab = "Weighted score",
                    main = "Weighted factor rating", ylim = c(0, max(r$total) * 1.15))
      text(bp, r$total, loc_fmt(r$total, fixed = TRUE), pos = 3)
    })

    # ================= 2. BREAK-EVEN =================
    be <- reactive({
      d <- loc_try(loc_parse_table(input$be_tab, "Cost table", c("Fixed", "Variable")))
      validate(need(nrow(d) >= 2, "Enter at least two sites."),
               need(all(d$Fixed >= 0) && all(d$Variable >= 0), "Fixed and variable costs cannot be negative."),
               need(is.numeric(input$be_vol) && !is.na(input$be_vol) && input$be_vol >= 0,
                    "Enter the expected volume (a number, 0 or more)."))
      env <- loc_envelope(d$Fixed, d$Variable)
      list(d = d, env = env, cross = loc_crossovers(d$Name, d$Fixed, d$Variable), Q = input$be_vol)
    })

    output$be_summary <- renderUI({
      r <- be(); d <- r$d
      tc <- d$Fixed + d$Variable * r$Q
      b <- which.min(tc)
      prof <- if (is.numeric(input$be_price) && !is.na(input$be_price))
        sprintf(" Profit at price %s = %s.", loc_fmt(input$be_price), loc_fmt(input$be_price * r$Q - tc[b])) else ""
      o <- order(tc)
      cr <- r$cross[!is.na(r$cross$Q), , drop = FALSE]
      near <- if (nrow(cr) > 0) cr[which.min(abs(cr$Q - r$Q)), ] else NULL
      adv <- c(
        sprintf("%s is %s cheaper than the second best site (%s) at this volume.", d$Name[b],
                loc_fmt(tc[o[2]] - tc[b]), d$Name[o[2]]),
        if (!is.null(near) && r$Q > 0 && abs(near$Q - r$Q) / r$Q < 0.15)
          sprintf("The expected volume is close to the crossover of %s and %s (%s units). If sales are %s than planned, the best site may change: check your forecast.",
                  near$Site1, near$Site2, loc_fmt(near$Q), if (near$Q > r$Q) "higher" else "lower"),
        sprintf("The best site at this volume has fixed cost %s and variable cost %s per unit.",
                loc_fmt(d$Fixed[b]), loc_fmt(d$Variable[b])),
        if (any(tc < 0)) NULL)
      tagList(
        tags$p(strong(sprintf("At %s units per year the cheapest site is %s (total cost %s).",
                              loc_fmt(r$Q), d$Name[b], loc_fmt(tc[b]))), prof,
               " Low volume favours the site with the low fixed cost; high volume favours the site with the low variable cost."),
        ux_box("good", "What this means", ux_bullets(adv)))
    })

    output$be_at_vol <- renderUI({
      r <- be(); d <- r$d
      tc <- d$Fixed + d$Variable * r$Q
      df <- data.frame(Site = d$Name, `Fixed cost` = loc_fmt(d$Fixed), `Variable cost` = loc_fmt(d$Variable),
                       `Total cost` = loc_fmt(tc, fixed = TRUE), check.names = FALSE, stringsAsFactors = FALSE)
      bg <- matrix(NA_character_, nrow(df), 4); bg[which.min(tc), ] <- GREEN
      loc_html_table(df, bg)
    })

    output$be_ranges <- renderUI({
      r <- be(); e <- r$env
      txt <- vapply(seq_len(nrow(e)), function(i) {
        if (nrow(e) == 1) "all volumes"
        else if (i == 1) sprintf("up to %s", loc_fmt(e$to[i]))
        else if (is.infinite(e$to[i])) sprintf("more than %s", loc_fmt(e$from[i]))
        else sprintf("%s to %s", loc_fmt(e$from[i]), loc_fmt(e$to[i]))
      }, "")
      loc_html_table(data.frame(`Volume per year` = txt, `Cheapest site` = r$d$Name[e$site],
                                check.names = FALSE, stringsAsFactors = FALSE))
    })

    output$be_cross <- renderUI({
      cr <- be()$cross
      loc_html_table(data.frame(`Site 1` = cr$Site1, `Site 2` = cr$Site2,
                                `Crossover volume` = ifelse(is.na(cr$Q), "\u2013", loc_fmt(cr$Q)),
                                Meaning = cr$Note, check.names = FALSE, stringsAsFactors = FALSE),
                     left_cols = c(1, 2, 4))
    })

    output$be_plot <- renderPlot({
      r <- be(); d <- r$d; e <- r$env
      bk <- e$to[is.finite(e$to)]
      qmax <- if (is.numeric(input$be_max) && !is.na(input$be_max) && input$be_max > 0) input$be_max
              else max(c(bk * 1.4, r$Q * 1.3, 10))
      q <- seq(0, qmax, length.out = 200)
      tcs <- sapply(seq_len(nrow(d)), function(i) d$Fixed[i] + d$Variable[i] * q)
      cols <- c("#1f77b4", "#ff7f0e", "#2ca02c", "#d62728", "#9467bd", "#8c564b", "#e377c2", "#7f7f7f")
      cols <- rep(cols, length.out = nrow(d))
      matplot(q, tcs, type = "l", lty = 1, lwd = 2, col = cols, xlab = "Volume per year (units)",
              ylab = "Total annual cost", main = "Total cost lines of the sites")
      grid()
      abline(v = bk[bk < qmax], lty = 2, col = "grey40")
      if (length(bk[bk < qmax])) text(bk[bk < qmax], par("usr")[3], loc_fmt(bk[bk < qmax]), pos = 3, cex = 0.85, col = "grey30")
      tcq <- d$Fixed + d$Variable * r$Q
      if (r$Q <= qmax) { points(r$Q, min(tcq), pch = 21, bg = "yellow", cex = 2); abline(v = r$Q, lty = 3) }
      legend("topleft", legend = d$Name, col = cols, lwd = 2, bty = "n")
    })

    # ================= 3. LOAD-DISTANCE & CENTRE OF GRAVITY =================
    ld_pts <- reactive({
      p <- loc_try(loc_parse_table(input$ld_pts, "Existing points", c("x", "y", "Load")))
      validate(need(all(p$Load >= 0), "Loads cannot be negative."), need(sum(p$Load) > 0, "The total load must be positive."))
      p
    })
    ld_cands <- reactive({
      if (input$ld_cand_src == "same") {
        p <- ld_pts(); data.frame(Name = p$Name, x = p$x, y = p$y, stringsAsFactors = FALSE)
      } else loc_try(loc_parse_table(input$ld_cands, "Candidate sites", c("x", "y")))
    })
    ld <- reactive({
      p <- ld_pts(); cd <- ld_cands()
      M <- loc_ld_table(cd, p, input$ld_type)
      g <- loc_gravity(p$x, p$y, p$Load)
      gm <- loc_ld_table(data.frame(Name = "CG", x = g[["x"]], y = g[["y"]]), p, input$ld_type)
      list(p = p, cd = cd, M = M, score = rowSums(M), g = g, g_score = sum(gm))
    })

    output$ld_summary <- renderUI({
      r <- ld(); b <- which.min(r$score)
      dn <- if (input$ld_type == "rect") "rectilinear" else "Euclidean"
      o <- order(r$score)
      adv <- c(
        if (length(o) >= 2) sprintf("%s beats the second best candidate (%s, score %s) by %s (%.1f%%).", r$cd$Name[b], r$cd$Name[o[2]],
                                    loc_fmt(r$score[o[2]]), loc_fmt(r$score[o[2]] - r$score[b]),
                                    100 * (r$score[o[2]] - r$score[b]) / max(r$score[o[2]], 1e-9)),
        if (r$g_score < r$score[b] - 1e-9)
          sprintf("The centre of gravity (%s, %s) has an even lower score (%s). A site near it would be better than every candidate: look for land near it.",
                  loc_fmt(r$g[["x"]], 2), loc_fmt(r$g[["y"]], 2), loc_fmt(r$g_score))
        else "No point at the centre of gravity beats the best candidate.",
        sprintf("The heaviest load is %s (%s): the best candidate should be close to it.", r$p$Name[which.max(r$p$Load)], loc_fmt(max(r$p$Load))))
      tagList(
        tags$p(strong(sprintf("Best candidate: %s with load-distance score %s ", r$cd$Name[b], loc_fmt(r$score[b]))),
               sprintf("(%s distance). Each cell below = load \u00d7 distance; the score is the row total, the smallest score wins.", dn)),
        ux_box("good", "What this means", ux_bullets(adv)))
    })

    output$ld_table <- renderUI({
      r <- ld(); nc <- nrow(r$cd); np <- nrow(r$p)
      df <- data.frame(Candidate = r$cd$Name, matrix(loc_fmt(r$M), nc, np),
                       `ld score` = loc_fmt(r$score), Rank = as.character(rank(r$score, ties.method = "min")),
                       check.names = FALSE, stringsAsFactors = FALSE)
      names(df)[2:(1 + np)] <- sprintf("%s (%s)", r$p$Name, loc_fmt(r$p$Load))
      bg <- matrix(NA_character_, nc, ncol(df)); bg[which.min(r$score), ] <- GREEN
      loc_html_table(df, bg)
    })

    output$ld_cg <- renderUI({
      r <- ld()
      df <- data.frame(`x` = loc_fmt(r$g[["x"]], 3), `y` = loc_fmt(r$g[["y"]], 3),
                       `Load-distance score at the centre of gravity` = loc_fmt(r$g_score),
                       check.names = FALSE, stringsAsFactors = FALSE)
      tagList(loc_html_table(df, left_cols = 1:3),
              helpText("x = sum(load \u00d7 x) / total load, y = sum(load \u00d7 y) / total load.",
                       "It is a good starting point, but generally not the optimal location for rectilinear or Euclidean distance."))
    })

    output$ld_plot <- renderPlot({
      r <- ld(); b <- which.min(r$score)
      allx <- c(r$p$x, r$cd$x, r$g[["x"]]); ally <- c(r$p$y, r$cd$y, r$g[["y"]])
      pad <- function(v) { s <- diff(range(v)); if (s == 0) s <- 1; range(v) + c(-0.1, 0.1) * s }
      plot(r$p$x, r$p$y, pch = 21, bg = "#90caf9", cex = 1.5 + 3 * r$p$Load / max(r$p$Load),
           xlim = pad(allx), ylim = pad(ally), xlab = "x", ylab = "y", main = "Existing points, candidates and centre of gravity")
      grid()
      text(r$p$x, r$p$y, r$p$Name, pos = 3, cex = 0.8)
      points(r$cd$x, r$cd$y, pch = 22, bg = "#ffe082", cex = 1.8)
      points(r$cd$x[b], r$cd$y[b], pch = 22, bg = "#43a047", cex = 2.4)
      points(r$g[["x"]], r$g[["y"]], pch = 8, col = "#d62728", cex = 2, lwd = 2)
      legend("topleft", bty = "n", pch = c(21, 22, 22, 8), pt.bg = c("#90caf9", "#ffe082", "#43a047", NA),
             col = c("black", "black", "black", "#d62728"),
             legend = c("Existing point (size = load)", "Candidate site", "Best candidate", "Centre of gravity"))
    })

    # ================= 4. SINGLE NEW FACILITY =================
    sf_pts <- reactive({
      p <- loc_try(loc_parse_table(input$sf_pts, "Existing facilities", c("x", "y", "Weight")))
      validate(need(all(p$Weight >= 0) && sum(p$Weight) > 0, "Weights cannot be negative and must not all be zero."))
      names(p)[1] <- "Name"
      p
    })
    sf <- reactive({
      p <- sf_pts()
      mx <- loc_median_rule(p$x, p$Weight, p$Name)
      my <- loc_median_rule(p$y, p$Weight, p$Name)
      wz <- loc_weiszfeld(p)
      g <- loc_gravity(p$x, p$y, p$Weight)
      list(p = p, mx = mx, my = my, wz = wz, g = g)
    })

    output$sf_summary <- renderUI({
      r <- sf()
      fr <- loc_total_distance(r$mx$lo, r$my$lo, r$p, "rect")
      iv <- function(m) if (m$interval) sprintf("any value from %s to %s", loc_fmt(m$lo), loc_fmt(m$hi)) else loc_fmt(m$lo)
      fe <- loc_total_distance(r$wz$x, r$wz$y, r$p, "euc")
      fg_rect <- loc_total_distance(r$g[["x"]], r$g[["y"]], r$p, "rect")
      fg_euc  <- loc_total_distance(r$g[["x"]], r$g[["y"]], r$p, "euc")
      heavy <- r$p$Name[which.max(r$p$Weight)]
      adv <- c(
        sprintf("Use the rectilinear answer if people or vehicles move along streets or aisles (a grid); use the Euclidean answer for straight-line travel (pipes, cables, flights)."),
        if (fg_rect > fr + 1e-9) sprintf("The centre of gravity would cost %s (rectilinear), which is %.1f%% more than the rectilinear minisum: the centre of gravity is not the best site here.",
                                         loc_fmt(fg_rect, 1), 100 * (fg_rect - fr) / fr),
        if (fg_euc > fe + 1e-9) sprintf("For straight-line distance the centre of gravity is %.1f%% worse than the Euclidean minisum.", 100 * (fg_euc - fe) / fe),
        sprintf("The heaviest weight is %s; the best location is pulled towards it.", heavy),
        if (r$mx$interval || r$my$interval) "A whole range of locations is optimal in at least one direction: pick the one that is easiest to build or cheapest to buy.")
      tagList(
        tags$p(strong(sprintf("Rectilinear minisum: x* = %s, y* = %s (total weighted distance %s). ", iv(r$mx), iv(r$my), loc_fmt(fr))),
               sprintf("Euclidean minisum: (%s, %s) after %d iterations (total weighted distance %s).",
                       loc_fmt(r$wz$x, 3), loc_fmt(r$wz$y, 3), nrow(r$wz$hist) - 1,
                       loc_fmt(fe, 1))),
        ux_box("good", "What this means", ux_bullets(adv)))
    })

    output$sf_compare <- renderUI({
      r <- sf(); p <- r$p
      sol <- data.frame(
        Solution = c("Centre of gravity (gravity problem)", "Rectilinear minisum (median rule)", "Euclidean minisum (Weiszfeld)"),
        x = c(r$g[["x"]], r$mx$lo, r$wz$x), y = c(r$g[["y"]], r$my$lo, r$wz$y))
      sol$rect <- mapply(function(a, b) loc_total_distance(a, b, p, "rect"), sol$x, sol$y)
      sol$euc  <- mapply(function(a, b) loc_total_distance(a, b, p, "euc"), sol$x, sol$y)
      df <- data.frame(Solution = sol$Solution, x = loc_fmt(sol$x, 3), y = loc_fmt(sol$y, 3),
                       `Weighted rectilinear distance` = loc_fmt(sol$rect, 1),
                       `Weighted Euclidean distance` = loc_fmt(sol$euc, 1), check.names = FALSE, stringsAsFactors = FALSE)
      bg <- matrix(NA_character_, 3, 5); bg[which.min(sol$rect), 4] <- GREEN; bg[which.min(sol$euc), 5] <- GREEN
      loc_html_table(df, bg)
    })

    med_table <- function(m, label) {
      t <- m$tab
      df <- data.frame(Name = t$Name, label = loc_fmt(t$Coord), w = loc_fmt(t$Weight), `Cum. w` = loc_fmt(t$Cum),
                       check.names = FALSE, stringsAsFactors = FALSE)
      names(df)[2:3] <- c(label, "w")
      bg <- matrix(NA_character_, nrow(df), 4); bg[m$k, ] <- GREEN
      msg <- if (m$interval)
        sprintf("W/2 = %s. The cumulative weight is exactly W/2 at %s, so every %s between %s and %s is optimal.",
                loc_fmt(m$half), loc_fmt(m$lo), tolower(label), loc_fmt(m$lo), loc_fmt(m$hi))
      else sprintf("W/2 = %s. The cumulative weight first reaches W/2 at %s = %s.", loc_fmt(m$half), label, loc_fmt(m$lo))
      tagList(h5(paste("Sorted by", label)), loc_html_table(df, bg), helpText(msg))
    }
    output$sf_x <- renderUI(med_table(sf()$mx, "x"))
    output$sf_y <- renderUI(med_table(sf()$my, "y"))

    output$sf_iter <- renderUI({
      h <- sf()$wz$hist
      df <- data.frame(k = as.character(h$k), x = loc_fmt(h$x, 4), y = loc_fmt(h$y, 4),
                       `Weighted Euclidean distance` = loc_fmt(h$f, 2),
                       `Change in x or y` = ifelse(is.na(h$change), "", formatC(h$change, format = "f", digits = 5)),
                       check.names = FALSE, stringsAsFactors = FALSE)
      tagList(
        div(style = "max-height:300px; overflow-y:auto;", loc_html_table(df)),
        helpText("Iteration 0 is the centre of gravity. Each step: x = sum(a\u1d62 g\u1d62) / sum(g\u1d62), y = sum(b\u1d62 g\u1d62) / sum(g\u1d62) with g\u1d62 = weight\u1d62 / distance\u1d62.",
                 "The iterations stop when x and y change by less than 0.0001."))
    })

    output$sf_plot <- renderPlot({
      r <- sf(); p <- r$p
      allx <- c(p$x, r$mx$lo, r$wz$x, r$g[["x"]]); ally <- c(p$y, r$my$lo, r$wz$y, r$g[["y"]])
      pad <- function(v) { s <- diff(range(v)); if (s == 0) s <- 1; range(v) + c(-0.1, 0.1) * s }
      plot(p$x, p$y, pch = 21, bg = "#90caf9", cex = 1.5 + 3 * p$Weight / max(p$Weight),
           xlim = pad(allx), ylim = pad(ally), xlab = "x", ylab = "y", main = "Existing facilities and the three solutions")
      grid(); text(p$x, p$y, p$Name, pos = 3, cex = 0.8)
      h <- r$wz$hist; lines(h$x, h$y, col = "#d62728", lty = 3)
      points(r$g[["x"]], r$g[["y"]], pch = 23, bg = "#ffe082", cex = 2)
      points(r$mx$lo, r$my$lo, pch = 22, bg = "#43a047", cex = 2)
      points(r$wz$x, r$wz$y, pch = 24, bg = "#d62728", cex = 2)
      legend("topleft", bty = "n", pch = c(21, 23, 22, 24), pt.bg = c("#90caf9", "#ffe082", "#43a047", "#d62728"),
             legend = c("Existing facility (size = weight)", "Centre of gravity", "Rectilinear minisum", "Euclidean minisum"))
    })
  })
}
