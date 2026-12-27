# =====================================================================
#  FACILITY LAYOUT MODULE  (Assignment 4 - part 1)
#  File: R/facility_layout.R
#
#  Part 1 - calculation functions (plain R, no Shiny)
#  Part 2 - UI function     : facility_layout_ui(id)
#  Part 3 - server function : facility_layout_server(id)
#
#  Sub-modules (one tab each):
#   1. From-to chart              -> lay_cost_chart()
#   2. Assignment model (Hungarian)-> lay_hungarian(), lay_solve_assignment()
#   3. Pairwise exchange (CRAFT)  -> lay_craft()
#
#  All helper names start with "lay_" so they cannot clash with the
#  other modules of the group project.
# =====================================================================

LAY_BIG <- 1e8   # the "M" (very large cost) of the assignment model

# ---------------------------------------------------------------------
# PART 1A - reading the text boxes
#   Users type (or paste from Excel) one row per line; values are
#   separated by commas, semicolons or tabs. Use a dot for decimals.
# ---------------------------------------------------------------------

lay_split_lines <- function(txt) {
  lines <- trimws(unlist(strsplit(as.character(txt), "\r?\n")))
  lines <- lines[nzchar(lines)]
  lapply(lines, function(l) trimws(strsplit(paste0(l, ","), "[,;\t]")[[1]]))
}

# empty cell or a dash means 0
lay_to_number <- function(s) {
  if (s %in% c("", "-", "\u2014", "\u2013")) return(0)
  suppressWarnings(as.numeric(s))
}

# Matrix: first row = column names, first column = row names
lay_parse_matrix <- function(txt, what = "Matrix", allow_M = FALSE) {
  rows <- lay_split_lines(txt)
  if (length(rows) < 2) stop(sprintf("%s: type a header row and at least one data row.", what))
  k <- length(rows[[1]])
  if (k < 2) stop(sprintf("%s: the header row needs the corner cell and at least one column name.", what))
  len <- vapply(rows, length, 1L)
  if (any(len != k)) {
    bad <- which(len != k)[1]
    stop(sprintf(paste0("%s: line %d has %d values but the header has %d. ",
                        "The first cell of the header is the corner (it can be empty or a label like 'From/To')."),
                 what, bad, len[bad], k))
  }
  cn <- rows[[1]][-1]
  rn <- vapply(rows[-1], function(r) r[1], "")
  cn[!nzchar(cn)] <- paste0("C", which(!nzchar(cn)))
  rn[!nzchar(rn)] <- paste0("R", which(!nzchar(rn)))
  m <- matrix(0, length(rn), length(cn))
  forbid <- matrix(FALSE, length(rn), length(cn))
  for (i in seq_along(rn)) for (j in seq_along(cn)) {
    cell <- rows[[i + 1]][j + 1]
    if (allow_M && toupper(cell) %in% c("M", "X")) {
      forbid[i, j] <- TRUE; m[i, j] <- LAY_BIG; next
    }
    v <- lay_to_number(cell)
    if (is.na(v)) stop(sprintf("%s: '%s' (row '%s', column '%s') is not a number.", what, cell, rn[i], cn[j]))
    if (v < 0) stop(sprintf("%s: negative value in row '%s', column '%s'.", what, rn[i], cn[j]))
    m[i, j] <- v
  }
  list(m = m, rn = rn, cn = cn, forbid = forbid)
}

# Table with a name column followed by numeric columns, e.g. Department,x,y
lay_parse_points <- function(txt, what, cols) {
  rows <- lay_split_lines(txt)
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
    v <- vapply(rows[-1], function(r) { s <- r[j + 1]; if (!nzchar(s)) NA_real_ else lay_to_number(s) }, 0)
    if (anyNA(v)) stop(sprintf("%s: missing or non-numeric value in column '%s' (row %d).", what, cols[j], which(is.na(v))[1]))
    df[[cols[j]]] <- v
  }
  if (anyDuplicated(df$Name)) stop(sprintf("%s: the names must be different (duplicate: '%s').", what, df$Name[anyDuplicated(df$Name)]))
  df
}

lay_fmt <- function(x, d = 2, fixed = FALSE) {
  vapply(x, function(v) {
    if (is.na(v)) return("")
    if (v >= LAY_BIG / 2) return("M")
    if (!fixed && abs(v - round(v)) < 1e-9) formatC(round(v), format = "f", digits = 0, big.mark = ",")
    else formatC(v, format = "f", digits = d, big.mark = ",")
  }, character(1))
}

# Small HTML table (lets us colour single cells).  df = data.frame of strings,
# cell_bg = character matrix of CSS colours (NA = none), same size as df.
lay_html_table <- function(df, cell_bg = NULL, bold_rows = integer(0)) {
  df <- as.data.frame(lapply(df, as.character), stringsAsFactors = FALSE, check.names = FALSE)
  head <- tags$tr(lapply(seq_along(df), function(j) tags$th(names(df)[j])))
  body <- lapply(seq_len(nrow(df)), function(i) {
    tags$tr(lapply(seq_along(df), function(j) {
      st <- if (j >= 2) "text-align:right;" else ""
      if (!is.null(cell_bg) && !is.na(cell_bg[i, j])) st <- paste0(st, "background:", cell_bg[i, j], ";")
      if (i %in% bold_rows) st <- paste0(st, "font-weight:bold;")
      tags$td(style = st, df[i, j])
    }))
  })
  div(style = "overflow-x:auto;",
      tags$table(class = "table table-bordered table-condensed", style = "width:auto;",
                 tags$thead(head), tags$tbody(body)))
}

lay_try <- function(expr) {
  tryCatch(expr, error = function(e) shiny::validate(shiny::need(FALSE, conditionMessage(e))))
}

# ---------------------------------------------------------------------
# PART 1B - from-to chart
#   cost matrix = trips x distance x cost per unit distance
# ---------------------------------------------------------------------
lay_cost_chart <- function(trips, dist, unit) {
  cost <- trips * dist * unit
  list(cost = cost, row = rowSums(cost), col = colSums(cost), total = sum(cost))
}

# ---------------------------------------------------------------------
# PART 1C - Hungarian method (the steps of the lecture)
#   1. subtract the smallest number of each row
#   2. subtract the smallest number of each column
#   3. if a zero assignment exists (one zero in every row and column) -> optimal
#   4. otherwise cover all zeros with the minimum number of lines
#   5. subtract the smallest uncovered number from the uncovered cells,
#      add it where two lines cross; go back to 3
# ---------------------------------------------------------------------

# maximum set of zeros, one per row and column (augmenting paths)
# Z = logical matrix (TRUE = zero). Returns, for each row, its column (NA = none)
lay_max_match <- function(Z) {
  n <- nrow(Z); m <- ncol(Z)
  col_owner <- rep(0L, m)
  seen <- rep(FALSE, m)
  aug <- function(i) {
    for (j in which(Z[i, ])) {
      if (!seen[j]) {
        seen[j] <<- TRUE
        if (col_owner[j] == 0L || aug(col_owner[j])) { col_owner[j] <<- i; return(TRUE) }
      }
    }
    FALSE
  }
  for (i in seq_len(n)) { seen <- rep(FALSE, m); aug(i) }
  match <- rep(NA_integer_, n)
  for (j in seq_len(m)) if (col_owner[j] > 0L) match[col_owner[j]] <- j
  match
}

# minimum number of lines that cover all zeros (Koenig's theorem)
lay_min_cover <- function(Z, match) {
  n <- nrow(Z)
  row_vis <- rep(FALSE, n); col_vis <- rep(FALSE, ncol(Z))
  col_owner <- rep(NA_integer_, ncol(Z))
  col_owner[match[!is.na(match)]] <- which(!is.na(match))
  queue <- which(is.na(match))
  row_vis[queue] <- TRUE
  while (length(queue)) {
    i <- queue[1]; queue <- queue[-1]
    for (j in which(Z[i, ] & !col_vis)) {
      col_vis[j] <- TRUE
      r <- col_owner[j]
      if (!is.na(r) && !row_vis[r]) { row_vis[r] <- TRUE; queue <- c(queue, r) }
    }
  }
  list(rows = !row_vis, cols = col_vis)   # TRUE = this row / column gets a line
}

lay_hungarian <- function(C) {
  n <- nrow(C)
  steps <- list(list(title = "Starting cost matrix (M = not allowed)", A = C))
  A <- C - apply(C, 1, min)
  steps[[2]] <- list(title = "Step 1: subtract the smallest number of each row", A = A)
  A <- sweep(A, 2, apply(A, 2, min))
  steps[[3]] <- list(title = "Step 2: subtract the smallest number of each column", A = A)
  iter <- 0
  repeat {
    Z <- A < 1e-7
    match <- lay_max_match(Z)
    if (all(!is.na(match))) {
      steps[[length(steps) + 1]] <- list(
        title = sprintf("Step 3: %d of %d rows can get a zero -> an optimal assignment exists (dark green)", n, n),
        A = A, assign = match)
      break
    }
    cov <- lay_min_cover(Z, match)
    k <- sum(cov$rows) + sum(cov$cols)
    steps[[length(steps) + 1]] <- list(
      title = sprintf("Step 4: the zeros need %d lines, which is less than %d -> not optimal yet (orange = covered by a line)", k, n),
      A = A, cov = cov)
    unc  <- outer(!cov$rows, !cov$cols, "&")
    both <- outer(cov$rows, cov$cols, "&")
    m <- min(A[unc])
    if (m >= LAY_BIG / 2) stop("No feasible assignment: the 'M' (not allowed) cells block every possible solution.")
    A[unc]  <- A[unc] - m
    A[both] <- A[both] + m
    steps[[length(steps) + 1]] <- list(
      title = sprintf("Step 5: smallest uncovered number = %s. Subtract it from the uncovered cells, add it where two lines cross",
                      lay_fmt(m)), A = A)
    iter <- iter + 1
    if (iter > 500) stop("The Hungarian method did not finish (check the cost matrix).")
  }
  list(match = match, steps = steps)
}

# Full assignment problem: machines (rows) to locations (columns).
# More locations than machines -> dummy machines with zero cost.
lay_solve_assignment <- function(pm) {
  m <- nrow(pm$m); L <- ncol(pm$m)
  if (m > L) stop(sprintf("There are more machines (%d) than locations (%d). Add locations or remove machines.", m, L))
  C <- pm$m
  rn <- pm$rn
  if (L > m) {
    C <- rbind(C, matrix(0, L - m, L))
    rn <- c(rn, paste("Dummy", seq_len(L - m)))
  }
  hg <- lay_hungarian(C)
  chosen <- C[cbind(seq_len(L), hg$match)]
  if (any(chosen >= LAY_BIG / 2)) stop("No feasible assignment: every solution would use a cell marked M.")
  res <- data.frame(Machine = rn, Location = pm$cn[hg$match], Cost = chosen, stringsAsFactors = FALSE)
  res$Dummy <- seq_len(L) > m
  list(table = res, total = sum(chosen[seq_len(m)]), steps = hg$steps, C = C, rn = rn, cn = pm$cn)
}

# ---------------------------------------------------------------------
# PART 1D - pairwise exchange (CRAFT idea)
#   cost = sum of flow x rectilinear distance between the centroids.
#   Every pair of departments is tried (their centroids are swapped);
#   the best exchange is applied; repeat until nothing improves.
# ---------------------------------------------------------------------
lay_total_cost <- function(P, F) {
  d <- abs(outer(P$x, P$x, "-")) + abs(outer(P$y, P$y, "-"))
  sum(F * d)
}

lay_craft <- function(pos, F, max_iter = 100) {
  n <- nrow(pos)
  diag(F) <- 0
  pairs <- t(utils::combn(n, 2))
  cur <- pos
  cur_cost <- lay_total_cost(cur, F)
  start_cost <- cur_cost
  iters <- list()
  for (it in seq_len(max_iter)) {
    cand <- data.frame(
      A = pos$Name[pairs[, 1]], B = pos$Name[pairs[, 2]],
      Exchange = paste(pos$Name[pairs[, 1]], "\u2194", pos$Name[pairs[, 2]]),
      Cost = NA_real_, stringsAsFactors = FALSE)
    for (r in seq_len(nrow(pairs))) {
      P <- cur
      i <- pairs[r, 1]; j <- pairs[r, 2]
      P[c(i, j), c("x", "y")] <- cur[c(j, i), c("x", "y")]
      cand$Cost[r] <- lay_total_cost(P, F)
    }
    cand$Change <- cand$Cost - cur_cost
    best <- which.min(cand$Cost)
    improved <- cand$Cost[best] < cur_cost - 1e-9
    iters[[it]] <- list(cost_before = cur_cost, cand = cand, best = best, improved = improved)
    if (!improved) break
    i <- pairs[best, 1]; j <- pairs[best, 2]
    cur[c(i, j), c("x", "y")] <- cur[c(j, i), c("x", "y")]
    cur_cost <- cand$Cost[best]
  }
  list(start = pos, final = cur, start_cost = start_cost, final_cost = cur_cost, iters = iters)
}

# =====================================================================
# PART 2 - USER INTERFACE
# =====================================================================

LAY_EX_TRIPS <- paste(
  "From/To,Saws,Milling,Punch press,Drills,Lathes,Sanders",
  "Saws,0,43,26,14,40,0",
  "Milling,0,0,75,60,0,23",
  "Punch press,0,0,0,0,45,16",
  "Drills,0,22,0,0,28,0",
  "Lathes,0,45,0,30,0,60",
  "Sanders,0,12,0,0,0,0", sep = "\n")

LAY_EX_DIST <- paste(
  "From/To,Saws,Milling,Punch press,Drills,Lathes,Sanders",
  "Saws,0,18,40,30,65,24",
  "Milling,18,0,38,75,16,30",
  "Punch press,40,38,0,22,38,12",
  "Drills,30,75,22,0,50,46",
  "Lathes,65,16,38,50,0,60",
  "Sanders,24,30,12,46,60,0", sep = "\n")

LAY_EX_ASSIGN <- paste(
  "Machine,A,B,C,D",
  "Punch press,94,13,62,71",
  "Grinder,62,19,84,96",
  "Lathe,75,88,18,80",
  "Welder,11,M,81,21", sep = "\n")

LAY_EX_CENTROIDS <- paste("Department,x,y", "A,30,35", "B,80,35", "C,20,10", "D,70,10", sep = "\n")

LAY_EX_FLOW <- paste(
  "From/To,A,B,C,D",
  "A,0,2,7,4",
  "B,3,0,5,5",
  "C,6,7,0,3",
  "D,8,2,3,0", sep = "\n")

lay_input_help <- function() helpText(
  "One row per line. Separate values with commas, semicolons or tabs (you can paste straight from Excel).",
  "Use a dot for decimals. The first row and the first column hold the names.",
  "An empty cell or a dash means 0.")

facility_layout_ui <- function(id) {
  ns <- NS(id)
  tagList(
    h3("Facility Layout"),
    tabsetPanel(
      # ---------------- 1. from-to chart ----------------
      tabPanel("From-to chart", br(),
        fluidRow(
          column(5,
            textAreaInput(ns("ft_trips"), "Number of trips (rows = from, columns = to)",
                          value = LAY_EX_TRIPS, rows = 8, width = "100%"),
            textAreaInput(ns("ft_dist"), "Distances between the departments",
                          value = LAY_EX_DIST, rows = 8, width = "100%"),
            numericInput(ns("ft_unit"), "Cost per unit distance", value = 0.20, min = 0, step = 0.05),
            numericInput(ns("ft_top"), "Highlight the largest ... cells", value = 3, min = 0, max = 20, step = 1),
            lay_input_help()),
          column(7,
            uiOutput(ns("ft_summary")),
            h4("Cost matrix (trips \u00d7 distance \u00d7 cost per unit distance)"),
            uiOutput(ns("ft_table")),
            helpText("Orange = the largest cells. Moving those pairs of departments closer together saves the most money."))
        )),
      # ---------------- 2. assignment model ----------------
      tabPanel("Assignment model (Hungarian)", br(),
        fluidRow(
          column(5,
            textAreaInput(ns("as_cost"), "Cost of each machine at each location (rows = machines, columns = locations)",
                          value = LAY_EX_ASSIGN, rows = 8, width = "100%"),
            helpText("Type M (or X) for a machine\u2013location pair that is not allowed.",
                     "If there are more locations than machines, dummy machines with zero cost are added."),
            lay_input_help()),
          column(7,
            uiOutput(ns("as_summary")),
            h4("Optimal assignment"),
            uiOutput(ns("as_table")),
            h4("Hungarian method, step by step"),
            uiOutput(ns("as_steps")))
        )),
      # ---------------- 3. CRAFT ----------------
      tabPanel("Pairwise exchange (CRAFT)", br(),
        fluidRow(
          column(4,
            textAreaInput(ns("cr_pos"), "Centroid (x, y) of each department",
                          value = LAY_EX_CENTROIDS, rows = 6, width = "100%"),
            textAreaInput(ns("cr_flow"), "Flow matrix (trips from row to column)",
                          value = LAY_EX_FLOW, rows = 6, width = "100%"),
            lay_input_help(),
            helpText("Cost = sum of flow \u00d7 rectilinear distance between the centroids.",
                     "Every pair of departments is tried by swapping their two centroids.")),
          column(8,
            uiOutput(ns("cr_summary")),
            plotOutput(ns("cr_plot"), height = "330px"),
            h4("Layout before and after"),
            uiOutput(ns("cr_final")),
            h4("All candidate exchanges, iteration by iteration"),
            uiOutput(ns("cr_iters")))
        ))
    )
  )
}

# =====================================================================
# PART 3 - SERVER
# =====================================================================
facility_layout_server <- function(id) {
  moduleServer(id, function(input, output, session) {

    # ================= 1. FROM-TO CHART =================
    ft <- reactive({
      tr <- lay_try(lay_parse_matrix(input$ft_trips, "Trips matrix"))
      ds <- lay_try(lay_parse_matrix(input$ft_dist, "Distance matrix"))
      validate(need(nrow(tr$m) == ncol(tr$m), "The trips matrix must be square (same departments in rows and columns)."),
               need(all(dim(tr$m) == dim(ds$m)),
                    sprintf("The trips matrix is %d x %d but the distance matrix is %d x %d.",
                            nrow(tr$m), ncol(tr$m), nrow(ds$m), ncol(ds$m))),
               need(is.numeric(input$ft_unit) && !is.na(input$ft_unit) && input$ft_unit >= 0,
                    "Cost per unit distance must be a number that is not negative."))
      res <- lay_cost_chart(tr$m, ds$m, input$ft_unit)
      c(res, list(names = tr$rn, trips = tr$m, dist = ds$m))
    })

    output$ft_table <- renderUI({
      r <- ft(); n <- length(r$names)
      top <- input$ft_top
      validate(need(is.numeric(top) && !is.na(top) && top >= 0, "Enter how many cells to highlight (0 or more)."))
      cells <- r$cost; diag(cells) <- 0
      bg <- matrix(NA_character_, n + 1, n + 2)
      if (top > 0 && any(cells > 0)) {
        ord <- order(cells, decreasing = TRUE)
        ord <- ord[cells[ord] > 0][seq_len(min(top, sum(cells > 0)))]
        idx <- arrayInd(ord, dim(cells))
        for (k in seq_len(nrow(idx))) bg[idx[k, 1], idx[k, 2] + 1] <- "#ffcc80"
      }
      body <- rbind(matrix(lay_fmt(r$cost, fixed = TRUE), n, n), lay_fmt(r$col, fixed = TRUE))
      df <- data.frame(`From \\ To` = c(r$names, "Total"), body,
                       Total = c(lay_fmt(r$row, fixed = TRUE), lay_fmt(r$total, fixed = TRUE)),
                       check.names = FALSE, stringsAsFactors = FALSE)
      names(df)[2:(n + 1)] <- r$names
      lay_html_table(df, bg, bold_rows = n + 1)
    })

    output$ft_summary <- renderUI({
      r <- ft(); n <- length(r$names)
      cells <- r$cost; diag(cells) <- 0
      if (r$total <= 0) return(tags$p("All costs are zero."))
      k <- arrayInd(which.max(cells), dim(cells))
      # advice: pairs (both directions together) and the busiest departments
      pair <- cells + t(cells)
      pair[lower.tri(pair, diag = TRUE)] <- 0
      po <- order(pair, decreasing = TRUE)[seq_len(min(3, sum(pair > 0)))]
      pidx <- arrayInd(po, dim(pair))
      pair_txt <- sprintf("%s and %s: %s (%.1f%% of the total cost, both directions)",
                          r$names[pidx[, 1]], r$names[pidx[, 2]], lay_fmt(pair[po], fixed = TRUE),
                          100 * pair[po] / r$total)
      busy <- r$row + r$col
      b <- which.max(busy)
      share3 <- 100 * sum(pair[po]) / r$total
      tagList(
        tags$p(strong(sprintf("Total cost: %s per period. ", lay_fmt(r$total, fixed = TRUE))),
               sprintf("The largest cell is %s \u2192 %s (%s, %.1f%% of the total: %s trips \u00d7 %s distance). Put these two departments closer together first.",
                       r$names[k[1]], r$names[k[2]], lay_fmt(cells[k], fixed = TRUE), 100 * cells[k] / r$total,
                       lay_fmt(r$trips[k]), lay_fmt(r$dist[k]))),
        ux_box("tip", "Suggestions",
               ux_bullets(c(
                 if (length(po) > 0) paste0("Department pairs that cost the most (they should be neighbours): ",
                                            paste(pair_txt, collapse = "; "), "."),
                 if (length(po) > 1) sprintf("The top %d pairs carry %.0f%% of all cost: moving only these closer gives most of the saving.",
                                             length(po), share3),
                 sprintf("%s has the most traffic (%.1f%% of the cost is going to or from it): a central location is a good idea.",
                         r$names[b], 100 * (r$row[b] + r$col[b]) / r$total)
               ))))
    })

    # ================= 2. ASSIGNMENT MODEL =================
    asg <- reactive({
      pm <- lay_try(lay_parse_matrix(input$as_cost, "Cost matrix", allow_M = TRUE))
      lay_try(lay_solve_assignment(pm))
    })

    output$as_summary <- renderUI({
      a <- asg()
      t <- a$table; m <- sum(!t$Dummy)
      C0 <- a$C[seq_len(m), , drop = FALSE]
      C0[C0 >= LAY_BIG / 2] <- Inf
      best_each <- apply(C0, 1, min)
      chosen <- t$Cost[seq_len(m)]
      extra <- chosen - best_each
      lines <- character(0)
      for (i in seq_len(m)) {
        if (extra[i] <= 1e-9) {
          lines <- c(lines, sprintf("%s gets its cheapest location (%s, cost %s).", t$Machine[i], t$Location[i],
                                    lay_fmt(chosen[i], fixed = TRUE)))
        } else {
          cheapest <- a$cn[which.min(C0[i, ])]
          lines <- c(lines, sprintf("%s does not get its cheapest location (%s, cost %s) because another machine needs it more; it pays %s extra at %s.",
                                    t$Machine[i], cheapest, lay_fmt(best_each[i], fixed = TRUE),
                                    lay_fmt(extra[i], fixed = TRUE), t$Location[i]))
        }
      }
      lower <- sum(best_each)
      tagList(
        tags$p(strong(sprintf("Minimum total cost = %s. ", lay_fmt(a$total, fixed = TRUE))),
               "The cost is read from the ORIGINAL matrix (not from the reduced matrices)."),
        ux_box("good", "What this means",
               tags$p(sprintf("If every machine could take its own cheapest location the cost would be %s; because machines compete for locations the best feasible total is %s (%s more).",
                              lay_fmt(lower, fixed = TRUE), lay_fmt(a$total, fixed = TRUE),
                              lay_fmt(a$total - lower, fixed = TRUE))),
               ux_bullets(lines)))
    })

    output$as_table <- renderUI({
      a <- asg(); t <- a$table
      df <- data.frame(Machine = ifelse(t$Dummy, paste0(t$Machine, " (no machine)"), t$Machine),
                       Location = ifelse(t$Dummy, paste(t$Location, "(stays empty)"), t$Location),
                       Cost = lay_fmt(ifelse(t$Dummy, 0, t$Cost), fixed = TRUE), stringsAsFactors = FALSE)
      df <- rbind(df, data.frame(Machine = "Total", Location = "", Cost = lay_fmt(a$total, fixed = TRUE)))
      lay_html_table(df, bold_rows = nrow(df))
    })

    output$as_steps <- renderUI({
      a <- asg(); n <- nrow(a$C)
      lapply(a$steps, function(s) {
        A <- s$A
        bg <- matrix(NA_character_, n, n + 1)
        if (!is.null(s$cov)) {
          cov <- outer(s$cov$rows, rep(TRUE, n), "&") | outer(rep(TRUE, n), s$cov$cols, "&")
          bg[, -1][cov] <- "#ffe0b2"
        }
        bg[, -1][A < 1e-7] <- "#c8e6c9"
        if (!is.null(s$assign)) bg[cbind(seq_len(n), s$assign + 1)] <- "#66bb6a"
        df <- data.frame(Machine = a$rn, matrix(lay_fmt(A), n, n), check.names = FALSE, stringsAsFactors = FALSE)
        names(df)[-1] <- a$cn
        tagList(h5(s$title), lay_html_table(df, bg))
      })
    })

    # ================= 3. CRAFT =================
    craft <- reactive({
      pos <- lay_try(lay_parse_points(input$cr_pos, "Centroids", c("x", "y")))
      fl  <- lay_try(lay_parse_matrix(input$cr_flow, "Flow matrix"))
      n <- nrow(pos)
      validate(need(n >= 2, "At least two departments are needed."),
               need(nrow(fl$m) == ncol(fl$m), "The flow matrix must be square."))
      ri <- match(pos$Name, fl$rn); ci <- match(pos$Name, fl$cn)
      validate(need(!anyNA(ri) && !anyNA(ci),
                    paste0("Every department in the centroid table must appear in the flow matrix (rows and columns). Missing: ",
                           paste(pos$Name[is.na(ri) | is.na(ci)], collapse = ", "))))
      F <- fl$m[ri, ci, drop = FALSE]
      lay_craft(pos, F)
    })

    output$cr_summary <- renderUI({
      r <- craft()
      nex <- sum(vapply(r$iters, function(i) i$improved, TRUE))
      saving <- r$start_cost - r$final_cost
      moved <- r$start$Name[r$start$x != r$final$x | r$start$y != r$final$y]
      pct <- if (r$start_cost > 0) 100 * saving / r$start_cost else 0
      advice <- c(
        if (nex == 0) "No exchange of two centroids lowers the cost, so the starting layout is already a local optimum. Try a different starting layout to see if a better one exists."
        else sprintf("The layout improved by %.1f%%. Departments that changed place: %s.", pct, paste(moved, collapse = ", ")),
        if (pct >= 10) "A saving of this size is worth the cost of moving departments in practice."
        else if (nex > 0) "The saving is small: check whether moving departments is worth the one-time cost of moving.",
        "CRAFT only swaps positions, so the result depends on the starting layout. Run it from two or three different starting layouts and keep the cheapest one.")
      tagList(
        tags$p(strong(sprintf("Cost: %s \u2192 %s ", lay_fmt(r$start_cost), lay_fmt(r$final_cost))),
               sprintf("(saving %s = %.1f%%) after %d exchange%s. ", lay_fmt(saving), pct, nex, if (nex == 1) "" else "s"),
               "The method stops at a local optimum: a different starting layout can give a different result."),
        ux_box(if (nex == 0) "warn" else "good", "What this means", ux_bullets(advice)))
    })

    output$cr_plot <- renderPlot({
      r <- craft()
      rng <- function(v) { s <- diff(range(v)); if (s == 0) s <- 1; range(v) + c(-0.15, 0.15) * s }
      xl <- rng(c(r$start$x, r$final$x)); yl <- rng(c(r$start$y, r$final$y))
      op <- par(mfrow = c(1, 2), mar = c(4, 4, 3, 1)); on.exit(par(op))
      draw <- function(P, ttl, col) {
        plot(P$x, P$y, pch = 21, bg = col, cex = 3.5, xlim = xl, ylim = yl, xlab = "x", ylab = "y", main = ttl)
        text(P$x, P$y, P$Name, font = 2); grid()
      }
      draw(r$start, sprintf("Before (cost %s)", lay_fmt(r$start_cost)), "#bdbdbd")
      moved <- r$start$x != r$final$x | r$start$y != r$final$y
      draw(r$final, sprintf("After (cost %s)", lay_fmt(r$final_cost)), ifelse(moved, "#ffcc80", "#bdbdbd"))
    })

    output$cr_final <- renderUI({
      r <- craft()
      df <- data.frame(Department = r$start$Name,
                       `Start (x, y)` = sprintf("(%s, %s)", lay_fmt(r$start$x), lay_fmt(r$start$y)),
                       `Final (x, y)` = sprintf("(%s, %s)", lay_fmt(r$final$x), lay_fmt(r$final$y)),
                       check.names = FALSE, stringsAsFactors = FALSE)
      moved <- r$start$x != r$final$x | r$start$y != r$final$y
      bg <- matrix(NA_character_, nrow(df), 3); bg[moved, 3] <- "#ffcc80"
      lay_html_table(df, bg)
    })

    output$cr_iters <- renderUI({
      r <- craft()
      lapply(seq_along(r$iters), function(k) {
        it <- r$iters[[k]]; c <- it$cand
        df <- data.frame(Exchange = c$Exchange, `Cost after exchange` = lay_fmt(c$Cost),
                         Change = ifelse(c$Change > 0, paste0("+", lay_fmt(c$Change)), lay_fmt(c$Change)),
                         check.names = FALSE, stringsAsFactors = FALSE)
        bg <- matrix(NA_character_, nrow(df), 3)
        bg[it$best, ] <- if (it$improved) "#c8e6c9" else "#eeeeee"
        verdict <- if (it$improved) {
          sprintf("Best exchange: %s. Cost %s \u2192 %s. It is applied.", c$Exchange[it$best],
                  lay_fmt(it$cost_before), lay_fmt(c$Cost[it$best]))
        } else {
          sprintf("No exchange reduces the cost (the best one would give %s). Stop.", lay_fmt(c$Cost[it$best]))
        }
        tagList(h5(sprintf("Iteration %d \u2013 current cost %s", k, lay_fmt(it$cost_before))),
                lay_html_table(df, bg), tags$p(em(verdict)))
      })
    })
  })
}
