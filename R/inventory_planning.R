# =====================================================================
#  INVENTORY PLANNING MODULE  (Assignment 5)
#  File: R/inventory_planning.R
#
#  Part 1 - calculation functions (plain R, no Shiny)
#  Part 2 - UI function     : inventory_planning_ui(id)
#  Part 3 - server function : inventory_planning_server(id)
#
#  Tabs:
#   1. ABC analysis              -> inv_abc(), inv_plot_pareto()
#   2. EOQ and reorder point     -> inv_eoq_at(), inv_plot_eoq()
#   3. Production lot size (EPQ) -> inv_epq_at(), inv_plot_epq()
#   4. All-units quantity discount -> inv_discount(), inv_plot_discount()
#   5. Single period (Newsvendor)-> inv_nv_*()
#
#  Rules used everywhere (see the assignment):
#   * every time value is converted to YEARS before any calculation
#   * order quantities and reorder points are rounded UP to whole units
#     and the cost of the rounded policy is shown
#   * packages: shiny, readxl, writexl (Excel download)
#  All helper names start with "inv_" (no clashes with other modules).
# =====================================================================

# ---------------------------------------------------------------------
# PART 1A - small helpers
# ---------------------------------------------------------------------

# periods per year of a time unit (day = working days per year)
inv_ppy <- function(unit, wd) switch(unit, day = wd, week = 52, month = 12, year = 1)

inv_fmt <- function(x, d = 2) {
  vapply(x, function(v) {
    if (is.na(v)) return("")
    if (!is.finite(v)) return(if (v > 0) "Inf" else "-Inf")
    if (abs(v - round(v)) < 1e-9) formatC(round(v), format = "f", digits = 0, big.mark = ",")
    else formatC(v, format = "f", digits = d, big.mark = ",")
  }, character(1))
}

inv_money <- function(x) formatC(x, format = "f", digits = 2, big.mark = ",")

# table display: numeric columns -> text (whole numbers without decimals)
inv_display <- function(df) {
  for (j in seq_along(df)) if (is.numeric(df[[j]])) df[[j]] <- inv_fmt(df[[j]])
  df[] <- lapply(df, as.character)
  df
}

inv_html <- function(df, bg = NULL, bold_rows = integer(0), left_cols = 1, nowrap = FALSE) {
  df <- inv_display(df)
  head <- tags$tr(lapply(seq_along(df), function(j) tags$th(names(df)[j])))
  body <- lapply(seq_len(nrow(df)), function(i) {
    tags$tr(lapply(seq_along(df), function(j) {
      st <- if (!(j %in% left_cols)) "text-align:right;" else ""
      if (nowrap) st <- paste0(st, "white-space:nowrap;")
      if (!is.null(bg) && !is.na(bg[i, j])) st <- paste0(st, "background:", bg[i, j], ";")
      if (i %in% bold_rows) st <- paste0(st, "font-weight:bold;")
      tags$td(style = st, df[i, j])
    }))
  })
  div(style = "overflow-x:auto;",
      tags$table(class = "table table-bordered table-condensed", style = "width:auto;",
                 tags$thead(head), tags$tbody(body)))
}

inv_try <- function(expr) {
  tryCatch(expr, error = function(e) shiny::validate(shiny::need(FALSE, conditionMessage(e))))
}

# time given in years -> "4.2 weeks", "1 month" ... (largest unit with value >= 1)
inv_best_unit <- function(T, wd) {
  units <- list(list("year", 1), list("month", 12), list("week", 52), list("day", wd))
  for (u in units) if (T * u[[2]] >= 0.999) return(list(name = u[[1]], ppy = u[[2]]))
  list(name = "day", ppy = wd)
}
inv_time_text <- function(T, wd) {
  u <- inv_best_unit(T, wd)
  v <- round(T * u$ppy, 1)
  s <- sub("\\.0$", "", formatC(v, format = "f", digits = 1, big.mark = ","))
  paste(s, if (abs(v - 1) < 0.05) u$name else paste0(u$name, "s"))
}

# ---------------------------------------------------------------------
# PART 1B - reading and checking files / text tables
# ---------------------------------------------------------------------
inv_as_num <- function(x) {
  if (is.numeric(x)) return(x)
  suppressWarnings(as.numeric(gsub(",", ".", gsub("[% ]", "", as.character(x)))))
}

inv_read_file <- function(path, name) {
  ext <- tolower(tools::file_ext(name))
  if (ext %in% c("xlsx", "xls")) {
    df <- as.data.frame(readxl::read_excel(path))
  } else if (ext %in% c("csv", "txt")) {
    first <- readLines(path, n = 1, warn = FALSE)
    sep <- if (grepl(";", first, fixed = TRUE) && !grepl(",", first, fixed = TRUE)) ";" else ","
    df <- utils::read.csv(path, sep = sep, stringsAsFactors = FALSE, check.names = FALSE, strip.white = TRUE)
  } else {
    stop("Please upload an .xlsx, .xls or .csv file.")
  }
  if (ncol(df) < 2) stop("The file needs at least two columns.")
  if (nrow(df) == 0) stop("The file has no data rows.")
  nonblank <- vapply(df, function(col) !is.na(col) & nzchar(trimws(as.character(col))), logical(nrow(df)))
  if (nrow(df) == 1) nonblank <- matrix(nonblank, nrow = 1)
  df[rowSums(nonblank) > 0, , drop = FALSE]
}

# find the standard columns in an uploaded item list (by header name)
INV_PATTERNS <- list(
  Item      = "^(item|itemcode|code|sku|id|name|product|part)",
  OrderCost = "(order|setup|^k$)",
  ProdRate  = "(prod|capacity|^p$)",
  LeadTime  = "(lead|^tau$|^l$)",
  Interest  = "(interest|rate$|^i$|holdingrate|holdingpercent)",
  Holding   = "(^h$|^hold|^carry)",
  Demand    = "(demand|lambda|annual|usage)",
  UnitCost  = "(unitcost|^c$|cost|price|value)")

inv_map_columns <- function(df) {
  nm <- tolower(gsub("[^A-Za-z]", "", names(df)))
  used <- rep(FALSE, ncol(df)); map <- character(0)
  for (key in names(INV_PATTERNS)) {
    hit <- which(grepl(INV_PATTERNS[[key]], nm) & !used)
    if (length(hit)) { map[key] <- names(df)[hit[1]]; used[hit[1]] <- TRUE }
  }
  # no usable header: assume the order Item, Demand, Unit cost
  if (!all(c("Demand", "UnitCost") %in% names(map)) && ncol(df) >= 3 && length(map) == 0) {
    map <- c(Item = names(df)[1], Demand = names(df)[2], UnitCost = names(df)[3])
  }
  out <- data.frame(row.names = seq_len(nrow(df)))
  for (key in names(map)) out[[key]] <- if (key == "Item") as.character(df[[map[[key]]]]) else inv_as_num(df[[map[[key]]]])
  attr(out, "map") <- map
  out
}

inv_list_names <- function(x) {
  x <- as.character(x)
  if (length(x) > 3) paste0(paste(x[1:3], collapse = ", "), ", ... (", length(x), " items)") else paste(x, collapse = ", ")
}

# problems in one column: missing / negative / zero
inv_check_col <- function(v, label, items, strict = TRUE) {
  msg <- character(0)
  miss <- is.na(v) | !is.finite(v)
  if (any(miss)) msg <- c(msg, sprintf("%s is missing or not a number for: %s.", label, inv_list_names(items[miss])))
  neg <- !miss & v < 0
  if (any(neg)) msg <- c(msg, sprintf("%s is negative for: %s.", label, inv_list_names(items[neg])))
  if (strict) {
    zero <- !miss & v == 0
    if (any(zero)) msg <- c(msg, sprintf("%s must be greater than zero (see: %s).", label, inv_list_names(items[zero])))
  }
  msg
}

# ---------------------------------------------------------------------
# PART 1C - ABC analysis
#   annual $ volume = annual demand x unit cost; sort; cumulative %.
#   An item is class A if the cumulative % BEFORE it is below the A limit
#   (so the item that crosses the limit still belongs to class A);
#   class B while that value is below the B limit; otherwise class C.
# ---------------------------------------------------------------------
inv_abc <- function(items, demand, cost, limA, limB) {
  df <- data.frame(Item = items, Demand = demand, UnitCost = cost, stringsAsFactors = FALSE)
  df$Volume <- df$Demand * df$UnitCost
  df <- df[order(-df$Volume, df$Item), , drop = FALSE]
  tot <- sum(df$Volume)
  df$Pct <- 100 * df$Volume / tot
  df$CumPct <- cumsum(df$Pct)
  before <- c(0, head(df$CumPct, -1))
  df$Class <- ifelse(before < limA - 1e-9, "A", ifelse(before < limB - 1e-9, "B", "C"))
  df$Rank <- seq_len(nrow(df))
  rownames(df) <- NULL
  df
}

inv_abc_summary <- function(df) {
  do.call(rbind, lapply(c("A", "B", "C"), function(k) {
    s <- df[df$Class == k, , drop = FALSE]
    data.frame(Class = k, Items = nrow(s), `% of items` = 100 * nrow(s) / nrow(df),
               `Annual $ volume` = sum(s$Volume), `% of $ volume` = sum(s$Pct), check.names = FALSE)
  }))
}

inv_plot_pareto <- function(df, limA, limB) {
  n <- nrow(df)
  col <- c(A = "#e53935", B = "#fb8c00", C = "#43a047")[df$Class]
  op <- par(mar = c(6, 6, 3, 4.8)); on.exit(par(op))
  bp <- barplot(df$Volume, names.arg = if (n <= 40) df$Item else rep("", n), col = col, border = NA, las = 2,
                axes = FALSE, main = "Pareto chart (ABC analysis)")
  axis(2, las = 1); mtext("Annual $ volume", side = 2, line = 4.2)
  usr <- par("usr")
  par(new = TRUE)
  plot(bp, df$CumPct, type = "b", pch = 19, ylim = c(0, 100), xlim = usr[1:2], xaxs = "i", yaxs = "i",
       axes = FALSE, xlab = "", ylab = "", col = "#1a237e", lwd = 2)
  axis(4); mtext("Cumulative % of $ volume", side = 4, line = 3)
  abline(h = c(limA, limB), lty = 2, col = "grey40")
  legend("right", bty = "n", fill = c("#e53935", "#fb8c00", "#43a047", NA), border = NA,
         lty = c(NA, NA, NA, 1), pch = c(NA, NA, NA, 19), col = c(NA, NA, NA, "#1a237e"),
         legend = c("Class A", "Class B", "Class C", "Cumulative %"))
}

# ---------------------------------------------------------------------
# PART 1D - EOQ and reorder point (all values in YEARS)
#   Q* = sqrt(2 K lambda / h),  T = Q / lambda
#   R = lambda * tau  (tau <= T)
#   if tau > T: keep only the fractional part of tau/T:  R = lambda*tau - n*Q
#               (n = whole cycles = orders already on the way)
# ---------------------------------------------------------------------
inv_eoq_at <- function(lam, K, h, tau, Q) {
  T <- Q / lam
  ratio <- tau / T
  n <- floor(ratio + 1e-9)
  R <- pmax(lam * tau - n * Q, 0)
  data.frame(Q = Q, T = T, orders = lam / Q, n_way = n, R = R,
             order_cost = K * lam / Q, hold_cost = h * Q / 2, total = K * lam / Q + h * Q / 2)
}

inv_eoq_sentence <- function(Qr, Rr, n, T, wd) {
  sprintf("Order %s units when the stock on the shelf falls to %s units%s; this happens about every %s.",
          inv_fmt(Qr), inv_fmt(Rr),
          if (n > 0) sprintf(" (%d order%s will already be on the way)", n, if (n == 1) "" else "s") else "",
          inv_time_text(T, wd))
}

inv_plot_eoq <- function(Q, R, lam, tau, n, wd, ncyc = 4) {
  T <- Q / lam
  u <- inv_best_unit(T, wd); sc <- u$ppy
  x <- as.vector(rbind(0:(ncyc - 1), 1:ncyc)) * T
  y <- rep(c(Q, 0), ncyc)
  plot(x * sc, y, type = "l", lwd = 2, col = "#1565c0", ylim = c(0, Q * 1.12),
       xlab = sprintf("Time (%ss)", u$name), ylab = "Inventory on hand (units)",
       main = "Inventory level over time")
  grid()
  abline(h = R, lty = 2, col = "#d62728")
  text(0, R, sprintf("R = %s", inv_fmt(R)), pos = 3, col = "#d62728", adj = 0, cex = 0.9)
  k <- 0:(ncyc - 1)
  tord <- k * T + (Q - R) / lam           # stock reaches R
  tarr <- tord + tau                      # the order arrives
  ok <- tord <= ncyc * T
  points(tord[ok] * sc, rep(R, sum(ok)), pch = 25, bg = "#d62728", col = "#d62728", cex = 1.6)
  ok2 <- tarr <= ncyc * T + 1e-9
  points(tarr[ok2] * sc, rep(Q, sum(ok2)), pch = 24, bg = "#43a047", col = "#43a047", cex = 1.6)
  legend("topright", bty = "n", pch = c(25, 24), pt.bg = c("#d62728", "#43a047"), col = c("#d62728", "#43a047"),
         legend = c("Order placed (stock = R)", "Order arrives"))
}

# ---------------------------------------------------------------------
# PART 1E - production lot size (EPQ)
#   h' = h (1 - lambda/P),  Q* = sqrt(2 K lambda / h')
#   uptime T1 = Q/P, cycle T = Q/lambda, downtime T2 = T - T1
#   maximum inventory H = Q (1 - lambda/P)
# ---------------------------------------------------------------------
inv_epq_at <- function(lam, P, K, h, Q) {
  hp <- h * (1 - lam / P)
  T <- Q / lam; T1 <- Q / P
  data.frame(Q = Q, T = T, T1 = T1, T2 = T - T1, H = Q * (1 - lam / P), runs = lam / Q,
             setup_cost = K * lam / Q, hold_cost = hp * Q / 2, total = K * lam / Q + hp * Q / 2)
}

inv_epq_sentence <- function(Qr, T1, T2, T, H, wd) {
  sprintf("Produce %s units per run: about %s of production, then about %s without production; a new run starts about every %s (maximum stock %s units).",
          inv_fmt(Qr), inv_time_text(T1, wd), inv_time_text(T2, wd), inv_time_text(T, wd), inv_fmt(H))
}

inv_plot_epq <- function(Q, lam, P, wd, ncyc = 4) {
  T <- Q / lam; T1 <- Q / P; H <- Q * (1 - lam / P)
  u <- inv_best_unit(T, wd); sc <- u$ppy
  k <- 0:(ncyc - 1)
  x <- c(as.vector(rbind(k * T, k * T + T1)), ncyc * T)   # start of run, end of run, ... end of last cycle
  y <- c(rep(c(0, H), ncyc), 0)
  plot(x * sc, y, type = "n", ylim = c(0, H * 1.15), xlab = sprintf("Time (%ss)", u$name),
       ylab = "Inventory on hand (units)", main = "Inventory level over time")
  rect(k * T * sc, 0, (k * T + T1) * sc, H * 1.15, col = rgb(0.1, 0.4, 0.8, 0.10), border = NA)
  lines(x * sc, y, lwd = 2, col = "#1565c0"); grid()
  abline(h = H, lty = 2, col = "#d62728")
  text(0, H, sprintf("H = %s", inv_fmt(H)), pos = 3, col = "#d62728", adj = 0, cex = 0.9)
  legend("topright", bty = "n", fill = rgb(0.1, 0.4, 0.8, 0.25), border = NA, legend = "Production running (uptime)")
}

# ---------------------------------------------------------------------
# PART 1F - all-units quantity discount
#   for each price: EOQ_i = sqrt(2 K lambda / h_i), h_i = I * price (or fixed h)
#   EOQ inside its range  -> candidate = EOQ
#   EOQ below the range   -> candidate = lower limit of the range
#   EOQ above the range   -> price skipped (the next lower price is cheaper)
#   total cost = K lambda / Q + h_i Q / 2 + price * lambda
# ---------------------------------------------------------------------
inv_split <- function(txt) {
  lines <- trimws(unlist(strsplit(as.character(txt), "\r?\n")))
  lines <- lines[nzchar(lines)]
  lapply(lines, function(l) trimws(strsplit(paste0(l, ","), "[,;\t]")[[1]]))
}

inv_parse_two <- function(txt, what, cols) {
  rows <- inv_split(txt)
  if (length(rows) < 2) stop(sprintf("%s: type a header row and at least one data row.", what))
  len <- vapply(rows, length, 1L)
  if (any(len != 2)) stop(sprintf("%s: line %d must have exactly 2 values (%s).", what, which(len != 2)[1], paste(cols, collapse = ", ")))
  out <- data.frame(a = vapply(rows[-1], function(r) inv_as_num(r[1]), 0),
                    b = vapply(rows[-1], function(r) inv_as_num(r[2]), 0))
  names(out) <- cols
  for (j in 1:2) if (anyNA(out[[j]])) stop(sprintf("%s: row %d has a missing or non-numeric value in '%s'.", what, which(is.na(out[[j]]))[1], cols[j]))
  out
}

inv_parse_breaks <- function(txt) {
  b <- inv_parse_two(txt, "Price breaks", c("MinQty", "UnitPrice"))
  if (any(b$MinQty < 0) || any(b$UnitPrice < 0)) stop("Price breaks: negative values are not allowed.")
  if (any(b$UnitPrice == 0)) stop("Price breaks: a unit price must be greater than zero.")
  bad <- which(diff(b$MinQty) <= 0)
  if (length(bad)) stop(sprintf("Price breaks must be in increasing order of quantity: row %d (%s) is not larger than row %d (%s).",
                                bad[1] + 1, inv_fmt(b$MinQty[bad[1] + 1]), bad[1], inv_fmt(b$MinQty[bad[1]])))
  b$MaxQty <- c(b$MinQty[-1], Inf)
  b
}

inv_discount <- function(b, lam, K, hmode, hval) {
  h <- if (hmode == "I") hval * b$UnitPrice else rep(hval, nrow(b))
  eoq <- sqrt(2 * K * lam / h)
  inside <- eoq >= b$MinQty & eoq < b$MaxQty
  status <- ifelse(inside, "Yes", ifelse(eoq < b$MinQty, "No: EOQ below the range, use the lower limit", "No: EOQ above the range, price skipped"))
  cand <- ifelse(inside, eoq, ifelse(eoq < b$MinQty, b$MinQty, NA_real_))
  Qr <- pmax(ceiling(cand - 1e-9), 1)
  # a rounded EOQ must stay inside its own range
  Qr <- ifelse(is.finite(b$MaxQty) & !is.na(Qr) & Qr >= b$MaxQty, ceiling(b$MaxQty) - 1, Qr)
  purchase <- b$UnitPrice * lam
  ordering <- K * lam / Qr
  holding <- h * Qr / 2
  data.frame(b, h = h, EOQ = eoq, Realizable = status, Candidate = cand, Q = Qr,
             Purchase = purchase, Ordering = ordering, Holding = holding,
             Total = ordering + holding + purchase, stringsAsFactors = FALSE)
}

inv_plot_discount <- function(d, lam, K) {
  ok <- !is.na(d$Q)
  qmax <- max(d$Q[ok]) * 1.3
  qmin <- max(1, min(d$Q[ok]) * 0.3)
  q <- seq(qmin, qmax, length.out = 400)
  best <- which.min(ifelse(ok, d$Total, Inf))
  ymin <- min(d$Total[ok]); ymax <- max(d$Total[ok])
  yl <- c(ymin - 0.05 * (ymax - ymin + 1), ymax + 0.35 * (ymax - ymin + 1))
  cols <- rep(c("#1f77b4", "#ff7f0e", "#2ca02c", "#d62728", "#9467bd", "#8c564b", "#e377c2", "#7f7f7f"), length.out = nrow(d))
  plot(NA, xlim = c(0, qmax), ylim = yl, xlab = "Order quantity Q", ylab = "Total annual cost",
       main = "Cost curve of every price (bold = valid range)")
  grid()
  for (i in seq_len(nrow(d))) {
    g <- K * lam / q + d$h[i] * q / 2 + d$UnitPrice[i] * lam
    lines(q, g, col = cols[i], lty = 3)
    v <- q >= d$MinQty[i] & q < d$MaxQty[i]
    if (any(v)) lines(q[v], g[v], col = cols[i], lwd = 3)
  }
  points(d$Q[ok], d$Total[ok], pch = 21, bg = cols[ok], cex = 1.6)
  points(d$Q[best], d$Total[best], pch = 8, cex = 2.6, lwd = 2)
  legend("topright", bty = "n", lwd = 3, col = cols,
         legend = sprintf("price %s (from %s units)", inv_fmt(d$UnitPrice), inv_fmt(d$MinQty)))
}

# ---------------------------------------------------------------------
# PART 1G - single period (newsvendor)
#   co = c - v (overage), cu = r - c + g (underage), CR = cu / (cu + co)
#   discrete demand: smallest Q with F(Q) >= CR
#   normal demand  : z with F(z) = CR, Q* = mu + z sigma
# ---------------------------------------------------------------------
inv_nv_normal <- function(Q, mu, sigma, co, cu) {
  z <- (Q - mu) / sigma
  short <- sigma * (dnorm(z) - z * (1 - pnorm(z)))   # sigma * L(z)
  over <- (Q - mu) + short
  data.frame(Q = Q, F = pnorm(z), over = over, short = short, cost = co * over + cu * short)
}

inv_nv_discrete <- function(Q, d, p, co, cu) {
  over <- vapply(Q, function(q) sum(p * pmax(q - d, 0)), 0)
  short <- vapply(Q, function(q) sum(p * pmax(d - q, 0)), 0)
  Fq <- vapply(Q, function(q) sum(p[d <= q + 1e-9]), 0)
  data.frame(Q = Q, F = Fq, over = over, short = short, cost = co * over + cu * short)
}

inv_parse_discrete <- function(df) {
  if (ncol(df) < 2) stop("The demand table needs two columns: demand and probability.")
  nm <- tolower(names(df))
  id <- grep("demand|quantity|units|^d$|^x$", nm)[1]; ip <- grep("prob|freq|weeks|count|^p$", nm)[1]
  if (is.na(id) || is.na(ip) || id == ip) { id <- 1; ip <- 2 }
  d <- inv_as_num(df[[id]]); p <- inv_as_num(df[[ip]])
  if (anyNA(d) || anyNA(p)) stop("The demand table has missing or non-numeric values.")
  if (any(d < 0) || any(p < 0)) stop("The demand table cannot contain negative values.")
  s <- sum(p)
  note <- ""
  if (s <= 0) stop("The probabilities must add up to 1.")
  if (abs(s - 1) > 1e-3) {
    if (s > 1.5) { p <- p / s; note <- sprintf("The second column added up to %s, so it was treated as frequencies and divided by that total.", inv_fmt(s)) }
    else stop(sprintf("The probabilities add up to %s, not 1.", inv_fmt(s, 4)))
  }
  o <- order(d)
  out <- list(d = d[o], p = p[o] / sum(p), note = note)
  out
}

inv_plot_newsvendor <- function(nv) {
  op <- par(mfrow = c(1, 2), mar = c(4.5, 4.5, 3, 1)); on.exit(par(op))
  Qs <- nv$Qstar
  if (nv$type == "normal") {
    x <- seq(max(0, nv$mu - 3.5 * nv$sigma), nv$mu + 3.5 * nv$sigma, length.out = 300)
    y <- dnorm(x, nv$mu, nv$sigma)
    plot(x, y, type = "l", lwd = 2, xlab = "Demand", ylab = "Density", main = "Demand and order-up-to level Q*")
    s <- x <= Qs
    polygon(c(x[s], Qs, min(x)), c(y[s], 0, 0), col = rgb(0.26, 0.63, 0.28, 0.35), border = NA)
    abline(v = Qs, col = "#d62728", lwd = 2)
    legend("topright", bty = "n", fill = c(rgb(0.26, 0.63, 0.28, 0.35), NA), border = NA, lty = c(NA, 1), col = c(NA, "#d62728"),
           legend = c(sprintf("P(demand <= Q*) = %.1f%%", 100 * nv$CR), "Q*"))
    Qg <- seq(max(0, nv$mu - 3 * nv$sigma), nv$mu + 3 * nv$sigma, length.out = 200)
    G <- inv_nv_normal(Qg, nv$mu, nv$sigma, nv$co, nv$cu)$cost
  } else {
    cols <- ifelse(nv$d <= Qs + 1e-9, "#66bb6a", "#bdbdbd")
    bp <- barplot(nv$p, names.arg = inv_fmt(nv$d), col = cols, xlab = "Demand", ylab = "Probability",
                  main = "Demand and order-up-to level Q*")
    legend("topright", bty = "n", fill = c("#66bb6a", "#bdbdbd"), legend = c("demand <= Q*", "demand > Q*"))
    Qg <- if (all(abs(nv$d - round(nv$d)) < 1e-9)) seq(min(nv$d), max(nv$d)) else seq(min(nv$d), max(nv$d), length.out = 200)
    G <- inv_nv_discrete(Qg, nv$d, nv$p, nv$co, nv$cu)$cost
  }
  plot(Qg, G, type = "l", lwd = 2, col = "#1565c0", xlab = "Order-up-to level Q", ylab = "Expected cost",
       main = "Expected cost of leftovers and shortages")
  grid()
  points(Qs, nv$cost_at_Qstar, pch = 21, bg = "#d62728", cex = 2)
  abline(v = Qs, lty = 2, col = "#d62728")
}

# =====================================================================
# PART 2 - USER INTERFACE
# =====================================================================

INV_EX_ITEMS <- data.frame(
  Item      = as.character(101:115),
  Demand    = c(240, 1000, 500, 2000, 400, 1100, 250, 300, 200, 500, 150, 1200, 175, 600, 900),
  UnitCost  = c(4, 0.5, 1.5, 1, 8, 15, 4, 2, 2.5, 25, 15, 0.5, 5, 2, 5),
  OrderCost = c(40, 30, 30, 40, 50, 60, 40, 30, 30, 60, 50, 30, 40, 40, 50),
  LeadTime  = c(1, 0.5, 1, 1, 2, 3, 1, 0.5, 1, 2.5, 2, 0.5, 1, 1.5, 2),
  ProdRate  = c(960, 4000, 2000, 8000, 1600, 4400, 1000, 1200, 800, 2000, 600, 4800, 700, 2400, 3600),
  stringsAsFactors = FALSE)

INV_EX_BREAKS <- paste("MinQty,UnitPrice", "0,10.00", "300,9.75", "600,9.50", "1000,9.40", "5000,9.00", sep = "\n")
INV_EX_DISCRETE <- paste("Demand,Probability", "0,0.05", "5,0.10", "10,0.15", "15,0.20",
                         "20,0.20", "25,0.15", "30,0.10", "35,0.05", sep = "\n")

# the item inputs shared by the EOQ and the EPQ tab
inv_item_inputs <- function(ns, p, with_lead, with_P, def) {
  tagList(
    radioButtons(ns(paste0(p, "_mode")), "Data source",
                 choices = c("Type the values of one item" = "manual", "Upload an item list (Excel or CSV)" = "file"),
                 inline = TRUE),
    conditionalPanel(
      condition = sprintf("input['%s'] == 'file'", ns(paste0(p, "_mode"))),
      fileInput(ns(paste0(p, "_file")), "Item list (.xlsx, .xls or .csv)", accept = c(".csv", ".xlsx", ".xls")),
      helpText("One row per item. Columns (names can vary): Item, Demand, UnitCost, OrderCost,",
               if (with_P) "ProdRate," else NULL, if (with_lead) "LeadTime," else NULL,
               "and optionally Holding (h) or Interest (I).",
               "A column that is missing in the file uses the value typed below.")),
    textInput(ns(paste0(p, "_name")), "Item name / code", value = "Item 1"),
    numericInput(ns(paste0(p, "_dem")), "Demand \u03bb (units per demand time unit)", value = def$dem, min = 0),
    if (with_P) numericInput(ns(paste0(p, "_P")), "Production rate P (units per demand time unit)", value = def$P, min = 0),
    numericInput(ns(paste0(p, "_K")), if (with_P) "Setup cost K (per production run)" else "Order cost K (per order)", value = def$K, min = 0),
    numericInput(ns(paste0(p, "_c")), "Unit cost c", value = def$c, min = 0),
    radioButtons(ns(paste0(p, "_hmode")), "Holding cost",
                 choices = c("Enter h (per unit per year)" = "h", "Enter I (% of the unit cost per year)" = "I"),
                 selected = def$hmode, inline = TRUE),
    conditionalPanel(condition = sprintf("input['%s'] == 'h'", ns(paste0(p, "_hmode"))),
      numericInput(ns(paste0(p, "_h")), "h = holding cost per unit per year", value = def$h, min = 0)),
    conditionalPanel(condition = sprintf("input['%s'] == 'I'", ns(paste0(p, "_hmode"))),
      numericInput(ns(paste0(p, "_I")), "I = interest rate in % per year (h = I \u00d7 c)", value = def$I, min = 0)),
    if (with_lead) numericInput(ns(paste0(p, "_lt")), "Lead time \u03c4 (in the lead time unit)", value = def$lt, min = 0)
  )
}

inv_dl_buttons <- function(ns, id) {
  div(downloadButton(ns(paste0(id, "_csv")), "Download CSV"),
      downloadButton(ns(paste0(id, "_xlsx")), "Download Excel"))
}

inventory_planning_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(
      width = 3,
      h4("Time units"),
      selectInput(ns("dem_unit"), "Time unit of demand", c("day", "week", "month", "year"), selected = "year"),
      selectInput(ns("lt_unit"), "Time unit of lead time", c("day", "week", "month", "year"), selected = "month"),
      numericInput(ns("wd"), "Working days per year", value = 250, min = 1),
      helpText("Every value is converted to years before the calculation:",
               "1 year = 12 months = 52 weeks = the working days above.",
               "Holding cost h is always per unit per YEAR.")
    ),
    mainPanel(
      width = 9,
      tabsetPanel(
        # ------------------------- ABC -------------------------
        tabPanel("ABC analysis", br(),
          fluidRow(
            column(4,
              fileInput(ns("abc_file"), "Item list (.xlsx, .xls or .csv)", accept = c(".csv", ".xlsx", ".xls")),
              helpText("Columns: item code, demand, unit cost. The demand uses the time unit chosen on the left;",
                       "it is converted to annual demand. Without a file the example list (15 items) is shown."),
              numericInput(ns("abc_a"), "Class A: up to ... % of the $ volume", value = 80, min = 1, max = 100),
              numericInput(ns("abc_b"), "Class B: up to ... % of the $ volume", value = 95, min = 1, max = 100),
              helpText("The rest is class C. The item that crosses a limit stays in the better class."),
              inv_dl_buttons(ns, "abc")),
            column(8,
              uiOutput(ns("abc_summary")), uiOutput(ns("abc_note")),
              plotOutput(ns("abc_plot"), height = "380px"),
              h4("Classes"), uiOutput(ns("abc_classes")),
              h4("Items, sorted by annual $ volume"), uiOutput(ns("abc_table")))
          )),
        # ------------------------- EOQ -------------------------
        tabPanel("EOQ and reorder point", br(),
          fluidRow(
            column(4, inv_item_inputs(ns, "eoq", TRUE, FALSE,
                     list(dem = 2400, K = 50, c = 30, hmode = "h", h = 6, I = 20, lt = 2.5))),
            column(8,
              uiOutput(ns("eoq_note")), uiOutput(ns("eoq_item_ui")),
              uiOutput(ns("eoq_summary")),
              plotOutput(ns("eoq_plot"), height = "330px"),
              h4("Results for the selected item"), uiOutput(ns("eoq_detail")),
              h4("Policy table (all items)"), uiOutput(ns("eoq_policy")),
              inv_dl_buttons(ns, "eoq"))
          )),
        # ------------------------- EPQ -------------------------
        tabPanel("Production lot size (EPQ)", br(),
          fluidRow(
            column(4, inv_item_inputs(ns, "epq", FALSE, TRUE,
                     list(dem = 2500, P = 10000, K = 50, c = 2, hmode = "I", h = 0.6, I = 30, lt = 0))),
            column(8,
              uiOutput(ns("epq_note")), uiOutput(ns("epq_item_ui")),
              uiOutput(ns("epq_summary")),
              plotOutput(ns("epq_plot"), height = "330px"),
              h4("Results for the selected item"), uiOutput(ns("epq_detail")),
              h4("Policy table (all items)"), uiOutput(ns("epq_policy")),
              inv_dl_buttons(ns, "epq"))
          )),
        # ------------------------- discount -------------------------
        tabPanel("All-units quantity discount", br(),
          fluidRow(
            column(4,
              numericInput(ns("qd_dem"), "Demand \u03bb (units per demand time unit)", value = 6240, min = 0),
              numericInput(ns("qd_K"), "Order cost K (per order)", value = 12, min = 0),
              radioButtons(ns("qd_hmode"), "Holding cost",
                           choices = c("I = % of the unit price per year (h = I \u00d7 price)" = "I",
                                       "h = fixed amount per unit per year" = "h"), selected = "I"),
              conditionalPanel(condition = sprintf("input['%s'] == 'I'", ns("qd_hmode")),
                numericInput(ns("qd_I"), "I = interest rate in % per year", value = 14, min = 0)),
              conditionalPanel(condition = sprintf("input['%s'] == 'h'", ns("qd_hmode")),
                numericInput(ns("qd_h"), "h = holding cost per unit per year", value = 1, min = 0)),
              textAreaInput(ns("qd_breaks"), "Price breaks (any number of ranges)", value = INV_EX_BREAKS, rows = 7),
              helpText("One range per line: the smallest quantity that gets the price, and the unit price.",
                       "The quantities must be in increasing order. Edit, add or delete lines freely.")),
            column(8,
              uiOutput(ns("qd_summary")),
              plotOutput(ns("qd_plot"), height = "360px"),
              h4("Results for every price"), uiOutput(ns("qd_table")),
              inv_dl_buttons(ns, "qd"))
          )),
        # ------------------------- newsvendor -------------------------
        tabPanel("Single period (Newsvendor)", br(),
          fluidRow(
            column(4,
              numericInput(ns("nv_c"), "Unit cost c", value = 0.08, min = 0, step = 0.01),
              numericInput(ns("nv_r"), "Selling price r", value = 0.35, min = 0, step = 0.01),
              numericInput(ns("nv_v"), "Salvage value v (price of an unsold unit)", value = 0.03, min = 0, step = 0.01),
              numericInput(ns("nv_g"), "Penalty cost g per lost customer (optional)", value = 0, min = 0, step = 0.01),
              numericInput(ns("nv_u"), "Starting inventory u (units already on hand)", value = 0, min = 0),
              radioButtons(ns("nv_dist"), "Demand",
                           choices = c("Discrete table" = "discrete", "Normal (mean and standard deviation)" = "normal")),
              conditionalPanel(condition = sprintf("input['%s'] == 'normal'", ns("nv_dist")),
                numericInput(ns("nv_mu"), "Mean demand \u03bc", value = 17.5, min = 0),
                numericInput(ns("nv_sd"), "Standard deviation \u03c3", value = 9.01, min = 0)),
              conditionalPanel(condition = sprintf("input['%s'] == 'discrete'", ns("nv_dist")),
                radioButtons(ns("nv_src"), "Table", choices = c("Type it here" = "text", "Upload a file" = "file"), inline = TRUE),
                conditionalPanel(condition = sprintf("input['%s'] == 'text'", ns("nv_src")),
                  textAreaInput(ns("nv_tab"), "Demand and probability", value = INV_EX_DISCRETE, rows = 9),
                  helpText("One line per demand value: demand, probability (the probabilities add up to 1).")),
                conditionalPanel(condition = sprintf("input['%s'] == 'file'", ns("nv_src")),
                  fileInput(ns("nv_file"), "Demand table (.xlsx, .xls or .csv, two columns)", accept = c(".csv", ".xlsx", ".xls"))))),
            column(8,
              uiOutput(ns("nv_summary")),
              plotOutput(ns("nv_plot"), height = "330px"),
              h4("Results"), uiOutput(ns("nv_table")))
          ))
      )
    )
  )
}

# =====================================================================
# PART 3 - SERVER
# =====================================================================
inventory_planning_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    GREEN <- "#c8e6c9"

    # ---------------- time units ----------------
    conv <- reactive({
      wd <- input$wd
      validate(need(is.numeric(wd) && length(wd) == 1 && !is.na(wd) && wd >= 1,
                    "Working days per year must be a number of at least 1."))
      list(wd = wd, dem = inv_ppy(input$dem_unit, wd), lt = inv_ppy(input$lt_unit, wd))
    })

    # ---------------- download buttons ----------------
    register_downloads <- function(id, data_fn, fname) {
      output[[paste0(id, "_csv")]] <- downloadHandler(
        filename = function() paste0(fname, ".csv"),
        content = function(file) utils::write.csv(data_fn(), file, row.names = FALSE, na = ""))
      output[[paste0(id, "_xlsx")]] <- downloadHandler(
        filename = function() paste0(fname, ".xlsx"),
        content = function(file) {
          if (!requireNamespace("writexl", quietly = TRUE)) stop("The package 'writexl' is needed for the Excel download.")
          writexl::write_xlsx(data_fn(), file)
        })
    }

    # ============================================================
    # 1. ABC ANALYSIS
    # ============================================================
    abc_raw <- reactive({
      f <- input$abc_file
      if (is.null(f)) return(list(df = INV_EX_ITEMS, example = TRUE))
      df <- inv_try(inv_read_file(f$datapath, f$name))
      list(df = df, example = FALSE)
    })

    abc <- reactive({
      cv <- conv()
      validate(need(is.numeric(input$abc_a) && is.numeric(input$abc_b) && !is.na(input$abc_a) && !is.na(input$abc_b),
                    "Enter both class limits."),
               need(input$abc_a > 0 && input$abc_a < input$abc_b && input$abc_b <= 100,
                    "The class limits must satisfy 0 < A limit < B limit <= 100."))
      r <- abc_raw()
      m <- inv_map_columns(r$df)
      validate(need(all(c("Demand", "UnitCost") %in% names(m)),
                    "Could not find the demand and unit cost columns. Use the headers: Item, Demand, UnitCost."))
      items <- if ("Item" %in% names(m)) m$Item else paste("Item", seq_len(nrow(m)))
      items[is.na(items) | !nzchar(items)] <- paste("Item", which(is.na(items) | !nzchar(items)))
      items <- make.unique(items)
      msgs <- c(inv_check_col(m$Demand, "Demand", items, strict = FALSE), inv_check_col(m$UnitCost, "Unit cost", items, strict = FALSE))
      validate(need(length(msgs) == 0, paste(msgs, collapse = "\n")),
               need(sum(m$Demand * m$UnitCost) > 0, "The total annual $ volume is zero."))
      factor <- if (r$example) 1 else cv$dem       # the example list is already annual
      list(df = inv_abc(items, m$Demand * factor, m$UnitCost, input$abc_a, input$abc_b),
           example = r$example, map = attr(m, "map"))
    })

    abc_out <- reactive({     # the table that is downloaded
      d <- abc()$df
      data.frame(Rank = d$Rank, Item = d$Item, `Annual demand` = d$Demand, `Unit cost` = d$UnitCost,
                 `Annual $ volume` = d$Volume, `% of total` = d$Pct, `Cumulative %` = d$CumPct, Class = d$Class,
                 check.names = FALSE)
    })
    register_downloads("abc", abc_out, "abc_analysis")

    output$abc_note <- renderUI({
      a <- abc()
      if (a$example) helpText(strong("Example data shown."), "Upload your own item list to analyse it.")
      else helpText("Columns used: ", paste(sprintf("%s = '%s'", names(a$map), a$map), collapse = ", "), ".")
    })

    output$abc_summary <- renderUI({
      s <- inv_abc_summary(abc()$df)
      df <- abc()$df
      a <- df[df$Class == "A", , drop = FALSE]; cC <- df[df$Class == "C", , drop = FALSE]
      top <- df[1, ]
      adv <- c(
        sprintf("Class A (%s): %s. Count them often (e.g. monthly), order in small lots and negotiate with suppliers: this is where money is saved.",
                nrow(a), if (nrow(a) <= 8) paste(a$Item, collapse = ", ") else paste(c(a$Item[1:8], "..."), collapse = ", ")),
        sprintf("Class C (%s items) is only %s%% of the $ volume: use simple rules (large lots, a yearly count) to save time.",
                nrow(cC), inv_fmt(sum(cC$Pct), 1)),
        if (top$Pct > 40) sprintf("Item %s alone is %s%% of the $ volume: any problem with this single item (price, supply) is a problem for the whole company.", top$Item, inv_fmt(top$Pct, 1)),
        if (nrow(a) > 0.5 * nrow(df)) "More than half of the items are in class A. The limits may be too high: lower the class A limit to separate the few most important items.",
        "Next step: use the EOQ tab for class A items (they have the largest savings).")
      tagList(
        tags$p(strong("Policy: "), paste(sprintf("class %s = %d item%s (%s%% of the items) carrying %s%% of the $ volume",
                                                s$Class, s$Items, if_else_s(s$Items), inv_fmt(s[["% of items"]], 1), inv_fmt(s[["% of $ volume"]], 1)),
                                        collapse = "; "),
               ". Control the A items most tightly; use simple rules for C items."),
        ux_box("good", "What this means", ux_bullets(adv)))
    })
    if_else_s <- function(n) ifelse(n == 1, "", "s")

    output$abc_plot <- renderPlot(inv_plot_pareto(abc()$df, input$abc_a, input$abc_b))

    output$abc_classes <- renderUI(inv_html(inv_abc_summary(abc()$df)))

    output$abc_table <- renderUI({
      d <- abc_out()
      col <- c(A = "#ffcdd2", B = "#ffe0b2", C = "#c8e6c9")[d$Class]
      bg <- matrix(NA_character_, nrow(d), ncol(d)); bg[, ncol(d)] <- col
      inv_html(d, bg, left_cols = c(2, 8))
    })

    # ============================================================
    # shared: build the item table of the EOQ and EPQ tabs
    # ============================================================
    get_items <- function(p, with_lead, with_P) {
      cv <- conv()
      g <- function(s) input[[paste0(p, "_", s)]]
      num1 <- function(v) if (is.numeric(v) && length(v) == 1) v else NA_real_
      hmode <- g("hmode")
      def <- list(Item = g("name"), Demand = num1(g("dem")), UnitCost = num1(g("c")), OrderCost = num1(g("K")),
                  Holding = if (hmode == "h") num1(g("h")) else NA_real_,
                  Interest = if (hmode == "I") num1(g("I")) else NA_real_,
                  LeadTime = if (with_lead) num1(g("lt")) else 0,
                  ProdRate = if (with_P) num1(g("P")) else NA_real_)
      if (g("mode") == "manual") {
        raw <- as.data.frame(def, stringsAsFactors = FALSE)
        map <- NULL
      } else {
        f <- g("file")
        validate(need(!is.null(f), "Upload an item list, or switch to 'Type the values of one item'."))
        m <- inv_map_columns(inv_try(inv_read_file(f$datapath, f$name)))
        map <- attr(m, "map")
        validate(need("Demand" %in% names(m), "Could not find a demand column in the file (use the header 'Demand')."))
        n <- nrow(m)
        raw <- data.frame(Item = if ("Item" %in% names(m)) m$Item else paste("Item", seq_len(n)), stringsAsFactors = FALSE)
        for (k in c("Demand", "UnitCost", "OrderCost", "LeadTime", "ProdRate")) raw[[k]] <- if (k %in% names(m)) m[[k]] else rep(def[[k]], n)
        if ("Holding" %in% names(m)) { raw$Holding <- m$Holding; raw$Interest <- NA_real_ }
        else if ("Interest" %in% names(m)) { raw$Holding <- NA_real_; raw$Interest <- ifelse(!is.na(m$Interest) & m$Interest <= 1, m$Interest * 100, m$Interest) }
        else { raw$Holding <- rep(def$Holding, n); raw$Interest <- rep(def$Interest, n) }
        raw$Item[is.na(raw$Item) | !nzchar(raw$Item)] <- paste("Item", which(is.na(raw$Item) | !nzchar(raw$Item)))
      }
      raw$Item <- make.unique(as.character(raw$Item))
      raw$h <- ifelse(!is.na(raw$Holding), raw$Holding, raw$Interest / 100 * raw$UnitCost)
      ids <- raw$Item
      msgs <- c(inv_check_col(raw$Demand, "Demand", ids),
                inv_check_col(raw$OrderCost, "Order (setup) cost K", ids),
                inv_check_col(raw$h, "Holding cost h (check h, or I and the unit cost)", ids))
      if (with_lead) msgs <- c(msgs, inv_check_col(raw$LeadTime, "Lead time", ids, strict = FALSE))
      if (with_P) {
        msgs <- c(msgs, inv_check_col(raw$ProdRate, "Production rate P", ids))
        bad <- !is.na(raw$ProdRate) & !is.na(raw$Demand) & raw$ProdRate <= raw$Demand & raw$ProdRate > 0
        if (any(bad)) msgs <- c(msgs, sprintf("The production rate P must be larger than the demand (P <= demand for: %s).", inv_list_names(ids[bad])))
      }
      validate(need(length(msgs) == 0, paste(msgs, collapse = "\n")))
      list(it = data.frame(Item = ids, lambda = raw$Demand * cv$dem, c = raw$UnitCost, K = raw$OrderCost, h = raw$h,
                           tau = raw$LeadTime / cv$lt, P = raw$ProdRate * cv$dem, stringsAsFactors = FALSE),
           map = map)
    }

    mapping_note <- function(x) {
      if (is.null(x$map)) return(NULL)
      helpText("Columns used: ", paste(sprintf("%s = '%s'", names(x$map), x$map), collapse = ", "),
               ". Columns that are not in the file use the values typed on the left.")
    }

    item_picker <- function(p, items_fn) {
      renderUI({
        it <- items_fn()$it
        if (nrow(it) > 1) selectInput(ns(paste0(p, "_item")), "Show the details of item", choices = it$Item)
      })
    }
    selected_row <- function(p, it) {
      sel <- input[[paste0(p, "_item")]]
      if (is.null(sel)) return(1)
      i <- match(sel, it$Item)
      if (is.na(i)) 1 else i
    }

    # ============================================================
    # 2. EOQ AND REORDER POINT
    # ============================================================
    eoq_items <- reactive(get_items("eoq", TRUE, FALSE))
    output$eoq_note <- renderUI(mapping_note(eoq_items()))
    output$eoq_item_ui <- item_picker("eoq", eoq_items)

    eoq <- reactive({
      it <- eoq_items()$it; wd <- conv()$wd
      Q0 <- sqrt(2 * it$K * it$lambda / it$h)
      Qr <- pmax(ceiling(Q0 - 1e-9), 1)
      ex <- inv_eoq_at(it$lambda, it$K, it$h, it$tau, Q0)
      rd <- inv_eoq_at(it$lambda, it$K, it$h, it$tau, Qr)
      rd$R <- ceiling(rd$R - 1e-9)
      pol <- vapply(seq_len(nrow(it)), function(i) inv_eoq_sentence(Qr[i], rd$R[i], rd$n_way[i], rd$T[i], wd), "")
      list(it = it, Q0 = Q0, Qr = Qr, ex = ex, rd = rd, pol = pol, wd = wd)
    })

    eoq_policy <- reactive({
      e <- eoq(); it <- e$it
      data.frame(Item = it$Item, `Annual demand` = it$lambda, `Order cost K` = it$K, `Holding cost h` = it$h,
                 `Lead time (years)` = it$tau, `EOQ (exact)` = e$Q0, `Order quantity Q` = e$Qr,
                 `Orders per year` = e$rd$orders, `Time between orders (working days)` = e$rd$T * e$wd,
                 `Orders on the way` = e$rd$n_way, `Reorder point R` = e$rd$R,
                 `Annual ordering cost` = e$rd$order_cost, `Annual holding cost` = e$rd$hold_cost,
                 `Total annual cost` = e$rd$total, Policy = e$pol, check.names = FALSE, stringsAsFactors = FALSE)
    })
    register_downloads("eoq", eoq_policy, "eoq_policy_table")

    output$eoq_summary <- renderUI({
      e <- eoq(); i <- selected_row("eoq", e$it)
      x <- e$ex[i, ]; r <- e$rd[i, ]
      up <- 100 * (r$total / x$total - 1)
      share <- if (r$total > 0) 100 * r$order_cost / r$total else 50
      adv <- c(
        sprintf("At the EOQ the yearly ordering cost (%s) and holding cost (%s) are equal. After rounding up they are %s and %s.",
                inv_money(x$order_cost), inv_money(x$hold_cost), inv_money(r$order_cost), inv_money(r$hold_cost)),
        sprintf("Rounding Q up to %s units costs only %s%% more than the exact EOQ.", inv_fmt(r$Q), inv_fmt(max(up, 0), 2)),
        "The total cost is flat near the EOQ: an order size 25% bigger or smaller than Q costs only about 2.5% more, so you can round to a convenient pack or pallet size.",
        if (r$n_way > 0) sprintf("The lead time is longer than the time between orders, so %d order%s will already be on the way when you reorder. R is what is left on the shelf, not the total stock position.", r$n_way, if (r$n_way == 1) "" else "s"),
        if (r$T * e$wd < 2) "Orders are placed more often than every 2 working days. Check that the ordering cost K is realistic; if it is, consider a standing supply agreement.")
      tagList(
        tags$p(strong("Policy"), if (nrow(e$it) > 1) paste0(" (", e$it$Item[i], ")"), ": ", e$pol[i]),
        ux_box("good", "What this means", ux_bullets(adv)))
    })

    output$eoq_detail <- renderUI({
      e <- eoq(); i <- selected_row("eoq", e$it); wd <- e$wd
      x <- e$ex[i, ]; r <- e$rd[i, ]
      rows <- list(
        c("Order quantity Q", inv_fmt(x$Q), inv_fmt(r$Q)),
        c("Number of orders per year \u03bb/Q", inv_fmt(x$orders), inv_fmt(r$orders)),
        c("Time between orders T = Q/\u03bb", inv_time_text(x$T, wd), inv_time_text(r$T, wd)),
        c("Lead time \u03c4", inv_time_text(e$it$tau[i], wd), inv_time_text(e$it$tau[i], wd)),
        c("Orders already on the way (whole cycles in \u03c4)", as.character(x$n_way), as.character(r$n_way)),
        c("Reorder point R", inv_fmt(x$R), inv_fmt(r$R)),
        c("Annual ordering cost K\u03bb/Q", inv_money(x$order_cost), inv_money(r$order_cost)),
        c("Annual holding cost hQ/2", inv_money(x$hold_cost), inv_money(r$hold_cost)),
        c("Total annual cost (ordering + holding)", inv_money(x$total), inv_money(r$total)))
      df <- data.frame(do.call(rbind, rows), stringsAsFactors = FALSE)
      names(df) <- c("Measure", "Exact EOQ", "Policy (rounded up)")
      bg <- matrix(NA_character_, nrow(df), 3); bg[, 3] <- GREEN
      tagList(inv_html(df, bg, bold_rows = nrow(df)),
              helpText("The purchase cost \u03bbc is not included: it does not depend on Q.",
                       "When the lead time is longer than the cycle time, R is computed from the fractional part of \u03c4/T."))
    })

    output$eoq_policy <- renderUI({
      d <- eoq_policy()
      inv_html(d[, setdiff(names(d), "Lead time (years)")], left_cols = c(1, ncol(d) - 1), nowrap = TRUE)
    })

    output$eoq_plot <- renderPlot({
      e <- eoq(); i <- selected_row("eoq", e$it)
      inv_plot_eoq(e$Qr[i], e$rd$R[i], e$it$lambda[i], e$it$tau[i], e$rd$n_way[i], e$wd)
    })

    # ============================================================
    # 3. EPQ
    # ============================================================
    epq_items <- reactive(get_items("epq", FALSE, TRUE))
    output$epq_note <- renderUI(mapping_note(epq_items()))
    output$epq_item_ui <- item_picker("epq", epq_items)

    epq <- reactive({
      it <- epq_items()$it; wd <- conv()$wd
      hp <- it$h * (1 - it$lambda / it$P)
      Q0 <- sqrt(2 * it$K * it$lambda / hp)
      Qr <- pmax(ceiling(Q0 - 1e-9), 1)
      ex <- inv_epq_at(it$lambda, it$P, it$K, it$h, Q0)
      rd <- inv_epq_at(it$lambda, it$P, it$K, it$h, Qr)
      rd$H <- ceiling(rd$H - 1e-9)
      pol <- vapply(seq_len(nrow(it)), function(i) inv_epq_sentence(Qr[i], rd$T1[i], rd$T2[i], rd$T[i], rd$H[i], wd), "")
      list(it = it, hp = hp, Q0 = Q0, Qr = Qr, ex = ex, rd = rd, pol = pol, wd = wd)
    })

    epq_policy <- reactive({
      e <- epq(); it <- e$it
      data.frame(Item = it$Item, `Annual demand` = it$lambda, `Production rate P (per year)` = it$P,
                 `Setup cost K` = it$K, `Holding cost h` = it$h, `Modified holding cost h'` = e$hp,
                 `Lot size (exact)` = e$Q0, `Lot size Q` = e$Qr, `Cycle time (working days)` = e$rd$T * e$wd,
                 `Uptime (working days)` = e$rd$T1 * e$wd, `Downtime (working days)` = e$rd$T2 * e$wd,
                 `Maximum inventory H` = e$rd$H, `Annual setup cost` = e$rd$setup_cost,
                 `Annual holding cost` = e$rd$hold_cost, `Total annual cost` = e$rd$total,
                 Policy = e$pol, check.names = FALSE, stringsAsFactors = FALSE)
    })
    register_downloads("epq", epq_policy, "epq_policy_table")

    output$epq_summary <- renderUI({
      e <- epq(); i <- selected_row("epq", e$it)
      x <- e$ex[i, ]; r <- e$rd[i, ]
      u <- e$it$lambda[i] / e$it$P[i]
      Qeoq <- x$Q * sqrt(1 - u)
      adv <- c(
        sprintf("The machine is busy %.0f%% of the time (demand / production rate).", 100 * u),
        if (u > 0.85) "The machine is almost fully used. Any breakdown or extra demand will cause shortages: consider more capacity or overtime."
        else if (u < 0.3) "The machine is idle most of the time. The extra capacity can be used for other products."
        else NULL,
        sprintf("Because production is gradual, the lot size (%s) is larger than the ordinary EOQ (%s) would be (about %.0f%% larger).",
                inv_fmt(x$Q), inv_fmt(Qeoq), 100 * (x$Q / Qeoq - 1)),
        sprintf("The highest stock is only %s units (not %s) because units are used up while the lot is still being produced.",
                inv_fmt(r$H), inv_fmt(r$Q)))
      tagList(
        tags$p(strong("Policy"), if (nrow(e$it) > 1) paste0(" (", e$it$Item[i], ")"), ": ", e$pol[i]),
        ux_box("good", "What this means", ux_bullets(adv)))
    })

    output$epq_detail <- renderUI({
      e <- epq(); i <- selected_row("epq", e$it); wd <- e$wd
      x <- e$ex[i, ]; r <- e$rd[i, ]
      rows <- list(
        c("Modified holding cost h' = h(1 \u2212 \u03bb/P)", inv_money(e$hp[i]), inv_money(e$hp[i])),
        c("Lot size Q", inv_fmt(x$Q), inv_fmt(r$Q)),
        c("Cycle time T = Q/\u03bb", inv_time_text(x$T, wd), inv_time_text(r$T, wd)),
        c("Uptime T\u2081 = Q/P", inv_time_text(x$T1, wd), inv_time_text(r$T1, wd)),
        c("Downtime T\u2082 = T \u2212 T\u2081", inv_time_text(x$T2, wd), inv_time_text(r$T2, wd)),
        c("Maximum inventory H = Q(1 \u2212 \u03bb/P)", inv_fmt(x$H), inv_fmt(r$H)),
        c("Annual setup cost K\u03bb/Q", inv_money(x$setup_cost), inv_money(r$setup_cost)),
        c("Annual holding cost h'Q/2", inv_money(x$hold_cost), inv_money(r$hold_cost)),
        c("Total annual cost", inv_money(x$total), inv_money(r$total)))
      df <- data.frame(do.call(rbind, rows), stringsAsFactors = FALSE)
      names(df) <- c("Measure", "Exact", "Policy (rounded up)")
      bg <- matrix(NA_character_, nrow(df), 3); bg[, 3] <- GREEN
      tagList(inv_html(df, bg, bold_rows = nrow(df)),
              helpText(sprintf("The machine produces during %.0f%% of the time (\u03bb/P).", 100 * e$it$lambda[i] / e$it$P[i]),
                       "The purchase / production cost \u03bbc is not included: it does not depend on Q."))
    })

    output$epq_policy <- renderUI({
      d <- epq_policy()
      inv_html(d, left_cols = c(1, ncol(d)), nowrap = TRUE)
    })

    output$epq_plot <- renderPlot({
      e <- epq(); i <- selected_row("epq", e$it)
      inv_plot_epq(e$Qr[i], e$it$lambda[i], e$it$P[i], e$wd)
    })

    # ============================================================
    # 4. ALL-UNITS QUANTITY DISCOUNT
    # ============================================================
    qd <- reactive({
      cv <- conv()
      lam <- input$qd_dem; K <- input$qd_K
      chk <- function(v) is.numeric(v) && length(v) == 1 && !is.na(v)
      validate(need(chk(lam) && lam > 0, "Demand must be a positive number."),
               need(chk(K) && K > 0, "The order cost K must be a positive number."))
      if (input$qd_hmode == "I") {
        validate(need(chk(input$qd_I) && input$qd_I > 0, "The interest rate I must be a positive number."))
        hv <- input$qd_I / 100
      } else {
        validate(need(chk(input$qd_h) && input$qd_h > 0, "The holding cost h must be a positive number."))
        hv <- input$qd_h
      }
      b <- inv_try(inv_parse_breaks(input$qd_breaks))
      lam_y <- lam * cv$dem
      d <- inv_discount(b, lam_y, K, input$qd_hmode, hv)
      validate(need(any(!is.na(d$Q)), "No price has a usable order quantity. Check the price breaks."))
      list(d = d, lam = lam_y, K = K, wd = cv$wd, best = which.min(ifelse(is.na(d$Q), Inf, d$Total)))
    })

    qd_out <- reactive({
      x <- qd(); d <- x$d
      data.frame(`Unit price` = d$UnitPrice, `From quantity` = d$MinQty, `Up to (not including)` = d$MaxQty,
                 `Holding cost h` = d$h, EOQ = d$EOQ, `EOQ realizable?` = d$Realizable,
                 `Candidate Q (exact)` = d$Candidate, `Candidate Q (rounded up)` = d$Q,
                 `Annual purchase cost` = d$Purchase, `Annual ordering cost` = d$Ordering,
                 `Annual holding cost` = d$Holding, `Total annual cost` = d$Total,
                 Best = ifelse(seq_len(nrow(d)) == x$best, "BEST", ""), check.names = FALSE, stringsAsFactors = FALSE)
    })
    register_downloads("qd", qd_out, "quantity_discount_table")

    output$qd_summary <- renderUI({
      x <- qd(); d <- x$d[x$best, ]
      base <- x$d[1, ]
      adv <- c(
        if (x$best != 1 && !is.na(base$Total))
          sprintf("Taking the discount saves %s per year (%.1f%%) compared with the best policy at the normal price of %s.",
                  inv_money(base$Total - d$Total), 100 * (base$Total - d$Total) / base$Total, inv_money(base$UnitPrice))
        else if (x$best == 1) "The normal price is already the best: the discounts are not big enough to pay for the extra stock.",
        if (d$Q > 0.5 * x$lam) sprintf("The best order (%s units) is more than half of the yearly demand. Check storage space, cash and the shelf life before you accept it.", inv_fmt(d$Q)),
        if (!is.na(d$EOQ) && d$Q > d$EOQ * 1.5) "The best order is far above the EOQ of this price: the saving comes from the cheaper price, not from lower ordering and holding costs.",
        sprintf("Purchase cost is %.0f%% of the total cost, so the unit price matters more than the order size here.", 100 * d$Purchase / d$Total))
      tagList(
        tags$p(strong("Policy: "), sprintf("Order %s units each time at the price of %s per unit; this happens about %s times a year (every %s). The total annual cost is %s (purchase %s + ordering %s + holding %s).",
                                           inv_fmt(d$Q), inv_money(d$UnitPrice), inv_fmt(x$lam / d$Q, 1), inv_time_text(d$Q / x$lam, x$wd),
                                           inv_money(d$Total), inv_money(d$Purchase), inv_money(d$Ordering), inv_money(d$Holding))),
        ux_box("good", "What this means", ux_bullets(adv)))
    })

    output$qd_table <- renderUI({
      x <- qd(); d <- x$d
      shown <- data.frame(
        `Unit price` = inv_money(d$UnitPrice),
        Range = ifelse(is.finite(d$MaxQty), sprintf("%s to %s", inv_fmt(d$MinQty), inv_fmt(d$MaxQty - 1)),
                       sprintf("%s and more", inv_fmt(d$MinQty))),
        EOQ = inv_fmt(d$EOQ), `Realizable?` = d$Realizable,
        `Candidate Q` = inv_fmt(d$Candidate), `Candidate Q (rounded up)` = inv_fmt(d$Q),
        Purchase = inv_money(d$Purchase), Ordering = inv_money(d$Ordering),
        Holding = inv_money(d$Holding), `Total annual cost` = inv_money(d$Total),
        check.names = FALSE, stringsAsFactors = FALSE)
      shown[is.na(d$Q), c("Purchase", "Ordering", "Holding", "Total annual cost", "Candidate Q (rounded up)")] <- ""
      bg <- matrix(NA_character_, nrow(shown), ncol(shown)); bg[x$best, ] <- GREEN
      tagList(inv_html(shown, bg, left_cols = c(2, 4)),
              helpText("Realizable = the EOQ lies inside the quantity range of its price.",
                       "If the EOQ is too small, the lower limit of the range is the candidate; if it is too large, the price is skipped.",
                       "Total annual cost includes the purchase cost."))
    })

    output$qd_plot <- renderPlot({
      x <- qd(); inv_plot_discount(x$d, x$lam, x$K)
    })

    # ============================================================
    # 5. SINGLE PERIOD (NEWSVENDOR)
    # ============================================================
    nv_table <- reactive({
      if (input$nv_src == "file") {
        f <- input$nv_file
        validate(need(!is.null(f), "Upload a demand table, or choose 'Type it here'."))
        inv_try(inv_parse_discrete(inv_read_file(f$datapath, f$name)))
      } else {
        t <- inv_try(inv_parse_two(input$nv_tab, "Demand table", c("Demand", "Probability")))
        inv_try(inv_parse_discrete(t))
      }
    })

    nv <- reactive({
      chk <- function(v) is.numeric(v) && length(v) == 1 && !is.na(v)
      validate(need(chk(input$nv_c) && chk(input$nv_r) && chk(input$nv_v), "Enter the unit cost, the selling price and the salvage value."),
               need(input$nv_c >= 0 && input$nv_r >= 0 && input$nv_v >= 0, "Cost, price and salvage value cannot be negative."))
      g <- if (chk(input$nv_g)) input$nv_g else 0
      u <- if (chk(input$nv_u)) input$nv_u else 0
      validate(need(g >= 0, "The penalty cost cannot be negative."), need(u >= 0, "The starting inventory cannot be negative."))
      co <- input$nv_c - input$nv_v
      cu <- input$nv_r - input$nv_c + g
      validate(need(co > 0, "The overage cost c \u2212 v must be positive: the salvage value must be lower than the unit cost."),
               need(cu > 0, "The underage cost r \u2212 c + g must be positive: the selling price must be higher than the unit cost (or add a penalty cost)."))
      CR <- cu / (cu + co)
      if (input$nv_dist == "normal") {
        validate(need(chk(input$nv_mu) && chk(input$nv_sd), "Enter the mean and the standard deviation."),
                 need(input$nv_mu >= 0, "The mean demand cannot be negative."),
                 need(input$nv_sd > 0, "The standard deviation must be greater than zero."))
        z <- qnorm(CR); Qexact <- max(0, input$nv_mu + z * input$nv_sd); Qr <- ceiling(Qexact - 1e-9)
        ex <- inv_nv_normal(Qexact, input$nv_mu, input$nv_sd, co, cu)
        rd <- inv_nv_normal(Qr, input$nv_mu, input$nv_sd, co, cu)
        list(type = "normal", co = co, cu = cu, CR = CR, z = z, mu = input$nv_mu, sigma = input$nv_sd, u = u,
             Qexact = Qexact, Qstar = Qr, ex = ex, rd = rd, cost_at_Qstar = rd$cost)
      } else {
        t <- nv_table()
        Q <- t$d[which(vapply(t$d, function(q) sum(t$p[t$d <= q + 1e-9]), 0) >= CR - 1e-9)[1]]
        rd <- inv_nv_discrete(Q, t$d, t$p, co, cu)
        list(type = "discrete", co = co, cu = cu, CR = CR, d = t$d, p = t$p, note = t$note, u = u,
             Qstar = Q, rd = rd, cost_at_Qstar = rd$cost)
      }
    })

    output$nv_summary <- renderUI({
      x <- nv(); ord <- max(x$Qstar - x$u, 0)
      mean_d <- if (x$type == "normal") x$mu else sum(x$d * x$p)
      adv <- c(
        sprintf("The critical ratio is %.1f%%: a unit that stays unsold costs %s, a unit you are short of costs %s in lost profit, so the best plan accepts about a %.1f%% chance of running out.",
                100 * x$CR, inv_money(x$co), inv_money(x$cu), 100 * (1 - x$rd$F)),
        sprintf("Q* (%s) is %s the average demand (%s): %s.", inv_fmt(x$Qstar), if (x$Qstar > mean_d) "above" else if (x$Qstar < mean_d) "below" else "equal to",
                inv_fmt(mean_d, 1), if (x$cu > x$co) "being short costs more than having leftovers, so it pays to stock extra" else "leftovers cost more than shortages, so it pays to stock less"),
        sprintf("On average you will have %s units left over and be short by %s units.", inv_fmt(x$rd$over, 1), inv_fmt(x$rd$short, 1)),
        if (x$u >= x$Qstar) "You already have at least Q* units: do not order.")
      tagList(
        tags$p(strong("Policy: "),
               sprintf("Stock up to %s units. %s This meets all demand with probability %.1f%%; the expected cost of leftovers and shortages is %s.",
                       inv_fmt(x$Qstar),
                       if (x$u > 0) sprintf("You already have %s units, so order %s.", inv_fmt(x$u), inv_fmt(ord)) else "With no starting stock, order that amount.",
                       100 * x$rd$F, inv_money(x$rd$cost)),
               if (x$type == "discrete" && nzchar(x$note)) em(x$note)),
        ux_box("good", "What this means", ux_bullets(adv)))
    })

    output$nv_table <- renderUI({
      x <- nv(); ord <- max(x$Qstar - x$u, 0)
      if (x$type == "normal") {
        rows <- list(
          c("Overage cost co = c \u2212 v", inv_money(x$co), inv_money(x$co)),
          c("Underage cost cu = r \u2212 c + g", inv_money(x$cu), inv_money(x$cu)),
          c("Critical ratio cu / (cu + co)", sprintf("%.4f", x$CR), sprintf("%.4f", x$CR)),
          c("z with F(z) = critical ratio", sprintf("%.3f", x$z), sprintf("%.3f", x$z)),
          c("Order-up-to level Q* = \u03bc + z\u03c3", inv_fmt(x$Qexact), inv_fmt(x$Qstar)),
          c("Probability that all demand is met F(Q*)", sprintf("%.1f%%", 100 * x$ex$F), sprintf("%.1f%%", 100 * x$rd$F)),
          c("Expected leftover units", inv_fmt(x$ex$over), inv_fmt(x$rd$over)),
          c("Expected units short", inv_fmt(x$ex$short), inv_fmt(x$rd$short)),
          c("Expected cost co\u00b7leftover + cu\u00b7short", inv_money(x$ex$cost), inv_money(x$rd$cost)),
          c(sprintf("Units to order (starting inventory u = %s)", inv_fmt(x$u)), inv_fmt(max(x$Qexact - x$u, 0)), inv_fmt(ord)))
        df <- data.frame(do.call(rbind, rows), stringsAsFactors = FALSE)
        names(df) <- c("Measure", "Exact", "Policy (rounded up)")
        bg <- matrix(NA_character_, nrow(df), 3); bg[, 3] <- GREEN
        tagList(inv_html(df, bg), helpText("The exact Q* is the continuous solution; the policy uses the next whole unit."))
      } else {
        rows <- list(
          c("Overage cost co = c \u2212 v", inv_money(x$co)),
          c("Underage cost cu = r \u2212 c + g", inv_money(x$cu)),
          c("Critical ratio cu / (cu + co)", sprintf("%.4f", x$CR)),
          c("Order-up-to level Q* (smallest Q with F(Q) \u2265 critical ratio)", inv_fmt(x$Qstar)),
          c("F(Q*) = probability that all demand is met", sprintf("%.1f%%", 100 * x$rd$F)),
          c("Expected leftover units", inv_fmt(x$rd$over)),
          c("Expected units short", inv_fmt(x$rd$short)),
          c("Expected cost co\u00b7leftover + cu\u00b7short", inv_money(x$rd$cost)),
          c(sprintf("Units to order (starting inventory u = %s)", inv_fmt(x$u)), inv_fmt(ord)))
        df <- data.frame(do.call(rbind, rows), stringsAsFactors = FALSE)
        names(df) <- c("Measure", "Value")
        inv_html(df)
      }
    })

    output$nv_plot <- renderPlot(inv_plot_newsvendor(nv()))
  })
}
