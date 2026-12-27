# =====================================================================
#  SHARED LOOK AND FEEL  (File: R/ux_helpers.R)
#  - ux_theme() : Bootstrap theme for navbarPage(theme = ...)
#  - ux_css()   : small style sheet (boxes, cards)
#  - ux_box()   : coloured box for results, advice and warnings
#  All names start with "ux_" so they do not clash with other files.
#  No Shiny calls at the top level of this file (R/ may be sourced
#  before library(shiny)).
# =====================================================================

# (no extra theme package is used: everything is plain CSS, see ux_css())
ux_theme <- function() NULL

ux_css <- function() {
  shiny::tags$head(shiny::tags$style(shiny::HTML("
    body { background: #f4f7fa; }
    .navbar-default { background: #1f3a5f; border: none; border-radius: 0; box-shadow: 0 2px 6px rgba(0,0,0,.15); }
    .navbar-default .navbar-brand { color: #ffffff; font-weight: 700; letter-spacing: .3px; }
    .navbar-default .navbar-nav > li > a { color: #dbe6f3; font-weight: 600; }
    .navbar-default .navbar-nav > li > a:hover { color: #ffffff; background: rgba(255,255,255,.08); }
    .navbar-default .navbar-nav > .active > a, .navbar-default .navbar-nav > .active > a:hover,
    .navbar-default .navbar-nav > .open > a { color: #ffffff; background: #2f5d94; }
    .navbar-default .navbar-toggle { border-color: #dbe6f3; }
    .navbar-default .navbar-toggle .icon-bar { background: #dbe6f3; }
    .dropdown-menu > li > a { padding: 6px 18px; }
    .btn-default { border-radius: 6px; }
    .nav-tabs > li.active > a, .nav-tabs > li.active > a:hover { color: #1f3a5f; border-top: 3px solid #2f5d94; }
    .well { background: #ffffff; border: 1px solid #e3e8ee; border-radius: 8px; box-shadow: 0 1px 2px rgba(0,0,0,.04); }
    .nav-tabs > li > a { font-weight: 600; }
    h4 { font-weight: 700; margin-top: 18px; }
    table.table { background: #ffffff; }
    .ux-box { border-left: 5px solid #2c7be5; background: #eef5ff; border-radius: 6px;
              padding: 10px 14px; margin: 10px 0 14px 0; }
    .ux-box .ux-title { font-weight: 700; margin-bottom: 4px; }
    .ux-box ul { margin: 4px 0 2px 0; padding-left: 20px; }
    .ux-box p { margin: 0 0 4px 0; }
    .ux-good { border-left-color: #2e9e5b; background: #eaf7ef; }
    .ux-warn { border-left-color: #e08a00; background: #fff6e5; }
    .ux-bad  { border-left-color: #c62828; background: #fdecec; }
    .ux-tip  { border-left-color: #7b5cd6; background: #f3efff; }
    .ux-card { background: #fff; border: 1px solid #e3e8ee; border-radius: 10px; padding: 16px 18px;
               margin-bottom: 14px; box-shadow: 0 1px 3px rgba(0,0,0,.05); min-height: 130px; }
    .ux-card h4 { margin-top: 0; }
    .ux-hero { background: linear-gradient(120deg, #2c3e50, #3b6ea8); color: #fff; border-radius: 12px;
               padding: 26px 30px; margin: 6px 0 20px 0; }
    .ux-hero h2 { margin-top: 0; font-weight: 700; }
    .ux-best td { background: #e1f4e8 !important; font-weight: 700; }
  ")))
}

# kind: "info" (blue), "good" (green), "warn" (orange), "bad" (red), "tip" (purple)
ux_box <- function(kind = "info", title = NULL, ...) {
  shiny::div(class = paste("ux-box", paste0("ux-", kind)),
             if (!is.null(title)) shiny::div(class = "ux-title", title),
             ...)
}

# bullet list from a character vector (NULL when empty)
ux_bullets <- function(items) {
  items <- items[!is.na(items) & nzchar(items)]
  if (length(items) == 0) return(NULL)
  shiny::tags$ul(lapply(items, shiny::tags$li))
}
