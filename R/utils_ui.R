# ══════════════════════════════════════════════════════════════════════════════
# utils_ui.R
# Reusable Shiny / bslib UI building blocks.
# All helpers are pure functions — no server-side dependencies.
#
# Adding a new tab:
#   1.  Create R/mod_mytab.R with mod_mytab_ui() and mod_mytab_server()
#   2.  In mod_mytab_ui() use tab_layout() / two_panel_tab() below
#   3.  Add mod_mytab_ui("mytab") to app_ui.R
#   4.  Add mod_mytab_server("mytab", app_data_r) to app.R
# ══════════════════════════════════════════════════════════════════════════════


# ── Cards ─────────────────────────────────────────────────────────────────────

#' A bslib card with a header and a loading spinner on its content
#'
#' @param header     String shown in the card header.
#' @param output_el  Any Shiny output element (plotOutput, uiOutput, etc.).
#' @return A bslib card.
spinner_card <- function(header, output_el) {
  card(
    card_header(header),
    withSpinner(output_el, color = "#048A81", type = 4, size = 0.7)
  )
}


# ── Download buttons ──────────────────────────────────────────────────────────

#' Standard plot + table download button pair for a module sidebar
#'
#' @param ns          The module namespace function.
#' @param plot_label  Label for the plot download button.
#' @param table_label Label for the table download button.
#' @return A tagList.
download_buttons <- function(ns,
                              plot_label  = "Download Plot",
                              table_label = "Download Table") {
  tagList(
    hr(),
    downloadButton(ns("dl_plot"),  plot_label,
                   class = "btn-sm btn-outline-primary w-100"),
    br(), br(),
    downloadButton(ns("dl_table"), table_label,
                   class = "btn-sm btn-outline-secondary w-100")
  )
}


# ── Tab layouts ───────────────────────────────────────────────────────────────

#' Standard nav_panel with a 260 px sidebar and arbitrary main content
#'
#' @param title            Tab title string.
#' @param icon_name        Font Awesome icon name (no "fa-" prefix).
#' @param sidebar_contents UI elements for the sidebar (a tagList or bare calls).
#' @param main_contents    UI elements for the main area.
#' @param sidebar_width    Width in pixels (default 260).
#' @return A bslib nav_panel.
tab_layout <- function(title, icon_name, sidebar_contents, main_contents,
                       sidebar_width = 260, fillable = FALSE) {
  nav_panel(
    title = title,
    icon  = icon(icon_name),
    layout_sidebar(
      fillable = fillable,
      sidebar  = sidebar(width = sidebar_width, title = "Options",
                         sidebar_contents),
      main_contents
    )
  )
}


#' Two-panel tab: plot card on the left, summary card on the right
#'
#' The most common module layout. Wraps tab_layout() + layout_columns() +
#' two spinner_card() calls.
#'
#' @param title            Tab title string.
#' @param icon_name        Font Awesome icon name.
#' @param sidebar_contents UI elements for the sidebar.
#' @param left_header      Card header for the left (plot) panel.
#' @param left_output      Shiny output element for the left panel.
#' @param right_header     Card header for the right (table/summary) panel.
#' @param right_output     Shiny output element for the right panel.
#' @param col_widths       Integer vector of Bootstrap column widths (must sum to 12).
#' @return A bslib nav_panel.
two_panel_tab <- function(title, icon_name, sidebar_contents,
                           left_header,  left_output,
                           right_header, right_output,
                           col_widths = c(7, 5)) {
  tab_layout(
    title            = title,
    icon_name        = icon_name,
    sidebar_contents = sidebar_contents,
    main_contents    = layout_columns(
      col_widths = col_widths,
      spinner_card(left_header,  left_output),
      spinner_card(right_header, right_output)
    )
  )
}
