# ══════════════════════════════════════════════════════════════════════════════
# utils_io.R
# File export helpers — PNG plots and Word documents.
# ══════════════════════════════════════════════════════════════════════════════

#' Save a single ggplot to PNG
#'
#' @param plot     A ggplot object.
#' @param filename Base filename (without extension; special chars are sanitised).
#' @param dir      Output directory (created if it doesn't exist).
#' @param width,height,dpi Passed to `ggsave()`.
#' @return Invisibly, the full output path.
save_plot <- function(plot, filename, dir = "plots/",
                      width = 9, height = 6, dpi = 300) {
  if (!dir.exists(dir)) dir.create(dir, recursive = TRUE)
  path <- file.path(dir, paste0(gsub("[^A-Za-z0-9_-]", "_", filename), ".png"))
  ggsave(path, plot = plot, width = width, height = height, dpi = dpi)
  message("Saved: ", path)
  invisible(path)
}

#' Save a named list of ggplots to PNG files
#'
#' @param plot_list Named list of ggplot objects.
#' @param ...       Passed to `save_plot()`.
#' @return Invisibly, the plot list.
save_plots <- function(plot_list, ...) {
  iwalk(plot_list, ~ save_plot(.x, .y, ...))
  invisible(plot_list)
}

#' Save a named list of plots to a zip, preserving folder structure
#'
#' Names of `plot_list` are treated as relative paths inside the zip, so
#' names like `"sex/by_completer.png"` produce a sub-folder called `sex/`.
#' Root-level names like `"unstratified.png"` sit at the top of the zip.
#'
#' @param plot_list Named list of ggplot objects.
#' @param zip_path  Destination zip file (absolute path provided by
#'                  Shiny's \code{downloadHandler} content function).
#' @param width,height,dpi Passed to \code{ggsave()}.
#' @return Invisibly, `zip_path`.
zip_plots <- function(plot_list, zip_path, width = 9, height = 6, dpi = 300) {
  tmp <- tempfile(pattern = "pfnc_zip_")
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)

  for (rel in names(plot_list)) {
    dest <- file.path(tmp, rel)
    dir.create(dirname(dest), showWarnings = FALSE, recursive = TRUE)
    ggsave(dest, plot = plot_list[[rel]], width = width, height = height, dpi = dpi)
  }

  old_wd <- getwd()
  on.exit(setwd(old_wd), add = TRUE)
  setwd(tmp)
  utils::zip(zipfile = zip_path, files = list.files(recursive = TRUE))
  invisible(zip_path)
}


#' Write flextables (and optionally ggplots) to a Word document
#'
#' @param table_list Named list of flextable objects (names become headings).
#' @param path       Output `.docx` path.
#' @param plot_list  Optional named list of ggplot objects (matched by name).
#' @param plot_width,plot_height Dimensions for embedded plots.
#' @return Invisibly, the output path.
save_doc <- function(table_list, path, plot_list = NULL,
                     plot_width = 6, plot_height = 4) {
  doc <- read_docx()
  iwalk(table_list, ~ {
    doc <<- doc |>
      body_add_par(.y, style = "heading 1") |>
      body_add_flextable(.x) |>
      body_add_par("")
    if (!is.null(plot_list) && .y %in% names(plot_list))
      doc <<- doc |>
        body_add_gg(
          plot_list[[.y]], width = plot_width, height = plot_height
        ) |>
        body_add_par("")
  })
  print(doc, target = path)
  message("Saved: ", path)
  invisible(path)
}
