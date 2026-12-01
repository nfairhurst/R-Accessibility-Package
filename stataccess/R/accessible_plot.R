
#' Make Plots Accessible
#'
#' Adds Braille-friendly text and colorblind-friendly colors.
#'
#' @param plot A ggplot object.
#' @param text Description of the plot.
#' @param mode "braille", "colorblind", or "both".
#' @param colour_type "discrete" or "continuous".
#' @param open_text Open the text in RStudio if TRUE.
#' @return An updated ggplot.
#' @export

accessible_plot <- function(plot, text = NULL, mode = "both",
                            colour_type = "discrete",
                            open_text = FALSE) {

  # Check plot
  if (!inherits(plot, "ggplot")) {
    stop("'plot' must be a ggplot object.")
  }

  # Check options
  mode <- match.arg(mode, c("both", "braille", "colorblind"))
  colour_type <- match.arg(colour_type, c("discrete", "continuous"))

  if (!is.logical(open_text) || length(open_text) != 1 ||
      is.na(open_text)) {
    stop("'open_text' must be TRUE or FALSE.")
  }

  # Braille text
  if (mode %in% c("both", "braille")) {

    if (is.null(text)) {
      text <- ggplot2::get_alt_text(plot)
    }

    if (!is.character(text) || length(text) != 1 ||
        is.na(text) || !nzchar(trimws(text))) {
      stop("Provide non-empty text for Braille mode.")
    }

    plot <- plot + ggplot2::labs(alt = text)
    cat(text, "\n", sep = "")

    # Open text only if requested
    if (open_text) {

      if (interactive() &&
          requireNamespace("rstudioapi", quietly = TRUE) &&
          rstudioapi::isAvailable()) {

        text_file <- tempfile(fileext = ".txt")
        writeLines(text, text_file)
        rstudioapi::navigateToFile(text_file)

      } else {
        warning("Opening text requires RStudio and rstudioapi.")
      }
    }
  }

  # Colorblind colors
  if (mode %in% c("both", "colorblind")) {

    if (colour_type == "discrete") {
      plot <- plot +
        ggplot2::scale_colour_viridis_d(option = "E") +
        ggplot2::scale_fill_viridis_d(option = "E")
    } else {
      plot <- plot +
        ggplot2::scale_colour_viridis_c(option = "E") +
        ggplot2::scale_fill_viridis_c(option = "E")
    }
  }

  return(plot)
}
