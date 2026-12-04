
#' Make Plots Accessible
#'
#' Adds Braille-friendly text and colorblind-friendly colors.
#'
#' @param plot A ggplot object.
#' @param text Description of the plot.
#' @param mode "braille", "colorblind", or "both".
#' @param colour_type "discrete" or "continuous".
#' @return An updated ggplot.
#' @export

accessible_plot <- function(plot, text = NULL, mode = "both",
                            colour_type = "discrete") {

  # Check that the plot is a ggplot
  if (!inherits(plot, "ggplot")) {
    stop("'plot' must be a ggplot object.")
  }

  # Check the selected modes
  mode <- match.arg(mode, c("both", "braille", "colorblind"))
  colour_type <- match.arg(colour_type, c("discrete", "continuous"))

  # Add Braille-compatible text
  if (mode %in% c("both", "braille")) {

    if (is.null(text)) {
      text <- ggplot2::get_alt_text(plot)
    }

    if (!is.character(text) || length(text) != 1 ||
        is.na(text) || !nzchar(trimws(text))) {
      stop("Provide non-empty text for Braille mode.")
    }

    # Attach the description to the plot
    plot <- plot + ggplot2::labs(alt = text)

    # Display the description in the Console
    cat(text, "\n", sep = "")
  }

  # Apply colorblind-friendly colors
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
