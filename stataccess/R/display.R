# Print the recap in the console: wrapped lines, a blank line between steps
print_recap <- function(steps, title = NULL) {
  width <- max(40, getOption("width") - 2)
  if (!is.null(title)) cat("\n", toupper(title), "\n", sep = "")
  cat("\nPlot recap\n", strrep("-", 10), "\n\n", sep = "")
  for (i in seq_along(steps)) {
    lines <- strwrap(steps[i], width = width - 4)
    cat(sprintf("%2d. ", i), lines[1], "\n", sep = "")
    if (length(lines) > 1) cat(paste0("    ", lines[-1], "\n"), sep = "")
    cat("\n")
  }
}

# Show the recap as a large-text page in RStudio's Viewer pane (or a browser)
view_recap <- function(steps, p = NULL, title = NULL, font_size = 22, dark = FALSE) {
  esc <- function(x) {
    x <- gsub("&", "&amp;", x, fixed = TRUE)
    x <- gsub("<", "&lt;", x, fixed = TRUE)
    gsub(">", "&gt;", x, fixed = TRUE)
  }
  bg <- if (dark) "#000000" else "#FFFFFF"
  fg <- if (dark) "#FFFFFF" else "#000000"
  # Save the plot as a picture next to the page, so both show together
  img <- ""
  if (!is.null(p)) {
    ggplot2::ggsave(file.path(tempdir(), "plot_recap.png"), p,
                    width = 8, height = 5, dpi = 150)
    img <- "<img src='plot_recap.png' alt='The plot described below' style='width:100%;max-width:900px;'>"
  }
  html <- paste0(
    "<!DOCTYPE html><html lang='en'><head><meta charset='utf-8'>",
    "<title>Plot recap</title><style>",
    "body{font-family:Verdana,Arial,sans-serif;font-size:", font_size, "px;",
    "line-height:1.6;background:", bg, ";color:", fg, ";",
    "max-width:45em;margin:1.5em auto;padding:0 1em;}",
    "h1{font-size:2em;font-weight:bold;margin-bottom:0.5em;}",
    "h2{font-size:1.3em;}",
    "li{margin-bottom:0.8em;}</style></head><body>",
    if (!is.null(title)) paste0("<h1>", esc(title), "</h1>") else "",
    img, "<h2>Plot recap</h2><ol>",
    paste0("<li>", esc(steps), "</li>", collapse = ""),
    "</ol></body></html>"
  )
  path <- file.path(tempdir(), "plot_recap.html")
  writeLines(html, path)
  viewer <- getOption("viewer")
  if (!is.null(viewer)) viewer(path) else utils::browseURL(path)
  invisible(path)
}

# Make all the text in a plot bigger
big_text <- function(p, size = 18) {
  p + ggplot2::theme(text = ggplot2::element_text(size = size))
}
