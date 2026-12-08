

#function prints recap in console when viewer = FALSE arugment in main function
#arugment steps variable = the title, and if title exists
print_recap <- function(steps, title = NULL) {
  width <- max(40, getOption("width") - 2)#places and checks R console maxwidth -2 and ensures no smaller than 40
  if (!is.null(title)) cat("\n", toupper(title), "\n", sep = "")#if heading print with capital
  cat("\nPlot recap\n", strrep("-", 10), "\n\n", sep = "")#prints plot recap with ---- line
  for (i in seq_along(steps)) {#loops through each sentence one by one
    lines <- strwrap(steps[i], width = width - 4)#breaks sentences in half if too long for console
    cat(sprintf("%2d. ", i), lines[1], "\n", sep = "")#prints first line and number and adding space to single digits
    #if sentence needed more space next line with 4 space indentations
    if (length(lines) > 1) cat(paste0("    ", lines[-1], "\n"), sep = "")
    cat("\n")
  }
}

#creates html webpage with heading, plot, and recap text in large font
#then opens it up in R studio viewer
#arguments recap sentences, the plot, title, font size, white text on black true false
view_recap <- function(steps, p = NULL, title = NULL, font_size = 22, dark = FALSE) {
  #replaces &, <,> with html appropriate code
  esc <- function(x) {
    x <- gsub("&", "&amp;", x, fixed = TRUE)
    x <- gsub("<", "&lt;", x, fixed = TRUE)
    gsub(">", "&gt;", x, fixed = TRUE)
  }
  bg <- if (dark) "#000000" else "#FFFFFF"#background color
  fg <- if (dark) "#FFFFFF" else "#000000"#text color

  #plot picture
  img <- ""#starts empty
  if (!is.null(p)) {
    ggplot2::ggsave(file.path(tempdir(), "plot_recap.png"), p,#draws plot into .png file in temp folder
                    width = 8, height = 5, dpi = 150)
    #instructions to show picture in html page
    img <- "<img src='plot_recap.png' alt='The plot described below' style='width:100%;max-width:900px;'>"
  }
  #html code for page creation
  html <- paste0(
    "<!DOCTYPE html><html lang='en'><head><meta charset='utf-8'>",
    "<title>Plot recap</title><style>",
    "body{font-family:Verdana,Arial,sans-serif;font-size:", font_size, "px;",
    "line-height:1.6;background:", bg, ";color:", fg, ";",
    "max-width:45em;margin:1.5em auto;padding:0 1em;}",
    "h1{font-size:2em;font-weight:bold;margin-bottom:0.5em;}",
    "h2{font-size:1.3em;}",
    "li{margin-bottom:0.8em;}</style></head><body>",
    if (!is.null(title)) paste0("<h1>", esc(title), "</h1>") else "",#if heading use <h1>
    img, "<h2>Plot recap</h2><ol>",
    paste0("<li>", esc(steps), "</li>", collapse = ""),#turns sentence into list item
    "</ol></body></html>"
  )
  path <- file.path(tempdir(), "plot_recap.html")#where the page is saved
  writeLines(html, path)#writes the text into file
  viewer <- getOption("viewer")#retrieves option from Rstudio to open viewer
  if (!is.null(viewer)) viewer(path) else utils::browseURL(path)#opens viewer if in rstudio, outside Rstudio in a webbrowser
  invisible(path)#returns the filepath but not shown, can be used to save file.
}

#changes plot text size, 18 but can be changed
big_text <- function(p, size = 18) {
  p + ggplot2::theme(text = ggplot2::element_text(size = size))
}
