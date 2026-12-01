# Name the type of chart, e.g. "Scatter plot with trend line"
chart_type <- function(p) {
  names_lookup <- c(
    point = "Scatter plot", jitter = "Scatter plot", count = "Scatter plot",
    line = "Line chart", path = "Line chart", step = "Step chart",
    bar = "Bar chart", col = "Bar chart", histogram = "Histogram",
    density = "Density plot", boxplot = "Box plot", violin = "Violin plot",
    area = "Area chart", tile = "Heatmap", raster = "Heatmap",
    text = "Text labels", label = "Text labels"
  )
  extras_lookup <- c(smooth = "trend line", text = "labels", label = "labels",
                     hline = "reference line", vline = "reference line",
                     abline = "reference line", errorbar = "error bars",
                     ribbon = "shaded band", rug = "rug marks")

  geoms <- vapply(p$layers, function(l) {
    g <- tolower(sub("^Geom", "", class(l$geom)[1]))
    s <- tolower(sub("^Stat", "", class(l$stat)[1]))
    if (g == "bar" && s == "bin") "histogram" else g
  }, character(1))
  if (length(geoms) == 0) return("Empty plot")

  main_i <- which(geoms %in% names(names_lookup))[1]
  if (is.na(main_i)) {
    main <- if (geoms[1] == "smooth") "Trend line" else
      paste0(toupper(substring(geoms[1], 1, 1)), substring(geoms[1], 2), " chart")
    main_i <- 1
  } else {
    main <- names_lookup[[geoms[main_i]]]
  }
  if (class(p$coordinates)[1] == "CoordPolar" && main == "Bar chart") main <- "Pie chart"

  # Bars split by a fill colour: stacked, side by side, or proportions
  if (main == "Bar chart") {
    l <- p$layers[[main_i]]
    if ("fill" %in% names(c(p$mapping, l$mapping)) &&
        !identical(rlang::as_label(c(p$mapping, l$mapping)$fill),
                   rlang::as_label(c(p$mapping, l$mapping)$x))) {
      pos <- tolower(sub("^Position", "", class(l$position)[1]))
      main <- switch(pos, stack = "Stacked bar chart", dodge = "Grouped bar chart",
                     dodge2 = "Grouped bar chart", fill = "Proportional bar chart", main)
    }
  }
  if (class(p$coordinates)[1] == "CoordFlip") main <- paste0(main, " (sideways)")

  extras <- unique(extras_lookup[intersect(geoms[-main_i], names(extras_lookup))])
  title <- main
  if (length(extras) > 0) title <- paste0(title, " with ", paste(extras, collapse = " and "))
  if (!inherits(p$facet, "FacetNull")) title <- paste0(title, ", split into panels")
  title
}
