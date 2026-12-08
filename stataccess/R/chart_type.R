#helper function that creates name of the plot for heading
chart_type <- function(p) {
  names_lookup <- c(#vector of various plot names based on geom name
    point = "Scatter plot", jitter = "Scatter plot", count = "Scatter plot",
    line = "Line chart", path = "Line chart", step = "Step chart",
    bar = "Bar chart", col = "Bar chart", histogram = "Histogram",
    density = "Density plot", boxplot = "Box plot", violin = "Violin plot",
    area = "Area chart", tile = "Heatmap", raster = "Heatmap",
    text = "Text labels", label = "Text labels"
  )
  #table for layers for on top of the graph
  #output as graph + "with line, labels, etc."
  extras_lookup <- c(smooth = "trend line", text = "labels", label = "labels",
                     hline = "reference line", vline = "reference line",
                     abline = "reference line", errorbar = "error bars",
                     ribbon = "shaded band", rug = "rug marks")
  #tiny function runs for each layer and extracts information
  #example c("point", "smooth")
  geoms <- vapply(p$layers, function(l) {
    g <- tolower(sub("^Geom", "", class(l$geom)[1]))#geom name example bar
    s <- tolower(sub("^Stat", "", class(l$stat)[1]))#stat name example bin
    if (g == "bar" && s == "bin") "histogram" else g#ensures bar geom with bin stat is called a histogram
    #and not a bar chart
  }, character(1))# each info one piece of text
  if (length(geoms) == 0) return("Empty plot")# if no geom generic text that there is nothing plotted

  main_i <- which(geoms %in% names(names_lookup))[1]#checks which layer is the main layer
  #and places in variable main_i
  if (is.na(main_i)) {# if no main layer generic name used trendline or chart
    main <- if (geoms[1] == "smooth") "Trend line" else
      paste0(toupper(substring(geoms[1], 1, 1)), substring(geoms[1], 2), " chart")
    main_i <- 1
  } else {
    main <- names_lookup[[geoms[main_i]]]#uses chart name such as scatterplot
  }
  #If bar chart and polar coordinates uses Pie chart as descriptor
  if (class(p$coordinates)[1] == "CoordPolar" && main == "Bar chart") main <- "Pie chart"

  #for bar charts split by colour
  if (main == "Bar chart") {
    l <- p$layers[[main_i]]#if statement if there is foll colour and is it different from x column
    if ("fill" %in% names(c(p$mapping, l$mapping)) &&
        !identical(rlang::as_label(c(p$mapping, l$mapping)$fill),
                   rlang::as_label(c(p$mapping, l$mapping)$x))) {
      #if true bars are split into coloured groups
      pos <- tolower(sub("^Position", "", class(l$position)[1]))#position name
      #more precise descriptive text via switch
      main <- switch(pos, stack = "Stacked bar chart", dodge = "Grouped bar chart",
                     dodge2 = "Grouped bar chart", fill = "Proportional bar chart", main)
    }
  }
  #if coordinates are flipped in bar chart making it sideways
  if (class(p$coordinates)[1] == "CoordFlip") main <- paste0(main, " (sideways)")
  #organizes extra layers, first all layers expect main, names in extra tables, keeps layers in extras
  #looks up description, removes repeats
  extras <- unique(extras_lookup[intersect(geoms[-main_i], names(extras_lookup))])
  #builds the name and sentence output
  title <- main
  if (length(extras) > 0) title <- paste0(title, " with ", paste(extras, collapse = " and "))
  if (!inherits(p$facet, "FacetNull")) title <- paste0(title, ", split into panels")
  title#returns the title sentence
}
