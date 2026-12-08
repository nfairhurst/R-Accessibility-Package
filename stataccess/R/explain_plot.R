
#These are helper functions for explain_plot

#this block creates a function called plot_data
#which finds the dataset for the plot called in explain_plot
#p is the variable the plot is in
plot_data <- function(p) {
  if (is.data.frame(p$data)) return(p$data)#checks if the dataset is is a real data table and returns int
  for (l in p$layers) if (is.data.frame(l$data)) return(l$data)# this function runs if there is no
  #data table associated to the ggplot and instead loops through each layer of data and returns it
  NULL#returns NULL is nothing was found running the function
}

#this block creates a function called friendly_var
#It takes mappings from the ggplot and changes it into plain more descriptive language
#example: log(price) turns into the natural log of (price)
friendly_var <- function(expr_text) {
  inner <- sub("^[a-zA-Z_.]+\\((.*)\\)$", "\\1", expr_text)#checks text within a function
  #factor(input) turns into input
  fun   <- sub("\\(.*$", "", expr_text)#simplifies the function name factor(input) turns into factor
  if (inner == expr_text) return(expr_text)# if there was no function the text stays the same
  #switch statement turning found functions into plain and simple text.
  #Example sqrt turns into "the square root of input"
  switch(fun,
         factor       = paste0(inner, " (treated as categories)"),
         as.factor    = paste0(inner, " (treated as categories)"),
         as.character = paste0(inner, " (treated as categories)"),
         log          = paste0("the natural log of ", inner),
         log10        = paste0("the log (base 10) of ", inner),
         sqrt         = paste0("the square root of ", inner),
         reorder      = paste0(sub(",.*$", "", inner), " (reordered by ",
                               trimws(sub("^[^,]*,", "", inner)), ")"),#ensures spaces are removed
         paste0(expr_text, " (calculated)")# generic if none of the above functions match.
  )
}


#checks if mapped columns which will be colored numeric
#example a numeric number column like age is displayed via color gradiance
#while a column of objects receives a color for each individual object
is_numeric_var <- function(var, data) {
  #checks of column has turned into a category, or factor in R, if yes function ends returning false
  if (grepl("^(factor|as\\.factor|as\\.character)\\(", var)) return(FALSE)
  #if not checks if there is data, if column exists in the dataset, and if it holds numbers
  #returns true
  !is.null(data) && var %in% names(data) && is.numeric(data[[var]])
}

#function that describes each mapping in simpler language
#example ("colour", "class") turns into "each value of class gets its own colour"
friendly_mapping <- function(aes_name, var, data = NULL, flipped = FALSE) {
  is_num <- is_numeric_var(var, data)#checks if value is numeric or categorical
  v <- friendly_var(var)#uses friendly_var to assist with simplyfing language
  #example v <- factor(cyl) turns into "cyl (treated as categories)"
  #variables horiz vert used to ensure if ggplot is flipped = true that the
  #plain text output accounts for this.
  #example class goes on the vertical axis" vs. "class goes on the horizontal axis.
  horiz <- if (flipped) "vertical" else "horizontal"
  vert  <- if (flipped) "horizontal" else "vertical"
  #switch statement which creates simple text according to each mapping
  #example x turns into "input goes on the horizontal axis"
  switch(aes_name,
         x        = paste0(v, " goes on the ", horiz, " axis"),
         y        = paste0(v, " goes on the ", vert, " axis"),
         colour   = if (is_num) paste0("colour shifts along a gradient as ", v, " increases")
         else paste0("each value of ", v, " gets its own colour"),
         fill     = if (is_num) paste0("fill colour shifts along a gradient as ", v, " increases")
         else paste0("each value of ", v, " gets its own fill colour"),
         size     = paste0("larger values of ", v, " are drawn bigger"),
         alpha    = paste0("larger values of ", v, " are drawn less see-through"),
         shape    = paste0("each value of ", v, " gets its own symbol"),
         linetype = paste0("each value of ", v, " gets its own line style (solid, dashed, ...)"),
         group    = paste0("the data is grouped by ", v),
         label    = paste0("the text shown comes from ", v),
         weight   = paste0("each row counts in proportion to ", v),
         paste0(v, " controls ", aes_name)
  )
}

#turns mappings into complete phrase
#arguments are the mapping, data from the ggplot, wheter or not it is flipped, and if its a pie
describe_mappings <- function(mapping, data, flipped, pie = FALSE) {
  if (length(mapping) == 0) return(NULL)#if mapping is empty function ends and returns NULL
  #example if geom_point() is empty it does nothing with it
  m <- vapply(mapping, rlang::as_label, character(1))#turns each mapping into simple text x = "whatever x is"
  names(m)[names(m) == "color"] <- "colour"#ggplot can use both color and colour, for out functions use color is changed to color
  m <- m[!grepl('^".*"$', m)]#removes fixed text that is created for certain charts
  #example some pie charts come with x = "" which would remove the simple text generation
  if (length(m) == 0) return(NULL)#checks if mapping is empty after fixed text removed and returns NULL
  #calls friendly_mapping for simple text creation of mappings
  parts <- mapply(friendly_mapping, names(m), m, #mapply used to run two lists, one of the names and one of the columns to pair them
#example friendly_mapping("x", "displ")
                  MoreArgs = list(data = data, flipped = flipped))#ensures that the dataset and wheter or not ggplot is flipped variables
  #stay the same for each function call
  if (pie && "y" %in% names(m)) {#if statement for pie charts to ensure the horizontal value is used to create the size of the pie slices
    parts[names(m) == "y"] <- paste0("the size of each slice comes from ", friendly_var(m[["y"]]))
  }
  paste(parts, collapse = "; ")#joins all phrases with a ; between
}

#function that changes ggplot geoms into simple descriptive via lookup table, easy to add
#example jitter turns into "a scatter of points, nudged slightly so they don't overlap"
friendly_geom <- function(geom) {
  lookup <- c(
    point     = "a scatter of points, one per row of data",
    jitter    = "a scatter of points, nudged slightly so they don't overlap",
    smooth    = "a trend line summarising the overall pattern",
    line      = "a line connecting the data points from left to right",
    path      = "a line connecting the data points in the order they appear",
    step      = "a staircase line connecting the data points",
    bar       = "bars",
    col       = "bars whose heights are the data values",
    histogram = "a histogram",
    density   = "a smooth curve showing where values are most common",
    boxplot   = "box plots showing the spread of each group",
    violin    = "violin shapes showing where values are most common in each group",
    area      = "a filled area under a line",
    text      = "text labels",
    label     = "text labels in boxes",
    tile      = "a grid of coloured tiles",
    raster    = "a grid of coloured tiles",
    hline     = "a horizontal reference line",
    vline     = "a vertical reference line",
    abline    = "a straight reference line",
    errorbar  = "error bars",
    ribbon    = "a shaded band",
    rug       = "small tick marks along the axes, one per data point"
  )
  #checks if any geom used is within the lookup table, if not present a generic "a something layer" is used
  if (geom %in% names(lookup)) lookup[[geom]] else paste0("a ", geom, " layer")
}

#function that describes what calculations are being made via ggplot for graph accuracy
#arguement is a layer from loop in explain_plot, the main function
describe_stat <- function(l) {
  #changes the stat object to its class name, removes Stat, and lower casing it
  #example StatBin = bin, StatCount = count
  stat <- tolower(sub("^Stat", "", class(l$stat)[1]))
  sp <- l$stat_params#holds the stats setting example bin = 20, or count = 30
  #switch which turns each stat then into simple to read text
  switch(stat,
         count = "the bar heights are counts of how many rows fall in each category",
         bin = {
           detail <- if (!is.null(sp$binwidth)) paste0(" of width ", sp$binwidth)
           else if (!is.null(sp$bins)) paste0(" (", sp$bins, " bins)")
           else " (30 bins by default)"
           paste0("values are grouped into ranges", detail,
                  " and the bar heights count the rows in each range")
         },
         boxplot = "each box shows the middle 50% of values, the line inside is the median, and dots are unusual values",
         smooth = {
           method <- sp$method
           if (is.function(method)) method <- "a custom"
           if (is.null(method) || identical(method, "auto")) {
             method <- "loess (a flexible curve) for under 1,000 rows, otherwise gam"
           } else if (identical(method, "lm")) {
             method <- "lm (a straight line of best fit)"
           }
           se <- if (isFALSE(sp$se)) "" else ", with a shaded band showing uncertainty"
           paste0("the trend is fitted using ", method, se)
         },
         sum = "points that share the same spot are merged and drawn bigger, so size shows how many rows overlap",
         density = "the curve is a smoothed estimate of how common each value is",
         ydensity = "the width shows how common each value is",
         NULL
  )
}

#function used to for fixed ggplot settings outside aes()
#example colour = "red, or width = 0.9
describe_fixed <- function(l) {
  #extracts fixed settings out of aes_params and "width" from geom_params and places it into variable params
  params <- c(l$aes_params, l$geom_params[intersect(names(l$geom_params), "width")])
  params <- Filter(Negate(is.null), params)#filters out items that are empty
  if (length(params) == 0) return(NULL)#checks if params is empty after filtering, and returns NULL if it is
  names(params)[names(params) == "color"] <- "colour"#code which changes color to colour for our functions
  #lookup table changing settings to easier to understand words or phrases
  words <- c(colour = "outline/line colour", fill = "fill colour",
             alpha = "transparency (0 = invisible, 1 = solid)",
             size = "size", linewidth = "line thickness", linetype = "line style",
             shape = "symbol", width = "width (1 = bars touching)")
  placement <- NULL
  #staements which turns changes of text placement from numerical values to understandable text
  if (!is.null(params$vjust)) {
    v <- params$vjust
    placement <- c(placement, if (v < 0.5) "each label sits just above its point"
                   else if (v > 0.5) "each label sits just below its point"
                   else "each label is centred vertically on its point")
  }
  if (!is.null(params$hjust)) {
    h <- params$hjust
    placement <- c(placement, if (h < 0.5) "each label starts just right of its point"
                   else if (h > 0.5) "each label ends just left of its point"
                   else "each label is centred horizontally on its point")
  }
  #removes placement settings after they were turned into text above and stored in params
  params <- params[setdiff(names(params), c("vjust", "hjust"))]
  if (length(params) == 0) return(placement)#checks if empty and moves on if so
  #each setting is either replaced to a more viewer friendly version or kept intact if version does not exist
  #example fill = skyblue turns into "fill colour skyblue"
  parts <- vapply(names(params), function(n) {
    label <- if (n %in% names(words)) words[[n]] else n
    paste0(label, " ", format(params[[n]]))
  }, character(1))
  #output combining settings such as colour and width into a sentence.
  c(paste0("every item uses the same ", paste(parts, collapse = ", ")), placement)
}

#function which describes how items are arranged
#arguments are each layer and grouped true/false set by explain_plot
describe_position <- function(l, grouped) {
  #takes position classes from ggplot and removes Position and lower cases
  #example PositionFill turns into fill
  pos <- tolower(sub("^Position", "", class(l$position)[1]))
  #ensures side by side settings, which are dodge and dodge2 are not printed when they are not in use,
  #this is set by ggplot to true by default even if it is not used.
  if (pos %in% c("dodge", "dodge2") && !grouped) return(NULL)
  #switch changing positions to more meaningful text
  switch(pos,
         stack  = NULL,
         dodge  = "groups are placed side by side",
         dodge2 = "groups are placed side by side",
         fill   = "groups are stacked and stretched to the same height, so bars show proportions",
         jitter = "points are nudged randomly so they don't overlap",
         nudge  = {#changes position change to readable text and removes negative sign via abs() to make more sense
           dx <- l$position$x; dy <- l$position$y
           moves <- c(if (!is.null(dy) && any(dy != 0)) paste0(if (dy[1] > 0) "up" else "down", " by ", abs(dy[1])),
                      if (!is.null(dx) && any(dx != 0)) paste0(if (dx[1] > 0) "right" else "left", " by ", abs(dx[1])))
           #final combined phrase output
           #example each item is shifted up by 8 and right by 5, returns NULL if nothing
           if (length(moves) > 0) paste0("each item is shifted ", paste(moves, collapse = " and ")) else NULL
         },
         NULL
  )
}
#looks at scales created by the user, example limit, palettes, order
#does not look at ggplot scales
describe_scales <- function(p, flipped) {
  out <- NULL#empty variable
  for (s in p$scales$scales) {#loops through each scale s
    aes1 <- s$aesthetics[1]#checks which visual the scale controls
    #example being x or fill
    #ifelse statements changing the scales to english text
    #example colour turns into "colour scale"
    if (aes1 %in% c("x", "y")) {
      is_x <- aes1 == "x"
      axis <- if (is_x != flipped) "horizontal axis" else "vertical axis"
    } else if (aes1 %in% c("colour", "fill")) {
      axis <- paste(aes1, "scale")
    } else {
      next
    }
    lim <- s$limits#retrieves limits from scales, if NULL no scales set by user
    if (is.character(lim)) {#checks if the limit is text and therefore categorical
      #prints them out in order set
      out <- c(out, paste0("Show the ", axis, " categories in this order: ",
                           paste(lim, collapse = ", "), "."))
      #checks if limits are numerical and if it is an x or y axis.
      #changes to text for the range of the axis
      #ensures limits set on colour scales are not printed out as sentence#
      #to avoid confusion example "Run the colour scale from 0 to 300"
    } else if (is.numeric(lim) && aes1 %in% c("x", "y")) {
      out <- c(out, paste0("Run the ", axis, " from ", lim[1], " to ", lim[2], "."))
    }
    #transformations such as log and sqrt which change the spacing along the axis
    #ensures both the old and new versions work
    tr <- if (!is.null(s$transformation)) s$transformation else s$trans
    #checks if there is a transformation, if it has a name, and that name isnt identity
    #every axis has a identitify transformation all 3 need to be true otherwise the function moves on
    if (!is.null(tr) && !is.null(tr$name) && tr$name != "identity") {
      #switch that creates plain text for each transmformation
      #example log turns into "a natural log scale"
      tr_words <- switch(tr$name,
                         log10   = "a log scale, so each step is ten times the last",
                         `log-10` = "a log scale, so each step is ten times the last",
                         log2    = "a log scale, so each step is double the last",
                         log     = "a natural log scale",
                         sqrt    = "a square-root scale, which spreads out small values",
                         reverse = "reverse order, with the largest values first",
                         paste0("a ", tr$name, " transformation"))
      #outputs a fully formed sentence
      out <- c(out, paste0("Draw the ", axis, " on ", tr_words, "."))
    }
    #looks at scales and wheter or not viridis colors were used or manual colors
    #viridis being colourblind friendly
    #There are three different places in ggplot where this information can be found, all three are checked
    #class(s)[1], s$call, s$scale_name
    pal_name  <- class(s)[1]#stores the scales class name
    #if s$call was used it is deparsed into text
    scale_call <- if (!is.null(s$call)) paste(deparse(s$call), collapse = "") else ""
    #checks for exact text "viridis" returns true or false
    is_viridis <- grepl("Viridis", pal_name) || grepl("viridis", scale_call) ||
      identical(s$scale_name, "viridis_d") || identical(s$scale_name, "viridis_c")
    #checks if manual text is present in scales
    is_manual  <- grepl("Manual", pal_name) || grepl("manual", scale_call) ||
      identical(s$scale_name, "manual")
    #if is_viridis returns true below sentence is used for description
    #otherwise else if statement for generic manual color description
    if (is_viridis) {
      out <- c(out, paste0("Use the viridis palette for the ", axis,
                           ", which stays readable for colourblind viewers."))
    } else if (is_manual) {
      out <- c(out, paste0("Use hand-picked colours for the ", axis, "."))
    }
  }
  out
}

#function that describes what coodrinate system is used
#flipped, circular (pie), or zoomed. These are special scenarios.
describe_coord <- function(p) {
  cl <- class(p$coordinates)[1]#reads the name of the coordinate system
  if (cl == "CoordFlip") {#checks if coordinates are flipped and uses descriptive language below
    return("Swap the axes, so the horizontal and vertical directions are flipped.")
  }
  if (cl == "CoordPolar") {#checks if the plot is circular and uses language below
    return("Wrap the plot into a circle (this is how ggplot makes pie charts).")
  }#normal plot checks
  lim <- p$coordinates$limits#retrieves the limits on zoom stores as x,y
  out <- NULL#empty string
  #checks if horizontal zoom set and uses language below
  if (!is.null(lim$x)) out <- c(out, paste0("Zoom the horizontal axis to ",
                                            lim$x[1], " to ", lim$x[2], "."))
  #checks if vertical zoom set and uses language below
  if (!is.null(lim$y)) out <- c(out, paste0("Zoom the vertical axis to ",
                                            lim$y[1], " to ", lim$y[2], "."))
  out
}

#function checking for labels created by user
#and describes them with descriptive language
describe_labels <- function(p, flipped) {
  labs <- p$labels#stores all labels the user created with ggplot
  #store all the mappings from the ggplot to determine which column uses what label
  maps <- c(p$mapping, unlist(lapply(p$layers, function(l) l$mapping)))
  default_of <- function(a) {#function that returns the automatically created label for a mapping
    if (is.null(maps[[a]])) NA_character_ else rlang::as_label(maps[[a]])#returns missing next if none found
  }
  is_set <- function(a) {#function that checks if the user manually set a label
    lab <- labs[[a]]
    if (is.null(lab)) return(FALSE)#checks if there is no label
    if (identical(as.character(lab), default_of(a))) return(FALSE)#if the label is the same as the column name
    if (is.na(default_of(a)) && as.character(lab) %in%#if there is no mapping and the label name is a calculation
        c("count", "density", "ncount", "ndensity", "value", "n", "prop")) return(FALSE)
    if (grepl('^".*"$', default_of(a)) || identical(as.character(lab), a)) return(FALSE)#if mapping is a fixed text
    TRUE#returns true if any of these checks fail. Meaning a real manual label was created by the user
  }
  #checks which label is hortizontal or vertical, accounting for flipped axes
  horiz <- if (flipped) "y" else "x"
  vert  <- if (flipped) "x" else "y"
  out <- NULL#emptry sentence to start
  #if statements to see if there is a title, subtitles, and user set labels for the axes
  #uses plain language to describe
  if (!is.null(labs$title))    out <- c(out, paste0("Give the plot the title \"", labs$title, "\"."))
  if (!is.null(labs$subtitle)) out <- c(out, paste0("Add the subtitle \"", labs$subtitle, "\"."))
  if (is_set(horiz))           out <- c(out, paste0("Label the horizontal axis \"", labs[[horiz]], "\"."))
  if (is_set(vert))            out <- c(out, paste0("Label the vertical axis \"", labs[[vert]], "\"."))
  #loop checking legend settings for colour, fill, size, and shape
  #uses plain language for description
  for (a in c("colour", "fill", "size", "shape")) {
    if (is_set(a)) out <- c(out, paste0("Title the ", a, " legend \"", labs[[a]], "\"."))
  }
  if (!is.null(labs$caption))  out <- c(out, paste0("Add the caption \"", labs$caption, "\" at the bottom."))
  out
}

#function that checks and describes the location of the legend
describe_theme <- function(p) {
  pos <- p$theme$legend.position#checks and stores the theme setting and the legend position, otherwise NULL
  if (is.character(pos) && length(pos) == 1) {#checks if legend position is text that can be used for descriptive text
    if (pos == "none") return("Hide the legend.")# if none the legend is hidden, which is noted by the descriptive text
    return(paste0("Put the legend at the ", pos, "."))#output where the legend is in text
  }
  NULL
}

#function describing where the reference line is located
#argument geon short name the layer and if flipped
describe_refline <- function(geom, l, flipped) {
  d <- l$data#line position data location example yintercept = 30
  fmt <- function(v) paste(format(v), collapse = ", ")#function that turns the number into text
  #checks if horizontal line "hline", variable d is a dataframe, and has y intercept
  if (geom == "hline" && is.data.frame(d) && !is.null(d$yintercept)) {
    dir <- if (flipped) "vertical" else "horizontal"
    return(paste0("Draw a ", dir, " reference line at ", fmt(d$yintercept),
                  " on the ", if (flipped) "horizontal" else "vertical", " axis."))
  }
  #same as above but for vertical line
  if (geom == "vline" && is.data.frame(d) && !is.null(d$xintercept)) {
    dir <- if (flipped) "horizontal" else "vertical"
    return(paste0("Draw a ", dir, " reference line at ", fmt(d$xintercept),
                  " on the ", if (flipped) "vertical" else "horizontal", " axis."))
  }
  #same as above but for a sloped line
  if (geom == "abline" && is.data.frame(d) && !is.null(d$slope)) {
    return(paste0("Draw a straight reference line with slope ", fmt(d$slope),
                  " crossing the vertical axis at ", fmt(d$intercept), "."))
  }
  paste0("Draw ", friendly_geom(geom), ".")#if none match above generic text is used
}

#function describing if layer has its own data instead of the plot used
#argument the layer and the dataset
describe_layer_data <- function(l, data) {
  #checks if plot has its own data, if there is no dataset, and the layer matches the dataframe data
  #if any TRUE returns NULL and function is done
  if (!is.data.frame(l$data) || is.null(data) || identical(l$data, data)) return(NULL)
  #checks if columns are the same, or the same dataset, and if it has fewer rows
  #uses descriptive text as output
  if (identical(names(l$data), names(data)) && nrow(l$data) < nrow(data)) {
    return(paste0("only ", nrow(l$data), " of the ", nrow(data),
                  " rows are used (a filtered part of the data)"))
  }
  #if checks fail uses generic sentence that a different dataset is used for the layer
  paste0("it uses a separate dataset of ", nrow(l$data), " rows")
}

#' Explain a ggplot in plain language
#'
#' Shows a ggplot together with a numbered, plain-language recap of how it
#' was built. In RStudio it opens as a large-text page in the Viewer; in
#' scripts and knitted reports the recap is printed in the console instead.
#'
#' @param p A ggplot object.
#' @param viewer Show the recap as a large-text page in RStudio's Viewer.
#'   Defaults to `TRUE` in interactive sessions and `FALSE` when knitting or
#'   running scripts.
#' @param font_size Text size in pixels for the Viewer page.
#' @param dark Use white text on a black background in the Viewer page.
#' @param plot_text_size Optional text size for the plot itself.
#' @return The plot, invisibly.
#' @export

#main function that creates the descriptive text
#argument: the plot, viewer settings, true/false/interactive(), fontsize, setting for page color, and actual plot text size
explain_plot <- function(p, viewer = interactive(), font_size = 22, dark = FALSE,
                         plot_text_size = NULL) {
  stopifnot(inherits(p, "ggplot"))#checks if plot is ggplot, error if not
  data    <- plot_data(p)#first helper function to see if ggplot dataset or from layer
  flipped <- class(p$coordinates)[1] == "CoordFlip"#checks if axes were flipped
  pie     <- class(p$coordinates)[1] == "CoordPolar" && identical(p$coordinates$theta, "y")#checks if pie chart

  #steps variable holds all the recap sentences, first sentence output either no dataset, or dataset used
  steps <- if (is.null(data)) "Start without a dataset." else
    sprintf("Start with a dataset of %d rows and %d columns.", nrow(data), ncol(data))

  #next sentence for mapping via helper function and sentence output
  m <- describe_mappings(p$mapping, data, flipped, pie)
  if (!is.null(m)) steps <- c(steps, paste0("Set up the plot so that ", m, "."))
  #sentence variable now has two sentences
  #for loop list of all layers in plot, one for each geom in order they were added
  #example plot with geom_point and geom_smooth the loop runs twice. Once for each layer in order
  for (l in p$layers) {
    geom <- tolower(sub("^Geom", "", class(l$geom)[1]))#Takes layer and removes Geom and lower cases
    #example GeomPoint turns into point

    if (geom %in% c("hline", "vline", "abline")) {#checks for if reference line
      #if so uses refline function to describe the line leaves loop and adds to steps
      steps <- c(steps, describe_refline(geom, l, flipped))
      next
    }
    #variable for next sentence separate from steps
    #if pie chart and layer is bars or columns use draw pie slice text
    step <- if (pie && geom %in% c("bar", "col")) "Draw pie slices" else
      #otherwise generic draw a point
      paste0("Draw ", friendly_geom(geom))
    #checkss with dataset layer uses and stores in variable layer_data
    layer_data <- if (is.data.frame(l$data)) l$data else data

    #describers mapping set in each layer like main mapping or geom mapping
    lm_txt <- describe_mappings(l$mapping, layer_data, flipped, pie)
    #compares layer data with plot data
    lm_txt <- c(describe_layer_data(l, data), lm_txt)

    #checks if data is split into groups
    all_maps <- names(c(p$mapping, l$mapping))#lists mapping that this layer uses
    #checks if any of the mappins split the data
    grouped  <- any(c("colour", "color", "fill", "group", "linetype") %in% all_maps)

    #collects all layer data into variable extras various helper functions used
    extras <- c(lm_txt, describe_stat(l), describe_position(l, grouped), describe_fixed(l))

    #finishes sentence adds them together
    if (length(extras) > 0) step <- paste0(step, ", where ", paste(extras, collapse = "; "))

    steps <- c(steps, paste0(step, "."))#adds full sentence to end of recap
  }

  #checks if plot is split
  if (!inherits(p$facet, "FacetNull")) {#ggplot set to FacetNull if plot without panels automatically, checks for this
    fp <- p$facet$params#stores panel settings in fp
    if (length(fp$facets) > 0) {#checks if split with facetwrap, if so stores in fp$facets
      #writes sentence and adds to the recap within variable steps
      steps <- c(steps, paste0(
        "Split the plot into separate panels, one for each value of ",
        paste(names(fp$facets), collapse = " and "), "."))
    } else {#if split with facet_grid makes grid with a column that splits the rows and another splitting columns
      grid <- c(if (length(fp$rows) > 0) paste0("rows by ", paste(names(fp$rows), collapse = " and ")),
                if (length(fp$cols) > 0) paste0("columns by ", paste(names(fp$cols), collapse = " and ")))
      steps <- c(steps, paste0("Split the plot into a grid of panels: ",
                               paste(grid, collapse = ", "), "."))
    }
  }
  #calls helper functions and includes their sentences to the entire recap stored in variables
  steps <- c(steps, describe_coord(p), describe_scales(p, flipped),
             describe_labels(p, flipped), describe_theme(p))

  #uses big_text function to determine plot text size or the users manual input
  if (!is.null(plot_text_size)) p <- big_text(p, plot_text_size)

  #Title from function chart_type placed into variable title
  title <- chart_type(p)

  #builds recap and small console message for user
  #determined by viewer argument, default TRUE
  if (viewer) {
    view_recap(steps, p, title = title, font_size = font_size, dark = dark)
    message("The plot and recap are in the Viewer tab (bottom right).")
  } else {
    print_recap(steps, title)
    print(p)
  }

  invisible(p)#returns the plot
}
