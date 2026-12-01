# ---- Helpers ---------------------------------------------------------------

# Find the data: plot-wide data, or else the first layer that has its own data
plot_data <- function(p) {
  if (is.data.frame(p$data)) return(p$data)
  for (l in p$layers) if (is.data.frame(l$data)) return(l$data)
  NULL
}

# Turn a mapping like factor(cyl) or log(hwy) into plain words
friendly_var <- function(expr_text) {
  inner <- sub("^[a-zA-Z_.]+\\((.*)\\)$", "\\1", expr_text)
  fun   <- sub("\\(.*$", "", expr_text)
  if (inner == expr_text) return(expr_text)
  switch(fun,
         factor       = paste0(inner, " (treated as categories)"),
         as.factor    = paste0(inner, " (treated as categories)"),
         as.character = paste0(inner, " (treated as categories)"),
         log          = paste0("the natural log of ", inner),
         log10        = paste0("the log (base 10) of ", inner),
         sqrt         = paste0("the square root of ", inner),
         reorder      = paste0(sub(",.*$", "", inner), " (reordered by ",
                               trimws(sub("^[^,]*,", "", inner)), ")"),
         paste0(expr_text, " (calculated)")
  )
}

# Is the mapped variable numeric? (decides gradient vs. separate colours)
is_numeric_var <- function(var, data) {
  if (grepl("^(factor|as\\.factor|as\\.character)\\(", var)) return(FALSE)
  !is.null(data) && var %in% names(data) && is.numeric(data[[var]])
}

friendly_mapping <- function(aes_name, var, data = NULL, flipped = FALSE) {
  is_num <- is_numeric_var(var, data)
  v <- friendly_var(var)
  horiz <- if (flipped) "vertical" else "horizontal"
  vert  <- if (flipped) "horizontal" else "vertical"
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

describe_mappings <- function(mapping, data, flipped, pie = FALSE) {
  if (length(mapping) == 0) return(NULL)
  m <- vapply(mapping, rlang::as_label, character(1))
  names(m)[names(m) == "color"] <- "colour"
  # Skip fixed text like x = "" (a trick used for pie charts)
  m <- m[!grepl('^".*"$', m)]
  if (length(m) == 0) return(NULL)
  parts <- mapply(friendly_mapping, names(m), m,
                  MoreArgs = list(data = data, flipped = flipped))
  if (pie && "y" %in% names(m)) {
    parts[names(m) == "y"] <- paste0("the size of each slice comes from ", friendly_var(m[["y"]]))
  }
  paste(parts, collapse = "; ")
}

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
  if (geom %in% names(lookup)) lookup[[geom]] else paste0("a ", geom, " layer")
}

# What ggplot calculates before drawing (counting, binning, ...)
describe_stat <- function(l) {
  stat <- tolower(sub("^Stat", "", class(l$stat)[1]))
  sp <- l$stat_params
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

# Settings fixed outside aes(), like colour = "red" or width = 0.7
describe_fixed <- function(l) {
  params <- c(l$aes_params, l$geom_params[intersect(names(l$geom_params), "width")])
  params <- Filter(Negate(is.null), params)
  if (length(params) == 0) return(NULL)
  names(params)[names(params) == "color"] <- "colour"
  words <- c(colour = "outline/line colour", fill = "fill colour",
             alpha = "transparency (0 = invisible, 1 = solid)",
             size = "size", linewidth = "line thickness", linetype = "line style",
             shape = "symbol", width = "width (1 = bars touching)")
  # Text placement (vjust / hjust) reads better as words
  placement <- NULL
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
  params <- params[setdiff(names(params), c("vjust", "hjust"))]
  if (length(params) == 0) return(placement)
  parts <- vapply(names(params), function(n) {
    label <- if (n %in% names(words)) words[[n]] else n
    paste0(label, " ", format(params[[n]]))
  }, character(1))
  c(paste0("every item uses the same ", paste(parts, collapse = ", ")), placement)
}

describe_position <- function(l, grouped) {
  pos <- tolower(sub("^Position", "", class(l$position)[1]))
  if (pos %in% c("dodge", "dodge2") && !grouped) return(NULL)
  switch(pos,
         stack  = NULL,  # the default for bars, not worth mentioning
         dodge  = "groups are placed side by side",
         dodge2 = "groups are placed side by side",
         fill   = "groups are stacked and stretched to the same height, so bars show proportions",
         jitter = "points are nudged randomly so they don't overlap",
         nudge  = {
           dx <- l$position$x; dy <- l$position$y
           moves <- c(if (!is.null(dy) && any(dy != 0)) paste0(if (dy[1] > 0) "up" else "down", " by ", abs(dy[1])),
                      if (!is.null(dx) && any(dx != 0)) paste0(if (dx[1] > 0) "right" else "left", " by ", abs(dx[1])))
           if (length(moves) > 0) paste0("each item is shifted ", paste(moves, collapse = " and ")) else NULL
         },
         NULL
  )
}

describe_scales <- function(p, flipped) {
  out <- NULL
  for (s in p$scales$scales) {
    aes1 <- s$aesthetics[1]
    if (aes1 %in% c("x", "y")) {
      is_x <- aes1 == "x"
      axis <- if (is_x != flipped) "horizontal axis" else "vertical axis"
    } else if (aes1 %in% c("colour", "fill")) {
      axis <- paste(aes1, "scale")
    } else {
      next
    }
    lim <- s$limits
    if (is.character(lim)) {
      out <- c(out, paste0("Show the ", axis, " categories in this order: ",
                           paste(lim, collapse = ", "), "."))
    } else if (is.numeric(lim) && aes1 %in% c("x", "y")) {
      out <- c(out, paste0("Run the ", axis, " from ", lim[1], " to ", lim[2], "."))
    }
    tr <- if (!is.null(s$transformation)) s$transformation else s$trans
    if (!is.null(tr) && !is.null(tr$name) && tr$name != "identity") {
      tr_words <- switch(tr$name,
                         log10   = "a log scale, so each step is ten times the last",
                         `log-10` = "a log scale, so each step is ten times the last",
                         log2    = "a log scale, so each step is double the last",
                         log     = "a natural log scale",
                         sqrt    = "a square-root scale, which spreads out small values",
                         reverse = "reverse order, with the largest values first",
                         paste0("a ", tr$name, " transformation"))
      out <- c(out, paste0("Draw the ", axis, " on ", tr_words, "."))
    }
    # Work out which palette was used. Older ggplot2 versions store the
    # name in the class or scale_name; newer ones store the call that made it
    pal_name  <- class(s)[1]
    scale_call <- if (!is.null(s$call)) paste(deparse(s$call), collapse = "") else ""
    is_viridis <- grepl("Viridis", pal_name) || grepl("viridis", scale_call) ||
      identical(s$scale_name, "viridis_d") || identical(s$scale_name, "viridis_c")
    is_manual  <- grepl("Manual", pal_name) || grepl("manual", scale_call) ||
      identical(s$scale_name, "manual")
    if (is_viridis) {
      out <- c(out, paste0("Use the viridis palette for the ", axis,
                           ", which stays readable for colourblind viewers."))
    } else if (is_manual) {
      out <- c(out, paste0("Use hand-picked colours for the ", axis, "."))
    }
  }
  out
}

describe_coord <- function(p) {
  cl <- class(p$coordinates)[1]
  if (cl == "CoordFlip") {
    return("Swap the axes, so the horizontal and vertical directions are flipped.")
  }
  if (cl == "CoordPolar") {
    return("Wrap the plot into a circle (this is how ggplot makes pie charts).")
  }
  lim <- p$coordinates$limits
  out <- NULL
  if (!is.null(lim$x)) out <- c(out, paste0("Zoom the horizontal axis to ",
                                            lim$x[1], " to ", lim$x[2], "."))
  if (!is.null(lim$y)) out <- c(out, paste0("Zoom the vertical axis to ",
                                            lim$y[1], " to ", lim$y[2], "."))
  out
}

# Labels set with labs(); skips defaults that just repeat the column name
describe_labels <- function(p, flipped) {
  labs <- p$labels
  maps <- c(p$mapping, unlist(lapply(p$layers, function(l) l$mapping)))
  default_of <- function(a) {
    if (is.null(maps[[a]])) NA_character_ else rlang::as_label(maps[[a]])
  }
  # Labels ggplot fills in by itself (older versions store these in the plot)
  is_set <- function(a) {
    lab <- labs[[a]]
    if (is.null(lab)) return(FALSE)
    if (identical(as.character(lab), default_of(a))) return(FALSE)
    if (is.na(default_of(a)) && as.character(lab) %in%
        c("count", "density", "ncount", "ndensity", "value", "n", "prop")) return(FALSE)
    if (grepl('^".*"$', default_of(a)) || identical(as.character(lab), a)) return(FALSE)
    TRUE
  }
  horiz <- if (flipped) "y" else "x"
  vert  <- if (flipped) "x" else "y"
  out <- NULL
  if (!is.null(labs$title))    out <- c(out, paste0("Give the plot the title \"", labs$title, "\"."))
  if (!is.null(labs$subtitle)) out <- c(out, paste0("Add the subtitle \"", labs$subtitle, "\"."))
  if (is_set(horiz))           out <- c(out, paste0("Label the horizontal axis \"", labs[[horiz]], "\"."))
  if (is_set(vert))            out <- c(out, paste0("Label the vertical axis \"", labs[[vert]], "\"."))
  for (a in c("colour", "fill", "size", "shape")) {
    if (is_set(a)) out <- c(out, paste0("Title the ", a, " legend \"", labs[[a]], "\"."))
  }
  if (!is.null(labs$caption))  out <- c(out, paste0("Add the caption \"", labs$caption, "\" at the bottom."))
  out
}

describe_theme <- function(p) {
  pos <- p$theme$legend.position
  if (is.character(pos) && length(pos) == 1) {
    if (pos == "none") return("Hide the legend.")
    return(paste0("Put the legend at the ", pos, "."))
  }
  NULL
}

# Where a reference line sits
describe_refline <- function(geom, l, flipped) {
  d <- l$data
  fmt <- function(v) paste(format(v), collapse = ", ")
  if (geom == "hline" && is.data.frame(d) && !is.null(d$yintercept)) {
    dir <- if (flipped) "vertical" else "horizontal"
    return(paste0("Draw a ", dir, " reference line at ", fmt(d$yintercept),
                  " on the ", if (flipped) "horizontal" else "vertical", " axis."))
  }
  if (geom == "vline" && is.data.frame(d) && !is.null(d$xintercept)) {
    dir <- if (flipped) "horizontal" else "vertical"
    return(paste0("Draw a ", dir, " reference line at ", fmt(d$xintercept),
                  " on the ", if (flipped) "vertical" else "horizontal", " axis."))
  }
  if (geom == "abline" && is.data.frame(d) && !is.null(d$slope)) {
    return(paste0("Draw a straight reference line with slope ", fmt(d$slope),
                  " crossing the vertical axis at ", fmt(d$intercept), "."))
  }
  paste0("Draw ", friendly_geom(geom), ".")
}

# Mention when a layer uses its own data instead of the plot's
describe_layer_data <- function(l, data) {
  if (!is.data.frame(l$data) || is.null(data) || identical(l$data, data)) return(NULL)
  if (identical(names(l$data), names(data)) && nrow(l$data) < nrow(data)) {
    return(paste0("only ", nrow(l$data), " of the ", nrow(data),
                  " rows are used (a filtered part of the data)"))
  }
  paste0("it uses a separate dataset of ", nrow(l$data), " rows")
}

# ---- Main function ---------------------------------------------------------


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
explain_plot <- function(p, viewer = interactive(), font_size = 22, dark = FALSE,
                         plot_text_size = NULL) {
  stopifnot(inherits(p, "ggplot"))
  data    <- plot_data(p)
  flipped <- class(p$coordinates)[1] == "CoordFlip"
  pie     <- class(p$coordinates)[1] == "CoordPolar" && identical(p$coordinates$theta, "y")

  steps <- if (is.null(data)) "Start without a dataset." else
    sprintf("Start with a dataset of %d rows and %d columns.", nrow(data), ncol(data))

  m <- describe_mappings(p$mapping, data, flipped, pie)
  if (!is.null(m)) steps <- c(steps, paste0("Set up the plot so that ", m, "."))

  for (l in p$layers) {
    geom <- tolower(sub("^Geom", "", class(l$geom)[1]))

    # Reference lines: say where they are, not how ggplot stores them
    if (geom %in% c("hline", "vline", "abline")) {
      steps <- c(steps, describe_refline(geom, l, flipped))
      next
    }

    step <- if (pie && geom %in% c("bar", "col")) "Draw pie slices" else
      paste0("Draw ", friendly_geom(geom))
    layer_data <- if (is.data.frame(l$data)) l$data else data
    lm_txt <- describe_mappings(l$mapping, layer_data, flipped, pie)
    lm_txt <- c(describe_layer_data(l, data), lm_txt)
    all_maps <- names(c(p$mapping, l$mapping))
    grouped  <- any(c("colour", "color", "fill", "group", "linetype") %in% all_maps)
    extras <- c(lm_txt, describe_stat(l), describe_position(l, grouped), describe_fixed(l))
    if (length(extras) > 0) step <- paste0(step, ", where ", paste(extras, collapse = "; "))
    steps <- c(steps, paste0(step, "."))
  }

  if (!inherits(p$facet, "FacetNull")) {
    fp <- p$facet$params
    if (length(fp$facets) > 0) {
      steps <- c(steps, paste0(
        "Split the plot into separate panels, one for each value of ",
        paste(names(fp$facets), collapse = " and "), "."))
    } else {
      grid <- c(if (length(fp$rows) > 0) paste0("rows by ", paste(names(fp$rows), collapse = " and ")),
                if (length(fp$cols) > 0) paste0("columns by ", paste(names(fp$cols), collapse = " and ")))
      steps <- c(steps, paste0("Split the plot into a grid of panels: ",
                               paste(grid, collapse = ", "), "."))
    }
  }

  steps <- c(steps, describe_coord(p), describe_scales(p, flipped),
             describe_labels(p, flipped), describe_theme(p))

  if (!is.null(plot_text_size)) p <- big_text(p, plot_text_size)
  title <- chart_type(p)

  if (viewer) {
    view_recap(steps, p, title = title, font_size = font_size, dark = dark)
    message("The plot and recap are in the Viewer tab (bottom right).")
  } else {
    print_recap(steps, title)
    print(p)
  }

  invisible(p)
}
