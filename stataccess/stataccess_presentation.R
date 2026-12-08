
# stataccess: Statistical Programming Class Presentation
# MATH 356: Statistical Programming in R
# Bridgewater State University
# Nathan Fairhurst and Sven Engelbrecht
#
# This presentation demonstrates:
# 1. Regular ggplot graphs
# 2. Plot explanations
# 3. Larger text
# 4. Light and dark Viewer modes
# 5. Different graph types
# 6. Colorblind-friendly colors
# 7. Discrete and continuous color scales
# 8. Color and shape accessibility
# 9. Braille-compatible descriptions
# 10. Both accessibility modes together
# 11. NVDA Braille Viewer
#
# Run each section separately using Ctrl + Enter.
#
# NVDA demonstrates Braille OUTPUT, not keyboard input.


# ---- 1. BEFORE: REGULAR GGPLOT -------------------------------------------

library(ggplot2)

p <- ggplot(
  mtcars,
  aes(
    x = wt,
    y = mpg,
    colour = factor(cyl)
  )
) +
  geom_point(size = 3) +
  labs(
    title = "Vehicle Weight and Fuel Economy",
    x = "Weight (1,000 pounds)",
    y = "Miles per Gallon",
    colour = "Cylinders"
  )

# Show the original graph
print(p)


# ---- 2. LOAD OUR PACKAGE -------------------------------------------------

library(stataccess)

# Show the package version
packageVersion("stataccess")

# Show our two main functions
intersect(
  c("explain_plot", "accessible_plot"),
  getNamespaceExports("stataccess")
)

# ---- 3. EXPLAIN A SCATTERPLOT --------------------------------------------

# Our first function explains how a graph was created.
explain_plot(p, viewer = FALSE)


# ---- 4. LARGE TEXT IN RSTUDIO VIEWER -------------------------------------

# Increase the explanation's font size.
explain_plot(
  p,
  viewer = TRUE,
  font_size = 28,
  dark = FALSE
)


# ---- 5. DARK MODE --------------------------------------------------------

# Show the explanation using dark mode.
explain_plot(
  p,
  viewer = TRUE,
  font_size = 28,
  dark = TRUE
)


# ---- 6. ENLARGE THE GRAPH'S OWN TEXT -------------------------------------

# Increase the text size on the graph itself.
explain_plot(p, viewer = FALSE, plot_text_size = 22)


# ---- 7. DIFFERENT GRAPH TYPES --------------------------------------------

# HISTOGRAM

p_hist <- ggplot(mtcars, aes(mpg)) +
  geom_histogram(bins = 8) +
  labs(
    title = "Distribution of Fuel Economy",
    x = "MPG",
    y = "Count"
  )

print(p_hist)
explain_plot(p_hist, viewer = FALSE)


# BOX PLOT

p_box <- ggplot(
  mtcars,
  aes(factor(cyl), mpg)
) +
  geom_boxplot() +
  labs(
    title = "Fuel Economy by Cylinder Count",
    x = "Cylinders",
    y = "MPG"
  )

print(p_box)
explain_plot(p_box, viewer = FALSE)


# BAR CHART

p_bar <- ggplot(
  mtcars,
  aes(factor(cyl))
) +
  geom_bar() +
  labs(
    title = "Number of Cars by Cylinder Count",
    x = "Cylinders",
    y = "Count"
  )

print(p_bar)
explain_plot(p_bar, viewer = FALSE)


# ---- 7b. A MORE COMPLEX GRAPH --------------------------------------------

# Trend line, panels, axis limits and legend position
p_complex <- ggplot(mtcars, aes(wt, mpg, colour = factor(cyl))) +
  geom_point(size = 3) +
  geom_smooth(method = "lm", se = FALSE) +
  facet_wrap(~ am) +
  scale_y_continuous(limits = c(10, 35)) +
  labs(title = "Weight and MPG by Transmission", colour = "Cylinders") +
  theme(legend.position = "bottom")

print(p_complex)
explain_plot(p_complex, viewer = FALSE)# recap in the console
explain_plot(p_complex, viewer = TRUE, font_size = 24)# and as the large-text page

# ---- 8. COLORBLIND-FRIENDLY COLORS ---------------------------------------

# BEFORE: regular ggplot colors
print(p)

# AFTER: apply the Cividis palette
p_color <- accessible_plot(
  p,
  mode = "colorblind"
)

print(p_color)

#Our explain_plot() notices the colourblind palette added by accessible_plot()
explain_plot(p_color, viewer = FALSE)

# ---- 9. COLOR AND SHAPE ACCESSIBILITY ------------------------------------

# Using shapes helps distinguish groups without color alone.

p_shapes <- p +
  aes(shape = factor(cyl))

# BEFORE
print(p_shapes)

# AFTER
p_shapes_accessible <- accessible_plot(
  p_shapes,
  mode = "colorblind"
)

print(p_shapes_accessible)


# ---- 10. CONTINUOUS COLOR SCALE ------------------------------------------

# Here, horsepower is a numerical variable.

p_continuous <- ggplot(
  mtcars,
  aes(
    x = wt,
    y = mpg,
    colour = hp
  )
) +
  geom_point(size = 3) +
  labs(
    title = "Vehicle Weight and MPG by Horsepower",
    x = "Weight (1,000 pounds)",
    y = "Miles per Gallon",
    colour = "Horsepower"
  )

# BEFORE
print(p_continuous)

# AFTER
p_continuous_accessible <- accessible_plot(
  p_continuous,
  mode = "colorblind",
  colour_type = "continuous"
)

print(p_continuous_accessible)


# ---- 11. CREATE A GRAPH DESCRIPTION --------------------------------------

# Calculate the relationship between weight and MPG.
r <- cor(mtcars$wt, mtcars$mpg)

direction <- if (r < 0) "negative" else "positive"

# Create text for screen readers and Braille output.
description <- paste(
  "This scatterplot compares vehicle weight",
  "and fuel economy.",
  sprintf("There are %d cars.", nrow(mtcars)),
  sprintf(
    "The Pearson correlation is %s %.2f.",
    direction,
    abs(r)
  ),
  "Heavier vehicles generally have lower",
  "fuel economy."
)

# Do not print here.
# accessible_plot() prints the description itself.


# ---- 12. BRAILLE-COMPATIBLE DESCRIPTION ----------------------------------

# BEFORE: the original graph
print(p)

# AFTER: add alternative text
p_braille <- accessible_plot(
  p,
  text = description,
  mode = "braille"
)

# This is ALT Text saved as an object for braille displays
print(p_braille)
# This is what is read on those displays
ggplot2::get_alt_text(p_braille)

# Confirm that the graph contains the description.
stopifnot(
  identical(
    ggplot2::get_alt_text(p_braille),
    description
  )
)


# ---- 13. BOTH ACCESSIBILITY MODES ----------------------------------------

# BEFORE: regular graph
print(p)

# AFTER:
# - Colorblind-friendly palette
# - Braille-compatible alternative text

p_both <- accessible_plot(
  p,
  text = description,
  mode = "both",
  colour_type = "discrete"
)

print(p_both)

# Confirm that alternative text is still attached.
stopifnot(
  identical(
    ggplot2::get_alt_text(p_both),
    description
  )
)

# Confirm that an accessible color scale was added.
stopifnot(
  !is.null(p_both$scales$get_scales("colour"))
)


# ---- 14. LIVE NVDA BRAILLE VIEWER DEMO -----------------------------------
#
# BEFORE THE PRESENTATION:
#
# 1. Install NVDA on Windows.
# 2. Open NVDA.
# 3. Open the NVDA menu.
# 4. Select Tools > Braille Viewer.
# 5. Open RStudio.
#
# DURING THE PRESENTATION:
#
# 1. Run the code below.
# 2. The description prints in the R Console.
# 3. Navigate the Console using NVDA.
# 4. Observe the Braille Viewer.
#
# IMPORTANT:
# The Braille Viewer may not follow Console text reliably.
# Test this on your computer before presenting.
#

p_nvda <- accessible_plot(
  p,
  text = description,
  mode = "braille"
)

# The description is also stored as alternative text.
stopifnot(
  identical(
    ggplot2::get_alt_text(p_nvda),
    description
  )
)


# ---- 15. PACKAGE DOCUMENTATION ------------------------------------------

# Show that our functions have help pages.
help(package = "stataccess")

?accessible_plot
?explain_plot


# ---- END OF PRESENTATION -------------------------------------------------
