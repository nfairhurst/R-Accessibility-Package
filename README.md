
# stataccess

### An R Package for Accessible Statistical Visualizations

`stataccess` is an R package designed to make statistical visualizations more accessible to individuals with visual impairments.

Developed as part of a Statistical Programming course at Bridgewater State University, the package provides tools for explaining graphs and improving accessibility using `ggplot2`.

## Features

The package includes two main functions:

### `explain_plot()`

- Generates plain-language explanations of ggplot2 graphs.
- Identifies graph types, variables, and plot features.
- Provides options for larger text and dark mode.

### `accessible_plot()`

- Provides Braille-compatible text descriptions.
- Applies colorblind-friendly palettes.
- Supports discrete and continuous color scales.
- Allows users to view descriptions in RStudio for Braille navigation.

## Installation

Install the package directly from GitHub:

```r
install.packages("remotes")

remotes::install_github("nfairhurst/R-Accessibility-Package")
```

Load the package:

```r
library(stataccess)
```

## Example Usage

```r
library(ggplot2)
library(stataccess)

# Create a graph
p <- ggplot(
  mtcars,
  aes(wt, mpg, colour = factor(cyl))
) +
  geom_point()

# Explain the graph
explain_plot(p)

# Colorblind-friendly graph
accessible_plot(p, mode = "colorblind")

# Braille-compatible description
accessible_plot(
  p,
  text = "Scatterplot comparing vehicle weight and fuel efficiency.",
  mode = "braille",
  open_text = TRUE
)
```

## Braille Accessibility

Braille output has been tested on Windows using
NVDA (NonVisual Desktop Access).

NVDA is free screen-reading software that supports
refreshable Braille displays and includes a Braille Viewer.

**Download NVDA:** https://www.nvaccess.org/download/

To demonstrate Braille output:

1. Install and open NVDA.
2. Open Tools > Braille Viewer.
3. Open RStudio and load `stataccess`.
4. Run `accessible_plot()` with `mode = "braille"` and `open_text = TRUE`.
5. Navigate the description using the keyboard.

NVDA is optional for general package use, but is needed
for the Braille demonstration described above.

The package provides Braille-compatible text output,
not direct Braille keyboard input or tactile graphics.

## Dependencies

- R
- ggplot2
- rlang
- RStudio and rstudioapi (optional, for opening text)

## Authors

- Nathan Fairhurst
- Sven Engelbrecht

Bridgewater State University

## Project Status

Version 0.1.0

Developed for a MATH 357 - Statistical Programming in R
