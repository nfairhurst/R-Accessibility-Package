
# stataccess

An R package for accessible statistical visualizations.

## Overview

`stataccess` is an R package designed to improve the accessibility of statistical graphics created using `ggplot2`.

This package is being developed as part of a Statistical Programming course.

## Features

- `explain_plot()` — Generates plain-language explanations of statistical visualizations, including graph types, variables, and plot features.
- `accessible_plot()` — Provides Braille-compatible text and colorblind-friendly visualization options.

### Accessibility Options

- **Braille:** Provides text descriptions that can be accessed through screen readers and Braille displays.
- **Colorblind:** Applies colorblind-friendly palettes to ggplot2 graphs.
- **Both:** Combines both accessibility features.

## Installation

Coming soon.

## Usage

```r
library(ggplot2)
library(stataccess)

p <- ggplot(mtcars, aes(wt, mpg)) +
  geom_point()

# Explain the graph
explain_plot(p)

# Add Braille accessibility
accessible_plot(
  p,
  text = "Scatterplot comparing vehicle weight and fuel efficiency.",
  mode = "braille",
  open_text = TRUE
)

# Apply colorblind-friendly colors
accessible_plot(p, mode = "colorblind")
```

## Accessibility

Braille output is supported through compatible assistive technology such as NVDA.

The package does not directly control Braille hardware.

## Authors

- Nathan Fairhurst
- Sven Engelbrecht

## Project Status

Version 0.1.0 — In development.
