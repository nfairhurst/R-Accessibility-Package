
# stataccess

### Making Statistical Visualizations More Accessible

`stataccess` is an R package designed to make statistical graphs easier to understand and more accessible to individuals with visual impairments.

This package was developed for **MATH 356: Statistical Programming in R** at Bridgewater State University.

## Features

The package contains two main functions: `explain_plot()` and `accessible_plot()`.

### 1. explain_plot()

The `explain_plot()` function provides explanations of graphs created using `ggplot2`.

Features include:

- Identifies the type of graph.
- Explains the variables used in the graph.
- Describes the graph's labels and construction.
- Provides step-by-step explanations of visualizations.
- Supports larger text for improved readability.
- Includes light and dark display modes in RStudio's Viewer.

### 2. accessible_plot()

The `accessible_plot()` function improves the accessibility of `ggplot2` graphs.

Features include:

- Adds alternative text descriptions to graphs.
- Provides Braille-compatible text output.
- Applies colorblind-friendly Cividis color palettes.
- Supports discrete and continuous color scales.
- Combines text and color accessibility features.

Available modes:

- `"braille"` - Attaches alternative text and prints the description in the R Console.
- `"colorblind"` - Applies a colorblind-friendly color palette.
- `"both"` - Combines both accessibility features.

## Installation

Install the package directly from GitHub.

First, install the `remotes` package:

```r
install.packages("remotes")
```

Then install `stataccess`:

```r
remotes::install_github("nfairhurst/R-Accessibility-Package/stataccess")
```

Load the package:

```r
library(stataccess)
```

The package is located in the `stataccess` subfolder of the GitHub repository.

## Example Usage

### Create a Regular Graph

First, create a graph using `ggplot2`.

```r
library(ggplot2)
library(stataccess)

p <- ggplot(mtcars, aes(
  x = wt,
  y = mpg,
  colour = factor(cyl)
)) +
  geom_point(size = 3) +
  labs(
    title = "Vehicle Weight and Fuel Economy",
    x = "Weight",
    y = "Miles per Gallon",
    colour = "Cylinders"
  )

print(p)
```

### Explain a Graph

Use `explain_plot()` to generate an explanation of the graph.

```r
explain_plot(p)
```

The explanation identifies the graph type, variables, labels, and how the graph was constructed.

### Larger Text

Display the explanation using larger text in RStudio's Viewer:

```r
explain_plot(
  p,
  viewer = TRUE,
  font_size = 28
)
```

Increase the text size on the graph itself:

```r
explain_plot(
  p,
  viewer = FALSE,
  plot_text_size = 22
)
```

### Dark Mode

Display the graph explanation using dark mode:

```r
explain_plot(
  p,
  viewer = TRUE,
  font_size = 28,
  dark = TRUE
)
```

### Colorblind-Friendly Graph

Use `accessible_plot()` to apply a colorblind-friendly color palette.

```r
p_color <- accessible_plot(
  p,
  mode = "colorblind"
)

print(p_color)
```

This applies the Cividis color palette to improve color accessibility.

### Continuous Color Scales

The package also supports continuous numerical color scales.

```r
p_continuous <- ggplot(
  mtcars,
  aes(wt, mpg, colour = hp)
) +
  geom_point(size = 3) +
  labs(
    title = "Vehicle Weight and MPG",
    x = "Weight",
    y = "Miles per Gallon",
    colour = "Horsepower"
  )

p_continuous_accessible <- accessible_plot(
  p_continuous,
  mode = "colorblind",
  colour_type = "continuous"
)

print(p_continuous_accessible)
```

### Color and Shape Accessibility

Color is not the only way to distinguish groups in a graph.

Different point shapes can also help users identify categories.

```r
p_shapes <- ggplot(
  mtcars,
  aes(
    wt,
    mpg,
    colour = factor(cyl),
    shape = factor(cyl)
  )
) +
  geom_point(size = 3)

p_shapes_accessible <- accessible_plot(
  p_shapes,
  mode = "colorblind"
)

print(p_shapes_accessible)
```

### Braille-Compatible Description

The `accessible_plot()` function attaches alternative text to a graph for screen-reader and Braille accessibility.

```r
description <- paste(
  "This scatterplot compares vehicle weight",
  "and fuel efficiency.",
  "There are 32 observations.",
  "Heavier vehicles generally have lower",
  "fuel efficiency."
)

p_braille <- accessible_plot(
  p,
  text = description,
  mode = "braille"
)

print(p_braille)
```

The description is attached to the graph as alternative text and printed in the R Console.

### Both Accessibility Modes

Use `"both"` to apply colorblind-friendly colors and attach a Braille-compatible description.

```r
p_both <- accessible_plot(
  p,
  text = description,
  mode = "both"
)

print(p_both)
```

This combines visual and text accessibility in a single graph.

## NVDA and Braille Accessibility

Braille-compatible text output has been tested on Windows using **NVDA (NonVisual Desktop Access)**.

NVDA is free screen-reading software that supports Braille displays and includes a Braille Viewer.

**Download NVDA:**

https://www.nvaccess.org/download/

### Demonstrating Braille Output

1. Install and open NVDA on Windows.
2. Open **NVDA Menu > Tools > Braille Viewer**.
3. Open RStudio and load `stataccess`.
4. Create a graph using `ggplot2`.
5. Run `accessible_plot()` using `mode = "braille"` or `mode = "both"`.
6. Navigate to the description in the R Console.
7. Use NVDA to read the description and observe the Braille output.

Braille Viewer behavior depends on NVDA's focus and output settings. Reading Console text may not be as reliable as reading text in an editor.

A physical Braille display is not required to use NVDA's Braille Viewer.

**Important:** The package provides Braille-compatible text output. It does not implement Braille keyboard input or tactile graphics.

NVDA is optional and is not required to install `stataccess` or use its other features.

## Dependencies

Required R packages:

- `ggplot2`
- `rlang`

Optional R packages:

- `testthat` - Used for package testing.

External accessibility software:

- **NVDA** - Optional screen-reading software used for demonstrating Braille output on Windows.

## Authors

- Nathan Fairhurst
- Sven Engelbrecht

**Bridgewater State University**

## Project Status

**Version 0.1.0**

Developed for **MATH 356: Statistical Programming in R** at Bridgewater State University.

This project focuses on improving the accessibility of statistical visualizations through plot explanations, colorblind-friendly palettes, and Braille-compatible text.
