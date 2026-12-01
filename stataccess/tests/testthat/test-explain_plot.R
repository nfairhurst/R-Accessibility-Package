test_that("explain_plot returns the plot invisibly", {
  p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point()
  out <- capture.output(result <- explain_plot(p, viewer = FALSE))
  expect_s3_class(result, "ggplot")
})

test_that("explain_plot describes axes and chart type", {
  p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point()
  out <- gsub("\\s+", " ", paste(capture.output(explain_plot(p, viewer = FALSE)), collapse = " "))
  expect_match(out, "SCATTER PLOT")
  expect_match(out, "wt goes on the horizontal axis")
  expect_match(out, "mpg goes on the vertical axis")
})

test_that("explain_plot reports the title and colourblind palette", {
  p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg, colour = factor(cyl))) +
    ggplot2::geom_point() +
    ggplot2::labs(title = "Weight and fuel economy")
  p <- accessible_plot(p, mode = "colorblind")
  out <- gsub("\\s+", " ", paste(capture.output(explain_plot(p, viewer = FALSE)), collapse = " "))
  expect_match(out, "Weight and fuel economy", fixed = TRUE)
  expect_match(out, "viridis")
})

test_that("explain_plot rejects things that are not ggplots", {
  expect_error(explain_plot(mtcars, viewer = FALSE))
})
