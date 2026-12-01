test_that("accessible_plot returns a ggplot", {

  p <- ggplot2::ggplot(
    mtcars,
    ggplot2::aes(wt, mpg)
  ) + ggplot2::geom_point()

  result <- accessible_plot(
    p,
    text = "Scatterplot of weight and MPG.",
    mode = "braille"
  )

  expect_s3_class(result, "ggplot")
})


test_that("braille mode adds text", {

  p <- ggplot2::ggplot(
    mtcars,
    ggplot2::aes(wt, mpg)
  ) + ggplot2::geom_point()

  result <- accessible_plot(
    p,
    text = "Scatterplot of weight and MPG.",
    mode = "braille"
  )

  expect_equal(
    ggplot2::get_alt_text(result),
    "Scatterplot of weight and MPG."
  )
})


test_that("invalid input produces an error", {

  expect_error(
    accessible_plot(123, text = "Test")
  )

})

test_that("colorblind mode changes plot colors", {

  p <- ggplot2::ggplot(
    mtcars,
    ggplot2::aes(wt, mpg, colour = factor(cyl))
  ) +
    ggplot2::geom_point()

  result <- accessible_plot(
    p,
    mode = "colorblind"
  )

  expect_s3_class(result, "ggplot")

  expect_false(
    is.null(result$scales$get_scales("colour"))
  )

})

test_that("open_text is optional", {

  p <- ggplot2::ggplot(
    mtcars,
    ggplot2::aes(wt, mpg)
  ) +
    ggplot2::geom_point()

  result <- accessible_plot(
    p,
    text = "Scatterplot of weight and MPG.",
    mode = "braille",
    open_text = FALSE
  )

  expect_s3_class(result, "ggplot")

  expect_equal(
    ggplot2::get_alt_text(result),
    "Scatterplot of weight and MPG."
  )

  expect_error(
    accessible_plot(
      p,
      text = "Test",
      open_text = "yes"
    )
  )
})
