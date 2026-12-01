context("check Grattan palette functions work")

# Create base object to use for test
base_plot <- ggplot(mtcars, aes(x = mpg, y = hp)) +
  geom_point()

p <- base_plot + theme_grattan()



test_that("grattan colour functions work as expected", {

  expect_length(make_grattan_pal()(6), 6)
  expect_length(make_grattan_pal(reverse = TRUE)(6), 6)
  expect_length(make_grattan_pal(palette = "graph")(6), 6)
  expect_length(make_grattan_pal(palette = "diverging")(6), 6)

  expect_length(make_grattan_pal_discrete(6), 6)

  # The graph palette holds 9 colours, since yellow no longer has a light and a
  # dark variant
  expect_length(make_grattan_pal_discrete(9), 9)

  expect_error(make_grattan_pal_discrete(10))

  expect_equal(make_grattan_pal_discrete(n = 5),
               c(grattan_yellow,
                 grattan_orange,
                 grattan_darkorange,
                 grattan_red,
                 grattan_darkred
                ))

  expect_s3_class(scale_colour_grattan(discrete = TRUE), "ScaleDiscrete")
  expect_s3_class(scale_colour_grattan(discrete = FALSE), "ScaleContinuous")
  expect_s3_class(scale_fill_grattan(discrete = TRUE), "ScaleDiscrete")
  expect_s3_class(scale_fill_grattan(discrete = FALSE), "ScaleContinuous")

  plot_w_col <- base_plot +
    geom_point(aes(col = factor(cyl))) +
    scale_colour_grattan(discrete = TRUE)

  expect_is(plot_w_col, "gg")

  plot_w_col_built <- ggplot_build(plot_w_col)

  expect_equal(plot_w_col_built$data[[2]]$colour[1], "#EF7900")

  expect_equal(length(unique(plot_w_col_built$data[[2]]$colour)), 3)

  vdiffr::expect_doppelganger("plot with three colours",
                              plot_w_col)
})


test_that("grattan continuous palette functions work as expected (colour)", {

  plot_cont <- ggplot(mtcars, aes(x = mpg, y = cyl)) +
    geom_point(aes(col = hp)) +
    scale_colour_grattan(discrete = FALSE)

  expect_is(plot_cont, "gg")

  plot_cont_built <- ggplot_build(plot_cont)

  expect_equal(length(unique(plot_cont_built$data[[1]]$colour)), 22)

  expect_equal(plot_cont_built$data[[1]]$colour[1], "#AB4316")

  vdiffr::expect_doppelganger("plot with continuous palette",
                              plot_cont)

})




test_that("grattan continuous palette functions work as expected (fill)", {

  plot_fill <-  ggplot(iris, aes(x = Species, y = Sepal.Length, fill = Sepal.Length)) +
    geom_col() +
    scale_fill_grattan(discrete = FALSE)

  expect_is(plot_fill, "gg")

  plot_fill_built <- ggplot_build(plot_fill)

  expect_equal(length(unique(plot_fill_built$data[[1]]$fill)), 35)

  expect_equal(plot_fill_built$data[[1]]$fill[35], "#9F3A1B")

  vdiffr::expect_doppelganger("plot with fill palette",
                              plot_fill)

})

test_that("scales are discrete by default, unless the palette is continuous", {

  expect_s3_class(scale_colour_grattan(), "ScaleDiscrete")
  expect_s3_class(scale_fill_grattan(), "ScaleDiscrete")
  expect_s3_class(scale_fill_grattan(palette = "graph"), "ScaleDiscrete")
  expect_s3_class(scale_colour_grattan(palette = "sequential"),
                  "ScaleContinuous")
  expect_s3_class(scale_fill_grattan(palette = "diverging"),
                  "ScaleContinuous")

  # An explicit discrete argument wins over the palette
  expect_s3_class(scale_fill_grattan(palette = "graph", discrete = FALSE),
                  "ScaleContinuous")
})

test_that("reverse reverses discrete scales", {

  bar_fills <- function(scale) {
    p <- ggplot(mtcars, aes(x = factor(cyl), fill = factor(cyl))) +
      geom_bar() +
      scale
    ggplot_build(p)$data[[1]]$fill
  }

  point_colours <- function(scale) {
    p <- ggplot(mtcars, aes(x = wt, y = mpg, colour = factor(gear))) +
      geom_point() +
      scale
    unique(ggplot_build(p)$data[[1]]$colour[order(mtcars$gear)])
  }

  expect_equal(bar_fills(scale_fill_grattan()), make_grattan_pal_discrete(3))
  expect_equal(bar_fills(scale_fill_grattan(reverse = TRUE)),
               rev(make_grattan_pal_discrete(3)))

  expect_equal(point_colours(scale_colour_grattan()),
               make_grattan_pal_discrete(3))
  expect_equal(point_colours(scale_colour_grattan(reverse = TRUE)),
               rev(make_grattan_pal_discrete(3)))
})

test_that("reverse reverses continuous scales", {

  fill_range <- function(scale) {
    p <- ggplot(mtcars, aes(x = wt, y = mpg, fill = hp)) +
      geom_point(shape = 21) +
      scale
    built <- ggplot_build(p)$data[[1]]
    built$fill[c(which.min(mtcars$hp), which.max(mtcars$hp))]
  }

  expect_equal(fill_range(scale_fill_grattan(palette = "sequential",
                                             reverse = TRUE)),
               rev(fill_range(scale_fill_grattan(palette = "sequential"))))
})

test_that("default scales pick discrete or continuous from the data", {

  withr::local_options(plot_opts_grattan)

  discrete_plot <- ggplot(mtcars, aes(x = factor(cyl), fill = factor(cyl))) +
    geom_bar()
  continuous_plot <- ggplot(mtcars, aes(x = wt, y = mpg, colour = hp)) +
    geom_point()

  expect_equal(ggplot_build(discrete_plot)$data[[1]]$fill,
               make_grattan_pal_discrete(3))
  expect_equal(
    ggplot_build(continuous_plot)$data[[1]]$colour,
    ggplot_build(continuous_plot +
                   scale_colour_grattan(discrete = FALSE))$data[[1]]$colour
  )
})

test_that("legacy colour names alias their replacement", {

  # Kept so old chart scripts keep working
  expect_equal(grattan_lightorange, grattan_orange)
  expect_equal(grattan_lightorange3, grattan_orange3)
  expect_equal(grattan_lightyellow, grattan_yellow)
  expect_equal(grattan_lightyellow5, grattan_yellow5)
  expect_equal(grattan_darkyellow, grattan_yellow)
  expect_equal(grattan_darkyellow5, grattan_yellow5)
  expect_equal(grattan_lightred, grattan_red)
  expect_equal(grattan_lightblue8, grattan_blue8)
})
