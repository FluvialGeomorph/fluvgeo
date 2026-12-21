test_that("goodness-of-fit graphs build and draw without deprecated ggplot2 APIs", {
  withr::local_options(lifecycle_verbosity = "error")
  stats <- expand.grid(reach_name = "Test", region = c("A", "B"),
                       bankfull_elevation = c(103, 104, 105))
  for (name in c("rmse_area", "rmse_width", "rmse_depth",
                 "mae_area", "mae_width", "mae_depth"))
    stats[[name]] <- seq_len(nrow(stats))

  for (stat in c("MAE", "RMSE")) {
    p <- gof_graph(stats, "Test", 104, stat)
    expect_no_warning(built <- ggplot2::ggplot_build(p))
    expect_equal(nrow(built$layout$layout), 3L)
    expect_equal(unique(built$data[[1]]$linewidth), 0.75)
    expect_equal(unique(built$data[[2]]$xintercept), 104)
    expect_equal(p$theme$legend.position, "inside")
    expect_equal(p$theme$legend.position.inside, c(0.15, 0.9))
    expect_no_warning(ggplot2::ggplotGrob(p))
  }
})

test_that("regional hydraulic geometry graphs retain mappings and line widths", {
  withr::local_options(lifecycle_verbosity = "error")
  dims <- expand.grid(reach_name = c("A", "B"), cross_section = 1:12,
                      xs_type = c("Regional curve", "DEM derived cross section"))
  dims$bankfull_elevation <- 104
  dims$drainage_area <- dims$cross_section
  dims$xs_area <- dims$drainage_area * 10
  dims$xs_width <- dims$drainage_area * 2
  dims$xs_depth <- dims$drainage_area * 0.5
  for (streams in list("A", c("A", "B"))) {
    for (trend in c(FALSE, TRUE)) {
      for (log in c(FALSE, TRUE)) {
        p <- reach_rhg_graph(dims, streams, rep(104, length(streams)),
                             xs_trend = trend, log_scale = log)
        expect_no_warning(built <- ggplot2::ggplot_build(p))
        expect_equal(nrow(built$layout$layout), 3L)
        expect_equal(unique(built$data[[1]]$linewidth), 1)
        expect_equal(unique(built$data[[2]]$size), 1)
        expect_no_warning(ggplot2::ggplotGrob(p))
      }
    }
  }
})

test_that("bend centers use a single annotation without recycling warnings", {
  withr::local_options(lifecycle_verbosity = "error")
  p <- bend_raduis_plot(sin_bankline_points_sf, 1, 1, "UTM 16N")
  expect_no_warning(built <- ggplot2::ggplot_build(p))
  expect_equal(nrow(built$data[[2]]), 1L)
  expect_equal(built$data[[2]]$size, 3)
  expect_equal(built$data[[2]]$colour, "blue")
  expect_no_warning(ggplot2::ggplotGrob(p))
})
