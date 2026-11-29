plot_branch_data <- function() {
  wb <- openxlsx2::wb_workbook()$add_worksheet("Data")$add_data(x = data.frame(
    k = c("a", "b", "c", "d", "e"), v = c(3, NA, 2, 5, 4), w = c(5, 6, 4, NA, 7),
    z = c(1, 2, 3, 4, 5), o = c(2, 3, 2, 4, 3), cl = c(3, 2, 4, 3, 5)))
  openxlsx2::wb_data(wb, sheet = "Data")
}

test_that("plots draw with missing values, label positions and legend overlays", {
  d <- plot_branch_data()
  for (pos in c("t", "b", "l", "r", "ctr", "inEnd", "outEnd")) {
    for (type in c("bar", "col", "line", "scatter")) {
      ch <- ec(type)$add_series(name = v, data = d, label = k, marker = "circle")$
        add_series(name = w, data = d, label = k, secondary = "y")$
        set_data_label_style(show_val = TRUE, show_cat = TRUE, show_legend_key = TRUE, pos = pos, fill = "FFFF00")$
        set_legend_style(pos = "b", overlay = TRUE)
      expect_no_error(gap_plot(ch))
    }
  }
  for (lp in c("t", "b", "r", "l")) {
    ch <- ec("col")$add_series(name = v, data = d, label = k)$set_legend_style(pos = lp, overlay = TRUE)
    expect_no_error(gap_plot(ch))
  }
})

test_that("plots draw error bars, trendlines, secondary x axes and rotated labels", {
  d <- plot_branch_data()
  for (type in c("bar", "col", "line", "scatter")) {
    ch <- ec(type)$add_series(name = v, data = d, label = k,
                              error_bars = list(type = "fixedVal", value = 1))$
      add_series(name = w, data = d, label = k, secondary = "xy",
                 trendline = list(type = "exp"))$
      add_series(name = o, data = d, label = k, trendline = list(type = "poly", order = 2))$
      add_series(name = cl, data = d, label = k, trendline = list(type = "movingAvg", period = 3))$
      set_x_axis(rotation = 45, minor_tick = "out")$set_y_axis(minor_tick = "out")
    expect_no_error(gap_plot(ch))
    ch <- ec(type)$add_series(name = v, data = d, label = k, secondary = "x")$
      set_x_axis(rotation = -45)$set_y_axis(crosses = "max")
    expect_no_error(gap_plot(ch))
  }
})

test_that("plots draw stock, pie, doughnut and bubble charts with gaps", {
  d <- plot_branch_data()
  for (type in c("pie", "doughnut")) {
    ch <- ec(type)$add_series(name = v, data = d, label = k)$set_data_label_style(show_val = TRUE, pos = "outEnd")
    expect_no_error(gap_plot(ch))
  }
  ch <- ec("bubble")$add_series(name = v, data = d, label = z, weight = o)$set_data_label_style(pos = "r")
  expect_no_error(gap_plot(ch))
})
