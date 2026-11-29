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

test_that("plots draw date axes in all units and number formats with date parts", {
  stamps <- list(
    years = as.Date("2020-01-01") + c(0, 400, 800, 1200),
    months = as.Date("2024-01-15") + c(0, 31, 62, 95),
    days = as.POSIXct("2024-03-01 10:15:30", tz = "UTC") + c(0, 86400, 172800, 259200)
  )
  fmts <- c("dddd d mmmm yyyy", "ddd h:mm:ss", "m/d/yy h:m:s", "yyyy-mm-dd hh:mm:ss", "[h]:mm", "mmm-yy")
  for (nm in names(stamps)) {
    df <- data.frame(t = stamps[[nm]], v = c(3, 5, 2, 4))
    wb <- openxlsx2::wb_workbook()$add_worksheet("Data")$add_data(x = df)
    d <- openxlsx2::wb_data(wb, sheet = "Data")
    for (f in fmts) {
      ch <- ec("line")$add_series(name = v, data = d, label = t)$set_x_axis(format = f)
      expect_no_error(gap_plot(ch))
    }
    ch <- ec("line")$add_series(name = v, data = d, label = t)$set_x_axis(min = 1, max = 100000)
    expect_no_error(gap_plot(ch))
  }
})

test_that("plots draw grids, bubbles, doughnut labels and stock charts with options", {
  d <- plot_branch_data()
  ch <- ec("line")$add_series(name = z, data = d, label = k, marker = "none")$
    set_x_axis(grid_lines = "solid", grid_color = "FF0000", grid_width = 2,
               minor_grid_lines = "dash", minor_grid_color = "00FF00", minor_grid_width = 1)$
    set_y_axis(grid_lines = "solid", grid_color = "FF0000", grid_width = 2,
               minor_grid_lines = "dash", minor_tick = "out", log_base = 10)
  expect_no_error(gap_plot(ch))
  ch <- ec("bubble")$set_bubble_options(size_represents = "w")$
    add_series(name = v, data = d, label = z, weight = o)$set_y_axis(log_base = 10)
  expect_no_error(gap_plot(ch))
  ch <- ec("doughnut")$set_pie_options(hole_size = 50)$add_series(name = z, data = d, label = k)$
    set_data_label_style(show_val = TRUE, pos = "ctr")
  expect_no_error(gap_plot(ch))
  for (type in c("stockChart")) {
    ch <- ec(type)$add_series(data = d, name = z, label = k, show_line = FALSE)$
      add_series(data = d, name = o, label = k, show_line = FALSE)$
      add_series(data = d, name = w, label = k, show_line = FALSE)$
      add_series(data = d, name = cl, label = k, show_line = FALSE)
    ch$up_down_bars <- TRUE
    expect_no_error(gap_plot(ch))
  }
})
