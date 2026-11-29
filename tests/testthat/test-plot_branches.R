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

test_that("theme colors with tints, text faces and number formats reach their branches", {
  d <- plot_branch_data()
  for (th in 0:11) {
    for (tint in c(0.4, -0.4)) {
      ch <- ec("bar")$add_series(name = z, data = d, label = k, color = openxlsx2::wb_color(theme = th, tint = tint))
      expect_no_error(gap_plot(ch))
    }
  }
  ch <- ec("bar")$add_series(name = z, data = d, label = k, color = openxlsx2::wb_color(auto = TRUE))
  expect_no_error(gap_plot(ch))
  for (st in list(list(italic = TRUE), list(bold = TRUE), list(bold = TRUE, italic = TRUE))) {
    ch <- do.call(ec("bar")$add_series(name = z, data = d, label = k)$set_x_axis, st)
    expect_no_error(gap_plot(ch))
  }
  for (f in c("0\\", "\"x\"0", "0\\%", "[Red]0.0", "0.0E+00", "_(0*-", "0.0%", "#,##0;[Red]-#,##0")) {
    expect_type(encharter:::plot_format(c(1.5, -2, 1234.5), f), "character")
  }
  stamps <- as.Date("2024-01-15") + c(0, 31, 62, 95)
  wb <- openxlsx2::wb_workbook()$add_worksheet("Data")$add_data(x = data.frame(t = stamps, v = c(3, 5, 2, 4)))
  dd <- openxlsx2::wb_data(wb, sheet = "Data")
  for (f in c("yyyy\\", "d\\", "dd\"x\"", "ddd", "m", "mm")) {
    ch <- ec("line")$add_series(name = v, data = dd, label = t)$set_x_axis(format = f)
    expect_no_error(gap_plot(ch))
  }
})

test_that("plots read series from sheet references in several layouts", {
  wb <- openxlsx2::wb_workbook()$add_worksheet("Data")$add_data(x = data.frame(
    k = c("a", "b", "c", "d"), v = c(3, 4, 2, 5), w = c(5, 6, 4, 7)))$
    add_data(dims = "F1", x = t(c(1, 3, 2, 4)), col_names = FALSE)$
    add_data(dims = "F3", x = t(c("p", "q", "r", "s")), col_names = FALSE)
  plot_refs <- function(...) {
    ch <- ec("line")$add_series(...)
    f <- tempfile(fileext = ".png")
    grDevices::png(f, 600, 400)
    on.exit(grDevices::dev.off(), add = TRUE)
    plot(ch, wb = wb)
  }
  expect_no_error(plot_refs(name = "Data!$B$1", data = "Data!$B$2:$B$5", label = "Data!$A$2:$A$5"))
  expect_no_error(plot_refs(name = "Data!$B$1", data = "Data!$B$2:$B$5"))
  expect_no_error(plot_refs(name = "Data!$B$1", data = "Data!$B$2:$B$5", label = "Data!$A$2:$A$3"))
  expect_no_error(plot_refs(name = "Data!$Z$9", data = "Data!$F$1:$I$1", label = "Data!$F$3:$I$3"))
  expect_no_error(plot_refs(name = "Data!$B$1", data = "Data!$B$2:$B$5", label = "Data!$Z$20:$Z$21"))
  expect_no_error(plot_refs(name = "Data!$B$1", data = "Data!$Z$20:$Z$21", label = "Data!$A$2:$A$5"))
})

test_that("plot_format keeps a trailing backslash in date formats", {
  expect_type(encharter:::plot_format(as.Date("2024-03-05"), "yyyy\\"), "character")
  expect_type(encharter:::plot_format(as.Date("2024-03-05"), "d\\"), "character")
})

test_that("plots combine secondary axes, labels, ticks and log scales for all chart types", {
  d <- plot_branch_data()
  for (type in c("bar", "col", "line", "scatter")) {
    for (sec in c("x", "y", "xy")) {
      for (fmt in list(NULL, "0.0")) {
        ch <- ec(type)$add_series(name = v, data = d, label = k, marker = "none")$
          add_series(name = w, data = d, label = z, secondary = sec, marker = "circle")$
          set_data_label_style(show_val = TRUE, pos = "t")$
          set_x_axis(minor_tick = "cross", format = fmt)$set_y_axis(minor_tick = "in", crosses = "max", format = fmt)
        ch$series_data[[1]]$point_labels <- list(list(idx = 0, delete = TRUE), list(idx = 1, show_val = TRUE))
        expect_no_error(gap_plot(ch))
      }
    }
    ch <- ec(type)$add_series(name = z, data = d, label = z)$set_y_axis(log_base = 10, min = 1, max = 100)$
      set_x_axis(log_base = 2, crosses = "max")
    expect_no_error(gap_plot(ch))
  }
  ch <- ec("pie")$add_series(name = v, data = d, label = k)$set_data_label_style(show_val = TRUE, pos = "bestFit")
  ch$series_data[[1]]$point_labels <- list(list(idx = 0, delete = TRUE))
  expect_no_error(gap_plot(ch))
})
