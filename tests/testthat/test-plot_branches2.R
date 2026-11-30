test_that("plots resolve names and labels on other sheets and unreadable names", {
  wb <- openxlsx2::wb_workbook()$add_worksheet("Data")$add_worksheet("Other")
  wb$add_data(sheet = "Data", x = data.frame(k = c("a", "b", "c", "d"), v = c(3, 4, 2, 5)))
  wb$add_data(sheet = "Other", x = data.frame(n = c("x", "y"), m = c(1, 2)))
  draw <- function(...) {
    ch <- ec("line")$add_series(...)
    grDevices::png(tempfile(fileext = ".png"), 600, 400)
    on.exit(grDevices::dev.off(), add = TRUE)
    plot(ch, wb = wb)
  }
  expect_no_error(draw(name = "Other!$B$1", data = "Data!$B$2:$B$5", label = "Data!$A$2:$A$5"))
  expect_no_error(draw(name = "Nope!$A$1", data = "Data!$B$2:$B$5", label = "Data!$A$2:$A$5"))
  expect_no_error(draw(name = "Data!$B$1", data = "Data!$B$2:$B$5", label = "Data!$A$2:$A$5"))
})

test_that("plots draw trendlines with fixed intercepts and default periods", {
  wb <- openxlsx2::wb_workbook()$add_worksheet("Data")$add_data(x = data.frame(
    k = c("a", "b", "c", "d", "e"), v = c(3, 4, 2, 5, 4), w = c(1, 2, 4, 8, 16)))
  d <- openxlsx2::wb_data(wb, sheet = "Data")
  for (tl in list(list(type = "poly", order = 2, intercept = 1), list(type = "exp", intercept = 1),
                  list(type = "linear", intercept = 1), list(type = "log"), list(type = "power"))) {
    ch <- ec("line")$add_series(name = w, data = d, label = k, trendline = tl)
    # essentially perfect fit: summary may be unreliable
    expect_no_error(suppressWarnings(gap_plot(ch)))
  }
  ch <- ec("line")$add_series(name = w, data = d, label = k, trendline = list(type = "poly", order = 2))
  ch$series_data[[1]]$trendline$intercept <- 1
  expect_no_error(gap_plot(ch))
  for (type in c("movingAvg", "bogus")) {
    ch <- ec("line")$add_series(name = w, data = d, label = k, trendline = list(type = "linear"))
    ch$series_data[[1]]$trendline$type <- type
    expect_no_error(gap_plot(ch))
  }
  for (dir in c("plus", "minus", "both")) {
    ch <- ec("col")$add_series(name = v, data = d, label = k, error_bars = list(type = "stdDev", direction = dir))
    expect_no_error(gap_plot(ch))
  }
})

test_that("plots draw grid lines with and without colors and widths", {
  d <- plot_branch_data()
  for (major in list(list(), list(grid_color = "FF0000"), list(grid_width = 2))) {
    for (minor in list(list(), list(minor_grid_color = "00FF00"), list(minor_grid_width = 2))) {
      ch <- ec("line")$add_series(name = z, data = d, label = k)
      ch <- do.call(ch$set_y_axis, c(list(grid_lines = "solid", minor_grid_lines = "solid"), major, minor))
      expect_no_error(gap_plot(ch))
    }
  }
})

test_that("plots align categories of unequal series and draw a single date", {
  wb <- openxlsx2::wb_workbook()$add_worksheet("Data")$add_data(x = data.frame(
    k = c("a", "b", NA, NA, NA), v = c(3, 4, 2, 5, 6), w = c(1, 2, 3, 4, 5)))
  ch <- ec("col")$add_series(name = "Data!$B$1", data = "Data!$B$2:$B$6", label = "Data!$A$2:$A$3")$
    add_series(name = "Data!$C$1", data = "Data!$C$2:$C$6")
  grDevices::png(tempfile(fileext = ".png"), 600, 400)
  expect_no_error(plot(ch, wb = wb))
  grDevices::dev.off()
  wb2 <- openxlsx2::wb_workbook()$add_worksheet("Data")$add_data(x = data.frame(t = as.Date("2024-01-15") + c(0, 0), v = c(3, 4)))
  d <- openxlsx2::wb_data(wb2, sheet = "Data")
  ch <- ec("line")$add_series(name = v, data = d, label = t)
  expect_no_error(gap_plot(ch))
})
