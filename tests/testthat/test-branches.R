test_that("data label flags are written for both values", {
  g <- gap_wb()
  pie <- ec("pie")$add_series(name = v, data = g$d, label = k)$
    set_data_label_style(show_val = TRUE, show_cat = TRUE, show_percent = TRUE, show_legend_key = TRUE,
                         leader_lines = TRUE)
  xml <- as.character(pie$render())
  expect_match(xml, '<c:showCatName val="1"/>', fixed = TRUE)
  expect_match(xml, '<c:showPercent val="1"/>', fixed = TRUE)
  bubble <- ec("bubble")$add_series(name = v, data = g$d, label = w, weight = w)$
    set_data_label_style(show_val = TRUE, show_bubble_size = TRUE)
  expect_match(as.character(bubble$render()), '<c:showBubbleSize val="1"/>', fixed = TRUE)
  lbl <- function(type, extra) {
    flags <- '<c:showLegendKey val="1"/><c:showVal val="1"/><c:showCatName val="1"/><c:showSerName val="0"/>'
    paste0("<c:dLbls><c:dLbl><c:idx val=\"0\"/>", flags, extra, "</c:dLbl>", flags, extra, "</c:dLbls>")
  }
  pie_xml <- paste0('<c:pieChart><c:varyColors val="1"/>', gap_ser(0, lbl("pie", '<c:showPercent val="1"/><c:showBubbleSize val="0"/>'),
                    "<c:cat>", gap_lit(1:3), "</c:cat><c:val>", gap_lit(c(3, 4, 2)), "</c:val>"), "</c:pieChart>")
  loaded <- gap_chart(pie_xml)
  expect_match(as.character(loaded$render()), '<c:dLbl><c:idx val="0"/>.*<c:showPercent val="1"/>')
})

test_that("secondary axis arguments and template settings are accepted", {
  g <- gap_wb()
  ch <- ec("line")$add_series(name = v, data = g$d, label = k, secondary = FALSE)$
    add_series(name = w, data = g$d, label = k, secondary = "xy")
  expect_equal(ch$series_data[[1]]$sec_type, "none")
  expect_equal(ch$series_data[[2]]$sec_type, "xy")
  surface <- ec("surface")$add_series(name = v, data = g$d, label = k, filled = TRUE)
  expect_match(as.character(surface$render()), '<c:wireframe val="1"/>', fixed = TRUE)
})

test_that("axis label colors follow the font color, the axis color or none", {
  g <- gap_wb()
  mk <- function(...) {
    ec("line")$add_series(name = v, data = g$d, label = k)$set_x_axis(...)$set_y_axis(...)
  }
  for (args in list(list(font_color = "FF0000"), list(color = "none"), list(color = "00FF00"))) {
    expect_no_error(do.call(mk, args)$render())
  }
})

test_that("charts with text styles, trendline flags and secondary axes survive a round trip", {
  wb <- openxlsx2::wb_workbook()$add_worksheet("Data")$add_data(x = data.frame(
    k = c("a", "b", "c", "d"), v = c(3, 4, 2, 5), w = c(5, 6, 4, 7)))
  d <- openxlsx2::wb_data(wb, sheet = "Data")
  charts <- list(
    ec("line")$add_series(name = v, data = d, label = k, marker = "circle", marker_fill = "FF0000",
                          trendline = list(type = "linear", name = "Trend", show_r2 = FALSE, show_eq = FALSE))$
      set_x_axis(rev = TRUE, rotation = 30, font_size = 9, bold = TRUE, italic = TRUE)$
      set_x_title("X", bold = TRUE, italic = TRUE)$
      set_data_label_style(show_val = TRUE, pos = "t"),
    ec("line")$add_series(name = v, data = d, label = k, secondary = "x")$add_series(name = w, data = d, label = k),
    ec("line")$add_series(name = v, data = d, label = k, secondary = "y"),
    ec("line")$add_series(name = v, data = d, label = k, secondary = "xy")$add_series(name = w, data = d, label = k),
    ec("bar3DChart")$add_series(name = v, data = d, label = k)$set_3d_options(right_angle_axes = TRUE)
  )
  for (i in seq_along(charts)) wb$add_encharter(dims = sprintf("A%d:H%d", 10 * i, 10 * i + 8), graph = charts[[i]])
  for (i in seq_along(charts)) {
    loaded <- encharter_load(wb, i)
    expect_no_error(loaded$render())
  }
  expect_true(encharter_load(wb, 1)$x_title$style$bold)
  expect_equal(encharter_load(wb, 3)$series_data[[1]]$sec_type, "y")
  expect_equal(encharter_load(wb, 4)$series_data[[1]]$sec_type, "xy")
})

test_that("extended charts keep text styles, rotation and axis line widths", {
  wb <- openxlsx2::wb_workbook()$add_worksheet("Data")$add_data(
    x = data.frame(k = c("a", "b", "c", "d"), v = c(3, -1, 2, 5)))
  charts <- list()
  for (pos in c("l", "r", "b", "t")) {
    charts[[length(charts) + 1L]] <- ec("waterfall")$
      add_series(name = "Data!$B$1", data = "Data!$B$2:$B$5", label = "Data!$A$2:$A$5")$
      set_x_axis(bold = TRUE, italic = TRUE, rotation = 30, font_size = 9, line_width = 2, color = "FF0000")$
      set_y_axis(bold = FALSE, italic = FALSE, line_width = 1)$
      set_legend_style(pos = pos, bold = TRUE, italic = TRUE, font_size = 9, color = "00FF00")$
      set_data_label_style(show_val = TRUE, pos = "outEnd")
  }
  for (i in seq_along(charts)) {
    wb$add_encharter(dims = sprintf("D%d:K%d", 10 * i, 10 * i + 8), graph = charts[[i]])
    expect_no_error(plot(charts[[i]], wb = wb))
    expect_no_error(encharter_load(wb, i)$render())
  }
  loaded <- encharter_load(wb, 1)
  expect_true(loaded$axis_params$x$bold)
  expect_equal(loaded$axis_params$x$rotation, 30)
})

test_that("extended charts write style flags set to FALSE and default line widths", {
  wb <- openxlsx2::wb_workbook()$add_worksheet("Data")$add_data(
    x = data.frame(k = c("a", "b", "c", "d"), v = c(3, -1, 2, 5)))
  d <- openxlsx2::wb_data(wb, sheet = "Data")
  ch <- ec("waterfall")$add_series(name = v, data = d, label = k)$
    set_x_axis(bold = FALSE, italic = FALSE)$set_y_axis(rotation = 20)$
    set_legend_style(pos = "b", bold = FALSE, italic = FALSE)$
    set_data_label_style(show_val = TRUE, bold = FALSE, italic = FALSE, rotation = 45)
  ch$axis_params$x["line_width"] <- list(NULL)
  x <- ch$render()
  expect_match(x, 'rot="2700000"', fixed = TRUE)
  expect_match(x, 'rot="1200000"', fixed = TRUE)
  expect_match(x, 'w="9525"', fixed = TRUE)
  expect_match(x, 'b="0"', fixed = TRUE)
  expect_match(x, 'i="0"', fixed = TRUE)
  ch$set_chart_title("Title")
  ch$chart_title$style$rotation <- 30
  expect_match(ch$render(), 'rot="1800000"', fixed = TRUE)
  d <- openxlsx2::wb_data(wb, sheet = "Data", col_names = FALSE)
  ch <- ec("waterfall")$add_series(name = B, data = d, label = A)
  expect_no_error(ch$render())
})
