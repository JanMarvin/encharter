test_that("plots draw horizontal bars with secondary axes, labels and layouts", {
  d <- plot_branch_data()
  for (sec in c("y", "x", "xy")) {
    for (pos in c("t", "b", "l", "r", "ctr", "inEnd", "outEnd")) {
      ch <- ec("bar")$add_series(name = v, data = d, label = k, dir = "bar")$
        add_series(name = w, data = d, label = k, dir = "bar", secondary = sec)$
        set_data_label_style(show_val = TRUE, show_legend_key = TRUE, pos = pos)
      expect_no_error(gap_plot(ch))
    }
    ch <- ec("bar")$add_series(name = v, data = d, label = k, dir = "bar")$add_series(name = w, data = d, label = k, dir = "bar", secondary = sec)
    ch$axis_params$y2$format <- "0.00"
    expect_no_error(gap_plot(ch))
    ch$plot_layout <- list(target = "inner", x = 0.2, y = 0.1, w = 0.7, h = 0.7)
    expect_no_error(gap_plot(ch))
  }
  ch <- ec("bar")$add_series(name = v, data = d, label = k, dir = "bar", invert_if_negative = TRUE)$set_x_axis(crosses = "max")$set_y_axis(crosses = "max")
  expect_no_error(gap_plot(ch))
  ch <- ec("col")$add_series(name = v, data = d, label = k, grouping = "percentStacked", secondary = "y")
  expect_no_error(gap_plot(ch))
  ch <- ec("area")$add_series(name = v, data = d, label = k)$set_y_axis(log_base = 10, min = 1, max = 100)
  expect_no_error(gap_plot(ch))
})

test_that("plots draw lines, stock charts, ticks, label positions, scatter ticks and pie of pie splits", {
  d <- plot_branch_data()
  ch <- ec("line")$add_series(name = v, data = d, label = k)$add_series(name = w, data = d, label = k)
  ch$high_low_lines <- TRUE
  ch$drop_lines <- TRUE
  expect_no_error(gap_plot(ch))
  ch <- ec("stock")$add_series(name = z, data = d, label = k)$add_series(name = v, data = d, label = k)$add_series(name = w, data = d, label = k)$add_series(name = cl, data = d, label = k)
  expect_no_error(gap_plot(ch))
  for (mt in c("none", "in", "out", "cross")) {
    ch <- ec("col")$add_series(name = z, data = d, label = k)$set_x_axis(major_tick = mt, minor_tick = mt)$set_y_axis(major_tick = mt, minor_tick = mt)
    expect_no_error(gap_plot(ch))
  }
  for (lp in c("low", "high", "nextTo", "none")) {
    for (type in c("bar", "col")) {
      ch <- ec(type)$add_series(name = z, data = d, label = k, dir = if (type == "bar") "bar" else "col")$set_x_axis(label_pos = lp)$set_y_axis(label_pos = lp)
      expect_no_error(gap_plot(ch))
    }
  }
  ch <- ec("line")$add_series(name = z, data = d, label = k)$set_y_axis(cross_between = "midCat")
  expect_no_error(gap_plot(ch))
  ch <- ec("scatter")$add_series(name = z, data = d, label = o)$set_x_axis(minor_tick = "out")$set_y_axis(minor_tick = "none")
  expect_no_error(gap_plot(ch))
  for (st in c("auto", "cust", "percent", "pos", "val")) {
    for (ty in c("pie", "bar")) {
      ch <- ec("ofPie")$add_series(name = z, data = d, label = k)
      ch$of_pie_type <- ty
      ch$split_type <- st
      ch$split_pos <- if (st == "cust") c(0, 1) else 2
      expect_no_error(gap_plot(ch))
    }
  }
  dz <- d
  dz$z <- c(1, 2, 3, 0, 0)
  ch <- ec("ofPie")$add_series(name = z, data = dz, label = k)
  expect_no_error(gap_plot(ch))
  ch$of_pie_type <- "bar"
  expect_no_error(gap_plot(ch))
})

test_that("plots draw combined bar and scatter charts, areas, data labels, data tables and point styles", {
  d <- plot_branch_data()
  ch <- ec("bar")$add_series(name = z, data = d, label = k, dir = "bar")$
    add_series(name = o, data = d, label = z, type = "scatterChart")
  expect_no_error(gap_plot(ch))
  ch <- ec("area")$add_series(name = z, data = d, label = k)
  expect_no_error(gap_plot(ch))
  ch <- ec("bar")$add_series(name = v, data = d, label = k, dir = "bar", invert_if_negative = TRUE, line_color = "FF0000")
  expect_no_error(gap_plot(ch))
  ch <- ec("col")$add_series(name = z, data = d, label = k, line_color = "FF0000")
  expect_no_error(gap_plot(ch))
  ch <- ec("stock")$add_series(name = v, data = d, label = k)$add_series(name = z, data = d, label = k)$add_series(name = o, data = d, label = k)$add_series(name = w, data = d, label = k)
  expect_no_error(gap_plot(ch))
  ch <- ec("line")$add_series(name = z, data = d, label = k, marker = "circle")$set_data_label_style(show_val = TRUE, show_cat = TRUE, fill = "FFFF00", align = "l")
  expect_no_error(gap_plot(ch))
  ch$label_params$align <- "r"
  expect_no_error(gap_plot(ch))
  ch$label_params$align <- "ctr"
  expect_no_error(gap_plot(ch))
  ch <- ec("bar")$add_series(name = z, data = d, label = k, dir = "bar")$set_data_label_style(show_val = TRUE, show_cat = TRUE, fill = "FFFF00", align = "r", pos = "l")
  expect_no_error(gap_plot(ch))
  ch$label_params$align <- "l"
  ch$label_params$pos <- "r"
  expect_no_error(gap_plot(ch))
  ch$label_params$align <- "ctr"
  expect_no_error(gap_plot(ch))
  ch <- ec("col")$add_series(name = z, data = d, label = k)$set_data_table(TRUE)
  expect_no_error(gap_plot(ch))
  ch <- ec("col")$add_series(name = v, data = d, label = k)$set_data_table(TRUE)
  expect_no_error(gap_plot(ch))
  ch <- ec("ofPie")$add_series(name = z, data = d, label = k)
  ch$split_type <- "pos"
  ch$split_pos <- NULL
  expect_no_error(gap_plot(ch))
  ch <- ec("pie")$add_series(name = z, data = d, label = k, color = c("FF0000", "00FF00", "0000FF", "FFFF00", "00FFFF"))
  expect_no_error(gap_plot(ch))
  ch <- ec("line")$add_series(name = z, data = d, label = k, marker = "circle")
  ch$series_data[[1]]$points <- list(list(idx = 1, marker = list(symbol = "none")), list(idx = 2, marker = list(symbol = "square")), list(idx = 3))
  expect_no_error(gap_plot(ch))
  ch <- ec("scatter")$add_series(name = z, data = d, label = o)$set_data_label_style(show_val = TRUE)
  ch$series_data[[1]]$point_labels <- list(list(idx = 1, delete = TRUE), list(idx = 2, show_val = TRUE, pos = "r"))
  expect_no_error(gap_plot(ch))
})

test_that("plots draw point label fills and alignments, borders, stock candles and axis crossings", {
  d <- plot_branch_data()
  for (al in c("l", "r", "ctr")) {
    for (type in c("line", "col")) {
      ch <- ec(type)$add_series(name = z, data = d, label = k, marker = "circle")$set_data_label_style(show_val = TRUE, show_cat = TRUE, show_legend_key = TRUE)
      ch$series_data[[1]]$point_labels <- list(list(idx = 0, fill = "FFFF00", style = list(align = al)), list(idx = 1, style = list(align = al)))
      expect_no_error(gap_plot(ch))
    }
    ch <- ec("bar")$add_series(name = z, data = d, label = k, dir = "bar")$set_data_label_style(show_val = TRUE, show_cat = TRUE)
    ch$series_data[[1]]$point_labels <- list(list(idx = 0, fill = "FFFF00", style = list(align = al)))
    expect_no_error(gap_plot(ch))
  }
  ch <- ec("col")$add_series(name = v, data = d, label = k, invert_if_negative = TRUE)
  ch$series_data[[1]]$border <- list(color = "FF0000")
  ch$series_data[[1]]$points <- list(list(idx = 0, color = "00FF00", border = list(color = "0000FF")), list(idx = 1, color = "none"))
  expect_no_error(gap_plot(ch))
  ch$series_data[[1]]$color <- "none"
  ch$series_data[[1]]$border <- NULL
  expect_no_error(gap_plot(ch))
  ch <- ec("stock")$add_series(name = v, data = d, label = k)$add_series(name = z, data = d, label = k)$add_series(name = o, data = d, label = k)$add_series(name = w, data = d, label = k)
  expect_no_error(gap_plot(ch))
  ch <- ec("stock")$add_series(name = z, data = d, label = k)$add_series(name = z, data = d, label = k)$add_series(name = o, data = d, label = k)$add_series(name = cl, data = d, label = k)
  expect_no_error(gap_plot(ch))
  ch <- ec("area")$add_series(name = z, data = d, label = k)
  expect_no_error(gap_plot(ch))
  ch <- ec("area")$add_series(name = z, data = d, label = k)$set_y_axis(log_base = 10, min = 1, max = 100)
  expect_no_error(gap_plot(ch))
  ch <- ec("bar")$add_series(name = z, data = d, label = k, dir = "bar")$add_series(name = w, data = d, label = k, dir = "bar", secondary = "x")
  expect_no_error(gap_plot(ch))
  ch <- ec("bar")$add_series(name = z, data = d, label = k, dir = "bar")$set_x_axis(cross_between = "midCat")$set_y_axis(cross_between = "midCat")
  expect_no_error(gap_plot(ch))
  ch <- ec("bar")$add_series(name = z, data = d, label = k, dir = "bar")$set_x_axis(major_tick = "out", minor_tick = "out")
  expect_no_error(gap_plot(ch))
  ch$axis_params$x$cross_between <- "midCat"
  expect_no_error(gap_plot(ch))
  ch$axis_params$y$cross_between <- "midCat"
  expect_no_error(gap_plot(ch))
  ch$axis_params$x$tick_mark_skip <- 2
  expect_no_error(gap_plot(ch))
})

test_that("plots draw wrapped labels, inverted bars, candles and pie outlines", {
  d <- plot_branch_data()
  wbn <- openxlsx2::wb_workbook()$add_worksheet("Data")$add_data(x = data.frame(k = c("a", "b", "c", "d", "e"), neg = c(3, -1, 2, -5, 4)))
  dn <- openxlsx2::wb_data(wbn, sheet = "Data")
  for (al in c("l", "r", "ctr")) {
    ch <- ec("line")$add_series(name = z, data = d, label = k, marker = "circle")$set_data_label_style(show_val = TRUE, show_cat = TRUE)
    ch$label_params$sep <- "\n"
    ch$series_data[[1]]$point_labels <- list(list(idx = 0, fill = "FFFF00", style = list(align = al), sep = "\n"))
    expect_no_error(gap_plot(ch))
  }
  ch <- ec("col")$add_series(name = neg, data = dn, label = k, invert_if_negative = TRUE)
  ch$series_data[[1]]$border <- list(color = "FF0000")
  expect_no_error(gap_plot(ch))
  ch$series_data[[1]]$border <- NULL
  ch$series_data[[1]]$points <- list(list(idx = 0, color = "00FF00", border = list(color = "0000FF")))
  expect_no_error(gap_plot(ch))
  ch$series_data[[1]]$color <- "none"
  expect_no_error(gap_plot(ch))
  ch <- ec("stock")$add_series(name = v, data = d, label = k)$add_series(name = z, data = d, label = k)$add_series(name = o, data = d, label = k)$add_series(name = w, data = d, label = k)
  ch$up_down_bars <- TRUE
  expect_no_error(gap_plot(ch))
  ch <- ec("stock")$add_series(name = z, data = d, label = k)$add_series(name = z, data = d, label = k)$add_series(name = o, data = d, label = k)$add_series(name = cl, data = d, label = k)
  ch$up_down_bars <- TRUE
  expect_no_error(gap_plot(ch))
  ch <- ec("pie")$add_series(name = z, data = d, label = k)
  ch$series_data[[1]]$line <- list(color = c("FF0000", "00FF00", "0000FF", "FFFF00", "00FFFF"))
  expect_no_error(gap_plot(ch))
})

test_that("plots use theme colors of every hue and skip unusable theme slots", {
  withr::defer(plot_set_theme(NULL))
  slot <- function(nm, inner) paste0("<a:", nm, ">", inner, "</a:", nm, ">")
  rgb_slot <- function(nm, hex) slot(nm, paste0('<a:srgbClr val="', hex, '"/>'))
  scheme <- paste0(
    slot("dk1", '<a:sysClr val="windowText" lastClr="101010"/>'), rgb_slot("lt1", "FFFFFF"),
    rgb_slot("dk2", "808080"), rgb_slot("lt2", "E8E8E8"),
    rgb_slot("accent1", "FF0000"), rgb_slot("accent2", "80FF00"), rgb_slot("accent3", "00FF00"),
    rgb_slot("accent4", "00FFFF"), rgb_slot("accent5", "0000FF"), rgb_slot("accent6", "FF00FF"),
    slot("hlink", '<a:scrgbClr r="0" g="0" b="0"/>'))
  xml <- paste0('<a:theme xmlns:a="http://schemas.openxmlformats.org/drawingml/2006/main"><a:themeElements>',
                '<a:clrScheme name="t">', scheme, "</a:clrScheme></a:themeElements></a:theme>")
  wb <- openxlsx2::wb_workbook()$add_worksheet("Data")$add_data(x = data.frame(k = c("a", "b", "c"), v = c(3, 4, 2)))
  wb$theme <- xml
  d <- openxlsx2::wb_data(wb, sheet = "Data")
  for (th in 0:11) {
    for (tint in c(0.4, -0.4)) {
      ch <- ec("col")$add_series(name = v, data = d, label = k, color = openxlsx2::wb_color(theme = th, tint = tint))
      grDevices::png(tempfile(fileext = ".png"), 600, 400)
      expect_no_error(plot(ch, wb = wb))
      grDevices::dev.off()
    }
  }
})

test_that("plots fall back to default grid styles and align unequal series", {
  d <- plot_branch_data()
  ch <- ec("line")$add_series(name = z, data = d, label = k)$
    set_y_axis(grid_lines = "solid", minor_grid_lines = "solid")
  for (nm in c("grid_color", "grid_width", "minor_grid_color", "minor_grid_width")) {
    ch$axis_params$y[nm] <- list(NULL)
  }
  expect_no_error(gap_plot(ch))
  wb <- openxlsx2::wb_workbook()$add_worksheet("Data")$add_data(x = data.frame(
    k = c("a", "b", "c", "d"), v = c(3, 4, 2, 5)))
  ch <- ec("col")$add_series(name = "Data!$B$1", data = "Data!$B$2:$B$3", label = "Data!$A$2:$A$3")$
    add_series(name = "Data!$B$1", data = "Data!$B$2:$B$5")
  grDevices::png(tempfile(fileext = ".png"), 600, 400)
  expect_no_error(plot(ch, wb = wb))
  grDevices::dev.off()
})

test_that("plots wrap long labels, draw multi level categories and horizontal candles", {
  wbl <- openxlsx2::wb_workbook()$add_worksheet("Data")$add_data(x = data.frame(
    k = c("a rather long category name", "another long category name", "third long category name"), v = c(3, 4, 2)))
  dl <- openxlsx2::wb_data(wbl, sheet = "Data")
  for (pos in c("t", "r", "l")) {
    for (al in c("l", "r", "ctr")) {
      ch <- ec("line")$add_series(name = v, data = dl, label = k, marker = "circle")$
        set_data_label_style(show_val = TRUE, show_cat = TRUE, pos = pos)
      ch$label_params$style$align <- al
      expect_no_error(gap_plot(ch))
    }
  }
  ch <- ec("ofPie")$add_series(name = v, data = dl, label = k)
  ch$series_data[[1]]$line <- list(color = c("FF0000", "00FF00", "0000FF"))
  expect_no_error(gap_plot(ch))

  wbm <- openxlsx2::wb_workbook()$add_worksheet("Data")
  wbm$add_data(sheet = "Data", col_names = FALSE, x = data.frame(
    g = c(NA, "g1", NA, "g2", NA), k = c("a", "b", "c", "d", "e"), v = c(3, 4, 2, 5, 1)))
  for (rng in c("Data!$C$2:$C$5", "Data!$C$1:$C$5")) {
    ch <- ec("col")$add_series(name = "Data!$C$1", data = rng, label = "Data!$A$1:$B$5")
    grDevices::png(tempfile(fileext = ".png"), 600, 400)
    expect_no_error(plot(ch, wb = wbm))
    grDevices::dev.off()
  }

  d <- plot_branch_data()
  ch <- ec("bar")$add_series(name = z, data = d, label = k, dir = "bar", type = "barChart")$
    add_series(name = z, data = d, label = k, type = "stockChart")$
    add_series(name = o, data = d, label = k, type = "stockChart")$
    add_series(name = w, data = d, label = k, type = "stockChart")$
    add_series(name = cl, data = d, label = k, type = "stockChart")
  ch$up_down_bars <- TRUE
  expect_no_error(gap_plot(ch))
})

test_that("plots draw horizontal bars with a secondary scatter on both axes", {
  d <- plot_branch_data()
  ch <- ec("bar")$add_series(name = z, data = d, label = k, dir = "bar")$
    add_series(name = w, data = d, label = z, secondary = "xy", type = "scatterChart")
  expect_no_error(gap_plot(ch))
  ch <- ec("bar")$add_series(name = z, data = d, label = k, dir = "bar")$
    add_series(name = w, data = d, label = k, dir = "bar", secondary = "x")
  expect_no_error(gap_plot(ch))
})
