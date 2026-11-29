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
      set_x_axis(bold = TRUE, italic = TRUE, font_size = 9, line_width = 2, color = "FF0000")$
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
})

test_that("extended charts write style flags set to FALSE and default line widths", {
  wb <- openxlsx2::wb_workbook()$add_worksheet("Data")$add_data(
    x = data.frame(k = c("a", "b", "c", "d"), v = c(3, -1, 2, 5)))
  d <- openxlsx2::wb_data(wb, sheet = "Data")
  ch <- ec("waterfall")$add_series(name = v, data = d, label = k)$
    set_x_axis(bold = FALSE, italic = FALSE)$set_y_axis(bold = TRUE)$
    set_legend_style(pos = "b", bold = FALSE, italic = FALSE)$
    set_data_label_style(show_val = TRUE, bold = FALSE, italic = FALSE, rotation = 45)
  ch$axis_params$x["line_width"] <- list(NULL)
  x <- ch$render()
  expect_match(x, 'rot="2700000"', fixed = TRUE)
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

test_that("extended chart legends accept all alignments and bold data labels", {
  wb <- openxlsx2::wb_workbook()$add_worksheet("Data")$add_data(
    x = data.frame(k = c("a", "b", "c", "d"), v = c(3, -1, 2, 5)))
  d <- openxlsx2::wb_data(wb, sheet = "Data")
  for (al in c("l", "t", "r", "b", "min", "max", "ctr")) {
    ch <- ec("waterfall")$add_series(name = v, data = d, label = k)$
      set_legend_style(pos = "b", align = al)$
      set_data_label_style(show_val = TRUE, bold = TRUE, italic = TRUE)
    expect_no_error(ch$render())
  }
})

test_that("update_series accepts all secondary axis values", {
  wb <- openxlsx2::wb_workbook()$add_worksheet("Data")$add_data(x = data.frame(k = c("a", "b", "c"), v = c(3, 4, 2)))
  d <- openxlsx2::wb_data(wb, sheet = "Data")
  ch <- ec("line")$add_series(name = v, data = d, label = k)
  ch$update_series(1, secondary = FALSE)
  expect_equal(ch$series_data[[1]]$sec_type, "none")
  ch$update_series(1, secondary = "xy")
  expect_equal(ch$series_data[[1]]$sec_type, "xy")
  ch$update_series(1, secondary = TRUE)
  expect_equal(ch$series_data[[1]]$sec_type, "y")
})

test_that("label parameters set on the chart and on points reach the writer", {
  wb <- openxlsx2::wb_workbook()$add_worksheet("Data")$add_data(
    x = data.frame(k = c("a", "b", "c"), v = c(3, 4, 2), z = c(1, 2, 3)))
  d <- openxlsx2::wb_data(wb, sheet = "Data")
  ch <- ec("bubble")$add_series(name = v, data = d, label = k, weight = z)$set_data_label_style(show_val = TRUE)
  ch$label_params$leader_lines <- FALSE
  ch$label_params$show_bubble_size <- TRUE
  ch$series_data[[1]]$point_labels <- list(list(idx = 0, show_val = TRUE, show_bubble_size = TRUE, show_percent = TRUE))
  x <- ch$render()
  expect_match(x, '<c:showLeaderLines val="0"/>', fixed = TRUE)
  expect_match(x, '<c:showBubbleSize val="1"/>', fixed = TRUE)
  ch <- ec("pie")$add_series(name = v, data = d, label = k)$set_data_label_style(show_val = TRUE)
  ch$label_params$leader_lines <- TRUE
  ch$series_data[[1]]$point_labels <- list(list(idx = 0, show_val = TRUE, show_percent = TRUE))
  expect_match(ch$render(), '<c:showLeaderLines val="1"/>', fixed = TRUE)

  for (ax in c("x", "y")) {
    ch <- ec("line")$add_series(name = v, data = d, label = k)
    ch$axis_params[[ax]]["font_color"] <- list(NULL)
    ch$axis_params[[ax]]$color <- "00FF00"
    expect_match(ch$render(), 'srgbClr val="00FF00"', fixed = TRUE)
    ch$axis_params[[ax]]$color <- "none"
    expect_no_error(ch$render())
  }

  d$k <- as.POSIXct("2024-03-01 10:00:00", tz = "UTC") + c(0, 3600, 7200)
  ch <- ec("line")$add_series(name = v, data = d, label = k)
  expect_match(ch$render(), "yyyy-mm-dd hh:mm:ss", fixed = TRUE)
})

test_that("template secondary axes and hidden outlines are written", {
  wb <- openxlsx2::wb_workbook()$add_worksheet("Data")$add_data(x = data.frame(k = c("a", "b", "c"), v = c(3, 4, 2)))
  d <- openxlsx2::wb_data(wb, sheet = "Data")
  ch <- ec("line")
  ch$template <- list(list(sec_type = "xy"))
  ch$add_series(name = v, data = d, label = k)
  expect_equal(ch$series_data[[1]]$sec_type, "xy")
  ch <- ec("bar")$add_series(name = v, data = d, label = k)
  ch$series_data[[1]]$border <- list(show = FALSE)
  expect_match(ch$render(), "<a:ln><a:noFill/></a:ln>", fixed = TRUE)
})

test_that("loading handles titles with outlines, hidden axis lines and missing optional nodes", {
  title <- paste0(
    '<c:title><c:tx><c:rich><a:bodyPr rot="1800000"/><a:p><a:r><a:rPr sz="1400" b="1"/><a:t>T</a:t></a:r></a:p></c:rich></c:tx>',
    '<c:spPr><a:ln w="25400"><a:solidFill><a:srgbClr val="FF0000"/></a:solidFill></a:ln></c:spPr></c:title>')
  ser <- function(i, extra = "") {
    paste0('<c:ser><c:idx val="', i, '"/><c:order val="', i, '"/>', extra,
           "<c:val>", gap_lit(c(1, 2, 3)), "</c:val></c:ser>")
  }
  mk <- '<c:marker><c:symbol val="circle"/><c:size val="5"/></c:marker>'
  xml <- paste0(
    '<c:chartSpace xmlns:c="http://schemas.openxmlformats.org/drawingml/2006/chart" ',
    'xmlns:a="http://schemas.openxmlformats.org/drawingml/2006/main"><c:chart>', title,
    '<c:view3D><c:rotX val="15"/></c:view3D><c:plotArea><c:layout/>',
    '<c:lineChart><c:grouping val="standard"/>', ser(0, mk), ser(1),
    '<c:dLbls><c:showVal val="1"/></c:dLbls></c:lineChart>',
    '<c:catAx><c:axId val="1"/><c:scaling/><c:delete val="0"/><c:axPos val="b"/>',
    '<c:spPr><a:ln><a:noFill/></a:ln></c:spPr><c:crossAx val="2"/></c:catAx>',
    '<c:valAx><c:axId val="2"/><c:scaling/><c:delete val="0"/><c:axPos val="l"/><c:crossAx val="1"/></c:valAx>',
    "</c:plotArea></c:chart></c:chartSpace>")
  ch <- encharter:::load_chart(xml)
  expect_equal(ch$chart_title$style$rotation, 30)
  expect_equal(ch$chart_title$style$line, "FF0000")
  expect_equal(ch$axis_params$x$color, "none")
  expect_null(ch$view3d$right_angle_axes)
  expect_no_error(ch$render())
})

test_that("print, colors, perspective and extended plot options reach their branches", {
  wb <- openxlsx2::wb_workbook()$add_worksheet("Data")$add_data(
    x = data.frame(k = c("a", "b", "c", "d"), v = c(3, -1, 2, 5), w = c(1, 2, 3, 4)))
  d <- openxlsx2::wb_data(wb, sheet = "Data")
  ch <- ec("bar")$add_series(name = v, data = d, label = k, secondary = "y", type = "lineChart")$
    add_series(data = d, label = k)
  ch$series_data[[2]]$name <- NULL
  ch$series_data[[2]]$type <- NULL
  ch$series_data[[2]]$sec_type <- NULL
  expect_output(print(ch), "Secondary Axis")
  for (col in list(openxlsx2::wb_color(hex = "FF0000"), openxlsx2::wb_color(theme = 5),
                   openxlsx2::wb_color(auto = TRUE), openxlsx2::wb_color(theme = 4, tint = 0.4),
                   openxlsx2::wb_color(name = "red"))) {
    ch <- ec("bar")$add_series(name = v, data = d, label = k, color = col)
    expect_no_error(ch$render())
  }
  ch <- ec("bar3DChart")$add_series(name = v, data = d, label = k)$set_3d_options(perspective = 0)
  expect_no_error(gap_plot(ch))
  ch <- ec("surface3DChart")$add_series(name = w, data = d, label = k)$add_series(name = v, data = d, label = k)$
    set_3d_options(h_percent = 80)
  expect_no_error(gap_plot(ch))
  gx <- ec("waterfall")$add_series(name = v, data = d, label = k, color = c("FF0000", "00FF00", "0000FF", "FFFF00"),
                                   line_width = 2)$set_x_axis(rotation = -30)
  expect_no_error(plot(gx, wb = wb))
  gx <- ec("boxWhisker")$add_series(name = w, data = d, label = k)$set_x_axis(rotation = 30)
  expect_no_error(plot(gx, wb = wb))
})

test_that("extended charts warn when an axis rotation is set", {
  wb <- openxlsx2::wb_workbook()$add_worksheet("Data")$add_data(x = data.frame(k = c("a", "b"), v = c(1, 2)))
  d <- openxlsx2::wb_data(wb, sheet = "Data")
  ch <- ec("waterfall")$add_series(name = v, data = d, label = k)
  expect_no_warning(ch$render())
  ch$set_x_axis(rotation = 45)
  expect_warning(ch$render(), "not written for extended charts")
})

test_that("text nodes report the other node type", {
  doc <- openxlsx2::read_xml("<a><b>text</b></a>")
  expect_equal(encharter:::xml_type(encharter:::xml_find_first(doc, "//b/text()")), "other")
})

test_that("loading handles point markers, label positions and combined axes", {
  val <- paste0("<c:val>", gap_lit(c(1, 2, 3)), "</c:val>")
  clr <- function(x) paste0('<a:solidFill><a:srgbClr val="', x, '"/></a:solidFill>')
  dpts <- paste0(
    '<c:dPt><c:idx val="0"/><c:marker><c:symbol val="circle"/><c:size val="7"/><c:spPr>', clr("FF0000"),
    "</c:spPr></c:marker></c:dPt>",
    '<c:dPt><c:idx val="1"/><c:marker><c:symbol val="square"/><c:size val="7"/></c:marker></c:dPt>')
  ch <- gap_chart(paste0(
    '<c:lineChart><c:grouping val="standard"/>', gap_ser(0, val, dpt = dpts), "</c:lineChart>"))
  pm <- ch$series_data[[1]]$point_styles
  expect_no_error(ch$render())

  lbl <- '<c:dLbls><c:showVal val="1"/></c:dLbls>'
  lbl_pos <- '<c:dLbls><c:dLblPos val="t"/><c:showVal val="1"/></c:dLbls>'
  axes <- paste0('<c:valAx><c:axId val="1"/><c:scaling/><c:delete val="0"/><c:axPos val="b"/><c:crossAx val="2"/></c:valAx>',
                 '<c:valAx><c:axId val="2"/><c:scaling/><c:delete val="0"/><c:axPos val="l"/><c:crossAx val="1"/></c:valAx>')
  ch <- gap_chart(paste0(
    '<c:lineChart><c:grouping val="standard"/>', gap_ser(0, lbl, val), gap_ser(1, lbl_pos, val),
    "</c:lineChart>"))
  expect_no_error(ch$render())
  ch <- gap_chart(paste0(
    '<c:lineChart><c:grouping val="standard"/>', gap_ser(0, val), gap_ser(1, lbl_pos, val),
    lbl, "</c:lineChart>"))
  expect_no_error(ch$render())
  ch <- gap_chart(paste0(
    '<c:barChart><c:barDir val="col"/><c:grouping val="clustered"/>', gap_ser(0, val), gap_ser(1, lbl_pos, val),
    lbl, "</c:barChart>"))
  expect_no_error(ch$render())
  ch <- gap_chart(paste0(
    '<c:scatterChart><c:scatterStyle val="lineMarker"/>', gap_ser(0, "<c:xVal>", gap_lit(1:3), "</c:xVal><c:yVal>", gap_lit(1:3), "</c:yVal>"),
    "</c:scatterChart>", '<c:lineChart><c:grouping val="standard"/>', gap_ser(1, val), "</c:lineChart>", axes))
  expect_no_error(ch$render())
  lbl_cat <- '<c:dLbls><c:showCatName val="1"/></c:dLbls>'
  lbl_b <- '<c:dLbls><c:dLblPos val="b"/><c:showVal val="1"/></c:dLbls>'
  for (grp in c("lineChart", "barChart")) {
    head <- if (grp == "barChart") '<c:barChart><c:barDir val="col"/><c:grouping val="clustered"/>' else '<c:lineChart><c:grouping val="standard"/>'
    ch <- gap_chart(paste0(head, gap_ser(0, lbl, val), gap_ser(1, lbl_cat, val), gap_ser(2, lbl_pos, val),
                           gap_ser(3, lbl_b, val), paste0("</c:", grp, ">")))
    expect_no_error(ch$render())
    ch <- gap_chart(paste0(head, gap_ser(0, lbl_pos, val), gap_ser(1, lbl_b, val), gap_ser(2, lbl, val),
                           paste0("</c:", grp, ">")))
    expect_no_error(ch$render())
  }
})

test_that("extended chart updates and color styles handle unusual input", {
  wb <- openxlsx2::wb_workbook()$add_worksheet("Data")$add_data(
    x = data.frame(k = c("a", "b", "c", "d"), v = c(3, -1, 2, 5)))
  d <- openxlsx2::wb_data(wb, sheet = "Data")
  ch <- ec("waterfall")$add_series(name = v, data = d, label = k)
  expect_no_error(ch$update_series(1, data = d, name = stop("lazy failure")))
  other <- openxlsx2::wb_data(wb, sheet = "Data", dims = "A1:A5")
  expect_error(ch$update_series(1, data = other, name = v), "not found in the wb_data object")
  expect_no_error(ch$update_series(1, data = d, name = "v"))
  ch$color_xml <- "<cs:colorStyle/>"
  expect_error(ch$set_waterfall_colors(increase = "FF0000"), "at least three")
  expect_no_error(ch$set_color_cycle("FF0000"))
})

test_that("loading extended chart axes reads text styles with and without sizes and rotation", {
  txpr <- function(body, rpr) {
    paste0("<cx:txPr><a:bodyPr", body, "/><a:p><a:pPr><a:defRPr", rpr, "/></a:pPr><a:endParaRPr/></a:p></cx:txPr>")
  }
  mk <- function(tx) {
    sub("</cx:plotArea>", paste0('<cx:axis id="0"><cx:catScaling gapWidth="1"/>', tx, "</cx:axis></cx:plotArea>"),
        gap_cx('<cx:series layoutId="waterfall" uniqueId="{1}"><cx:dataId val="0"/></cx:series>'), fixed = TRUE)
  }
  wb <- openxlsx2::wb_workbook()$add_worksheet("Data")$add_data(x = data.frame(a = letters[1:4], b = 1:4))
  wb$add_encharter(dims = "D2:L20", graph = ec("waterfall")$
    add_series(name = "Data!B1", data = "Data!B2:B5", label = "Data!A2:A5"))
  a <- encharter:::load_chartex(mk(txpr(' rot="-5400000"', "")), wb, 1)
  b <- encharter:::load_chartex(mk(txpr("", ' sz="900"')), wb, 1)
  expect_equal(a$axis_params$x$rotation, -90)
  expect_equal(b$axis_params$x$font_size, 9)
})

test_that("references without a sheet are written as literals", {
  mk <- function(type, ...) ec(type)$add_series(name = "Data!$B$1", data = "Data!$B$2:$B$4", label = "Data!$A$2:$A$4", ...)
  ch <- mk("line")
  ch$series_data[[1]]$data <- "B2:B4"
  ch$series_data[[1]]$label <- "A2:A4"
  x <- ch$render()
  expect_match(x, "<c:val><c:numLit><c:f>B2:B4</c:f>", fixed = TRUE)
  expect_match(x, "<c:cat><c:strLit><c:f>A2:A4</c:f>", fixed = TRUE)
  ch <- mk("scatter")
  ch$series_data[[1]]$data <- "B2:B4"
  ch$series_data[[1]]$label <- "C2:C4"
  x <- ch$render()
  expect_match(x, "<c:xVal><c:numLit><c:f>C2:C4</c:f>", fixed = TRUE)
  expect_match(x, "<c:yVal><c:numLit><c:f>B2:B4</c:f>", fixed = TRUE)
  ch <- mk("bubble", weight = "Data!$B$2:$B$4")
  ch$series_data[[1]]$weight <- "D2:D4"
  expect_match(ch$render(), "<c:bubbleSize><c:numLit><c:f>D2:D4</c:f>", fixed = TRUE)
})

test_that("data with several header rows gives a multi row series name", {
  wb <- openxlsx2::wb_workbook()$add_worksheet("Data")$add_data(
    x = data.frame(k = c("a", "b", "c", "d"), v = c(3, 4, 2, 5)))
  d <- openxlsx2::wb_data(wb, sheet = "Data", dims = "A1:B5")
  dm <- attr(d, "dims")
  attr(d, "dims") <- rbind(dm, dm[nrow(dm), ])
  attr(d, "header") <- matrix(c("top", "sub", "top2", "sub2"), nrow = 2)
  ch <- ec("line")$add_series(name = v, data = d, label = k)
  expect_equal(ch$series_data[[1]]$name, "'Data'!$B$1:$B$2")
  expect_match(ch$render(), "sub2", fixed = TRUE)
})

test_that("boxes with outlines, nested node lists and flat 3D views draw", {
  wb <- openxlsx2::wb_workbook()$add_worksheet("Data")$add_data(
    x = data.frame(k = c("a", "a", "b", "b", "b"), v = c(3, 4, 2, 5, 7)))
  d <- openxlsx2::wb_data(wb, sheet = "Data")
  ch <- ec("boxWhisker")$add_series(name = v, data = d, label = k, line_color = "FF0000")
  expect_no_error(plot(ch, wb = wb))
  doc <- openxlsx2::read_xml("<a><b/></a>")
  nodes <- xml_find_all(doc, "//b")
  expect_no_error(xml_add_child(nodes, "c"))
  for (type in c("bar3DChart", "line3DChart", "area3DChart", "pie3DChart")) {
    ch <- ec(type)$add_series(name = v, data = d, label = k)$set_3d_options(perspective = 0)
    expect_no_error(gap_plot(ch))
  }
})
