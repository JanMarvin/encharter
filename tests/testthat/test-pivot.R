library(openxlsx2)

pivot_wb <- function() {
  wb <- wb_workbook()$add_worksheet("Data")$add_data(x = mtcars)
  wb$add_pivot_table(wb_data(wb, 1), dims = "A3", rows = "cyl", data = "mpg", fun = "average", pivot_table = "mpg_by_cyl")
  wb$add_pivot_table(wb_data(wb, 1), dims = "A3", rows = "cyl", cols = "gear", data = "mpg", pivot_table = "by_gear")
  wb
}

test_that("a pivot chart points to its pivot table", {
  wb <- pivot_wb()
  chart <- ec("barChart")$set_pivot_table(wb, "mpg_by_cyl", color = "FF0000", dir = "bar")
  expect_equal(chart$pivot, list(file = "Book1.xlsx", sheet = "Sheet 1", name = "mpg_by_cyl", format_id = 0L, buttons = TRUE))
  xml <- chart$render()
  source <- "<c:pivotSource><c:name>[Book1.xlsx]Sheet 1!mpg_by_cyl</c:name><c:fmtId val=\"0\"/></c:pivotSource><c:chart>"
  expect_match(xml, source, fixed = TRUE)
  look <- "<c:pivotFmt><c:idx val=\"0\"/><c:spPr><a:solidFill><a:srgbClr val=\"FF0000\"/></a:solidFill></c:spPr></c:pivotFmt>"
  expect_match(xml, look, fixed = TRUE)
  # the cells that the three items will take
  expect_match(xml, "<c:f>'Sheet 1'!$B$3</c:f>", fixed = TRUE)
  expect_match(xml, "<c:f>'Sheet 1'!$A$4:$A$6</c:f>", fixed = TRUE)
  expect_match(xml, "<c:f>'Sheet 1'!$B$4:$B$6</c:f>", fixed = TRUE)
  expect_match(xml, "<c14:dropZonesVisible val=\"1\"/>", fixed = TRUE)
  # rendering again gives the same chart
  expect_identical(chart$render(), xml)

  chart <- ec("lineChart")$set_pivot_table(wb, "mpg_by_cyl", buttons = FALSE)
  expect_match(chart$render(), "<c14:dropZonesVisible val=\"0\"/>", fixed = TRUE)
})

test_that("a pivot chart is loaded back", {
  wb <- pivot_wb()
  chart <- ec("barChart")$set_pivot_table(wb, "by_gear", buttons = FALSE)
  wb$add_encharter(dims = "D3:K18", graph = chart)
  tmp <- withr::local_tempfile(fileext = ".xlsx")
  wb$save(tmp)
  loaded <- ec_load(wb_load(tmp))
  expect_equal(loaded$pivot, chart$pivot)
  expect_identical(loaded$render(), chart$render())
  # a second chart of the same pivot table has its own format id
  expect_equal(ec("lineChart")$set_pivot_table(wb, "by_gear")$pivot$format_id, 1L)
  expect_equal(ec("lineChart")$set_pivot_table(wb, "mpg_by_cyl")$pivot$format_id, 0L)
})

# the cells of the second pivot table, as spreadsheet software fills them
fill_by_gear <- function(wb) {
  wb$pivotTables[[2]] <- sub("<location [^>]*/>", "<location ref=\"A3:E8\" firstHeaderRow=\"1\" firstDataRow=\"2\" firstDataCol=\"1\"/>",
                             wb$pivotTables[[2]])
  wb$add_data("Sheet 2", x = "Sum of mpg", dims = "A3", col_names = FALSE)
  wb$add_data("Sheet 2", x = matrix(c("Row Labels", "3", "4", "5", "Grand Total"), 1), dims = "A4", col_names = FALSE)
  sums <- tapply(mtcars$mpg, list(mtcars$cyl, mtcars$gear), sum)
  wb$add_data("Sheet 2", x = data.frame(rownames(sums), unclass(sums), rowSums(sums, na.rm = TRUE)), dims = "A5", col_names = FALSE, na = NULL)
  wb$add_data("Sheet 2", x = "Grand Total", dims = "A8", col_names = FALSE)
  wb
}

test_that("the series of a filled pivot table are its columns without the totals", {
  wb <- fill_by_gear(pivot_wb())
  chart <- ec("barChart")$set_pivot_table(wb, "by_gear")
  field <- function(what) vapply(chart$series_data, function(s) s[[what]], "")
  expect_equal(field("name"), paste0("'Sheet 2'!$", c("B", "C", "D"), "$4"))
  expect_equal(field("data"), c("'Sheet 2'!$B$5:$B$7", "'Sheet 2'!$C$5:$C$7", "'Sheet 2'!$D$5:$D$7"))
  expect_equal(unique(field("label")), "'Sheet 2'!$A$5:$A$7")
  expect_equal(field("name_cache"), c("3", "4", "5"))
  expect_equal(chart$series_data[[2]]$data_cache, c(215.4, 79, NA))
  expect_equal(chart$series_data[[1]]$cat_cache, c("4", "6", "8"))
  expect_length(gregexpr("<c:pivotFmt>", chart$render(), fixed = TRUE)[[1]], 3L)
  colors <- function(x) vapply(x$series_data, function(s) s$line$color, "")
  expect_equal(colors(chart), c("4472C4", "ED7D31", "A5A5A5"))
  expect_equal(colors(ec("barChart")$set_pivot_table(wb, "by_gear", color = c("FF0000", "00FF00"))), c("FF0000", "00FF00", "FF0000"))
  # and there is something to draw
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  expect_no_error(plot(chart, wb))
})

test_that("series added with wb_data() are linked to the pivot table", {
  wb <- fill_by_gear(pivot_wb())
  chart <- ec("barChart")$
    add_series(data = wb_data(wb, "Sheet 2", dims = "A4:D7"), name = "4", label = "Row Labels", color = "FF0000")$
    set_pivot_table(wb, "by_gear")
  expect_length(chart$series_data, 1L)
  expect_match(chart$series_data[[1]]$data, "$C$5:$C$7", fixed = TRUE)
  expect_match(chart$render(), "<c:name>[Book1.xlsx]Sheet 2!by_gear</c:name>", fixed = TRUE)
})

test_that("pivot tables are found by name and sheet", {
  wb <- pivot_wb()
  expect_error(ec("barChart")$set_pivot_table(wb), "Several pivot tables match")
  expect_equal(ec("barChart")$set_pivot_table(wb, sheet = "Sheet 2")$pivot$name, "by_gear")
  expect_error(ec("barChart")$set_pivot_table(wb, "other"), "Available: mpg_by_cyl, by_gear")
  expect_error(ec("barChart")$set_pivot_table(wb_workbook()$add_worksheet()), "no pivot tables")
  expect_error(ec("barChart")$set_pivot_table("wb"), "wbWorkbook")
  expect_error(ec("barChart")$set_pivot_table(wb, "by_gear", buttons = NA), "TRUE or FALSE")
  expect_error(ec("scatterChart")$set_pivot_table(wb, "by_gear"), "cannot show a pivot table")
})

test_that("the series of an empty pivot table point to the cells that will be filled", {
  empty <- ec("barChart")$set_pivot_table(pivot_wb(), "by_gear")
  filled <- ec("barChart")$set_pivot_table(fill_by_gear(pivot_wb()), "by_gear")
  for (what in c("name", "data", "label")) {
    expect_equal(lapply(empty$series_data, `[[`, what), lapply(filled$series_data, `[[`, what))
  }
  wb <- wb_workbook()$add_worksheet("Data")$add_data(x = mtcars)
  wb$add_pivot_table(wb_data(wb, 1), dims = "C5", rows = "cyl", data = c("mpg", "hp"))
  chart <- ec("barChart")$set_pivot_table(wb)
  expect_equal(vapply(chart$series_data, function(s) s$data, ""), c("'Sheet 1'!$D$6:$D$8", "'Sheet 1'!$E$6:$E$8"))
})
