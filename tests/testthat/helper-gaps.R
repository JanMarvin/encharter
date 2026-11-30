gap_chart <- function(plot_area) {
  encharter:::load_chart(paste0(
    '<c:chartSpace xmlns:c="http://schemas.openxmlformats.org/drawingml/2006/chart" ',
    'xmlns:a="http://schemas.openxmlformats.org/drawingml/2006/main"><c:chart><c:plotArea><c:layout/>',
    plot_area, "</c:plotArea></c:chart></c:chartSpace>"
  ))
}

gap_lit <- function(vals) {
  paste0('<c:numLit><c:ptCount val="', length(vals), '"/>',
         paste0('<c:pt idx="', seq_along(vals) - 1L, '"><c:v>', vals, "</c:v></c:pt>", collapse = ""),
         "</c:numLit>")
}

gap_wb <- function() {
  wb <- openxlsx2::wb_workbook()$add_worksheet("Data")$add_data(x = data.frame(
    k = c("a", "b", "c"), v = c(3, 4, 2), w = c(5, 6, 4)))
  list(wb = wb, d = openxlsx2::wb_data(wb, sheet = "Data"))
}

gap_plot <- function(chart) {
  f <- tempfile(fileext = ".png")
  grDevices::png(f, 600, 400)
  on.exit(grDevices::dev.off(), add = TRUE)
  plot(chart)
  invisible(TRUE)
}

gap_lit_na <- function(vals) {
  keep <- which(!is.na(vals))
  paste0('<c:numLit><c:ptCount val="', length(vals), '"/>',
         paste0('<c:pt idx="', keep - 1L, '"><c:v>', vals[keep], "</c:v></c:pt>", collapse = ""),
         "</c:numLit>")
}

gap_ser <- function(idx, ..., dpt = "") {
  paste0('<c:ser><c:idx val="', idx, '"/><c:order val="', idx, '"/>', dpt, ..., "</c:ser>")
}

gap_dpt <- function(idx, color) {
  paste0('<c:dPt><c:idx val="', idx, '"/><c:spPr><a:solidFill><a:srgbClr val="', color, '"/></a:solidFill></c:spPr></c:dPt>')
}

gap_cx <- function(series) {
  paste0('<cx:chartSpace xmlns:cx="http://schemas.microsoft.com/office/drawing/2014/chartex" ',
         'xmlns:a="http://schemas.openxmlformats.org/drawingml/2006/main"><cx:chartData>',
         '<cx:data id="0"><cx:numDim type="val"><cx:f>Data!$B$2:$B$5</cx:f></cx:numDim></cx:data></cx:chartData>',
         "<cx:chart><cx:plotArea><cx:plotAreaRegion>", series, "</cx:plotAreaRegion></cx:plotArea></cx:chart></cx:chartSpace>")
}

plot_branch_data <- function() {
  wb <- openxlsx2::wb_workbook()$add_worksheet("Data")$add_data(x = data.frame(
    k = c("a", "b", "c", "d", "e"), v = c(3, NA, 2, 5, 4), w = c(5, 6, 4, NA, 7),
    z = c(1, 2, 3, 4, 5), o = c(2, 3, 2, 4, 3), cl = c(3, 2, 4, 3, 5)))
  openxlsx2::wb_data(wb, sheet = "Data")
}
