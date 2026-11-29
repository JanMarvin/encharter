# The 'Super' routing vectors

#' @noRd
ENCHARTER_STANDARD <- c(
  "barChart", "lineChart", "areaChart", "scatterChart",
  "pieChart", "doughnutChart", "radarChart", "bubbleChart",
  "stockChart", "surfaceChart", "ofPieChart",
  "bar3DChart", "line3DChart", "pie3DChart", "area3DChart", "surface3DChart"
)

#' @noRd
ENCHARTER_3D <- c(
  "bar3DChart", "line3DChart", "pie3DChart", "area3DChart", "surface3DChart"
)

#' @noRd
ENCHARTER_PIE_FAMILY <- c(
  "pieChart", "doughnutChart", "pie3DChart", "ofPieChart"
)

#' @noRd
ENCHARTER_EXTENDED <- c(
  "waterfall", "sunburst", "treemap", "regionMap", "clusteredColumn", "funnel",
  "paretoLine", "boxWhisker"
)

#' Create an Encharter Chart
#'
#' @description
#' Factory function that initialises an R6 chart object. Returns a `Chart`
#' object for standard OOXML chart types (bar, line, scatter, ...) or a
#' `ChartEx` object for modern extended chart types (waterfall, treemap, ...).
#'
#' @param type A character string specifying the chart type. Common R-style
#'   aliases are accepted (see Details).
#'
#' @details
#' **Supported Chart Types:**
#'
#'   * **Bar/Column:** `"barChart"`, `"barplot"`,
#'     `"hist"`, `"histogram"`
#'   * **Line/Area:** `"lineChart"`, `"line"`,
#'     `"areaChart"`, `"area"`
#'   * **Scatter:** `"scatterChart"`, `"scatter"`,
#'     `"point"`
#'   * **Pie/Doughnut:** `"pieChart"`, `"pie"`,
#'     `"doughnutChart"`, `"doughnut"`
#'   * **Pie of Pie / Bar of Pie:** `"ofPieChart"`, `"pieOfPie"`,
#'     `"barOfPie"` (the latter preselects the bar subtype; see
#'     `$set_of_pie_options()`)
#'   * **3D:** `"bar3DChart"`, `"line3DChart"`, `"pie3DChart"`,
#'     `"area3DChart"`, `"surface3DChart"` (see `$set_3d_options()`)
#'   * **Extended (ChartEx):** `"waterfall"`, `"treemap"`,
#'     `"sunburst"`, `"regionMap"`,
#'     `"boxWhisker"` / `"boxplot"`, `"funnel"`
#'
#' **Bar vs Column direction:**
#' For bar/column charts, orientation is set via the `dir` argument in
#' `$add_series()`: `"col"` (vertical, default) or `"bar"`
#' (horizontal).
#'
#' @return An R6 object of class `Chart` or `ChartEx`.
#'
#' @section Further examples:
#' Additional runnable example scripts ship in `inst/examples`. Each file
#' defines a single function (named after the file) that builds a workbook
#' and opens it in interactive sessions. List or run them with:
#'
#' ```
#' list.files(system.file("examples", package = "encharter"))
#' source(system.file("examples", "Bar_Line_Chart.R", package = "encharter"))
#' ```
#'
#' The available files are:
#'
#'   * `01_Chart_examples.R` — tour of standard + extended types in one wb
#'   * `All_chartex.R` — every ChartEx type (waterfall, sunburst, treemap, ...)
#'   * `Axis_labels.R` — negative-value bar with axis crossing logic
#'   * `BW_with_args.R` — box-whisker visibility toggles
#'   * `Bar_Area_Chart.R` — bars + area combo
#'   * `Bar_Line_Chart.R` — bars + dashed line on secondary axis
#'   * `Bar_Line_and_Data_Table.R` — date axis + data table below chart
#'   * `Bar_Line_and_Line.R` — two independent line/bar demos
#'   * `Bar_chart2.R` — area-base combo with chart/plot styling
#'   * `Bubble_Doughnut.R` — doughnut + bubble on one sheet
#'   * `Chart_and_plot_style.R` — chart-area vs plot-area styling
#'   * `Droplines_highlowlines_updownbars.R` — line adornments
#'   * `Histogram_with_args.R` — histogram via clusteredColumn binning
#'   * `Label_Grouping.R` — multi-level category labels
#'   * `Load_and_extend.R` — load a chart back from a workbook and extend its range
#'   * `Chart_template.R` — save a chart as a .crtx template, read and apply it
#'   * `Line.R` — line with markers and global data labels
#'   * `New_chart_types.R` — 0.11 showcase: pie/bar of pie, all 3D types,
#'     display units, tick skips, directional error bars
#'   * `Pie.R` — pie with viridis palette
#'   * `Radar_chart.R` — standard vs filled radar
#'   * `Scatter.R` — markers-only scatter
#'   * `Seatbelts.R` — Seatbelts time series with rolling rates
#'   * `StockCharts.R` — stockChart with high/low and up/down bars
#'   * `Styled_Bars.R` — heavy series + axis + grid styling
#'   * `Surface_Plot.R` — surface (contour) plot from a matrix
#'   * `Treemap_with_args.R` — treemap with parent_label = "banner"
#'   * `Trendline_and_errorbars.R` — series error bars + linear trendline
#'   * `Waterfall.R` — financial bridge with subtotal
#'   * `Waterfall2.R` — waterfall with date X-axis
#'   * `Waterfall3.R` — fully themed waterfall
#'   * `line_scatterplot.R` — multi-species scatter from iris
#'
#' Run all of them in one session with `run_all_examples()` (defined in
#' `inst/examples/run_all_examples.R`).
#'
#' @examples
#' # Standard line chart
#' ec("lineChart")
#'
#' # Extended waterfall chart
#' ec("waterfall")
#'
#' # R-style alias
#' ec("barplot")
#'
#' @export
encharter <- function(type = "lineChart") {

  type_raw <- tolower(as.character(type))
  type <- normalize_encharter_type(type)
  type <- match.arg(as.character(type), choices = c(ENCHARTER_STANDARD, ENCHARTER_EXTENDED))

  if (type %in% ENCHARTER_EXTENDED) {
    ec <- ChartEx$new(type = type)
  }

  if (type %in% ENCHARTER_STANDARD) {
    ec <- Chart$new(type = type)
    if (length(type_raw) == 1 && type_raw %in% c("barofpie", "barof")) {
      ec$of_pie_type <- "bar"
    }
  }

  ec
}

#' @rdname encharter
#' @export
ec <- encharter

#' Encharter Base R6 Class
#'
#' @description
#' Abstract base class inherited by `Chart` and `ChartEx`. Holds all
#' shared fields (palette, titles, axis params, legend/label settings) and the
#' shared private helpers (`render_color_core`, `render_color`,
#' `set_axis_params`, `validate_input`).
#'
#' Users should not instantiate `EncharterBase` directly; use
#' [encharter()] instead.
#'
#' @useDynLib encharter, .registration=TRUE, .fixes="C_"
#' @import R6
#' @importFrom openxlsx2 wb_color dims_to_dataframe read_xml fmt_txt
#  some XML functions from openxlsx2 are used but not imported because of name
#  clashes
EncharterBase <- R6::R6Class(
  "EncharterBase",
  public = list(
    #' @field xml The raw xml2 object containing the chart space.
    xml = NULL,
    #' @field series_data A list containing all added data series and their styles.
    series_data = list(),
    #' @field type The default chart type for the object (e.g., `"lineChart"`).
    type = NULL,
    #' @field palette A character vector of six-digit hex colors. Series added
    #'   with `color = NULL` take the next color of the palette. In pie,
    #'   doughnut and pie-of-pie charts, and in a chart with a single bubble
    #'   series at its default color, the palette colors the data points.
    #'   Defaults to the standard Office theme palette.
    palette = c("4472C4", "ED7D31", "A5A5A5", "FFC000", "5B9BD5", "70AD47"),

    #' @field chart_title Named list with elements `text` (character) and
    #'   `style` (list of font/fill/line options) for the main chart title.
    chart_title = list(text = NULL, style = list()),
    #' @field x_title Named list with elements `text` and `style` for
    #'   the primary X-axis title.
    x_title  = list(text = NULL, style = list()),
    #' @field y_title Named list with elements `text` and `style` for
    #'   the primary Y-axis title.
    y_title  = list(text = NULL, style = list()),

    #' @field chart_style Named list controlling the outer chart area:
    #'   `fill` (hex), `line` (hex), `line_width` (numeric).
    chart_style = list(fill = "FFFFFF", line = NULL, line_width = 1),
    #' @field plot_style Named list controlling the inner plot area:
    #'   `fill` (hex), `line` (hex), `line_width` (numeric).
    plot_style  = list(fill = NULL, line = NULL, line_width = 1),

    #' @field label_params Named list of global data label defaults:
    #'   `show_val`, `show_cat`, `show_legend_key`, `leader_lines` (logicals),
    #'   `pos`, `sep`, `fill` (character), `style` (list).
    label_params  = list(show_val = FALSE, show_cat = FALSE, show_legend_key = FALSE, pos = "t", style = list()),
    #' @field legend_params Named list of legend defaults:
    #'   `pos` (character), `overlay` ("0"/"1"), `style` (list).
    legend_params = list(pos = "r", overlay = "0", style = list()),

    #' @field axis_params Named list with one entry per axis (`x`, `x2`,
    #'   `y`, `y2`). Each entry is a named list of scaling, formatting,
    #'   and style parameters. Modified via `$set_x_axis()`, etc.
    axis_params = list(
      x  = list(min = NULL, max = NULL, major = NULL, minor = NULL, major_time = NULL, minor_time = NULL, base_time = NULL, major_tick = NULL, minor_tick = NULL, format = NULL, log_base = NULL, rev = NULL, color = "000000", font_name = NULL, font_size = NULL, bold = NULL, italic = NULL, font_color = "000000", rotation =  NULL, grid_color = "D9D9D9", grid_lines = FALSE, minor_grid_lines = FALSE, minor_grid_color = "F2F2F2", cross_between = "between", line_width = 1, grid_width = 1, minor_grid_width = 0.5, crosses = NULL, crosses_at = NULL, label_pos = "nextTo"),
      x2 = list(min = NULL, max = NULL, major = NULL, minor = NULL, major_time = NULL, minor_time = NULL, base_time = NULL, major_tick = NULL, minor_tick = NULL, format = NULL, log_base = NULL, rev = NULL, color = "000000", font_name = NULL, font_size = NULL, bold = NULL, italic = NULL, font_color = "000000", rotation =  NULL, grid_color = "D9D9D9", grid_lines = FALSE, minor_grid_lines = FALSE, minor_grid_color = "F2F2F2", cross_between = "between", line_width = 1, grid_width = 1, minor_grid_width = 0.5, crosses = NULL, crosses_at = NULL, label_pos = "nextTo"),
      y  = list(min = NULL, max = NULL, major = NULL, minor = NULL, major_time = NULL, minor_time = NULL, base_time = NULL, major_tick = NULL, minor_tick = NULL, format = NULL, log_base = NULL, rev = NULL, color = "000000", font_name = NULL, font_size = NULL, bold = NULL, italic = NULL, font_color = "000000", rotation =  NULL, grid_color = "D9D9D9", grid_lines = TRUE,  minor_grid_lines = FALSE, minor_grid_color = "F2F2F2", cross_between = "between", line_width = 1, grid_width = 1, minor_grid_width = 0.5, crosses = NULL, crosses_at = NULL, label_pos = "nextTo"),
      y2 = list(min = NULL, max = NULL, major = NULL, minor = NULL, major_time = NULL, minor_time = NULL, base_time = NULL, major_tick = NULL, minor_tick = NULL, format = NULL, log_base = NULL, rev = NULL, color = "000000", font_name = NULL, font_size = NULL, bold = NULL, italic = NULL, font_color = "000000", rotation =  NULL, grid_color = "D9D9D9", grid_lines = FALSE, minor_grid_lines = FALSE, minor_grid_color = "F2F2F2", cross_between = "between", line_width = 1, grid_width = 1, minor_grid_width = 0.5, crosses = NULL, crosses_at = NULL, label_pos = "nextTo")
    ),

    #' @description Set the chart's main title.
    #' @param text Title string. Accepts a plain character or an
    #'   `openxlsx2::fmt_txt()` object for rich-text formatting.
    #' @param font_size Numeric font size in points (e.g. `14`).
    #' @param font_name Font typeface name (e.g. `"Arial"`).
    #' @param font_color Six-digit hex color for the title text (e.g.
    #'   `"FF0000"` for red).
    #' @param bold Logical; `TRUE` renders the title in bold.
    #' @param italic Logical; `TRUE` renders the title in italics.
    #' @param fill Six-digit hex color for the title background box.
    #' @param line Six-digit hex color for the title border.
    #' @param line_width Numeric border width in points.
    #' @examples
    #' ec("line")$set_chart_title("Monthly Sales", font_size = 14, bold = TRUE)
    set_chart_title = function(text, font_size = NULL, font_name = NULL, font_color = NULL, bold = NULL, italic = NULL, fill = NULL, line = NULL, line_width = NULL) {
      check_title_text(text)
      font_color <- check_color(font_color, "font_color")
      fill <- check_color(fill, "fill")
      line <- check_color(line, "line")
      check_font_size(font_size)
      check_num(line_width, "line_width", min = 0, max = MAX_LINE_WIDTH)
      if (!inherits(text, "fmt_txt")) text <- private$sanitize_xml(text)
      self$chart_title <- list(text = text, style = list(font_size = font_size, font_name = font_name, font_color = font_color, bold = bold, italic = italic, fill = fill, line = line, line_width = line_width))
      invisible(self)
    },

    #' @description Set the primary X-axis title.
    #' @param text Title string.
    #' @param font_size Numeric font size in points.
    #' @param font_name Font typeface name.
    #' @param font_color Six-digit hex color for the title text.
    #' @param bold Logical.
    #' @param italic Logical.
    #' @param fill Six-digit hex color for the title background box.
    #' @param line Six-digit hex color for the title border.
    #' @param line_width Numeric border width in points.
    #' @examples
    #' ec("line")$set_x_title("Month", font_color = "888888", italic = TRUE)
    set_x_title = function(text, font_size = NULL, font_name = NULL, font_color = NULL, bold = NULL, italic = NULL, fill = NULL, line = NULL, line_width = NULL) {
      check_title_text(text)
      font_color <- check_color(font_color, "font_color")
      fill <- check_color(fill, "fill")
      line <- check_color(line, "line")
      check_font_size(font_size)
      check_num(line_width, "line_width", min = 0, max = MAX_LINE_WIDTH)
      if (!inherits(text, "fmt_txt")) text <- private$sanitize_xml(text)
      self$x_title <- list(text = text, style = list(font_size = font_size, font_name = font_name, font_color = font_color, bold = bold, italic = italic, fill = fill, line = line, line_width = line_width))
      invisible(self)
    },

    #' @description Set the primary Y-axis title.
    #' @param text Title string.
    #' @param font_size Numeric font size in points.
    #' @param font_name Font typeface name.
    #' @param font_color Six-digit hex color for the title text.
    #' @param bold Logical.
    #' @param italic Logical.
    #' @param fill Six-digit hex color for the title background box.
    #' @param line Six-digit hex color for the title border.
    #' @param line_width Numeric border width in points.
    #' @examples
    #' ec("line")$set_y_title("Revenue (USD)", bold = TRUE)
    set_y_title = function(text, font_size = NULL, font_name = NULL, font_color = NULL, bold = NULL, italic = NULL, fill = NULL, line = NULL, line_width = NULL) {
      check_title_text(text)
      font_color <- check_color(font_color, "font_color")
      fill <- check_color(fill, "fill")
      line <- check_color(line, "line")
      check_font_size(font_size)
      check_num(line_width, "line_width", min = 0, max = MAX_LINE_WIDTH)
      if (!inherits(text, "fmt_txt")) text <- private$sanitize_xml(text)
      self$y_title <- list(text = text, style = list(font_size = font_size, font_name = font_name, font_color = font_color, bold = bold, italic = italic, fill = fill, line = line, line_width = line_width))
      invisible(self)
    },

    #' @description Set primary X-axis scaling, tick marks, and label formatting.
    #'   Arguments that are not given keep their
    #'   current value, so the method can be called several times.
    #' @param min,max Numeric axis limits.
    #' @param major,minor Numeric major/minor unit intervals. For date axes, unit
    #'   is set by `major_time`/`minor_time`.
    #' @param major_time,minor_time Time unit for major/minor steps on date axes:
    #'   `"days"`, `"months"`, or `"years"`.
    #' @param base_time Base time unit for date axes: `"days"`,
    #'   `"months"`, or `"years"`.
    #' @param major_tick,minor_tick Tick mark style: `"cross"`,
    #'   `"in"`, `"out"`, or `"none"`.
    #' @param format Number or date format string (e.g. `"#,##0"`,
    #'   `"yyyy-mm-dd"`).
    #' @param log_base Numeric base for logarithmic scaling (e.g. `10`).
    #' @param rev Logical to reverse the value order
    #' @param color Six-digit hex color for the axis line.
    #' @param font_color Six-digit hex color for axis tick labels. Defaults to
    #'   `color` when not set.
    #' @param font_size Numeric label font size in points.
    #' @param font_name Font typeface name for tick labels.
    #' @param bold,italic Logical font style for tick labels.
    #' @param rotation Numeric label rotation in degrees. Extended charts such as
    #'   waterfall or histogram do not write it, because spreadsheet software
    #'   offers no label rotation for them; a warning is issued on rendering.
    #' @param grid_color,minor_grid_color Six-digit hex colors for major/minor
    #'   grid_lines.
    #' @param grid_lines,minor_grid_lines Show grid lines. `TRUE`/`FALSE`
    #'   to toggle; or a dash style string (`"dash"`, `"dot"`,
    #'   `"dashDot"`, etc.) to show styled lines.
    #' @param line_width,grid_width,minor_grid_width Numeric widths in points for
    #'   the axis line, major grid lines, and minor grid lines respectively.
    #' @param cross_between Where the value axis crosses: `"between"`
    #'   (default, between categories) or `"midCat"` (through categories).
    #' @param crosses Where this axis crosses its perpendicular axis:
    #'   `"autoZero"` (default), `"min"`, or `"max"`.
    #' @param crosses_at Numeric axis value at which to cross. Overrides
    #'   `crosses` when supplied.
    #' @param label_pos Tick label position: `"nextTo"` (default),
    #'   `"high"`, `"low"`, or `"none"`.
    #' @param tick_lbl_skip Integer (>= 1); draw a tick label only every n-th
    #'   category (category axes only).
    #' @param tick_mark_skip Integer (>= 1); draw a tick mark only every n-th
    #'   category (category axes only).
    #' @param disp_units Display units for value axes: a built-in unit string
    #'   (`"hundreds"`, `"thousands"`, `"tenThousands"`,
    #'   `"hundredThousands"`, `"millions"`, `"tenMillions"`,
    #'   `"hundredMillions"`, `"billions"`, `"trillions"`) or a
    #'   positive number for a custom unit.
    #' @examples
    #' ec("line")$set_x_axis(
    #'   min = 0, max = 12,
    #'   major_tick = "out",
    #'   grid_lines = TRUE,
    #'   font_color = "666666",
    #'   rotation   = -45
    #' )
    set_x_axis = function(min = NULL, max = NULL, major = NULL, minor = NULL,
                          major_time = NULL, minor_time = NULL, base_time = NULL,
                          major_tick = NULL, minor_tick = NULL,
                          format = NULL, log_base = NULL, rev = NULL, color = NULL,
                          font_name = NULL, font_size = NULL, bold = NULL, italic = NULL,
                          font_color = NULL, rotation =  NULL,
                          grid_color = NULL, grid_lines = NULL,
                          minor_grid_color = NULL, minor_grid_lines = NULL, cross_between = NULL,
                          line_width = NULL, grid_width = NULL, minor_grid_width = NULL,
                          crosses = NULL, crosses_at = NULL, label_pos = NULL,
                          tick_lbl_skip = NULL, tick_mark_skip = NULL, disp_units = NULL) {
        private$set_axis_params(
          "x",
          min = min, max = max, major = major, minor = minor, major_time = major_time,
          minor_time = minor_time, base_time = base_time, major_tick = major_tick,
          minor_tick = minor_tick, format = format, log_base = log_base, rev = rev, color = color,
          font_name = font_name, font_size = font_size, bold = bold, italic = italic,
          font_color = font_color, rotation = rotation, grid_color = grid_color, grid_lines = grid_lines,
          minor_grid_color = minor_grid_color, minor_grid_lines = minor_grid_lines,
          cross_between = cross_between, line_width = line_width, grid_width = grid_width,
          minor_grid_width = minor_grid_width, crosses = crosses, crosses_at = crosses_at,
          label_pos = label_pos,
          tick_lbl_skip = tick_lbl_skip, tick_mark_skip = tick_mark_skip,
          disp_units = disp_units
        )
    },

    #' @description Set primary Y-axis scaling, tick marks, and label formatting.
    #'   Arguments that are not given keep their
    #'   current value, so the method can be called several times.
    #' @param min,max Numeric axis limits.
    #' @param major,minor Numeric major/minor unit intervals.
    #' @param major_time,minor_time Time unit for date axes: `"days"`,
    #'   `"months"`, or `"years"`.
    #' @param base_time Base time unit for date axes.
    #' @param major_tick,minor_tick Tick mark style: `"cross"`,
    #'   `"in"`, `"out"`, or `"none"`.
    #' @param format Number format string.
    #' @param log_base Numeric base for logarithmic scaling.
    #' @param rev Logical to reverse the value order
    #' @param color Six-digit hex color for the axis line.
    #' @param font_color Six-digit hex color for axis tick labels.
    #' @param font_size Numeric label font size in points.
    #' @param font_name Font typeface name.
    #' @param bold,italic Logical font style.
    #' @param rotation Numeric label rotation in degrees. Extended charts such as
    #'   waterfall or histogram do not write it, because spreadsheet software
    #'   offers no label rotation for them; a warning is issued on rendering.
    #' @param grid_color,minor_grid_color Hex colors for major/minor grid lines.
    #' @param grid_lines,minor_grid_lines `TRUE`/`FALSE` or a dash style
    #'   string.
    #' @param line_width,grid_width,minor_grid_width Numeric widths in points.
    #' @param cross_between `"between"` or `"midCat"`.
    #' @param crosses `"autoZero"`, `"min"`, or `"max"`.
    #' @param crosses_at Numeric crossing value; overrides `crosses`.
    #' @param label_pos `"nextTo"`, `"high"`, `"low"`, or
    #'   `"none"`.
    #' @param tick_lbl_skip,tick_mark_skip Integer (>= 1); label/tick every
    #'   n-th category (category axes only).
    #' @param disp_units Display units: a built-in unit string (e.g.
    #'   `"thousands"`, `"millions"`) or a positive number for a custom
    #'   unit. Value axes only.
    #' @examples
    #' ec("bar")$set_y_axis(
    #'   min        = 0,
    #'   max        = 1000,
    #'   major      = 200,
    #'   format     = "#,##0",
    #'   grid_lines = TRUE,
    #'   grid_color = "DDDDDD"
    #' )
    set_y_axis = function(min = NULL, max = NULL, major = NULL, minor = NULL,
                          major_time = NULL, minor_time = NULL, base_time = NULL,
                          major_tick = NULL, minor_tick = NULL,
                          format = NULL, log_base = NULL, rev = NULL, color = NULL,
                          font_name = NULL, font_size = NULL, bold = NULL, italic = NULL,
                          font_color = NULL, rotation =  NULL,
                          grid_color = NULL, grid_lines = NULL,
                          minor_grid_color = NULL, minor_grid_lines = NULL, cross_between = NULL,
                          line_width = NULL, grid_width = NULL, minor_grid_width = NULL,
                          crosses = NULL, crosses_at = NULL, label_pos = NULL,
                          tick_lbl_skip = NULL, tick_mark_skip = NULL, disp_units = NULL) {
        private$set_axis_params(
          "y",
          min = min, max = max, major = major, minor = minor, major_time = major_time,
          minor_time = minor_time, base_time = base_time, major_tick = major_tick,
          minor_tick = minor_tick, format = format, log_base = log_base, rev = rev, color = color,
          font_name = font_name, font_size = font_size, bold = bold, italic = italic,
          font_color = font_color, rotation = rotation, grid_color = grid_color, grid_lines = grid_lines,
          minor_grid_color = minor_grid_color, minor_grid_lines = minor_grid_lines,
          cross_between = cross_between, line_width = line_width, grid_width = grid_width,
          minor_grid_width = minor_grid_width, crosses = crosses, crosses_at = crosses_at,
          label_pos = label_pos,
          tick_lbl_skip = tick_lbl_skip, tick_mark_skip = tick_mark_skip,
          disp_units = disp_units
        )
    },

    #' @description Configure global data label defaults for all series.
    #'
    #' Per-series overrides can be set via the `show_val`/`show_cat`
    #' arguments in `$add_series()`.
    #'
    #' @param show_val Logical; show the data point value. Default `TRUE`.
    #' @param show_cat Logical; show the category name. Default `FALSE`.
    #' @param show_legend_key Logical; show the series color swatch next to each
    #'   label. Default `FALSE`.
    #' @param pos Label position: `"t"` (top, default), `"b"`
    #'   (bottom), `"l"`, `"r"`, `"ctr"`, `"inEnd"`,
    #'   `"outEnd"`, `"bestFit"`.
    #' @param show_ser_name Logical; show the series name. Default `FALSE`.
    #' @param show_percent Logical; show the percentage (pie-type charts).
    #'   Default `FALSE`.
    #' @param show_bubble_size Logical; show the bubble size (bubble charts).
    #'   Default `FALSE`.
    #' @param format Number format string for the labels (e.g. `"#,##0"`,
    #'   `"0.0%"`).
    #' @param ... Additional font style arguments passed to the label text
    #'   properties (e.g. `font_size`, `font_color`, `bold`).
    #' @examples
    #' ec("bar")$set_data_label_style(show_val = TRUE, pos = "outEnd", font_size = 9)
    set_data_label_style = function(show_val = TRUE, show_cat = FALSE, show_legend_key = FALSE, pos = "t",
                                    show_ser_name = FALSE, show_percent = FALSE, show_bubble_size = FALSE,
                                    format = NULL, ...) {
      pos <- normalize_encharter_string(pos)
      pos <- private$validate_input(pos, c("t", "b", "l", "r", "ctr", "inEnd", "outEnd", "bestFit", "none"), "pos")
      check_bool(show_val, "show_val")
      check_bool(show_cat, "show_cat")
      check_bool(show_legend_key, "show_legend_key")
      check_bool(show_ser_name, "show_ser_name")
      check_bool(show_percent, "show_percent")
      check_bool(show_bubble_size, "show_bubble_size")
      check_format(format)
      self$label_params <- list(
        show_val = show_val, show_cat = show_cat, show_legend_key = show_legend_key,
        show_ser_name = show_ser_name, show_percent = show_percent,
        show_bubble_size = show_bubble_size,
        pos = pos, format = format, style = list(...)
      )
      invisible(self)
    },

    #' @description Configure the chart legend.
    #' @param pos Legend position: `"t"`, `"b"`, `"l"`, `"r"`, or `"none"` to
    #'   hide. Not given, the current position is kept: `"r"` for standard
    #'   and `"t"` for extended charts, unless set before.
    #' @param align Legend alignment relative to the chart: `"ctr"`
    #'   (default), `"min"`, or `"max"`.
    #' @param overlay Logical; if `TRUE` the legend overlaps the plot area.
    #' @param font_size Numeric font size in points.
    #' @param font_name Font typeface name.
    #' @param bold,italic Logical font style.
    #' @param color Six-digit hex color for the legend text.
    #' @examples
    #' ec("line")$set_legend_style(pos = "b", font_size = 9)
    set_legend_style = function(pos = NULL, align = "ctr", overlay = FALSE, font_size = NULL, font_name = NULL, bold = NULL, italic = NULL, color = NULL) {
      pos <- normalize_encharter_string(pos)
      align <- normalize_encharter_string(align)
      pos <- check_choice(pos, c("t", "b", "l", "r", "tr", "none"), "pos") %||% self$legend_params$pos
      check_bool(overlay, "overlay")
      check_font_size(font_size)
      color <- check_color(color, "color")
      self$legend_params <- list(pos = pos, align = align, overlay = ifelse(overlay, "1", "0"),
                                 style = list(font_size = font_size, font_name = font_name, bold = bold, italic = italic, color = color))
      invisible(self)
    },

    #' @description Style the outer chart area (background and border).
    #' @param fill Six-digit hex color for the chart background.
    #'   Default `"FFFFFF"`.
    #' @param line Six-digit hex color for the chart border. `NULL` for no
    #'   border.
    #' @param line_width Numeric border width in points. Default `1`.
    #' @examples
    #' ec("bar")$set_chart_style(fill = "F5F5F5", line = "CCCCCC", line_width = 0.5)
    set_chart_style = function(fill = "FFFFFF", line = NULL, line_width = 1) {
      fill <- check_color(fill, "fill")
      line <- check_color(line, "line")
      check_num(line_width, "line_width", min = 0, max = MAX_LINE_WIDTH)
      self$chart_style <- list(fill = fill, line = line, line_width = line_width)
      invisible(self)
    },

    #' @description Style the inner plot area (background and border).
    #' @param fill Six-digit hex color for the plot area background.
    #'   `NULL` for transparent.
    #' @param line Six-digit hex color for the plot area border.
    #' @param line_width Numeric border width in points. Default `1`.
    #' @examples
    #' ec("line")$set_plot_style(fill = "FAFAFA")
    set_plot_style = function(fill = NULL, line = NULL, line_width = 1) {
      fill <- check_color(fill, "fill")
      line <- check_color(line, "line")
      check_num(line_width, "line_width", min = 0, max = MAX_LINE_WIDTH)
      self$plot_style <- list(fill = fill, line = line, line_width = line_width)
      invisible(self)
    },

    #' @description Print a summary of the chart object.
    #' @examples
    #' ec("line")
    print = function() {
      nSeries <- length(self$series_data)

      cat("An encharter object\n")
      cat("Number of Series:", nSeries, "\n")

      if (nSeries > 0) {
        cat(rep("-", 30), "\n", sep = "")

        for (i in seq_len(nSeries)) {
          s <- self$series_data[[i]]

          is_secondary <- if (is.null(s$sec_type)) FALSE else s$sec_type %in% c("x", "y", "xy")
          axis_hint <- if (is_secondary) " [Secondary Axis]" else ""

          s_type <- if (!is.null(s$type)) s$type else self$type
          # series_data stores the name under 'name'
          s_name <- if (!is.null(s$name)) xml_unescape(s$name) else paste("Series", i)

          cat(sprintf("Series %d: %s %s\n", i, s_name, axis_hint))
          cat(sprintf("  - Type: %s\n", s_type))

          if (!is.null(s$data)) {
            cat(sprintf("  - Data: [%s]\n", xml_unescape(s$data)))
          }

          if (!is.null(s$label) && !is.na(s$label)) {
            cat(sprintf("  - Cat:  [%s]\n", xml_unescape(s$label)))
          }

          cat(rep("-", 30), "\n", sep = "")
        }
      }

      invisible(self)
    }
  ),
  private = list(

    # Internal helper: validate and merge axis parameters into self$axis_params.
    # 'which' must be one of "x", "y", "x2", "y2".
    # All other arguments mirror the public set_*_axis() signatures exactly.
    set_axis_params = function(which, min, max, major, minor,
                               major_time, minor_time, base_time,
                               major_tick, minor_tick,
                               format, log_base, rev, color,
                               font_name, font_size, bold, italic,
                               font_color, rotation,
                               grid_color, grid_lines,
                               minor_grid_color, minor_grid_lines, cross_between,
                               line_width, grid_width, minor_grid_width,
                               crosses, crosses_at, label_pos,
                               tick_lbl_skip = NULL, tick_mark_skip = NULL,
                               disp_units = NULL) {

      # arguments not given keep their current value (set before or loaded
      # with ec_load()); only without one the first choice is the default
      if (is.null(crosses))    crosses    <- self$axis_params[[which]]$crosses
      if (is.null(label_pos))  label_pos  <- self$axis_params[[which]]$label_pos
      if (is.null(major_tick)) major_tick <- self$axis_params[[which]]$major_tick
      if (is.null(minor_tick)) minor_tick <- self$axis_params[[which]]$minor_tick
      crosses    <- private$validate_input(crosses,    c("autoZero", "min", "max"), "crosses")
      label_pos  <- private$validate_input(label_pos,  c("nextTo", "high", "low", "none"), "label_pos")
      major_tick <- private$validate_input(major_tick, c("cross", "in", "out", "none"), "major_tick")
      minor_tick <- private$validate_input(minor_tick, c("cross", "in", "out", "none"), "minor_tick")

      DASH_TYPES <- c("solid", "dash", "dot", "dashDot", "lgDash",
                      "lgDashDot", "sysDash", "sysDot", "dashed", "dotted")
      if (is.character(grid_lines))       grid_lines       <- private$validate_input(grid_lines,       DASH_TYPES, "grid_lines")
      if (is.character(minor_grid_lines)) minor_grid_lines <- private$validate_input(minor_grid_lines, DASH_TYPES, "minor_grid_lines")

      color            <- check_color(color, "color")
      font_color       <- check_color(font_color, "font_color")
      grid_color       <- check_color(grid_color, "grid_color")
      minor_grid_color <- check_color(minor_grid_color, "minor_grid_color")

      params <- list(
        min = min, max = max, major = major, minor = minor,
        major_time = major_time, minor_time = minor_time, base_time = base_time,
        major_tick = major_tick, minor_tick = minor_tick,
        format = format, log_base = log_base, rev = rev, color = color,
        font_name = font_name, font_size = font_size, bold = bold, italic = italic,
        font_color = font_color, rotation = rotation,
        grid_color = grid_color, grid_lines = grid_lines,
        minor_grid_color = minor_grid_color, minor_grid_lines = minor_grid_lines,
        cross_between = cross_between,
        line_width = line_width, grid_width = grid_width, minor_grid_width = minor_grid_width,
        crosses = crosses, crosses_at = crosses_at, label_pos = label_pos,
        tick_lbl_skip = tick_lbl_skip, tick_mark_skip = tick_mark_skip,
        disp_units = disp_units
      )

      check_axis_params(params)

      self$axis_params[[which]] <- modifyList(
        self$axis_params[[which]],
        Filter(Negate(is.null), params)
      )
      invisible(self)
    },

    # Core color renderer. Writes the appropriate DrawingML color child node
    # (<a:srgbClr>, <a:schemeClr>) directly into `target_node`.
    # When wrap = TRUE, first inserts an <a:solidFill> wrapper and writes into
    # that instead, which is the correct structure for text run properties.
    render_color_core = function(target_node, color_val, wrap = FALSE) {
      # Guard: treat NULL and zero-length as no-op
      if (is.null(color_val) || length(color_val) == 0) return()

      node <- if (wrap) xml_add_child(target_node, "a:solidFill") else target_node

      # "auto" -> accent1 scheme color
      if (length(color_val) == 1 && tolower(as.character(color_val)) == "auto") {
        xml_add_child(node, "a:schemeClr", val = "accent1")
        return()
      }

      type <- names(color_val)[1]

      # wbColour objects (from openxlsx2::wb_color())
      if (inherits(color_val, "wbColour")) {
        if (!is.null(type) && type == "auto") {
          xml_add_child(node, "a:schemeClr", val = "accent1")
          return()
        }

        if (!is.null(type) && type == "theme") {
          theme_map <- c(
            "bg1", "tx1", "bg2", "tx2",
            "accent1", "accent2", "accent3", "accent4", "accent5", "accent6",
            "hlink", "folHlink", "phClr",
            "dk1", "lt1", "dk2", "lt2"
          )
          if (as.character(color_val)[1] %in% theme_map) {
            val_name <- as.character(color_val)[1]
          } else {
            theme_idx <- as.integer(as.character(color_val)[1])
            val_name <- theme_map[as.numeric(theme_idx) + 1]
          }
          scheme <- xml_add_child(node, "a:schemeClr", val = val_name)
          # luminance modifiers kept by encharter_load() on theme colors
          lum_mod <- attr(color_val, "lumMod")
          lum_off <- attr(color_val, "lumOff")
          # a wb_color() tint is the same as lumMod / lumOff
          tint <- if ("tint" %in% names(color_val)) as.numeric(color_val[["tint"]]) else 0
          if (is.null(lum_mod) && is.null(lum_off) && !is.na(tint) && tint != 0) {
            lum_mod <- 1 - abs(tint)
            if (tint > 0) lum_off <- tint
          }
          if (!is.null(lum_mod)) xml_add_child(scheme, "a:lumMod", val = as.character(round(lum_mod * 100000)))
          if (!is.null(lum_off)) xml_add_child(scheme, "a:lumOff", val = as.character(round(lum_off * 100000)))
          return()
        }
      }

      hex <- as.character(color_val[1])

      # RGB hex path
      clean <- toupper(gsub("^#", "", hex))

      alpha_val <- NULL
      if (nchar(clean) == 8) {
        aa_hex <- substr(clean, 1, 2)
        aa_dec <- as.numeric(paste0("0x", aa_hex))
        alpha_val <- as.integer(round((aa_dec / 255) * 100000))
        clean <- substr(clean, 3, 8)
      }

      if (nchar(clean) != 6) clean <- "000000"

      color_node <- xml_add_child(node, "a:srgbClr", val = clean)
      if (!is.null(alpha_val)) {
        xml_add_child(color_node, "a:alpha", val = as.character(alpha_val))
      }
    },

    # Convenience wrapper: adds <a:solidFill> to parent_node then delegates to
    # render_color_core. Returns silently for NULL or "auto" (no fill emitted).
    render_color = function(parent_node, color_val) {
      if (is.null(color_val) || identical(color_val, "auto")) return()
      if (identical(color_val, "none")) {
        xml_add_child(parent_node, "a:noFill")
        return()
      }
      private$render_color_core(
        xml_add_child(parent_node, "a:solidFill"),
        color_val
      )
    },

    sanitize_xml = function(text) {
      if (is.null(text) || !is.character(text)) return(text)
      # Standard XML entities replacement
      text <- gsub("&", "&amp;", text, fixed = TRUE)
      text <- gsub("<", "&lt;", text, fixed = TRUE)
      text <- gsub(">", "&gt;", text, fixed = TRUE)
      text <- gsub("\"", "&quot;", text, fixed = TRUE)
      text <- gsub("'", "&apos;", text, fixed = TRUE)
      text
    },

    # Input validator. Returns choices[1] for NULL input, or the matched choice.
    # Throws an informative error for unrecognised values.
    validate_input = function(val, choices, arg_name = "Argument") {
      if (is.null(val)) return(choices[1])

      res <- try(match.arg(val, choices), silent = TRUE)

      if (inherits(res, "try-error")) {
        stop(sprintf("'%s' must be one of: %s", arg_name, paste(choices, collapse = ", ")), call. = FALSE)
      }
      res
    }
  )
)
