
#' Plot Time-Series Data Frame (tdf) Objects
#'
#' A unified S3 plotting method for tdf objects. This function generates either
#' interactive HTML visualizations (line, bar, or combo charts) or layered,
#' native charts exported directly to an Excel file.
#'
#' @param x A tdf (time-series data frame) object to be plotted.
#' @param type Character string. The output format for the chart. Either "echarts" (interactive HTML widget) or "excel" (native Excel chart). Defaults to "echarts".
#' @param xl_file Character string. The path to the output Excel file. Must be provided if type = "excel".
#' @param na_omit Logical. If TRUE (default), omits missing values from the dataset before plotting.
#' @param single_layer_monthly Logical. If TRUE (default), uses a single-layer category axis for monthly data. If FALSE, uses a two-level year/period axis.
#' @param second_layer_monthly Character string. Specifies the macro-period layer for monthly data when single_layer_monthly = FALSE. One of "fy" (fiscal year) or "calender" (calendar year).
#' @param num_digits_for_round Numeric. Number of decimal places to round numeric columns to. Defaults to 1.
#' @param asterisk_data_till Integer. Number of trailing periods to flag with a leading \code{*} (e.g., incomplete periods in Excel outputs). Ignored if \code{asterisk_data_time_points} is supplied. Defaults to 0.
#' @param asterisk_data_time_points Optional vector of time points matching \code{x$time} to flag with a leading \code{*}. Defaults to NULL.
#' @param title Character string or NULL. The main title of the chart.
#' @param subtitle Character string or NULL. The subtitle of the chart.
#' @param stylised_chart Logical. Enables stylised combo-chart rendering (e.g., headline line with stacked column splits). Defaults to FALSE unless auto-detected. When TRUE, \code{is_combo_chart} and \code{combo_chart_types} are configured internally and ignored if supplied via \code{...}.
#' @param auto_stylised_chart Logical. If TRUE (default), automatically detects a headline-split structure in \code{x} and sets \code{stylised_chart = TRUE}. Set to FALSE to disable auto-detection.
#' @param stylised_chart_type Character string or NULL. Type of stylised chart to render. Currently supports \code{"headline_split"} (the default when NULL), which plots the headline indicator (or the first series if no split is auto-detected) as \code{"Line"} and the component series as \code{"Stacked Column"}.
#' @param ... Additional arguments passed down to \code{viz_unified()} and the underlying rendering engines.
#'
#'   \strong{Shared / Appearance Options:}
#'   \itemize{
#'     \item \code{colors}: Optional character vector of hex colors (e.g., "#4472C4") recycled or scaled to the number of series.
#'     \item \code{ylim} (ECharts) / \code{ymin}, \code{ymax} (Excel): Numeric value-axis limits.
#'     \item \code{chart_type}: Character; "line" (default) or "bar" (clustered column chart) when \code{is_combo_chart = FALSE}.
#'     \item \code{is_combo_chart}: Logical; when TRUE, \code{combo_chart_types} sets the chart style for each series. Default FALSE. Ignored when \code{stylised_chart = TRUE}.
#'     \item \code{combo_chart_types}: Character vector with one type per series (optionally named), or a two-column data frame mapping series names to types. Accepted values: "Line", "Clustered Column", "Stacked Column", and "100% Stacked Column" (ECharts also accepts "bar", "column", "stacked bar", "100% stacked bar"). Ignored when \code{stylised_chart = TRUE}.
#'   }
#'
#'   \strong{Excel-Specific Options:}
#'   \itemize{
#'     \item \code{sheet}: Character; the worksheet name.
#'     \item \code{digits}: Numeric; controls exact decimal formatting for cells and end-point labels.
#'     \item \code{show_avg}: Logical; whether to draw the rounded-rectangle average box. Default TRUE.
#'     \item \code{avg_label}: Character; heading shown inside the average box.
#'     \item \code{avg_window}: Numeric; number of trailing complete periods averaged per series.
#'     \item \code{bullet_type}: Character; average-box glyph style ("option1", "option2", "option3", or "custom").
#'     \item \code{custom_bullet_hex}: Character; Unicode hex (e.g., "29BF") used if bullet_type = "custom".
#'     \item \code{add_footnote}: Logical; triggers a footnote if incomplete periods (*) exist.
#'     \item \code{footnote_msg}: Character; text used when the footnote is shown.
#'     \item \code{enable_gridline}: Logical; draws faint major gridlines. Default TRUE.
#'     \item \code{if_single_series_disable_legend}: Logical; hides the legend if only one series exists.
#'     \item \code{legend_type}: Character; end-point data label style ("type1" for colored text, "type2" for boxed).
#'     \item \code{data_label_till}: Numeric; number of trailing observations from the right to label. Default 1.
#'     \item \code{add_points}: Logical; adds hollow data point markers to line charts. Default FALSE.
#'     \item \code{unit_for_summary}: Character; unit string (e.g., "%" or " (Lakhs)") for average values.
#'   }
#'
#'   \strong{ECharts-Specific Options:}
#'   \itemize{
#'     \item \code{legend_type_to_col_map}: A list mapping series types ("type1", "type2", "no_legend") to column names.
#'     \item \code{annual_col_name}: Character; column for annual reference dotted markLines.
#'     \item \code{halyearly_col_name}: Character; column for half-yearly reference dotted markLines.
#'     \item \code{add_zoom}: Logical; enables toolbox zoom/reset icons. Default FALSE.
#'     \item \code{add_vertical_scrollbar}: Logical; shows a vertical Y-axis dataZoom. Default FALSE.
#'     \item \code{add_horizontal_scrollbar}: Logical; shows a horizontal X-axis dataZoom. Default TRUE.
#'     \item \code{add_data_label}: Logical; shows data labels on the series. Default FALSE.
#'     \item \code{colors_auto_scale_up}: Logical; interpolates \code{colors} when there are more series than colors. Default TRUE.
#'   }
#'
#' @return For type = "echarts", returns an echarts4r htmlwidget object. For type = "excel", invisibly returns the normalized path to the written file.
#'
#' @details Requires the openxlsx2 package and a system zip program on the PATH for utils::zip() (bundled with Rtools on Windows) for Excel outputs. Note that LibreOffice under-renders dotted line segments, whereas Microsoft Excel renders them correctly.
#'
#' @export
plot.tdf <- function(
    x,
    type = c("echarts","excel"),
    xl_file,
    na_omit = TRUE,
    single_layer_monthly = TRUE,
    second_layer_monthly = c("fy","calender"),
    num_digits_for_round = 1,
    asterisk_data_till = 0,
    asterisk_data_time_points = NULL,
    title = NULL,
    subtitle = NULL,
    stylised_chart = FALSE,
    auto_stylised_chart = TRUE,
    stylised_chart_type = NULL,
    ...) {

  viz_unified(
    td = x,
    xl_file = xl_file,
    na_omit = na_omit,
    single_layer_monthly = single_layer_monthly,
    second_layer_monthly = second_layer_monthly,
    num_digits_for_round = num_digits_for_round,
    type = type,
    title = title,
    subtitle = subtitle,
    asterisk_data_time_points = asterisk_data_time_points,
    asterisk_data_till = asterisk_data_till,
    stylised_chart = stylised_chart,
    auto_stylised_chart = auto_stylised_chart,
    stylised_chart_type = stylised_chart_type,
    ...
  )
}
