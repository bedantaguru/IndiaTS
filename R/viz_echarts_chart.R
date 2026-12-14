
#' Create a Layered ECharts Time Series Visualization (Internal)
#'
#' Writes an interactive time-series line, bar, or combo chart using `echarts4r`
#' from a tidy dataframe. Supports standard single-layered axes (e.g., monthly
#' or continuous dates) as well as two-layered category axes (e.g., quarterly or
#' semi-annual periods grouped within financial years).
#'
#' @param data A dataframe containing the time series data.
#' @param single_layered Logical; if `TRUE`, uses a single-level category axis
#'   based on `single_layer_col`. If `FALSE` (default), uses a two-level
#'   year/period axis.
#' @param single_layer_col Character string. Name of the column used when
#'   `single_layered = TRUE`. Defaults to `"time"`.
#' @param year_col Character string. Name of the outer (year/macro-period)
#'   column used when `single_layered = FALSE`. Defaults to `"year"`.
#' @param period_col Character string. Name of the inner (sub-period, e.g.,
#'   Q1..Q4, Jan..Dec) column used when `single_layered = FALSE`. Defaults to
#'   `"period"`.
#' @param legend_type_to_col_map A list mapping series styles (`"type1"`,
#'   `"type2"`, `"no_legend"`) to column names. Defaults to an empty list, which
#'   automatically maps all plotted series to `"type1"`.
#' @param annual_col_name Character string or `NULL`. Optional column name for
#'   annual reference lines (rendered as dotted markLines).
#' @param halyearly_col_name Character string or `NULL`. Optional column name
#'   for half-yearly reference lines (rendered as dotted markLines).
#' @param ylim Numeric vector of length 2 or `NULL`. Optional Y-axis limits
#'   (e.g., `c(4, 10)`).
#' @param title_text Character string or `NULL`. Chart main title. Defaults to
#'   `NULL`.
#' @param subtitle_text Character string or `NULL`. Chart subtitle. Defaults to
#'   `NULL`.
#' @param colors Optional character vector of hex or named R colors for the
#'   series palette. Defaults to `NULL` (uses built-in palette selected by
#'   `default_palette_option`).
#' @param add_zoom Logical. Whether to enable the top-right toolbox zoom and
#'   reset icons. Defaults to `FALSE`.
#' @param add_vertical_scrollbar Logical. Whether to show the vertical Y-axis
#'   dataZoom scrollbar. Defaults to `FALSE`.
#' @param add_horizontal_scrollbar Logical. Whether to show the horizontal
#'   X-axis dataZoom scrollbar. Defaults to `TRUE`.
#' @param add_data_label Logical. Whether to show data labels on the series.
#'   Defaults to `FALSE`.
#' @param colors_auto_scale_up Logical. Whether to interpolate `colors` when
#'   there are more series than colors. Defaults to `TRUE`.
#' @param default_palette_option Integer (`1L` or `2L`). Built-in default
#'   palette used when `colors = NULL`. Defaults to `1L`.
#' @param chart_type Character; the default chart style when
#'   `is_combo_chart = FALSE`: `"line"` (default) or `"bar"` (clustered column).
#' @param is_combo_chart Logical; when `TRUE`, `combo_chart_types` sets the
#'   chart style for each series. Defaults to `FALSE`.
#' @param combo_chart_types A vector with one type per series (optionally
#'   named), or a two-column data frame mapping series names to types. Accepted
#'   values: `"Line"`, `"Clustered Column"`, `"Stacked Column"`, and
#'   `"100% Stacked Column"` (plus `"bar"`, `"column"`, `"stacked bar"`,
#'   `"100% stacked bar"`).
#'
#' @return An `echarts4r` htmlwidget object.
#' @keywords internal
viz_echarts_time_series <- function(
    data,
    single_layered = FALSE,
    single_layer_col = "time",
    year_col = "year",
    period_col = "period",
    legend_type_to_col_map = list(),
    annual_col_name = "annual_vals",
    halyearly_col_name = "halyearly_vals",
    ylim = NULL,
    title_text = NULL,
    subtitle_text = NULL,
    colors = NULL,
    add_zoom = FALSE,
    add_vertical_scrollbar = FALSE,
    add_horizontal_scrollbar = TRUE,
    add_data_label = FALSE,
    colors_auto_scale_up = TRUE,
    default_palette_option = 1L,
    chart_type = c("line", "bar"),
    is_combo_chart = FALSE,
    combo_chart_types = NULL
) {

  # ---------------------------------------------------------
  # 0. Input Validation, Series Mapping & Combo Type Setup
  # ---------------------------------------------------------
  chart_type <- match.arg(chart_type)

  if (isTRUE(single_layered)) {
    if (!single_layer_col %in% names(data)) {
      stop(sprintf("`data` must contain column '%s' when single_layered = TRUE.", single_layer_col))
    }
    time_col <- single_layer_col
  } else {
    if (!all(c(year_col, period_col) %in% names(data))) {
      stop(sprintf("`data` must contain columns '%s' and '%s' when single_layered = FALSE.", year_col, period_col))
    }
    time_col <- ".composite_time"
  }

  # Default fallback: map unassigned numeric series to type1
  if (is.null(legend_type_to_col_map) || length(legend_type_to_col_map) == 0) {
    ignore_cols <- c(single_layer_col, year_col, period_col, time_col, annual_col_name, halyearly_col_name)
    all_series_cols <- setdiff(names(data), ignore_cols[!is.na(ignore_cols)])
    legend_type_to_col_map <- list(type1 = all_series_cols)
  } else {
    all_series_cols <- unique(unlist(legend_type_to_col_map, use.names = FALSE))
    all_series_cols <- intersect(all_series_cols, names(data))
  }

  if (length(all_series_cols) < 1L) {
    stop("`data` has no plotted series columns.")
  }

  # Resolve per-series chart type (matching viz_excel_chart_layered_axis)
  if (isTRUE(is_combo_chart)) {
    if (is.null(combo_chart_types)) {
      stop("`combo_chart_types` is required when `is_combo_chart = TRUE`.")
    }
    if (is.data.frame(combo_chart_types)) {
      if (ncol(combo_chart_types) < 2L) {
        stop("`combo_chart_types` data frame needs series names in column 1 and chart types in column 2.")
      }
      map_names <- as.character(combo_chart_types[[1L]])
      if (anyDuplicated(map_names) || !all(all_series_cols %in% map_names)) {
        stop("`combo_chart_types` must uniquely map every plotted series by name.")
      }
      raw_types <- as.character(combo_chart_types[[2L]][match(all_series_cols, map_names)])
    } else {
      if (length(combo_chart_types) != length(all_series_cols)) {
        stop("`combo_chart_types` must have one type per plotted series.")
      }
      raw_types <- as.character(combo_chart_types)
      if (!is.null(names(combo_chart_types))) {
        if (!all(all_series_cols %in% names(combo_chart_types))) {
          stop("Named `combo_chart_types` must include every plotted series.")
        }
        raw_types <- raw_types[match(all_series_cols, names(combo_chart_types))]
      }
    }
    type_key <- tolower(gsub("[[:space:]_-]+", " ", trimws(raw_types)))
    type_map <- c(
      "line" = "line",
      "clustered column" = "bar",
      "clustered bar" = "bar",
      "bar" = "bar",
      "column" = "bar",
      "stacked column" = "stacked bar",
      "stacked bar" = "stacked bar",
      "100% stacked column" = "100% stacked bar",
      "100% stacked bar" = "100% stacked bar"
    )
    series_type_map <- stats::setNames(unname(type_map[type_key]), all_series_cols)
    if (anyNA(series_type_map)) {
      stop("Use Line, Clustered Column, Stacked Column, or 100% Stacked Column for combo chart types.")
    }
  } else {
    series_type_map <- stats::setNames(rep(chart_type, length(all_series_cols)), all_series_cols)
  }

  has_bars <- any(series_type_map != "line")
  pct_bar_cols <- names(series_type_map)[series_type_map == "100% stacked bar"]

  # Resolve series colors via shared helper
  colors <- viz_resolve_colors(
    n = length(all_series_cols),
    colors = colors,
    auto_scale_up = colors_auto_scale_up,
    with_hash = TRUE,
    default_palette_option = default_palette_option
  )

  # ---------------------------------------------------------
  # 1. Grid Construction & Chronological Alignment
  # ---------------------------------------------------------
  df_parsed <- data

  if (isTRUE(single_layered)) {
    plot_df <- df_parsed
    plot_df$.time <- as.character(plot_df[[single_layer_col]])
  } else {
    ordered_years <- unique(as.character(df_parsed[[year_col]])) |> sort()
    ordered_periods <- unique(as.character(df_parsed[[period_col]])) |> sort()

    full_grid <- expand.grid(
      year = factor(ordered_years, levels = ordered_years),
      period = factor(ordered_periods, levels = ordered_periods)
    ) |>
      dplyr::arrange(.data$year, .data$period) |>
      dplyr::mutate(
        year = as.character(.data$year),
        period = as.character(.data$period)
      )

    full_grid[[time_col]] <- paste(full_grid$year, full_grid$period)

    df_join <- df_parsed
    df_join[[time_col]] <- paste(df_join[[year_col]], df_join[[period_col]])
    df_join <- df_join[, setdiff(names(df_join), c(year_col, period_col)), drop = FALSE]

    plot_df <- full_grid |>
      dplyr::left_join(df_join, by = time_col)

    plot_df$.time <- plot_df[[time_col]]
  }

  # Row-wise normalization for 100% Stacked Column series
  if (length(pct_bar_cols) > 0L) {
    pct_mat <- as.matrix(plot_df[, pct_bar_cols, drop = FALSE])
    row_totals <- rowSums(abs(pct_mat), na.rm = TRUE)
    row_totals[row_totals == 0] <- NA_real_
    pct_norm <- round((pct_mat / row_totals) * 100, 2)
    for (k in seq_along(pct_bar_cols)) {
      plot_df[[pct_bar_cols[k]]] <- pct_norm[, k]
    }
  }

  # ---------------------------------------------------------
  # 2. Series Bridging Logic (line series only)
  # ---------------------------------------------------------
  last_obs_idx <- -1
  if (!is.null(legend_type_to_col_map$type1) && length(legend_type_to_col_map$type1) > 0) {
    ref_col <- legend_type_to_col_map$type1[1]
    if (ref_col %in% names(plot_df) && series_type_map[[ref_col]] == "line") {
      non_na_idx <- which(!is.na(plot_df[[ref_col]]))
      if (length(non_na_idx) > 0L) {
        last_obs_idx <- max(non_na_idx)

        if (is.finite(last_obs_idx) && !is.null(legend_type_to_col_map$type2)) {
          for (proj_col in legend_type_to_col_map$type2) {
            if (proj_col %in% names(plot_df) && series_type_map[[proj_col]] == "line") {
              plot_df[[proj_col]] <- replace(
                plot_df[[proj_col]],
                last_obs_idx,
                plot_df[[ref_col]][last_obs_idx]
              )
            }
          }
        }
      }
    }
  }

  # ---------------------------------------------------------
  # 3. Dynamic Tooltip Configuration
  # ---------------------------------------------------------
  label_fmt <- htmlwidgets::JS(sprintf("function(p) {
    var v = Array.isArray(p.value) ? p.value[1] : p.value;
    return (p.dataIndex === %d ? '{startBox|' : '{usualBox|') + v + '}';
  }", max(0, last_obs_idx - 1)))

  ann_label <- ifelse(!is.null(annual_col_name), annual_col_name, "")
  half_label <- ifelse(!is.null(halyearly_col_name), halyearly_col_name, "")
  pct_js_arr <- if (length(pct_bar_cols) > 0L) {
    paste0("[", paste(sprintf("'%s'", gsub("'", "\\\\'", pct_bar_cols)), collapse = ","), "]")
  } else {
    "[]"
  }

  tooltip_fmt <- htmlwidgets::JS(sprintf("function(p) {
    var pctCols = %s;
    var res = p[0].name + '<br/>';
    for (var i = 0; i < p.length; i++) {
      var v = Array.isArray(p[i].value) ? p[i].value[1] : p[i].value;
      if (v != null && v !== '' && !isNaN(v) && p[i].seriesName !== 'Phantom') {
        if (p[i].seriesName === '%s') {
          res += p[i].marker + '<b>Annual Growth Rate:</b> ' + v + '%%<br/>';
        } else if (p[i].seriesName === '%s') {
          res += p[i].marker + '<b>Semi-Annual Growth Rate:</b> ' + v + '%%<br/>';
        } else {
          var suffix = pctCols.indexOf(p[i].seriesName) !== -1 ? '%%' : '';
          res += p[i].marker + p[i].seriesName + ': ' + v + suffix + '<br/>';
        }
      }
    }
    return res;
  }", pct_js_arr, ann_label, half_label))

  style_box <- function(c) list(borderColor = c, borderWidth = 1.5, backgroundColor = "white", padding = c(4, 4), color = "black", fontSize = 12)
  style_inv <- list(borderColor = "transparent", color = "transparent", fontSize = 0)

  # Helper to add a series according to its resolved chart type & legend style
  add_series_to_chart <- function(chart, col, col_color, style_group, lbl_pos = "bottom") {
    stype <- series_type_map[[col]]
    show_in_legend <- style_group != "no_legend"

    if (stype == "line") {
      l_type <- switch(style_group, type1 = "solid", type2 = "dashed", no_legend = "dotted")
      l_width <- if (style_group == "no_legend") 2 else 3
      sym_sz <- if (style_group == "no_legend") 6 else 8

      lbl_cfg <- if (style_group == "type2") {
        list(
          show = add_data_label,
          formatter = label_fmt,
          position = lbl_pos,
          rich = list(startBox = style_inv, usualBox = style_box(col_color))
        )
      } else if (style_group == "type1") {
        list(show = add_data_label, position = "bottom", color = "black", fontWeight = "bold")
      } else {
        list(show = FALSE)
      }

      chart |>
        echarts4r::e_line_(
          serie = col,
          name = col,
          color = col_color,
          legend = show_in_legend,
          symbolSize = sym_sz,
          z = 5,
          lineStyle = list(width = l_width, type = l_type),
          emphasis = list(focus = "series"),
          label = lbl_cfg
        )
    } else {
      stack_id <- if (stype == "stacked bar") {
        "stacked_bar"
      } else if (stype == "100% stacked bar") {
        "pct_stacked_bar"
      } else {
        NULL
      }

      bar_lbl_pos <- if (is.null(stack_id)) "top" else "inside"
      bar_lbl_cfg <- list(
        show = add_data_label && show_in_legend,
        position = bar_lbl_pos,
        color = if (is.null(stack_id)) "black" else "white",
        fontWeight = "bold"
      )
      if (stype == "100% stacked bar") {
        bar_lbl_cfg$formatter <- "{c}%"
      }

      chart |>
        echarts4r::e_bar_(
          serie = col,
          name = col,
          stack = stack_id,
          color = col_color,
          legend = show_in_legend,
          z = 2,
          barMaxWidth = 40,
          emphasis = list(focus = "series"),
          label = bar_lbl_cfg
        )
    }
  }

  # ---------------------------------------------------------
  # 4. Base Chart Initialization & Series Rendering
  # ---------------------------------------------------------
  my_chart <- plot_df |>
    echarts4r::e_charts(.time)

  color_idx <- 1

  # --- Type 1 Series (Solid lines / standard bars) ---
  if (!is.null(legend_type_to_col_map$type1)) {
    for (col in legend_type_to_col_map$type1) {
      if (col %in% names(plot_df)) {
        col_color <- colors[((color_idx - 1) %% length(colors)) + 1]
        my_chart <- add_series_to_chart(my_chart, col, col_color, "type1")
        color_idx <- color_idx + 1
      }
    }
  }

  # --- Type 2 Series (Dashed lines with boxed labels / bars) ---
  if (!is.null(legend_type_to_col_map$type2)) {
    pos_toggle <- TRUE
    for (col in legend_type_to_col_map$type2) {
      if (col %in% names(plot_df)) {
        col_color <- colors[((color_idx - 1) %% length(colors)) + 1]
        lbl_pos <- ifelse(pos_toggle, "top", "bottom")
        my_chart <- add_series_to_chart(my_chart, col, col_color, "type2", lbl_pos = lbl_pos)
        color_idx <- color_idx + 1
        pos_toggle <- !pos_toggle
      }
    }
  }

  # --- No-Legend Series ---
  if (!is.null(legend_type_to_col_map$no_legend)) {
    for (col in legend_type_to_col_map$no_legend) {
      if (col %in% names(plot_df)) {
        col_color <- colors[((color_idx - 1) %% length(colors)) + 1]
        my_chart <- add_series_to_chart(my_chart, col, col_color, "no_legend")
        color_idx <- color_idx + 1
      }
    }
  }

  # ---------------------------------------------------------
  # 5A. Optional Reference Layer: Annual MarkLines
  # ---------------------------------------------------------
  if (!is.null(annual_col_name) && annual_col_name %in% names(plot_df) && any(!is.na(plot_df[[annual_col_name]]))) {
    my_chart <- my_chart |>
      echarts4r::e_line_(serie = annual_col_name, name = annual_col_name, color = "#9B0056", symbol = "none", z = 6, lineStyle = list(opacity = 0))

    if (isTRUE(single_layered)) {
      annual_segments <- plot_df |>
        dplyr::filter(!is.na(.data[[annual_col_name]])) |>
        dplyr::summarise(
          start_period = dplyr::first(.data$.time),
          end_period = dplyr::last(.data$.time),
          y_val = dplyr::first(.data[[annual_col_name]]),
          .groups = "drop"
        )
    } else {
      annual_segments <- plot_df |>
        dplyr::filter(!is.na(.data[[annual_col_name]])) |>
        dplyr::group_by(.data$year) |>
        dplyr::summarise(
          start_period = dplyr::first(.data$.time),
          end_period = dplyr::last(.data$.time),
          y_val = dplyr::first(.data[[annual_col_name]]),
          .groups = "drop"
        )
    }

    annual_mark_lines_data <- lapply(seq_len(nrow(annual_segments)), function(i) {
      list(
        list(xAxis = annual_segments$start_period[i], yAxis = annual_segments$y_val[i]),
        list(xAxis = annual_segments$end_period[i], yAxis = annual_segments$y_val[i])
      )
    })

    series_names <- sapply(my_chart$x$opts$series, function(s) s$name)
    ann_idx <- which(series_names == annual_col_name)

    if (length(ann_idx) > 0) {
      my_chart$x$opts$series[[ann_idx[1]]]$markLine <- list(
        data = annual_mark_lines_data,
        symbol = c("none", "none"),
        lineStyle = list(color = "#9B0056", width = 2, opacity = 0.6, type = "dotted"),
        label = list(show = FALSE),
        tooltip = list(show = FALSE)
      )
    }
  }

  # ---------------------------------------------------------
  # 5B. Optional Reference Layer: Half-Yearly MarkLines
  # ---------------------------------------------------------
  if (!is.null(halyearly_col_name) && halyearly_col_name %in% names(plot_df) && any(!is.na(plot_df[[halyearly_col_name]]))) {
    my_chart <- my_chart |>
      echarts4r::e_line_(serie = halyearly_col_name, name = halyearly_col_name, color = "#D66011", symbol = "none", z = 6, lineStyle = list(opacity = 0))

    if (isTRUE(single_layered)) {
      half_segments <- plot_df |>
        dplyr::filter(!is.na(.data[[halyearly_col_name]])) |>
        dplyr::summarise(
          start_period = dplyr::first(.data$.time),
          end_period = dplyr::last(.data$.time),
          y_val = dplyr::first(.data[[halyearly_col_name]]),
          .groups = "drop"
        )
    } else {
      half_point <- ceiling(length(unique(plot_df$period)) / 2)
      first_half_periods <- unique(plot_df$period)[1:half_point]

      half_segments <- plot_df |>
        dplyr::filter(!is.na(.data[[halyearly_col_name]])) |>
        dplyr::mutate(half = ifelse(.data$period %in% first_half_periods, "H1", "H2")) |>
        dplyr::group_by(.data$year, .data$half) |>
        dplyr::summarise(
          start_period = dplyr::first(.data$.time),
          end_period = dplyr::last(.data$.time),
          y_val = dplyr::first(.data[[halyearly_col_name]]),
          .groups = "drop"
        )
    }

    half_mark_lines_data <- lapply(seq_len(nrow(half_segments)), function(i) {
      list(
        list(xAxis = half_segments$start_period[i], yAxis = half_segments$y_val[i]),
        list(xAxis = half_segments$end_period[i], yAxis = half_segments$y_val[i])
      )
    })

    series_names <- sapply(my_chart$x$opts$series, function(s) s$name)
    half_idx <- which(series_names == halyearly_col_name)

    if (length(half_idx) > 0) {
      my_chart$x$opts$series[[half_idx[1]]]$markLine <- list(
        data = half_mark_lines_data,
        symbol = c("none", "none"),
        lineStyle = list(color = "#D66011", width = 2, opacity = 0.6, type = "dotted"),
        label = list(show = FALSE),
        tooltip = list(show = FALSE)
      )
    }
  }

  # ---------------------------------------------------------
  # 6A. Layout, Formatting, and Axis Configuration
  # ---------------------------------------------------------
  has_main <- !is.null(title_text) && title_text != ""
  has_sub  <- !is.null(subtitle_text) && subtitle_text != ""

  if (has_main && has_sub) {
    legend_top <- "10%"
    grid_top   <- "20%"
  } else if (has_main || has_sub) {
    legend_top <- "8%"
    grid_top   <- "18%"
  } else {
    legend_top <- "2%"
    grid_top   <- "12%"
  }

  if (has_main || has_sub) {
    my_chart <- my_chart |>
      echarts4r::e_title(
        text = if (has_main) title_text else "",
        subtext = if (has_sub) subtitle_text else "",
        left = "center",
        itemGap = 4,
        textStyle = list(fontWeight = "bold", fontSize = 16),
        subtextStyle = list(color = "black", fontWeight = "normal", fontStyle = "italic", fontSize = 14)
      )
  }

  legend_scroll <- if (length(all_series_cols) > 5L) "scroll" else "plain"

  my_chart <- my_chart |>
    echarts4r::e_legend(top = legend_top, itemWidth = 25, type = legend_scroll) |>
    echarts4r::e_grid(top = grid_top, bottom = "15%") |>
    echarts4r::e_tooltip(
      trigger = "axis",
      axisPointer = list(type = if (has_bars) "shadow" else "line"),
      formatter = tooltip_fmt
    )

  y_axis_args <- list(splitLine = list(show = FALSE))
  if (!is.null(ylim) && length(ylim) == 2) {
    y_axis_args$min <- ylim[1]
    y_axis_args$max <- ylim[2]
  }
  if (length(pct_bar_cols) == length(all_series_cols)) {
    y_axis_args$axisLabel <- list(formatter = "{value}%")
  }
  my_chart <- do.call(echarts4r::e_y_axis, c(list(e = my_chart), y_axis_args))

  if (isTRUE(single_layered)) {
    my_chart$x$opts$xAxis <- list(
      type = "category",
      data = plot_df$.time,
      axisTick = list(alignWithLabel = TRUE),
      axisLabel = list(
        fontWeight = "bold",
        color = "black",
        margin = 8
      )
    )
  } else {
    my_chart$x$opts$xAxis <- list(
      list(
        type = "category",
        data = plot_df$.time,
        axisTick = list(alignWithLabel = TRUE),
        axisLabel = list(
          fontWeight = "bold",
          color = "black",
          margin = 8,
          formatter = htmlwidgets::JS("function(value) {
            var parts = value.split(' ');
            return parts.length > 1 ? parts.slice(1).join(' ') : value;
          }")
        )
      ),
      list(
        type = "category",
        position = "bottom",
        offset = 25,
        axisLine = list(show = FALSE),
        axisTick = list(
          show = TRUE,
          length = 25,
          inside = TRUE,
          alignWithLabel = FALSE,
          lineStyle = list(color = "black", width = 1)
        ),
        splitLine = list(
          show = TRUE,
          lineStyle = list(color = "grey", width = 1, type = "dashed", opacity = 0.8)
        ),
        axisLabel = list(fontWeight = "bold", color = "black", interval = 0),
        data = unique(plot_df$year)
      )
    )
  }

  # ---------------------------------------------------------
  # 6B. Zoom & Scrollbar Controls
  # ---------------------------------------------------------
  if (isTRUE(add_horizontal_scrollbar)) {
    my_chart <- my_chart |>
      echarts4r::e_datazoom(
        type = "slider",
        x_index = if (isTRUE(single_layered)) 0 else c(0, 1),
        bottom = "2%",
        start = 0,
        end = 100,
        toolbox = add_zoom
      )
  }

  if (isTRUE(add_vertical_scrollbar)) {
    my_chart <- my_chart |>
      echarts4r::e_datazoom(
        type = "slider",
        y_index = 0,
        right = "2%",
        start = 0,
        end = 100,
        toolbox = add_zoom
      )
  }

  if (isTRUE(add_zoom) && !isTRUE(add_horizontal_scrollbar) && !isTRUE(add_vertical_scrollbar)) {
    my_chart <- my_chart |>
      echarts4r::e_datazoom(
        type = "inside",
        x_index = if (isTRUE(single_layered)) 0 else c(0, 1),
        toolbox = TRUE
      )
  }

  return(my_chart)
}
