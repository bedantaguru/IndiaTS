



viz_unified <- function(
    td, xl_file,
    na_omit =  TRUE,
    single_layer_monthly = TRUE,
    second_layer_monthly = c("fy","calender"),
    num_digits_for_round = 1, type = c("echarts","excel"),
    asterisk_data_till = 0,
    asterisk_data_time_points =  NULL,
    title = NULL, subtitle = NULL,
    # Special chart types like headline split charts (more chart type can be added later)
    stylised_chart = FALSE,
    # Whether to determine automatically based on data itself to do which kind of special stylised chart can be done
    auto_stylised_chart = TRUE,
    # Which type of stylised_chart to plot. As of now headline_split contribution chart is there but there can be different types.
    stylised_chart_type = c("headline_split"),
    ...){

  type <- match.arg(type)
  stylised_chart_type <- match.arg(stylised_chart_type)
  second_layer_monthly <- match.arg(second_layer_monthly)

  # Section for stylised chart
  if(auto_stylised_chart){
    #  Check for headline split charts
    chk <- tdf_conformity_with_headline_split(td)
    if(chk$check){
      if(!stylised_chart) {
        message("Note: `stylised_chart` is automatically set to TRUE as a `headline_split` structure is detected in the supplied input. If this is not intended, set `auto_stylised_chart = FALSE` to disable automatic detection.")
        stylised_chart <- TRUE
      }
      stylised_chart_type <- "headline_split"
    }
  }

  # Chart ornamentation for stylised charts
  required_args_for_stylised_chart <- c("is_combo_chart", "combo_chart_types")

  is_combo_chart_THIS <- list(...)[["is_combo_chart"]]
  combo_chart_types_THIS <- list(...)[["combo_chart_types"]]


  if(is.null(is_combo_chart_THIS)) is_combo_chart_THIS <- FALSE
  if(is.null(combo_chart_types_THIS)) combo_chart_types_THIS <- NULL
  # Check whether arguments reserved for internal chart configuration are passed through ...
  if (stylised_chart) {
    conflicting_args <- intersect(required_args_for_stylised_chart, names(list(...)))

    if (length(conflicting_args) > 0) {
      warning(
        sprintf(
          "The following arguments are ignored when `stylised_chart = TRUE`: %s. Chart ornamentation is handled internally for stylised charts.",
          paste(sprintf("`%s`", conflicting_args), collapse = ", ")
        ),
        call. = FALSE
      )
    }

    # SET required_args_for_stylised_chart

    is_combo_chart_THIS <- TRUE

    hsplit <- tdf_conformity_with_headline_split(td)
    cns <- colnames(td)
    vns <- cns |> setdiff("time")

    if(hsplit$check){

      combo_chart_types_THIS <- rep("Stacked Column", length(vns))

      combo_chart_types_THIS[which(vns==hsplit$indicator_name)] <- "Line"

    } else {
      # Treat 1st variable as head in case no split auto detected

      combo_chart_types_THIS <- c("Line", rep("Stacked Column", length(vns)-1))
    }

  }


  if(type == "excel" && missing(xl_file)){
    stop(
      "'xl_file' must be supplied when 'type = \"excel\"'.",
      call. = FALSE
    )
  }

  if(!is_tdf(td)){
    stop("TDF-expected!", call. = FALSE)
  }

  # Simplify TDF
  pd <- sort(td)
  pd <- dplyr::as_tibble(pd)

  if(na_omit){
    pd <- stats::na.omit(pd)
  }

  if(NROW(pd)==0){
    stop("No complete observation!", call. = FALSE)
  }

  fq <- frequency.tdf(pd)

  supported_freqs <- c("month","quarter","halfyear","year")

  if (!(fq %in% supported_freqs)) {
    stop(
      sprintf(
        "Unsupported frequency '%s'. Supported frequencies are: %s.",
        fq,
        paste(supported_freqs, collapse = ", ")
      ),
      call. = FALSE
    )
  }

  # Asterisk data (like incomplete, special case etc. Only one such case is handled here.)

  pd$.is_asterisk <- FALSE

  asterisk_data_till <- as.integer(asterisk_data_till)
  if(asterisk_data_till>0 && length(asterisk_data_time_points)==0){
    asterisk_data_time_points <- sort(pd$time, decreasing = TRUE)[1:asterisk_data_till]
  }

  if(length(asterisk_data_time_points)>0){
    pd$.is_asterisk[pd$time %in% asterisk_data_time_points] <- TRUE
  }

  # Note: single layer for month and year and double layer for quarter and half year
  # with monthly can be made double layer if chosen

  # Double Layer charts
  if((fq %in% c("quarter", "halfyear")) || (!single_layer_monthly && fq == "month")) {

    period_func <- switch(
      fq,
      "quarter"  = fiscal_quarter,
      "halfyear" = fiscal_halfyear,
      "month"    = fiscal_month
    )

    yr_fun <- fiscal_year

    if(fq == "month" && second_layer_monthly == "calender") {
      yr_fun <- function(x){
        as.Date(x) |> lubridate::year()
      }
    }

    pd1 <- pd |>
      dplyr::mutate(
        year = yr_fun(.data$time) |> as.character(),
        prd = period_func(.data$time, with_year = FALSE) |> as.character()
      ) |>
      dplyr::select(-"time") |>
      dplyr::arrange(.data$year, .data$prd) |>
      dplyr::mutate(
        dplyr::across(
          tidyselect::where(is.numeric),
          ~ base::round(.x, num_digits_for_round)
        )
      )

    # asterisk data type handling
    if(type == "excel"){
      pd1$prd[pd1$.is_asterisk] <- paste0("*", pd1$prd[pd1$.is_asterisk])
    }
    pd1$.is_asterisk <- NULL

    if(type == "echarts"){
      return(
        viz_echarts_time_series(
          pd1,
          single_layered = FALSE,
          year_col = "year", period_col = "prd",
          title_text = title, subtitle_text = subtitle,
          # stylised_chart
          is_combo_chart = is_combo_chart_THIS,
          combo_chart_types = combo_chart_types_THIS,
          ...)
      )
    }

    if(type == "excel"){
      return(
        viz_excel_chart_layered_axis(
          pd1, file = xl_file,
          single_layered = FALSE,
          year_col = "year", period_col = "prd",
          title = title, subtitle = subtitle,
          # stylised_chart
          is_combo_chart = is_combo_chart_THIS,
          combo_chart_types = combo_chart_types_THIS,
          ...)
      )
    }
  }

  if((fq %in% c("year")) || (single_layer_monthly && fq == "month")) {

    pd1 <- pd |>
      dplyr::arrange(as.Date(.data$time)) |>
      dplyr::mutate(
        time = as.character(.data$time)
      ) |>
      dplyr::mutate(
        dplyr::across(
          tidyselect::where(is.numeric),
          ~ base::round(.x, num_digits_for_round)
        )
      )

    # asterisk data type handling
    if(type == "excel"){
      pd1$time[pd1$.is_asterisk] <- paste0("*", pd1$time[pd1$.is_asterisk])
    }
    pd1$.is_asterisk <- NULL

    if(type == "echarts"){
      return(
        viz_echarts_time_series(
          pd1,
          single_layered = TRUE,
          single_layer_col = "time",
          title_text = title, subtitle_text = subtitle,
          # stylised_chart
          is_combo_chart = is_combo_chart_THIS,
          combo_chart_types = combo_chart_types_THIS,
          ...)
      )
    }

    if(type == "excel"){
      return(
        viz_excel_chart_layered_axis(
          pd1, file = xl_file,
          single_layered = TRUE,
          single_layer_col = "time",
          title = title, subtitle = subtitle,
          # stylised_chart
          is_combo_chart = is_combo_chart_THIS,
          combo_chart_types = combo_chart_types_THIS,
          ...)
      )
    }
  }

}




viz_resolve_colors <- function(
    n,
    colors = NULL,
    auto_scale_up = TRUE,
    with_hash = TRUE,
    default_palette_option = 1L
) {
  if (!default_palette_option %in% c(1L, 2L)) {
    stop("`default_palette_option` must be 1 or 2.", call. = FALSE)
  }

  default_palette <- if (default_palette_option == 1L) {
    c(
      "#4472C4", "#C00000", "#ED7D31", "#70AD47", "#7030A0",
      "#FFC000", "#255E91", "#9E480E", "#636363", "#997300"
    )
  } else {
    c("#4472C4", "#00B050", "red", "#E69F00", "#56B4E9")
  }

  base_cols <- if (is.null(colors) || length(colors) == 0L) default_palette else colors

  # Normalize bare 6-digit hex and R named colors (e.g. "red") to #RRGGBB
  base_cols <- ifelse(grepl("^[0-9A-Fa-f]{6}$", base_cols), paste0("#", base_cols), base_cols)
  rgb_mat <- grDevices::col2rgb(base_cols)
  hex_cols <- grDevices::rgb(rgb_mat[1, ], rgb_mat[2, ], rgb_mat[3, ], maxColorValue = 255)

  out <- if (isTRUE(auto_scale_up) && n > length(hex_cols)) {
    grDevices::colorRampPalette(hex_cols)(n)
  } else {
    hex_cols[((seq_len(n) - 1L) %% length(hex_cols)) + 1L]
  }

  if (with_hash) toupper(out) else toupper(sub("^#", "", out))
}
