
#' Extract Indian fiscal Month
#'
#' Determines the Indian fiscal month corresponding to a date or a
#' textual representation of a fiscal reporting period. The function
#' supports both date-like inputs and character strings commonly encountered
#' in economic data, corporate disclosures, and administrative records.
#'
#' The Indian fiscal year follows the April–March convention. fiscal
#' months are interpreted relative to this fiscal calendar; however, when
#' year information is included in the output, it reflects the **calendar
#' year associated with the month**, not the fiscal year label.
#'
#' For character inputs, the function recognises month names and month-based
#' expressions embedded in free-form text. When possible, the corresponding
#' calendar year is also extracted and included in the output.
#'
#' Invalid or unrelated text results in \code{NA}.
#'
#' @param x A vector representing time. Can be a date-like object
#'   (\code{Date}, \code{POSIXct}) or a character vector describing a month or
#'   reporting period.
#'
#' @param with_year Logical. If \code{TRUE} (default), the **calendar year**
#'   associated with the month is included in the output when available.
#'   If \code{FALSE}, only the month identifier is returned.
#'
#' @return A character vector representing the fiscal month. Depending on
#'   the input and \code{with_year}, values may include a month label with
#'   calendar year information or only the month component. Elements that
#'   cannot be parsed return \code{NA}.
#'
#' @examples
#' ## Date inputs
#' fiscal_month(as.Date("2024-04-15"))
#' fiscal_month(as.Date("2025-01-10"), with_year = FALSE)
#'
#' ## Character inputs with month information
#' fiscal_month("April 2024")
#' fiscal_month("Jan 2023")
#'
#' ## Mixed real-world inputs
#' x <- c(
#'   "April 2024",
#'   "Dec 2022",
#'   "Results for July 2023",
#'   "random note"
#' )
#' fiscal_month(x)
#'
#' ## Vectorised usage
#' dates <- seq(as.Date("2024-04-01"), by = "month", length.out = 6)
#' fiscal_month(dates)
#'
#' @seealso
#' \code{\link{fiscal_year}},
#' \code{\link{fiscal_quarter}}
#'
#' @export
fiscal_month <- function(x, with_year = TRUE){
  if(is_date_type(x)){
    res <- fiscal_month_for_date(as.Date(x), with_year = with_year)
  } else {
    if(is.character(x)){
      res <- fiscal_month_for_txt(x, with_year = with_year)
    } else {
      stop("Input must be either a date or character vector.", call. = FALSE)
    }
  }
  if(with_year) {
    class(res) <- fiscal_period_class
  } else {
    res <- as.character(res)
  }
  res
}




#' Extract Indian fiscal Quarter
#'
#' Determines the Indian fiscal quarter corresponding to a date or a
#' textual representation of a fiscal reporting period. The function
#' supports both date-like inputs and free-form character strings commonly
#' found in economic, corporate, and administrative datasets.
#'
#' The fiscal year follows the April–March convention:
#' \itemize{
#'   \item Q1: April–June
#'   \item Q2: July–September
#'   \item Q3: October–December
#'   \item Q4: January–March
#' }
#'
#' For character inputs, the function recognises quarter labels (e.g. \code{Q1}),
#' month ranges (e.g. \code{Apr-Jun}, \code{October to December}), and fiscal
#' year formats such as \code{FY24}, \code{FY2024}, or \code{2023-24}.
#'
#' A full quarter–fiscal-year label is returned only when both components
#' can be identified. Invalid or unrelated text results in \code{NA}.
#'
#' @param x A vector representing time. Can be a date-like object
#'   (\code{Date}, \code{POSIXct}) or a character vector describing a fiscal
#'   quarter, month range, or fiscal year.
#'
#' @param with_year Logical. If \code{TRUE} (default), the fiscal year is
#'   included in the output when available. If \code{FALSE}, only the quarter
#'   identifier is returned.
#'
#' @return A character vector of fiscal quarter labels.
#'   Possible values include \code{"Q1:2024-25"}, \code{"Q3"}, or \code{NA}.
#'
#' @examples
#' ## Date inputs
#' fiscal_quarter(as.Date("2024-06-30"))
#' fiscal_quarter(as.Date("2025-02-10"), with_year = FALSE)
#'
#' ## Character inputs with quarter labels
#' fiscal_quarter("Q1 FY2024")
#' fiscal_quarter("q4 2022-23")
#'
#' ## Month-range based inputs
#' fiscal_quarter("Apr-Jun FY24")
#' fiscal_quarter("October to December 2023-24")
#'
#' ## Mixed and messy real-world inputs
#' x <- c(
#'   "Q1 FY2024",
#'   "Jul-Sep 2023-24",
#'   "January to March FY2022",
#'   "random note"
#' )
#' fiscal_quarter(x)
#'
#' ## Vectorised usage in data workflows
#' dates <- seq(as.Date("2024-04-01"), by = "month", length.out = 6)
#' fiscal_quarter(dates)
#'
#' @seealso
#' \code{\link{fiscal_year}}
#'
#' @export
fiscal_quarter <- function(x, with_year = TRUE, auto_convert_calendar_quarter = TRUE){
  if(is_date_type(x) || inherits(x,"fiscal_period")){
    res <- fiscal_quarter_for_date(as.Date(x), with_year = with_year)
  } else {
    if (inherits(x , calendar_period_class[1])) {
      res <- fiscal_quarter_for_date(calendar_quarter_to_date(x, anchor = "mid"))
    } else {
      if(is.character(x)){
        res <- fiscal_quarter_for_txt(x, with_year = with_year)
        if(auto_convert_calendar_quarter) {
          res_alt <- calendar_quarter_for_txt(x, with_year = with_year)
          res_alt <- fiscal_quarter_for_date(calendar_quarter_to_date(res_alt, anchor = "mid"))
          res <- ifelse(is.na(res), res_alt, res)
        }
      } else {
        stop("Input must be either a date, character or calendar_period vector.", call. = FALSE)
      }
    }
  }
  if(with_year) {
    class(res) <- fiscal_period_class
  } else {
    res <- as.character(res)
  }
  res
}


#' Calendar quarter extractor
#'
#' Extract calendar quarter labels from text or Date inputs.
#'
#' @param x A character vector or Date vector
#' @param with_year Logical; whether to include year (Qx:YYYY) or only Qx
#'
#' @return A character vector of calendar quarters
#'
#' @examples
#' calendar_quarter("GDP grew in Q2:2025")
#' calendar_quarter(as.Date("2025-08-15"))
#' calendar_quarter(as.Date("2025-08-15"), with_year = FALSE)
#'
#' @export
calendar_quarter <- function(x, with_year = TRUE, auto_convert_fiscal_quarter = TRUE) {

  if (is_date_type(x)) {

    res <- calendar_quarter_for_date(
      as.Date(x),
      with_year = with_year
    )

  } else {

    if (inherits(x, fiscal_period_class[1])) {

      res <- calendar_quarter_for_date(
        fiscal_quarter_to_date(x, anchor = "mid"),
        with_year = with_year
      )

    } else {

      if (is.character(x)) {

        res <- calendar_quarter_for_txt(
          x,
          with_year = with_year
        )

        # similar to above add auto conversion from fiscal calender
        if(auto_convert_fiscal_quarter) {
          res_alt <- fiscal_quarter_for_txt(x, with_year = with_year)
          res_alt <- calendar_quarter_for_date(fiscal_quarter_to_date(res_alt, anchor = "mid"))
          res <- ifelse(is.na(res), res_alt, res)
        }

      } else {

        stop(
          "Input must be either a date, character or fiscal_period vector.",
          call. = FALSE
        )
      }
    }
  }

  if(with_year){
    class(res) <- calendar_period_class
  } else {
    res <- as.character(res)
  }
  res
}



#' Extract Indian fiscal Half-Year
#'
#' Determines the Indian fiscal half-year corresponding to a date or a
#' textual representation of a fiscal reporting period.
#'
#' The Indian fiscal year follows the April–March convention:
#' \itemize{
#'   \item H1: April–September
#'   \item H2: October–March
#' }
#'
#' For character inputs, the function recognises half-year labels
#' (e.g. \code{H1}, \code{H2}), month ranges (e.g. \code{Apr-Sep},
#' \code{October to March}), and fiscal year formats such as
#' \code{FY24}, \code{FY2024}, or \code{2023-24}.
#'
#' A full half-year–fiscal-year label is returned only when both components
#' can be identified. Invalid or unrelated text results in \code{NA}.
#'
#' @param x A vector representing time. Can be a date-like object
#'   (\code{Date}, \code{POSIXct}) or a character vector describing a
#'   fiscal half-year, month range, or fiscal year.
#'
#' @param with_year Logical. If \code{TRUE} (default), the fiscal year
#'   is included in the output when available. If \code{FALSE}, only
#'   the half-year identifier is returned.
#'
#' @return A character vector of fiscal half-year labels.
#'   Possible values include \code{"H1:2024-25"}, \code{"H2"}, or \code{NA}.
#'
#' @examples
#' ## Date inputs
#' fiscal_halfyear(as.Date("2024-06-30"))
#' fiscal_halfyear(as.Date("2025-02-10"), with_year = FALSE)
#'
#' ## Character inputs with half-year labels
#' fiscal_halfyear("H1 FY2024")
#' fiscal_halfyear("h2 2022-23")
#'
#' ## Month-range based inputs
#' fiscal_halfyear("Apr-Sep FY24")
#' fiscal_halfyear("October to March 2023-24")
#'
#' ## Mixed real-world inputs
#' x <- c(
#'   "H1 FY2024",
#'   "Apr-Sep 2023-24",
#'   "October to March FY2022",
#'   "random note"
#' )
#' fiscal_halfyear(x)
#'
#' @seealso
#' \code{\link{fiscal_quarter}},
#' \code{\link{fiscal_year}}
#'
#' @export
fiscal_halfyear <- function(x, with_year = TRUE){
  if(is_date_type(x) || inherits(x,"fiscal_period")){
    res <- fiscal_halfyear_for_date(as.Date(x), with_year = with_year)
  } else {
    if(is.character(x)){
      res <- fiscal_halfyear_for_txt(x, with_year = with_year)
    } else {
      stop("Input must be either a date or character vector.", call. = FALSE)
    }
  }
  if(with_year){
    class(res) <- fiscal_period_class
  } else {
    res <- as.character(res)
  }
  res
}




#' Extract Indian fiscal Year
#'
#' Determines the Indian fiscal year corresponding to a date or a
#' textual representation of a fiscal reporting period. The function
#' supports both date-like inputs and character strings commonly found in
#' macroeconomic data, corporate disclosures, and administrative records.
#'
#' The Indian fiscal year follows the April–March convention and is
#' returned in the standard \code{"YYYY-YY"} format (e.g. \code{"2023-24"}).
#'
#' For character inputs, the function recognises explicit fiscal year
#' ranges (e.g. \code{"2023-24"}) as well as shorthand notations such as
#' \code{"FY24"} or \code{"FY2024"}. Two-digit fiscal years are interpreted
#' relative to the current century using conservative disambiguation rules.
#'
#' Invalid or unrelated text results in \code{NA}.
#'
#' @param x A vector representing time. Can be a date-like object
#'   (\code{Date}, \code{POSIXct}) or a character vector describing a
#'   fiscal year.
#'
#' @return A character vector of fiscal years in \code{"YYYY-YY"} format,
#'   or \code{NA} when the fiscal year cannot be determined.
#'
#' @examples
#' ## Date inputs
#' fiscal_year(as.Date("2024-06-30"))
#' fiscal_year(as.Date("2025-01-15"))
#'
#' ## Character inputs: explicit ranges
#' fiscal_year("2023-24")
#' fiscal_year("fiscal Year 2022–23")
#'
#' ## Character inputs: FY notation
#' fiscal_year("FY2024")
#' fiscal_year("FY24")
#'
#' ## Mixed real-world inputs
#' x <- c(
#'   "FY2023",
#'   "2021-22",
#'   "Results for FY24",
#'   "random text"
#' )
#' fiscal_year(x)
#'
#' ## Vectorised usage
#' dates <- seq(as.Date("2023-01-01"), by = "quarter", length.out = 6)
#' fiscal_year(dates)
#'
#' @seealso
#' \code{\link{fiscal_quarter}}
#'
#' @export
fiscal_year <- function(x){
  if(is_date_type(x) || inherits(x,"fiscal_period")){
    res <- fiscal_year_for_date(as.Date(x))
  } else {
    if(is.character(x)){
      res <- extract_fy(x)
    } else {
      stop("Input must be either a date or character vector.", call. = FALSE)
    }
  }
  class(res) <- fiscal_period_class
  res
}




#' Parse character input as fiscal periods
#'
#' Coerces a character vector representing fiscal time periods into a
#' standardized fiscal period format.
#'
#' Parsing is attempted in order of decreasing temporal granularity:
#' \itemize{
#'   \item fiscal month (finest resolution)
#'   \item fiscal quarter
#'   \item fiscal year (coarsest resolution, optional)
#' }
#'
#' For each element, the first successful match is retained. Elements that
#' cannot be parsed at any supported resolution are returned as \code{NA}.
#'
#' @param x A character vector representing fiscal periods.
#' @param with_year Logical. If \code{TRUE}, fiscal year detection is used
#'   as a fallback when month and quarter detection fail.
#' @param homogeneous_frequency Logical. If \code{TRUE} (default), prioritizes a
#'   single consistent frequency across all parsed elements, disabling sequential
#'   detection for text inputs.
#' @param frequency Character. The desired target frequency for the conversion.
#'   Must be one of \code{"month"}, \code{"quarter"}, \code{"halfyear"}, or
#'   \code{"year"}. If \code{NULL} (default), the frequency is inferred
#'   automatically based on the input data and detection rules.
#' @param omni_channel_conversion Logical. If \code{TRUE} (default), enables
#'   robust auto-conversion across mixed data types. This automatically coerces
#'   calendar quarters to fiscal periods, handles mixed character date formats,
#'   and resolves Excel's numeric date serialization issues (e.g., parsing
#'   "45017" back to a valid date).
#'
#' @return
#' A character vector of the same length as \code{x}, containing standardized
#' fiscal period labels. The result is assigned class
#' \code{fiscal_period_class}.
#'
#' @details
#' Detection follows a greedy strategy, always preferring the finest
#' available temporal resolution:
#' \enumerate{
#'   \item Month detection is applied to all elements.
#'   \item Quarter detection is applied only to unresolved elements.
#'   \item fiscal year detection is applied last (if enabled).
#' }
#'
#' This ensures consistent frequency preference across mixed inputs.
#'
#' @examples
#' x <- c(
#'   "Jan:2026",
#'   "Q2:2024-25",
#'   "2018-19",
#'   "invalid"
#' )
#'
#' as_fiscal_period(x)
#'
#' @export
as_fiscal_period <- function(
    x,
    with_year = TRUE, homogeneous_frequency = TRUE,
    frequency = NULL,
    omni_channel_conversion = TRUE) {

  all_numeric_chars <- FALSE

  if(is.numeric(x)){
    x <- as.character(x)
    all_numeric_chars <- TRUE
  }

  if(is.character(x) && any(!is.na(x)) && is_all_digits_or_na(x)){
    all_numeric_chars <- TRUE
  }

  # Only clean text: str_squish() would turn Date / calendar_period into character
  if(is.character(x) && !inherits(x, calendar_period_class[1])){
    x <- stringr::str_squish(x)
    x <- add_num_alpha_space(x)
  }

  if(all_numeric_chars){
    # # Not required
    # message(
    #   "Input is numeric (or numeric-only character) and will be parsed in priority order: ",
    #   "YYYYMM, MMYYYY, or Excel serial date numbers. ",
    #   "If this is not expected, please verify your input."
    # )

    # Seq : 202503 YYYYMM types where year is at least 1800 or higher
    # or MMYYYY format
    # add excel type also

    x1 <- format_YYYYMM_date(x)

    # YYYYMM / MMYYYY values carry month-level detail. If every non-NA input
    # matched and no frequency was requested, let the dates decide; fall back
    # to month only when that is not possible (a single date such as
    # "202202", or irregular / mixed gaps).
    if(is.null(frequency) && any(!is.na(x1)) && all(!is.na(x1) | is.na(x))){
      fq_x1 <- frequency.Date(as.Date(x1))
      if(is.na(fq_x1) || fq_x1 == "mixed"){
        frequency <- "month"
      }
    }

    if(mean(!is.na(x1))<0.5){
      x2 <- as_fiscal_period_for_txt_via_date_chars(x, enable_xl_date = TRUE)
    } else{
      # In this case majority is already in YYYYMM or MMYYYY format so no further verification is required.
      x2 <- rep(NA, times = length(x1))
    }

    x1[is.na(x1)]<- x2[is.na(x1)]

    frac_before <- mean(!is.na(x))
    frac_after <- mean(!is.na(x1))

    if (frac_before > 0 && frac_after < frac_before * (2 / 3)) {
      if (frac_after == 0) {
        message("All non-NA values became NA during format pattern casting.")
      } else {
        loss_pct <- round((1 - frac_after / frac_before) * 100, 1)
        message(
          stringr::str_c(
            "More than one-third of non-NA values (", loss_pct,
            "%) were lost during format pattern casting."
          )
        )
      }
    }

    x<- x1
  }

  if(!is.null(frequency)){
    # Use target frequency (to be used mainly for as_fiscal_period_for_date case directly or via as_fiscal_period_for_txt)
    frequency <- match.arg(frequency, c("month","quarter","halfyear","year"))
  }

  if(is_date_type(x)){
    res <- as_fiscal_period_for_date(as.Date(x), with_year = with_year, to_frequency = frequency)
  } else {
    if(inherits(x, calendar_period_class[1])){
      res <- as_fiscal_period_for_calendar_period(x, with_year = with_year)
    } else {
      if(is.character(x)){
        res <- as_fiscal_period_for_txt(
          x, with_year = with_year,
          homogeneous_frequency_priority = homogeneous_frequency,
          disable_sequential_detection = homogeneous_frequency,
          to_frequency = frequency,
          omni_channel_conversion = omni_channel_conversion)
      } else {
        stop("Input must be a date, calendar_period, or character (or coercible to character) vector.", call. = FALSE)
      }
    }
  }
  if(with_year){
    class(res) <- fiscal_period_class
  } else {
    res <- as.character(res)
  }

  res
}


#' Coerce input to a calendar period
#'
#' Converts dates, fiscal periods, or character representations into a
#' standardized calendar period object. The function resolves the finest
#' possible calendar granularity supported by the input, subject to the
#' \code{with_year} flag.
#'
#' Dispatch is performed in the following order:
#' \enumerate{
#'   \item Date-like inputs are interpreted using calendar date rules
#'   \item Objects inheriting from \code{fiscal_period_class} are converted
#'         using fiscal-to-calendar mappings
#'   \item Character inputs are parsed heuristically for calendar periods
#' }
#'
#' @param x A vector of dates, character strings, or objects inheriting from
#'   \code{fiscal_period_class}.
#' @param with_year Logical. If \code{TRUE}, year information is included in the
#'   resulting calendar period where applicable. If \code{FALSE}, only
#'   sub-annual periods (such as months or quarters) are returned.
#'
#' @return A character vector of class \code{calendar_period_class}, with one
#'   element per input. Unparseable inputs return \code{NA}.
#'
#' @details
#' This function is a high-level coercion wrapper. It delegates parsing and
#' conversion to the following internal helpers depending on input type:
#' \itemize{
#'   \item \code{as_calendar_period_for_date()}
#'   \item \code{as_calendar_period_for_fiscal_period()}
#'   \item \code{as_calendar_period_for_txt()}
#' }
#'
#' Character inputs may represent months, quarters, or years using common
#' calendar conventions. When multiple interpretations are possible, the
#' finest granularity is preferred.
#'
#' @examples
#'
#' as_calendar_period("Q2 2023")
#'
#' as_calendar_period("2021")
#'
#' fp <- as_fiscal_period("Q4 2022-23")
#' as_calendar_period(fp)
#'
#' @seealso
#' \code{\link{as_fiscal_period}},
#' \code{\link{as_calendar_period_for_txt}}
#'
#' @export
as_calendar_period <- function(x, with_year = TRUE) {

  if(is_date_type(x)){
    res <- as_calendar_period_for_date(as.Date(x), with_year = with_year)
  } else {
    if(inherits(x, fiscal_period_class[1])){
      res <- as_calendar_period_for_fiscal_period(x, with_year = with_year)
    } else {
      if(is.character(x)){
        res <- as_calendar_period_for_txt(x, with_year = with_year)
      } else {
        stop("Input must be a date, fiscal_period, or character vector.", call. = FALSE)
      }
    }
  }
  if(with_year){
    class(res) <- calendar_period_class
  } else {
    res <- as.character(res)
  }
  res
}


#' Extract frequency from fiscal periods
#'
#' Determines the temporal frequency of each element in a
#' \code{fiscal_period} object based on its textual format.
#'
#' @param x A character vector of class \code{fiscal_period}.
#' @param singular Logical. If \code{TRUE}, returns a single frequency label if
#'  all elements share the same frequency, or "mixed" if they differ. Default
#'  is \code{FALSE} to return individual frequencies.
#'
#' @return
#' A character vector of the same length as \code{x}, with values
#' \code{"month"}, \code{"quarter"}, \code{"year"}, or \code{NA}.
#'
#' @export
frequency.fiscal_period <- function(x, singular = FALSE) {

  n <- length(x)
  out <- rep(NA_character_, n)

  # Month: Jan:YYYY
  is_month <- grepl("^[A-Za-z]{3}:\\d{4}$", x)
  out[is_month] <- "month"

  # Quarter: Q1:YYYY-YY
  is_quarter <- grepl("^Q[1-4]:\\d{4}-\\d{2}$", x)
  out[is_quarter] <- "quarter"

  # Half-year: H1:YYYY-YY or H2:YYYY-YY
  is_halfyear <- grepl("^H[12]:\\d{4}-\\d{2}$", x)
  out[is_halfyear] <- "halfyear"

  # Year: YYYY-YY
  is_year <- grepl("^\\d{4}-\\d{2}$", x)
  out[is_year] <- "year"

  if (singular) {
    unique_freq <- unique(na.omit(out))
    if (length(unique_freq) == 1) {
      return(unique_freq)
    } else {
      return("mixed")
    }
  }

  out
}


#' Extract frequency from calendar periods
#'
#' Determines the temporal frequency of each element in a \code{calendar_period}
#' object based on its textual format.
#'
#' @param x A character vector of class \code{calendar_period}.
#' @param singular Logical. If \code{TRUE}, returns a single frequency label if
#'   all elements share the same frequency, or "mixed" if they differ. Default
#'   is \code{FALSE} to return individual frequencies.
#'
#' @return A character vector of the same length as \code{x}, with values
#' \code{"month"}, \code{"quarter"}, \code{"year"}, or \code{NA}.
#'
#' @export
frequency.calendar_period <- function(x, singular = FALSE) {

  n <- length(x)
  out <- rep(NA_character_, n)

  # Month: Jan:YYYY
  is_month <- grepl("^[A-Za-z]{3}:\\d{4}$", x)
  out[is_month] <- "month"

  # Quarter: Q1:YYYY
  is_quarter <- grepl("^Q[1-4]:\\d{4}$", x)
  out[is_quarter] <- "quarter"

  # Year: YYYY
  is_year <- grepl("^\\d{4}$", x)
  out[is_year] <- "year"

  if(singular){
    # If singular is TRUE, convert to singular form (month -> month, quarter -> quarter, year -> year) (if all are same) otherwise "mixed"
    unique_freq <- unique(na.omit(out))
    if(length(unique_freq) == 1){
      return(unique_freq)
    } else {
      return("mixed")
    }
  }

  out
}


#' Detect Frequency Pattern in Date Vectors
#'
#' Automatically detects the temporal frequency of a Date vector by analyzing
#' the intervals between consecutive dates. Uses the median interval and
#' coefficient of variation to classify the frequency pattern.
#'
#' @param x A vector of Date objects to analyze
#' @param ... Additional arguments (currently unused, for S3 method compatibility)
#'
#' @return A character string indicating the detected frequency:
#' \describe{
#'   \item{\code{"day"}}{Daily data (1-2 day intervals)}
#'   \item{\code{"week"}}{Weekly data (6-8 day intervals)}
#'   \item{\code{"biweek"}}{Bi-weekly data (13-16 day intervals)}
#'   \item{\code{"month"}}{Monthly data (25-35 day intervals)}
#'   \item{\code{"bimonth"}}{Bi-monthly data (60-67 day intervals)}
#'   \item{\code{"quarter"}}{Quarterly data (85-95 day intervals)}
#'   \item{\code{"halfyear"}}{Half-yearly data (175-190 day intervals)}
#'   \item{\code{"year"}}{Annual data (350-380 day intervals)}
#'   \item{\code{"mixed"}}{Irregular or mixed frequency (CV > 0.3)}
#'   \item{\code{NA_character_}}{Unable to determine (insufficient data or no clear pattern)}
#' }
#'
#' @details
#' The function works by:
#' \enumerate{
#'   \item Removing NA values and sorting dates
#'   \item Calculating differences between consecutive dates
#'   \item Computing the median interval (robust to outliers)
#'   \item Checking coefficient of variation (CV = SD/mean) to detect irregular patterns
#'   \item Classifying into standard frequency categories
#' }
#'
#' A CV threshold of 0.3 (30\%) is used to identify mixed/irregular frequencies.
#' The classification ranges are intentionally wide to accommodate real-world
#' variations such as weekends, holidays, month-end adjustments, and leap years.
#'
#' @section Edge Cases:
#' \itemize{
#'   \item Empty vectors or vectors with only NA values return \code{NA_character_}
#'   \item Single date observations return \code{NA_character_} (frequency cannot be determined)
#'   \item All identical dates return \code{NA_character_}
#'   \item Highly variable intervals (CV > 0.3) return \code{"mixed"}
#' }
#'
#' @examples
#' # Monthly data
#' monthly_dates <- seq.Date(as.Date("2020-01-01"), by = "month", length.out = 12)
#' frequency.Date(monthly_dates)
#' # Returns: "month"
#'
#' # Quarterly data
#' quarterly_dates <- seq.Date(as.Date("2020-01-01"), by = "quarter", length.out = 8)
#' frequency.Date(quarterly_dates)
#' # Returns: "quarter"
#'
#' # Annual data
#' yearly_dates <- seq.Date(as.Date("2015-01-01"), by = "year", length.out = 10)
#' frequency.Date(yearly_dates)
#' # Returns: "year"
#'
#' # Mixed/irregular frequency
#' mixed_dates <- c(
#'   as.Date("2020-01-01"),
#'   as.Date("2020-02-01"),
#'   as.Date("2020-05-01"),
#'   as.Date("2021-01-01")
#' )
#' frequency.Date(mixed_dates)
#' # Returns: "mixed"
#'
#' # Edge case: single observation
#' frequency.Date(as.Date("2020-01-01"))
#' # Returns: NA_character_
#'
#' # Edge case: with NA values (automatically removed)
#' dates_with_na <- c(as.Date("2020-01-01"), NA, as.Date("2020-02-01"),
#'                    as.Date("2020-03-01"), NA)
#' frequency.Date(dates_with_na)
#' # Returns: "month"
#'
#' @seealso \code{\link{diff}}, \code{\link{seq.Date}}
#'
#' @export
frequency.Date <- function(x, ...) {
  # Remove NA values
  x_cl <- x[!is.na(x)]

  # Handle edge cases
  if (length(x_cl) == 0) {
    return(NA_character_)
  }

  if (length(x_cl) == 1) {
    return(NA_character_)  # Can't determine frequency with single observation
  }

  # Sort and calculate differences
  freq_chk <- x_cl %>% sort() %>% diff() %>% as.numeric()

  # Handle case where all dates are identical
  if (all(freq_chk == 0)) {
    return(NA_character_)
  }

  # Check for mixed frequency (only if we have 3+ observations)
  # With only 2 observations (1 difference), we can't assess variability
  if (length(freq_chk) > 1) {
    sd_chk <- sd(freq_chk)
    mean_chk <- mean(freq_chk)
    cv <- sd_chk / mean_chk

    if (cv > 0.3) {  # 30% coefficient of variation threshold
      return("mixed")
    }
  }

  # Use median for classification (more robust to outliers)
  primary_metric <- median(freq_chk)

  # Classify frequency based on median interval
  # Using wider ranges to account for real-world variations
  # (weekends, holidays, month-end variations, leap years)
  if (primary_metric >= 1 && primary_metric <= 2) {
    return("day")
  } else if (primary_metric >= 6 && primary_metric <= 8) {
    return("week")
  } else if (primary_metric >= 13 && primary_metric <= 16) {
    return("biweek")
  } else if (primary_metric >= 25 && primary_metric <= 35) {
    return("month")
  } else if (primary_metric >= 60 && primary_metric <= 67) {
    return("bimonth")
  } else if (primary_metric >= 85 && primary_metric <= 95) {
    return("quarter")
  } else if (primary_metric >= 175 && primary_metric <= 190) {
    return("halfyear")
  } else if (primary_metric >= 350 && primary_metric <= 380) {
    return("year")
  } else {
    return(NA_character_)
  }
}

#' Coerce fiscal_period to Date
#'
#' Converts a \code{fiscal_period} object to a Date using
#' the specified anchor.
#'
#' @param x A character vector of class \code{fiscal_period}.
#' @param anchor One of "first", "mid", or "last".
#' @param ... Unused.
#'
#' @return A Date vector of the same length as \code{x}.
#'
#' @export
as.Date.fiscal_period <- function(
    x,
    anchor = c("last", "first", "mid"),
    ...) {

  anchor <- match.arg(anchor)

  fq <- frequency.fiscal_period(x)

  out <- rep(as.Date(NA), length(x))

  # month
  is_month <- fq == "month"
  if (any(is_month)) {
    out[is_month] <- fiscal_month_to_date(
      x[is_month],
      anchor = anchor
    )
  }

  # quarter
  is_quarter <- fq == "quarter"
  if (any(is_quarter)) {
    out[is_quarter] <- fiscal_quarter_to_date(
      x[is_quarter],
      anchor = anchor
    )
  }

  # half-year
  is_halfyear <- fq == "halfyear"
  if (any(is_halfyear)) {
    out[is_halfyear] <- fiscal_halfyear_to_date(
      x[is_halfyear],
      anchor = anchor
    )
  }

  # year
  is_year <- fq == "year"
  if (any(is_year)) {
    out[is_year] <- fiscal_year_to_date(
      x[is_year],
      anchor = anchor
    )
  }

  out
}



#' Coerce calendar_period to Date
#'
#' Converts a \code{calendar_period} object to a Date using
#' the specified anchor.
#'
#' @param x A character vector of class \code{calendar_period}.
#' @param anchor One of "first", "mid", or "last".
#' @param ... Unused.
#'
#' @return A Date vector of the same length as \code{x}.
#'
#' @export
as.Date.calendar_period <- function(
    x,
    anchor = c("last", "first", "mid"),
    ...
) {

  anchor <- match.arg(anchor)

  fq <- frequency.calendar_period(x)

  out <- rep(as.Date(NA), length(x))

  ## month: reuse fiscal_month_to_date (grammar identical)
  is_month <- fq == "month"
  if (any(is_month)) {
    out[is_month] <- fiscal_month_to_date(
      x[is_month],
      anchor = anchor
    )
  }

  ## quarter
  is_quarter <- fq == "quarter"
  if (any(is_quarter)) {
    out[is_quarter] <- calendar_quarter_to_date(
      x[is_quarter],
      anchor = anchor
    )
  }

  ## year: YYYY (inline, no helper)
  is_year <- fq == "year"
  if (any(is_year)) {

    year <- as.integer(x[is_year])

    start_date <- as.Date(sprintf("%04d-01-01", year))
    end_date   <- as.Date(sprintf("%04d-12-31", year))

    out[is_year] <- switch(
      anchor,
      first = start_date,
      last  = end_date,
      mid   = start_date + as.integer((end_date - start_date) / 2)
    )
  }

  out
}

#' Previous period conversion
#'
#' Returns the immediately preceding period of the same frequency for each
#' element of a fiscal or calendar period vector.
#'
#' For example:
#' \itemize{
#'   \item The previous period of \code{"Q2:2024-25"} is \code{"Q1:2024-25"}
#'   \item The previous period of \code{"Q1:2024-25"} is \code{"Q4:2023-24"}
#'   \item The previous period of \code{"Jan:2014"} is \code{"Dec:2013"}
#' }
#'
#' The function is an S3-style dispatcher and selects the appropriate internal
#' method based on the class of \code{x}. Supported classes are
#' \code{fiscal_period} and \code{calendar_period}. Supplying any other
#' input will result in an error.
#'
#' @param x A character vector of class \code{fiscal_period} or
#'   \code{calendar_period}.
#'
#' @return
#' A character vector of the same length and class as \code{x}, containing the
#' immediately preceding periods.
#'
#' @examples
#' # Monthly fiscal periods
#' x <- as_fiscal_period(c("Jan:2014", "Feb:2014", "Mar:2014"))
#' previous_period(x)
#'
#' # Quarterly fiscal periods
#' q <- as_fiscal_period(c("Q1:2024-25", "Q2:2024-25"))
#' previous_period(q)
#'
#' # Calendar periods
#' y <- as_calendar_period(c("2022", "2023"))
#' previous_period(y)
#'
#' @export
previous_period <- function(x) {
  if(inherits(x, fiscal_period_class[1])){
    res <- previous_period_for_fiscal_period(x)
  } else if (inherits(x, calendar_period_class[1])) {
    res <- previous_period_for_calendar_period(x)
  } else {
    stop("Input must be either a fiscal_period or calendar_period vector.", call. = FALSE)
  }
  res
}


#' Next period conversion
#'
#' Returns the immediately succeeding period of the same frequency for each
#' element of a fiscal or calendar period vector.
#'
#' This is the forward counterpart of \code{\link{previous_period}}.
#'
#' For example:
#' \itemize{
#'   \item \code{"Q1:2024-25"} becomes \code{"Q2:2024-25"}
#'   \item \code{"Q4:2023-24"} becomes \code{"Q1:2024-25"}
#'   \item \code{"Dec:2013"} becomes \code{"Jan:2014"}
#' }
#'
#' @param x A character vector of class \code{fiscal_period} or
#'   \code{calendar_period}.
#'
#' @return
#' A character vector of the same length and class as \code{x}, containing the
#' immediately succeeding periods.
#'
#' @examples
#' x <- as_fiscal_period(c("Jan:2014", "Feb:2014"))
#' next_period(x)
#'
#' q <- as_fiscal_period("Q4:2023-24")
#' next_period(q)
#'
#' y <- as_calendar_period(c("2022", "2023"))
#' next_period(y)
#'
#' @seealso
#' \code{\link{previous_period}}
#'
#' @export
next_period <- function(x) {

  if (inherits(x, fiscal_period_class[1])) {

    res <- previous_period_for_fiscal_period(
      x,
      sign = +1
    )

  } else if (inherits(x, calendar_period_class[1])) {

    res <- previous_period_for_calendar_period(
      x,
      sign = +1
    )

  } else {

    stop(
      "Input must be either a fiscal_period or calendar_period vector.",
      call. = FALSE
    )
  }

  res
}



#' Previous year conversion
#'
#' Returns the period corresponding to the same frequency in the previous year
#' for each element of a fiscal or calendar period vector.
#'
#' Unlike \code{\link{previous_period}}, which moves back by one period unit
#' (for example, one month or one quarter), \code{previous_year} moves back
#' approximately one year while preserving the original frequency.
#'
#' For example:
#' \itemize{
#'   \item \code{"Jan:2014"} becomes \code{"Jan:2013"}
#'   \item \code{"Q2:2024-25"} becomes \code{"Q2:2023-24"}
#'   \item \code{"2023"} becomes \code{"2022"}
#' }
#'
#' Internally, this is implemented by shifting the underlying date
#' representation by a one-year lag (365 days) and re-mapping it back to the
#' appropriate period format.
#'
#' @param x A character vector of class \code{fiscal_period} or
#'   \code{calendar_period}.
#'
#' @return
#' A character vector of the same length and class as \code{x}, containing the
#' corresponding periods from the previous year.
#'
#' @examples
#' # Monthly fiscal periods
#' x <- as_fiscal_period(c("Jan:2014", "Feb:2014"))
#' previous_year(x)
#'
#' # Quarterly fiscal periods
#' q <- as_fiscal_period("Q3:2024-25")
#' previous_year(q)
#'
#' # Calendar years
#' y <- as_calendar_period(c("2022", "2023"))
#' previous_year(y)
#'
#' @seealso
#' \code{\link{previous_period}}
#'
#' @export
previous_year <- function(x) {
  if(inherits(x, fiscal_period_class[1])){
    res <- previous_period_for_fiscal_period(x, year_lag = TRUE)
  } else if (inherits(x, calendar_period_class[1])) {
    res <- previous_period_for_calendar_period(x, year_lag = TRUE)
  } else {
    stop("Input must be either a fiscal_period or calendar_period vector.", call. = FALSE)
  }
  res
}


#' Next year conversion
#'
#' Returns the period corresponding to the same frequency in the next year
#' for each element of a fiscal or calendar period vector.
#'
#' This is the forward counterpart of \code{\link{previous_year}}.
#'
#' For example:
#' \itemize{
#'   \item \code{"Jan:2014"} becomes \code{"Jan:2015"}
#'   \item \code{"Q2:2024-25"} becomes \code{"Q2:2025-26"}
#'   \item \code{"2023"} becomes \code{"2024"}
#' }
#'
#' Internally, this is implemented by shifting the underlying date
#' representation forward by one year (365 days) and re-mapping it back
#' to the appropriate period format.
#'
#' @param x A character vector of class \code{fiscal_period} or
#'   \code{calendar_period}.
#'
#' @return
#' A character vector of the same length and class as \code{x}, containing the
#' corresponding periods from the next year.
#'
#' @examples
#' x <- as_fiscal_period(c("Jan:2014", "Feb:2014"))
#' next_year(x)
#'
#' q <- as_fiscal_period("Q3:2024-25")
#' next_year(q)
#'
#' y <- as_calendar_period(c("2022", "2023"))
#' next_year(y)
#'
#' @seealso
#' \code{\link{previous_year}}
#'
#' @export
next_year <- function(x) {

  if (inherits(x, fiscal_period_class[1])) {

    res <- previous_period_for_fiscal_period(
      x,
      year_lag = TRUE,
      sign = +1
    )

  } else if (inherits(x, calendar_period_class[1])) {

    res <- previous_period_for_calendar_period(
      x,
      year_lag = TRUE,
      sign = +1
    )

  } else {

    stop(
      "Input must be either a fiscal_period or calendar_period vector.",
      call. = FALSE
    )

  }

  res
}


#' Check whether a period vector is continuous
#'
#' Determines whether a vector of calendar periods, fiscal periods, or a
#' time series data frame forms a continuous sequence with no missing periods.
#'
#' Continuity is assessed using the period's natural sequential ordering. The
#' input does not need to be ordered, and duplicate periods are ignored.
#'
#' Supported frequencies are month, quarter, half-year, and year. Mixed
#' frequencies are treated as non-continuous.
#'
#' @param x An object to check for continuity. See the "Supported Methods"
#'   section below for recognized classes.
#' @param ... Additional arguments passed to specific methods (e.g., `return_missing`).
#' @param return_missing Logical. If `FALSE` (default), returns a logical
#'   scalar indicating whether the periods are continuous. If `TRUE`,
#'   returns the missing periods. For a continuous sequence, an empty vector
#'   of the same period type as `x` is returned. For mixed frequencies,
#'   the input `x` is returned.
#'
#' @return If `return_missing = FALSE`, a logical scalar:
#'   `TRUE` if the periods form a continuous sequence and `FALSE`
#'   otherwise. If `return_missing = TRUE`, returns the periods missing
#'   from the sequence between the minimum and maximum periods.
#'
#' @section Supported Methods:
#' \itemize{
#'   \item \code{fiscal_period} / \code{calendar_period}: Assesses the continuity of
#'     a raw period vector.
#'   \item \code{tdf}: Extracts the \code{time} column from a standard time series
#'     data frame and checks its continuity.
#'   \item \code{tdf_long}: Groups the data frame by \code{meta.release_tag},
#'     \code{meta.price_basis}, \code{meta.name}, and \code{meta.disaggregation_group},
#'     checking continuity within each specific group. Returns \code{TRUE} only if all groups are continuous.
#' }
#'
#' @details
#' The function first verifies that `x` is a recognized period type and
#' determines its frequency. Mixed-frequency vectors cannot be assessed for
#' continuity and are therefore treated as non-continuous.
#'
#' Duplicate periods are removed and the remaining periods are sorted before
#' continuity is assessed. The complete sequence from the minimum to the
#' maximum period is then generated using the period's natural increment, and
#' the observed periods are compared with this sequence.
#'
#' @examples
#' x <- as_calendar_period(c("Jan 2020", "Feb 2020", "Mar 2020"))
#' is_continuous(x)
#'
#' x <- as_calendar_period(c("Jan 2020", "Mar 2020"))
#' is_continuous(x)
#'
#' is_continuous(x, return_missing = TRUE)
#'
#' @export
is_continuous <- function(x, ...) {
  UseMethod("is_continuous")
}

#' @rdname is_continuous
#' @export
is_continuous.fiscal_period <- function(x, return_missing = FALSE) {

  fp <- x


  if(!is_period_type(fp)){
    stop("Input is not a recognized period type (fiscal or calendar).", call. = FALSE)
  }

  freq <- stats::frequency(fp, singular = TRUE)

  if(freq == "mixed"){
    if(return_missing) return(fp)
    return(FALSE)
  }

  fp <- unique(fp)
  fp <- sort(fp)

  mp <- min(fp)
  Mp <- max(fp)
  expected_all <- mp + 0:(Mp-mp)
  this_missing <- expected_all |> setdiff(fp)

  if(length(this_missing)>0){
    if(return_missing){
      return(this_missing)
    }
    return(FALSE)
  } else {
    if(return_missing) return(fp[0])
    return(TRUE)
  }

}

#' @rdname is_continuous
#' @export
is_continuous.calendar_period <- is_continuous.fiscal_period

#' @rdname is_continuous
#' @export
is_continuous.tdf_long <- function(x){

  x |> dplyr::group_by(meta.release_tag, meta.price_basis, meta.name, meta.disaggregation_group) |>
    dplyr::summarise(cont = is_continuous(time), .groups = "drop") |>
    dplyr::pull(cont) |> all()
}

#' @rdname is_continuous
#' @export
is_continuous.tdf <- function(x){
  is_continuous(x$time)
}



############ Basic Operations on Fiscal and Calender Period ################

#' @export
sort.fiscal_period <- function(x, decreasing = FALSE, ...) {

  if(frequency.fiscal_period(x, singular = TRUE) == "mixed") {
    stop("Cannot sort fiscal_period vector with mixed frequencies.", call. = FALSE)
  }

  x_dt <- as.Date(x, anchor = "mid")

  ord <- order(x_dt, decreasing = decreasing)

  x[ord]
}

#' @export
unique.fiscal_period <- function(x, ...) {

  if(length(x)<=1) return(x)

  if(frequency.fiscal_period(x, singular = TRUE) == "mixed") {
    stop("Cannot get unique values from fiscal_period vector with mixed frequencies.", call. = FALSE)
  }

  keep <- !duplicated(as.character(x))

  x[keep]
}


#' @export
sort.calendar_period <- function(x, decreasing = FALSE, ...) {

  if(frequency.calendar_period(x, singular = TRUE) == "mixed") {
    stop("Cannot sort calendar_period vector with mixed frequencies.", call. = FALSE)
  }

  x_dt <- as.Date(x, anchor = "mid")

  ord <- order(x_dt, decreasing = decreasing)

  x[ord]
}


#' @export
unique.calendar_period <- function(x, ...) {

  if(frequency.calendar_period(x, singular = TRUE) == "mixed") {
    stop("Cannot get unique values from calendar_period vector with mixed frequencies.", call. = FALSE)
  }

  keep <- !duplicated(as.character(x))

  x[keep]
}



#' @export
min.fiscal_period <- function(..., na.rm = FALSE) {

  args <- list(...)

  if(length(args) == 1) {
    x <- args[[1]]
  } else {
    if(!all(vapply(args, inherits, logical(1), fiscal_period_class[1]))) {
      stop("All arguments must be fiscal_period.", call. = FALSE)
    }
    x <- do.call(c, args) %>% as_fiscal_period()
  }

  if(frequency.fiscal_period(x, singular = TRUE) == "mixed") {
    stop("Cannot compute min for fiscal_period vector with mixed frequencies.", call. = FALSE)
  }

  x_dt <- as.Date(x, anchor = "mid")

  x[which.min(x_dt)]
}

#' @export
max.fiscal_period <- function(..., na.rm = FALSE) {

  args <- list(...)

  if(length(args) == 1) {
    x <- args[[1]]
  } else {
    if(!all(vapply(args, inherits, logical(1), fiscal_period_class[1]))) {
      stop("All arguments must be fiscal_period.", call. = FALSE)
    }
    x <- do.call(c, args) %>% as_fiscal_period()
  }

  if(frequency.fiscal_period(x, singular = TRUE) == "mixed") {
    stop("Cannot compute max for fiscal_period vector with mixed frequencies.", call. = FALSE)
  }

  x_dt <- as.Date(x, anchor = "mid")

  x[which.max(x_dt)]
}


#' @export
min.calendar_period <- function(..., na.rm = FALSE) {

  args <- list(...)

  if(length(args) == 1) {
    x <- args[[1]]
  } else {
    if(!all(vapply(args, inherits, logical(1), calendar_period_class[1]))) {
      stop("All arguments must be calendar_period.", call. = FALSE)
    }
    x <- do.call(c, args) %>% as_calendar_period()
  }

  if(frequency.calendar_period(x, singular = TRUE) == "mixed") {
    stop("Cannot compute min for calendar_period vector with mixed frequencies.", call. = FALSE)
  }

  x_dt <- as.Date(x, anchor = "mid")

  x[which.min(x_dt)]
}


#' @export
max.calendar_period <- function(..., na.rm = FALSE) {

  args <- list(...)

  if(length(args) == 1) {
    x <- args[[1]]
  } else {
    if(!all(vapply(args, inherits, logical(1), calendar_period_class[1]))) {
      stop("All arguments must be calendar_period.", call. = FALSE)
    }
    x <- do.call(c, args) %>% as_calendar_period()
  }

  if(frequency.calendar_period(x, singular = TRUE) == "mixed") {
    stop("Cannot compute max for calendar_period vector with mixed frequencies.", call. = FALSE)
  }

  x_dt <- as.Date(x, anchor = "mid")

  x[which.max(x_dt)]
}


#' @export
c.fiscal_period <- function(..., recursive = FALSE) {

  args <- list(...)

  if(!all(vapply(args, inherits, logical(1), fiscal_period_class[1]))) {
    stop("All arguments must be fiscal_period.", call. = FALSE)
  }

  res <- unlist(args, use.names = FALSE)

  class(res) <- fiscal_period_class

  res
}

#' @export
c.calendar_period <- function(..., recursive = FALSE) {

  args <- list(...)

  if(!all(vapply(args, inherits, logical(1), calendar_period_class[1]))) {
    stop("All arguments must be calendar_period.", call. = FALSE)
  }

  res <- unlist(args, use.names = FALSE)

  class(res) <- calendar_period_class

  res
}



#' @export
Ops.fiscal_period <- function(e1, e2) {

  op <- .Generic

  # Normally rest of the function assumes e1 is period_type But in case user gives other-side then swap them
  # If e2 is the period and e1 is not, swap them so downstream code only has to handle one orientation
  if (is_period_type(e2) && !is_period_type(e1)) {
    supported_swappable_op <- c("==", "!=", "<", "<=", ">", ">=", "+")

    if (op %in% supported_swappable_op) {
      # 1. Swap the operands (requires curly braces!)
      swp <- e2
      e2 <- e1
      e1 <- swp

      # 2. Reverse the relational operators to maintain mathematical truth
      op <- switch(op,
                   "<"  = ">",
                   "<=" = ">=",
                   ">"  = "<",
                   ">=" = "<=",
                   op # Keep "==", "!=", and "+" exactly as they are
      )
    }
  }

  # 1. Handle Relational (Comparison) Operators using as.Date
  relational_ops <- c("==", "!=", "<", "<=", ">", ">=")
  if (op %in% relational_ops) {
    if(op == "==" || op == "!="){

      fq1 <- frequency.fiscal_period(e1)

      comp_e2 <- as.character(e2)

      if(is.character(e2) || is_period_type(e2)){


        if(length(unique(fq1))==1){
          which_one <- unique(fq1)[1]
          comp_e2 <- as.character(
            as_fiscal_period(e2, frequency = which_one)
          )
        } else {
          comp_e2 <- as.character(
            as_fiscal_period(e2)
          )
          if(as.character(e2)!=as.character(comp_e2)){
            message(
              "One side is of mixed frequency. Text converted from '",
              e2, "' to '", comp_e2, "'. Please check!"
            )
          }

        }

      } else if(is_date_type(e2)){

        if(length(unique(fq1))==1){
          which_one <- unique(fq1)[1]
          comp_e2 <- as_fiscal_period_for_date(e2, to_frequency = which_one)
        } else {
          stop("Unable to convert time object since one side is of mixed frequency!", call. = FALSE)
        }

      }

      return(
        do.call(
          op,
          list(
            as.character(e1),
            comp_e2
          )
        )
      )
    }

    # in other cases "<", "<=", ">", ">=" (convert to date for comparison)

    if(is_period_type(e2)){
      return(do.call(op, list(as.Date(e1), as.Date(e2))))
    }

    if(is_date_type(e2)){
      return(do.call(op, list(as.Date(e1), as.Date(e2))))
    }

    if(is.character(e2)){

      dt_try <- tryCatch(
        as.Date(e2),
        error = \(e) NULL
      )

      if(is.null(dt_try)){

        fq1 <- frequency.fiscal_period(e1)

        if(length(unique(fq1))==1){
          which_one <- unique(fq1)[1]
          comp_e2 <- as.Date(
            as_fiscal_period_for_txt(e2, to_frequency = which_one)
          )
        } else {
          comp_e2 <- as.Date(as_fiscal_period(e2))
        }

        return(do.call(op, list(as.Date(e1), comp_e2)))

      } else {
        return(do.call(op, list(as.Date(e1), dt_try)))
      }

    }

    stop("Unsupported comparison!", call. = FALSE)

  }

  # 2. For all other non-arithmetic / non logical operators behave like character
  if (!(op %in% c("+", "-"))) {
    return(do.call(op, list(as.character(e1), as.character(e2))))
  }

  e1_is_period <- inherits(e1, fiscal_period_class[1])
  e2_is_period <- inherits(e2, fiscal_period_class[1])

  e1_is_num <- is.numeric(e1)
  e2_is_num <- is.numeric(e2)

  # Specific case of subtract
  if((e1_is_period && e2_is_period) && (op == "-")) {

    doable <- FALSE

    if(length(e1)==1 || length(e2)==1){
      doable <- TRUE
    }

    if(length(e1) == length(e2)){
      doable <- TRUE
    }

    if(doable){
      if(frequency.fiscal_period(e1, singular = TRUE)!= frequency.fiscal_period(e2, singular = TRUE)) {
        doable <- FALSE
      }
    }

    if(doable){

      fq <- frequency.fiscal_period(e1, singular = TRUE)
      dif <- difftime(as.Date(e1), as.Date(e2), units = "days") |> as.numeric()
      u <- freq_info_for_one_freq(fq)
      return(as.integer(round(dif/(365/u$unit))))

    } else {
      stop("Subtraction requires the two elements to have the same frequency and either equal lengths or one element of length 1.", call. = FALSE)
    }

  }

  if (e1_is_period && e2_is_period) {
    stop("Operation between two fiscal_period objects is not supported.", call. = FALSE)
  }

  if (!((e1_is_period && e2_is_num) || (e2_is_period && e1_is_num))) {
    stop("One operand must be a fiscal_period and the other must be numeric.", call. = FALSE)
  }

  # determine canonical sides
  if (e1_is_period) {
    period_vec <- e1
    num_vec <- e2
    period_first <- TRUE
  } else {
    period_vec <- e2
    num_vec <- e1
    period_first <- FALSE
  }

  if (!period_first && op == "-") {
    stop("numeric - fiscal_period is not supported.", call. = FALSE)
  }

  # numeric validation
  if (any(is.na(num_vec))) {
    stop("NA shift amounts not supported.", call. = FALSE)
  }

  if (any(abs(num_vec - round(num_vec)) > .Machine$double.eps^0.5)) {
    stop("Fractional shifts are not allowed.", call. = FALSE)
  }

  num_vec <- as.integer(num_vec)

  # optimize for common case of scalar shift
  if(length(unique(num_vec))==1) num_vec <- num_vec[1]

  n_period <- length(period_vec)
  n_num <- length(num_vec)

  # Special Case of 1 : many recycling
  if((op %in% c("+","-")) && n_period == 1 && n_num > 1){
    if(period_first){
      return(do.call(op, list(rep(e1, length(e2)), e2)))
    } else {
      return(do.call(op, list(e1, rep(e2, length(e1)))))
    }
  }

  # strict length rule (no arbitrary recycling)
  if (!(n_num == 1 || n_num == n_period)) {
    stop("Numeric operand must be length 1 (scalar) or same length as fiscal_period.", call. = FALSE)
  }

  # determine shift direction
  if (op == "-") {
    num_vec <- (-1) * num_vec
  }

  # For general case (supports mixed frequency)

  res <- period_vec |> shift_fiscal_period(x = num_vec)

  class(res) <- class(period_vec)

  res
}


#' @export
Ops.calendar_period <- function(e1, e2) {

  op <- .Generic

  # 1. Handle Relational (Comparison) Operators using as.Date
  relational_ops <- c("==", "!=", "<", "<=", ">", ">=")
  if (op %in% relational_ops) {
    if(is_period_type(e2) || is_date_type(e2)){
      return(do.call(op, list(as.Date(e1), as.Date(e2))))
    }

    if(is.character(e2)){

      dt_try <- tryCatch(
        as.Date(e2),
        error = \(e) NULL
      )

      if(is.null(dt_try)){
        return(do.call(op, list(
          as.Date(e1),
          as.Date(as_calendar_period(e2)))))
      } else {
        return(do.call(op, list(as.Date(e1), dt_try)))
      }

    }

    stop("Unsupported comparison!", call. = FALSE)

  }

  # 2. For all other non-arithmetic operators behave like character
  if (!(op %in% c("+", "-"))) {
    return(do.call(op, list(as.character(e1), as.character(e2))))
  }

  e1_is_period <- inherits(e1, calendar_period_class[1])
  e2_is_period <- inherits(e2, calendar_period_class[1])

  e1_is_num <- is.numeric(e1)
  e2_is_num <- is.numeric(e2)

  # Specific case of subtract
  if((e1_is_period && e2_is_period) && (op == "-")) {

    doable <- FALSE

    if(length(e1)==1 || length(e2)==1){
      doable <- TRUE
    }

    if(length(e1) == length(e2)){
      doable <- TRUE
    }

    if(doable){
      if(frequency.calendar_period(e1, singular = TRUE)!= frequency.calendar_period(e2, singular = TRUE)) {
        doable <- FALSE
      }
    }

    if(doable){

      fq <- frequency.calendar_period(e1, singular = TRUE)
      dif <- difftime(as.Date(e1), as.Date(e2), units = "days") |> as.numeric()
      u <- freq_info_for_one_freq(fq)
      return(as.integer(round(dif/(365/u$unit))))

    } else {
      stop("Subtraction requires the two elements to have the same frequency and either equal lengths or one element of length 1.", call. = FALSE)
    }

  }

  if (e1_is_period && e2_is_period) {
    stop("Operation between two calendar_period objects is not supported.", call. = FALSE)
  }

  if (!((e1_is_period && e2_is_num) || (e2_is_period && e1_is_num))) {
    stop("One operand must be a calendar_period and the other must be numeric.", call. = FALSE)
  }

  # determine canonical sides
  if (e1_is_period) {
    period_vec <- e1
    num_vec <- e2
    period_first <- TRUE
  } else {
    period_vec <- e2
    num_vec <- e1
    period_first <- FALSE
  }

  if (!period_first && op == "-") {
    stop("numeric - calendar_period is not supported.", call. = FALSE)
  }

  # numeric validation
  if (any(is.na(num_vec))) {
    stop("NA shift amounts not supported.", call. = FALSE)
  }

  if (any(abs(num_vec - round(num_vec)) > .Machine$double.eps^0.5)) {
    stop("Fractional shifts are not allowed.", call. = FALSE)
  }

  num_vec <- as.integer(num_vec)

  # optimize for common case of scalar shift
  if(length(unique(num_vec)) == 1) num_vec <- num_vec[1]

  n_period <- length(period_vec)
  n_num <- length(num_vec)

  # Special Case of 1 : many recycling
  if((op %in% c("+","-")) && n_period == 1 && n_num > 1){
    return(do.call(op, list(rep(e1, length(e2)), e2)))
  }

  # strict length rule
  if (!(n_num == 1 || n_num == n_period)) {
    stop("Numeric operand must be length 1 (scalar) or same length as calendar_period.", call. = FALSE)
  }

  # determine shift direction
  if (op == "-") {
    num_vec <- (-1) * num_vec
  }

  res <- period_vec |> shift_calendar_period(x = num_vec)

  class(res) <- class(period_vec)

  res
}


#' @export
`[.fiscal_period` <- function(x, i, ...) {
  res <- NextMethod("[")
  class(res) <- class(x)
  res
}


#' @export
`[.calendar_period` <- function(x, i, ...) {
  res <- NextMethod("[")
  class(res) <- class(x)
  res
}


#' @export
rep.fiscal_period <- function(x, ...) {
  res <- NextMethod()

  # Restore the class
  class(res) <- class(x)

  res
}


#' @export
rep.calendar_period <- function(x, ...) {
  res <- NextMethod()

  # Restore the class
  class(res) <- class(x)

  res
}
