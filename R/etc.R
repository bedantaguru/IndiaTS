

is_date_type <- function(x){
  lubridate::is.Date(x) || lubridate::is.POSIXt(x) || lubridate::is.POSIXlt(x) || lubridate::is.POSIXct(x)
}


is_time <- function(x){
  is_date_type(x) || inherits(x, calendar_period_class[1]) || inherits(x, fiscal_period_class[1])
}

is_period_type <- function(x){
  inherits(x, calendar_period_class[1]) || inherits(x, fiscal_period_class[1])
}

is_all_digits_or_na <- function(x) {
  x <- as.character(x)
  u <- unique(x)
  all(is.na(u) | stringr::str_detect(u, "^[0-9]+$"))
}

add_num_alpha_space <- function(
    x,
    exclude = c(
      "(?<![[:alpha:]])Q[1-4](?![0-9])",                               # Quarters: Q1-Q4
      "(?<![[:alpha:]])H[1-2](?![0-9])",                               # Half-years: H1-H2
      "(?<![[:alpha:]])(?:FY|CY|AY)(?:[0-9]{4}|[0-9]{2})(?![0-9])",    # Fiscal/Calendar/Assessment years: FY25, CY2024
      "(?<![[:alpha:]])M(?:1[0-2]|0?[1-9])(?![0-9])",                  # Months: M1-M12, M01-M12
      "(?<![[:alpha:]])W(?:5[0-3]|[1-4][0-9]|0?[1-9])(?![0-9])",       # Weeks: W1-W53
      "(?<![[:alpha:]])T[1-3](?![0-9])",                               # Trimesters: T1-T3
      "(?<![[:alpha:]])S[1-2](?![0-9])",                               # Semesters: S1-S2
      "(?<![0-9])[0-9]+(?:st|nd|rd|th)(?![[:alpha:]])",                # Ordinals: 1st, 2nd, 3rd, 4th
      "(?<![0-9])(?:1[0-2]|0?[1-9])(?:am|pm)(?![[:alpha:]])"           # 12h time: 9am, 12pm
    ),
    ignore_case = TRUE
) {
  x_chr <- as.character(x)
  u <- unique(x_chr)

  boundary_re <- "(?<=[0-9])(?=[[:alpha:]])|(?<=[[:alpha:]])(?=[0-9])"
  res <- u

  if (length(exclude) > 0L) {
    protected_re <- stringr::regex(
      stringr::str_c(exclude, collapse = "|"),
      ignore_case = ignore_case
    )
    # Temporarily shield internal boundaries inside protected tokens
    res <- stringr::str_replace_all(
      res,
      protected_re,
      \(m) stringr::str_replace_all(m, boundary_re, "\u0001")
    )
  }

  res <- res |>
    stringr::str_replace_all(boundary_re, " ") |>
    stringr::str_remove_all("\u0001")

  res[match(x_chr, u)]
}

str_clean <- function(x,
                      allow_numbers = TRUE,
                      allow_specials = FALSE,
                      no_space = FALSE,
                      special_chars = "_%&@") {

  # 1. Validation & Setup
  if (length(x) == 0) return(character(0))
  x <- as.character(x)
  x <- stringr::str_to_lower(x)

  # 2. Number Handling (Pre-processing)
  if (allow_numbers) {
    # Collapse space between sign and digit: "+  10" -> "+10"
    x <- stringr::str_replace_all(x, "([+-])\\s+(?=\\d)", "\\1")

    # Remove dangling signs (signs not followed by digits)
    x <- stringr::str_replace_all(x, "([+-])(?!\\d)", " ")
  }

  # 3. Build Allowed Character Pattern
  # Start with standard letters
  allowed_class <- "a-z"

  if (allow_numbers) {
    # Add digits and literal + or -
    allowed_class <- paste0(allowed_class, "0-9+\\-")
  }

  if (allow_specials && nzchar(special_chars)) {
    # FIX: Split the special_chars string into individual characters,
    # escape them using the package (handles [], $, ., etc. safely),
    # then collapse them back together.
    chars_vec <- unlist(stringr::str_split(special_chars, ""))
    safe_specials <- paste0(stringr::str_escape(chars_vec), collapse = "")

    allowed_class <- paste0(allowed_class, safe_specials)
  }

  # Create a "Negative Character Class" (match anything NOT allowed)
  # We keep \\s to preserve spaces during this phase
  pattern <- paste0("[^", allowed_class, "\\s]")

  # 4. Clean and Standardize
  # Remove forbidden characters
  x <- stringr::str_replace_all(x, pattern, " ")

  # squish() is optimized: it trims whitespace AND collapses internal spaces
  x <- stringr::str_squish(x)

  # 5. Handle underscores if requested
  if (no_space) {
    x <- stringr::str_replace_all(x, "\\s+", "_")
  }

  return(x)
}


get_extdata_path <- function(file) {
  system.file("extdata", file,
              package = utils::packageName())
}

pkg_user_dir <- function(which = "data") {
  pkg <- utils::packageName()
  path <- tools::R_user_dir(pkg, which = which)
  dir.create(path, recursive = TRUE, showWarnings = FALSE)
  path
}



#' Identify Columns Varying Within Groups
#'
#' Identifies non-grouping columns in a data frame or tibble that have more than
#' one distinct value within at least one group (i.e., columns that break
#' group-level uniqueness).
#'
#' @param d A `data.frame` or `tibble` (grouped or ungrouped).
#' @param group_colnames Character vector of column names defining the groups.
#'   If omitted, existing grouping variables from `d` are used (see Details).
#' @param auto_group Logical; if `TRUE` (default) and `d` is ungrouped with
#'   fewer than `1e8` rows, a single dummy group is created across the entire
#'   dataset so that overall column variation can be evaluated when
#'   `group_colnames` is omitted.
#'
#' @details
#' For each column not in `group_colnames`, the function computes the number of
#' distinct values within each group using [dplyr::n_distinct()]. Any column
#' whose maximum distinct count across groups exceeds 1 is returned, preserving
#' the original column order of `d`.
#'
#' Edge cases:
#' * Returns `character(0)` if `d` has 0 rows or if `group_colnames` covers all
#'   columns in `d`.
#' * If `group_colnames` is missing and `d` is not grouped (e.g.,
#'   `auto_group = FALSE` or `NROW(d) >= 1e8`), all original column names are
#'   returned.
#'
#' @return A character vector of column names from `d` that vary within at least
#'   one group, or `character(0)` if no columns vary.
#'
#' @export
#'
#' @examples
#' df <- data.frame(
#'   id = c(1, 1, 2, 2),
#'   const_in_grp = c("a", "a", "b", "b"),
#'   varies_in_grp = c(10, 20, 30, 30)
#' )
#'
#' # Specify grouping columns explicitly
#' cols_causing_group_variation(df, group_colnames = "id")
#'
#' # Use existing dplyr grouping
#' df |>
#'   dplyr::group_by(id) |>
#'   cols_causing_group_variation()
#'
#' # Check variation across the entire ungrouped data frame
#' cols_causing_group_variation(df)
cols_causing_group_variation <- function(d, group_colnames, auto_group = TRUE) {
  if (!inherits(d, "data.frame")) {
    stop("`d` must be a data.frame or tibble.")
  }

  if (NROW(d) == 0) {
    return(character(0))
  }

  # Before any edits to d
  orig_col_names <- colnames(d)

  if (auto_group) {
    if (NROW(d) < 10^8) {
      if (!dplyr::is_grouped_df(d)) {
        d$.cosnt_dummy_col <- 1
        d <- d |> dplyr::group_by(.data$.cosnt_dummy_col)
      }
    }
  }

  # If group columns not supplied
  if (missing(group_colnames)) {
    if (dplyr::is_grouped_df(d)) {
      group_colnames <- dplyr::group_vars(d)
    } else {
      return(intersect(orig_col_names, colnames(d)))
    }
  }

  group_colnames <- unique(group_colnames)

  # If grouping uses all columns, nothing can break uniqueness
  if (length(group_colnames) == ncol(d)) {
    return(character(0))
  }

  rest_cols <- setdiff(colnames(d), group_colnames)

  # Compute within-group distinct counts
  d2 <- d |>
    dplyr::ungroup() |>
    dplyr::group_by(dplyr::across(dplyr::all_of(group_colnames))) |>
    dplyr::summarise(
      dplyr::across(dplyr::all_of(rest_cols), dplyr::n_distinct),
      .groups = "drop"
    )

  # Max distinct count for each column across groups
  max_counts <- d2 |>
    dplyr::summarise(dplyr::across(dplyr::all_of(rest_cols), max))

  max_counts <- as.matrix(max_counts)

  # Columns with variation (>1)
  out <- colnames(max_counts)[max_counts > 1]
  intersect(orig_col_names, out)
}

rows_append_distinct_df <- function(dmain, dincre, primary_key, type = c("left", "right")) {

  type <- match.arg(type)

  if (!is.data.frame(dmain)) {
    stop("`dmain` must be a data.frame or tibble.", call. = FALSE)
  }

  if (!is.data.frame(dincre)) {
    stop("`dincre` must be a data.frame or tibble.", call. = FALSE)
  }

  if(missing(primary_key)){
    # plain rbind
    return(dplyr::bind_rows(dmain, dincre))
  }

  if (!is.character(primary_key)) {
    stop("`primary_key` must be a character vector of column names.", call. = FALSE)
  }

  if (!all(primary_key %in% names(dmain))) {
    stop("All `primary_key` columns must exist in `dmain`.", call. = FALSE)
  }

  if (!all(primary_key %in% names(dincre))) {
    stop("All `primary_key` columns must exist in `dincre`.", call. = FALSE)
  }

  if(type=="left"){
    dincre_excl <- dplyr::anti_join(
      dincre,
      dmain,
      by = primary_key
    )

    return(
      dplyr::bind_rows(
        dmain,
        dincre_excl
      )
    )
  } else {
    dmain_excl <- dplyr::anti_join(
      dmain,
      dincre,
      by = primary_key
    )

    return(
      dplyr::bind_rows(
        dmain_excl,
        dincre
      )
    )
  }

}


rows_append_distinct_lst <- function(df_list, primary_key, type = c("left", "right")) {

  type <- match.arg(type)

  if (!is.list(df_list)) {
    stop("Input must be a list of data.frames.", call. = FALSE)
  }

  if (length(df_list) == 0) {
    return(tibble::tibble())
  }

  purrr::reduce(
    df_list,
    function(dmain, dincre) {
      rows_append_distinct_df(dmain, dincre, primary_key, type = type)
    }
  )
}


rows_append_distinct <- function(dmain, dincre = NULL, primary_key, type = c("left", "right")) {

  type <- match.arg(type)

  if (is.list(dmain) && is.null(dincre)) {

    return(
      rows_append_distinct_lst(
        df_list = dmain,
        primary_key = primary_key,
        type = type
      )
    )

  } else {

    return(
      rows_append_distinct_df(
        dmain = dmain,
        dincre = dincre,
        primary_key = primary_key,
        type = type
      )
    )

  }
}

#' Quartile Deviation
#'
#' Computes the semi-interquartile range (quartile deviation) of a numeric
#' vector, or a generalized quantile-based half-spread for a custom probability.
#'
#' @param x A numeric vector.
#' @param na.rm Logical; if `TRUE` (default), `NA` values are removed before
#'   computing quantiles.
#' @param prob Numeric scalar in `(0, 1)` specifying the lower tail probability
#'   (default `0.25` for standard quartiles). Values greater than `0.5` are
#'   automatically mirrored to `1 - prob`.
#'
#' @return A single numeric value representing `(Q_{1-prob} - Q_{prob}) / 2`.
#'
#' @importFrom stats quantile
#' @export
#'
#' @examples
#' quartile_deviation(c(1, 2, 4, 7, 10, 15))
#' quartile_deviation(c(1, 2, 4, 7, 10, 15), prob = 0.1)
quartile_deviation <- function(x, na.rm = TRUE, prob = 0.25) {
  prob <- min(prob, 1-prob)
  q <- quantile(x, probs = c(prob, 1-prob), na.rm = na.rm)
  q <- as.numeric(q)
  (max(x) - min(q)) / 2
}


# Duplicate : janitor::remove_constant()
drop_constant_cols <- function(data, na = FALSE) {

  data %>%
    dplyr::select(
      dplyr::where(~ {
        if (na) {
          dplyr::n_distinct(.x) > 1
        } else {
          dplyr::n_distinct(.x, na.rm = TRUE) > 1
        }
      })
    )
}


col_extend_from_ref <- function(d, dref, keys){
  cdif <- colnames(dref) |> setdiff(colnames(d))
  for_each_col <- function(cn){
    lchk <- dref[[cn]] |> unique() |> length()
    if(lchk == 1){
      d[[cn]] <- dref[[cn]][1]
    } else {
      dd <- dref[c(keys, cn)] |> dplyr::distinct()
      d <- d |> dplyr::left_join(dd, by = keys)
    }
    d[cn]
  }

  for_all <- cdif |> purrr::map(for_each_col) |> dplyr::bind_cols()
  do <- dplyr::bind_cols(d, for_all)
  do[colnames(dref)]
}


# TODO later
# For performance (linked to zzz.R and )
vector_operation_optim <- function(f) {
  force(f)

  function(x, ...) {
    if (length(x) <= 1L || !isTRUE(.pkg_env$use_vector_optim)) {
      return(f(x, ...))
    }

    if (isTRUE(.pkg_env$has_collapse)) {
      g <- collapse::qG(x, sort = FALSE, return.groups = TRUE, na.exclude = FALSE)
      ux <- attr(g, "groups")
      return(f(ux, ...)[g])
    }

    ux <- unique(x)
    f(ux, ...)[match(x, ux)]
  }
}
