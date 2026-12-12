# Cross-sectional and temporal balancing for IndiaTS tally data.
#
# `balance_temporal_tally_data()` is the only entry point intended for use by other package
# functions. The `ctbalance_*()` functions below are documented internal
# helpers. They solve the fixed-low-frequency Denton endpoint, the minimum-change
# endpoint, diagnostics, and the constraints used by those endpoints.

#' Balance a temporally linked tally data frame
#'
#' @description Balance high-frequency values against low-frequency values and
#' enforce the cross-sectional identity between one total series and its
#' component series. The low-frequency total remains fixed when `balance_weight
#' = 1`, which is the default. Lower weights blend in a minimum-change solution
#' that permits low-frequency values to move.
#'
#' @param tm A high-frequency layout of temporally linked tally data. It must
#'   contain `time`, `meta.name`, `meta.disaggregation_group`,
#'   `meta.low_freq_time`, high-frequency `value.level`, and low-frequency
#'   `value.level_from_low`. Both time columns must use supported IndiaTS period
#'   classes and each must have one frequency.
#' @param balance_weight Numeric value between 0 and 1. A value of 1 selects the
#'   Denton solution with fixed low-frequency total; 0 selects the
#'   minimum-change solution; intermediate values linearly blend both solutions.
#' @param total_group,comp_group Disaggregation groups identifying the total and
#'   its components.
#' @param w_total Positive finite scalar Denton weight for the total series
#'   (default 100). It weights squared changes in the total's high-frequency
#'   adjustment ratios; larger values favor a smoother ratio path for the total.
#' @param w_comp Positive finite scalar or numeric vector of component weights
#'   (default 1). An unnamed scalar applies to every component. An unnamed
#'   vector must have one value per component, in sorted `meta.name` order. A
#'   named vector maps component `meta.name` values to weights; omitted
#'   components retain weight 1. Larger weights favor smoother high-frequency
#'   adjustment ratios.
#' @details The Denton endpoint minimises the weighted sum of squared changes in
#'   each series' ratio of balanced to original high-frequency values. `w_total`
#'   applies to the total series. `w_comp` applies to component series; a scalar
#'   is shared across components, an unnamed vector follows sorted `meta.name`,
#'   and a named vector overrides only the named components.
#' @param partial_period Treatment for incomplete low-frequency periods:
#'   `"extrapolate"` includes observed high-frequency periods and continues the
#'   ratio path; `"keep"` leaves incomplete low-frequency periods unchanged;
#'   `"drop"` removes eligible incomplete low-frequency periods. Defaults to
#'   `"drop"`.
#' @param keep_raw If `TRUE`, add raw high-frequency and low-frequency values to
#'   the result.
#'
#' @return A data frame with balanced values in `value.level` and
#'   `value.level_from_low`. The `balancing` attribute contains settings and
#'   before/after accounting diagnostics.
#'
#' @keywords internal
balance_temporal_tally_data <- function(
    tm,
    balance_weight = 1,
    total_group = "indicator",
    comp_group = "early_industry",
    w_total = 100,
    w_comp = 1,
    partial_period = c("drop", "extrapolate", "keep"),
    keep_raw = TRUE) {

  # Validate the table and the key fields before applying the variation guard.
  if (!is.data.frame(tm)) {
    stop("`tm` must be a data frame or tibble.", call. = FALSE)
  }
  required_columns <- c(
    "time", "meta.name", "meta.disaggregation_group", "meta.low_freq_time",
    "value.level", "value.level_from_low"
  )
  missing_columns <- setdiff(required_columns, names(tm))
  if (length(missing_columns) > 0L) {
    stop("Missing columns: ", paste(missing_columns, collapse = ", "), call. = FALSE)
  }

  # Ensure no columns vary within each group
  # (So that it works only on single meta.release_tag and single meta.price_basis)
  varying_cols <- tm |>
    dplyr::group_by(time, meta.name, meta.disaggregation_group) |>
    cols_causing_group_variation()

  if (length(varying_cols) > 0) {
    stop(
      "Unexpected variation within groups, caused by column(s): ",
      paste(varying_cols, collapse = ", "),
      call. = FALSE
    )
  }

  # Require the low-frequency benchmark field used by linked tally data.
  if (!"value.level_from_low" %in% names(tm)) {
    stop("`tm` must contain `value.level_from_low`.")
  }
  if (keep_raw && "value.level_from_low_raw" %in% names(tm)) {
    stop("`tm` already contains `value.level_from_low_raw`; rename it before balancing.")
  }

  # Validate the blend parameter and normalize the incomplete-period choice once.
  partial_period <- match.arg(partial_period)
  if (length(balance_weight) != 1L || !is.finite(balance_weight) ||
      balance_weight < 0 || balance_weight > 1) {
    stop("`balance_weight` must be one finite number between 0 and 1.")
  }

  # Calculate only the endpoint solution needed at 0 or 1. For an intermediate
  # weight, calculate both endpoints with the same options and row selection.
  denton <- if (balance_weight > 0) {
    ctbalance_denton_solution(
      tm, total_group, comp_group, w_total, w_comp, partial_period, keep_raw = TRUE
    )
  } else {
    NULL
  }
  min_change <- if (balance_weight < 1) {
    ctbalance_min_change_solution(
      tm, total_group, comp_group, partial_period, keep_raw = TRUE
    )
  } else {
    NULL
  }

  # At the endpoints, return the selected method directly. Between endpoints,
  # first confirm matching row panels, then linearly blend their values.
  if (balance_weight == 1) {
    out <- denton
  } else if (balance_weight == 0) {
    out <- min_change
  } else {
    row_keys <- c("time", "meta.name", "meta.disaggregation_group", "meta.low_freq_time")
    same_rows <- nrow(denton) == nrow(min_change) &&
      all(purrr::map_lgl(row_keys, function(nm) {
        identical(as.character(denton[[nm]]), as.character(min_change[[nm]]))
      }))
    if (!same_rows) {
      stop("The two balancing methods returned different row panels.")
    }

    # A convex combination retains the shared linear accounting constraints.
    out <- denton
    out$value.level <- balance_weight * denton$value.level +
      (1 - balance_weight) * min_change$value.level
    out$value.level_from_low <- balance_weight * denton$value.level_from_low +
      (1 - balance_weight) * min_change$value.level_from_low
  }

  # Remove the internal raw-value columns when the caller did not request them.
  if (!keep_raw) {
    out$value.level_raw <- NULL
    out$value.level_from_low_raw <- NULL
  }

  # Measure the balanced result using its low-frequency benchmark column.
  after <- ctbalance_check(out, total_group, comp_group)

  # Store the blend controls and the diagnostics from the returned values.
  endpoint <- if (!is.null(denton)) denton else min_change
  before <- attr(endpoint, "balancing")$before
  attr(out, "balancing") <- list(
    settings = list(method = "Denton/minimum-change solution blend",
                    balance_weight = balance_weight,
                    min_change_weight = 1 - balance_weight,
                    low_frequency_total_fixed = balance_weight == 1,
                    low_frequency_value_column = "value.level_from_low",
                    partial_period = partial_period,
                    denton = if (!is.null(denton)) attr(denton, "balancing")$settings else NULL,
                    min_change = if (!is.null(min_change)) attr(min_change, "balancing")$settings else NULL),
    before = before,
    after = after
  )
  out
}

#' Solve the fixed-low-frequency Denton endpoint
#'
#' @description Balance a complete high-frequency panel to its low-frequency
#'   benchmarks while enforcing cross-sectional additivity at each high period.
#' @param tm High-frequency linked tally data.
#' @param total_group,comp_group Disaggregation groups for total and components.
#' @param w_total,w_comp Positive Denton weights for the total and components.
#' @param partial_period Treatment for incomplete low-frequency periods.
#' @param keep_raw Whether original values are copied to raw columns.
#' @return Balanced data with a `balancing` attribute.
#' @keywords internal
ctbalance_denton_solution <- function(tm, total_group, comp_group,
                                      w_total, w_comp, partial_period,
                                      keep_raw = TRUE) {
  # Record the benchmark frequency ratio and validate the required data fields.
  partial_period <- match.arg(partial_period, c("drop", "extrapolate", "keep"))
  need <- c("time", "meta.name", "meta.disaggregation_group", "value.level",
            "meta.low_freq_time", "value.level_from_low")
  miss <- setdiff(need, names(tm))
  if (length(miss) > 0L) stop("Missing columns: ", paste(miss, collapse = ", "))
  periods_per_low <- ctbalance_periods_per_low(tm$time, tm$meta.low_freq_time)

  # Build a solver tibble with one row identifier and explicit high/low periods.
  d <- tm |>
    dplyr::mutate(.row = dplyr::row_number()) |>
    dplyr::filter(.data$meta.disaggregation_group %in% c(.env$total_group, .env$comp_group)) |>
    dplyr::transmute(
      .row,
      series = as.character(.data$meta.name),
      is_total = .data$meta.disaggregation_group == .env$total_group,
      high_period = .data$time,
      high_key = ctbalance_period_key(.data$time),
      low_period = as.character(.data$meta.low_freq_time),
      low_key = ctbalance_period_key(.data$meta.low_freq_time),
      high_value = as.numeric(.data$value.level),
      low_value = as.numeric(.data$value.level_from_low)
    )

  # Validate values and define the expected series panel for every high period.
  total_names <- unique(d$series[d$is_total])
  component_names <- sort(unique(d$series[!d$is_total]))
  if (length(total_names) != 1L || length(component_names) == 0L) {
    stop("Expected one total series and at least one component series.")
  }
  if (anyDuplicated(d[c("series", "high_key")])) {
    stop("Duplicate series-high-frequency-period rows.")
  }
  if (any(!is.finite(d$high_value)) || any(!is.finite(d$low_value))) {
    stop("High- and low-frequency values must be finite.")
  }
  series <- c(total_names, component_names)

  # Retain periods where each selected series occurs exactly once.
  complete_high_keys <- d |>
    dplyr::group_by(.data$high_key) |>
    dplyr::summarise(
      complete_panel = dplyr::n_distinct(.data$series) == length(.env$series) &&
        setequal(.data$series, .env$series),
      .groups = "drop"
    ) |>
    dplyr::filter(.data$complete_panel) |>
    dplyr::pull(.data$high_key)
  if (length(complete_high_keys) == 0L) {
    stop("No high-frequency period has a complete total-plus-components panel.")
  }
  d <- d |> dplyr::filter(.data$high_key %in% complete_high_keys)
  if (any(d$high_value == 0)) {
    stop("Proportional Denton cannot adjust zero values in a complete high-frequency panel; use `balance_weight = 0`.")
  }
  if (!is_continuous(unique(d$high_period))) {
    stop("The complete high-frequency panel has missing periods between observations.")
  }

  # Distinguish incomplete low periods from internal gaps using fiscal-period
  # continuity, which works with each period class's natural step size.
  low_period_panel <- d |>
    dplyr::distinct(.data$low_period, .data$low_key, .data$high_period) |>
    dplyr::group_by(.data$low_period, .data$low_key) |>
    dplyr::summarise(
      high_period_count = dplyr::n(),
      high_periods = list(.data$high_period),
      .groups = "drop"
    ) |>
    dplyr::mutate(
      high_periods_contiguous = purrr::map_lgl(.data$high_periods, is_continuous)
    )
  if (any(!low_period_panel$high_periods_contiguous)) {
    stop("High-frequency periods contain a gap within a low-frequency period.")
  }
  if (any(low_period_panel$high_period_count > periods_per_low)) {
    stop("A low-frequency period has more high-frequency periods than its frequency ratio allows.")
  }
  complete_low_periods <- low_period_panel |>
    dplyr::filter(.data$high_period_count == periods_per_low) |>
    dplyr::arrange(.data$low_key) |>
    dplyr::pull(.data$low_period)
  incomplete_low_periods <- low_period_panel |>
    dplyr::filter(.data$high_period_count < periods_per_low) |>
    dplyr::arrange(.data$low_key) |>
    dplyr::pull(.data$low_period)
  if (length(complete_low_periods) == 0L) {
    stop("No complete low-frequency period is available as a benchmark.")
  }

  # Ensure each series has one stable low-frequency benchmark per period.
  low_values <- d |>
    dplyr::distinct(.data$series, .data$is_total, .data$low_period, .data$low_value)
  if (anyDuplicated(low_values[c("series", "low_period")])) {
    stop("Low-frequency value is not constant within a series-low-frequency period.")
  }

  # Reconcile low-frequency components to their total. Use proportional scaling
  # when their signed sum is nonzero; use magnitude-weighted additive allocation
  # when positive and negative components cancel to zero.
  low_values <- low_values |>
    dplyr::group_by(.data$low_period) |>
    dplyr::mutate(
      n_total = sum(.data$is_total),
      total_value = sum(.data$low_value[.data$is_total]),
      component_sum = sum(.data$low_value[!.data$is_total]),
      component_abs_sum = sum(abs(.data$low_value[!.data$is_total])),
      component_count = sum(!.data$is_total),
      safe_component_sum = dplyr::if_else(.data$component_sum == 0, 1, .data$component_sum),
      low_value_balanced = dplyr::if_else(
        .data$is_total,
        .data$low_value,
        dplyr::if_else(
          .data$component_sum != 0,
          .data$low_value * .data$total_value / .data$safe_component_sum,
          .data$low_value + (.data$total_value - .data$component_sum) *
            dplyr::if_else(
              .data$component_abs_sum > 0,
              abs(.data$low_value) / .data$component_abs_sum,
              1 / .data$component_count
            )
        )
      )
    ) |>
    dplyr::ungroup()
  if (any(low_values$n_total != 1L)) {
    stop("Some low-frequency period has no (or multiple) total benchmarks.")
  }

  # Lay out high-frequency inputs and low-frequency benchmarks in matrices.
  high_keys <- sort(unique(d$high_key))
  P <- matrix(NA_real_, length(series), length(high_keys), dimnames = list(series, NULL))
  P[cbind(match(d$series, series), match(d$high_key, high_keys))] <- d$high_value
  if (anyNA(P)) stop("Internal high-frequency panel construction failed.")
  low_period_by_high <- d |>
    dplyr::distinct(.data$high_key, .data$low_period) |>
    dplyr::arrange(.data$high_key)
  if (anyDuplicated(low_period_by_high$high_key)) {
    stop("A high-frequency period maps to multiple low-frequency periods.")
  }
  low_period_of_high <- low_period_by_high$low_period
  B <- matrix(NA_real_, length(series), length(complete_low_periods),
              dimnames = list(series, complete_low_periods))
  low_benchmarks <- low_values |>
    dplyr::filter(.data$low_period %in% complete_low_periods)
  B[cbind(match(low_benchmarks$series, series),
          match(low_benchmarks$low_period, complete_low_periods))] <-
    low_benchmarks$low_value_balanced
  if (anyNA(B)) stop("Missing low-frequency benchmark for a complete period.")

  # Apply component weights by sorted series order or by explicit series name.
  if (length(w_total) != 1L || !is.numeric(w_total) ||
      !is.finite(w_total) || w_total <= 0) {
    stop("`w_total` must be one positive finite number.")
  }
  if (!is.numeric(w_comp) || length(w_comp) == 0L ||
      any(!is.finite(w_comp)) || any(w_comp <= 0)) {
    stop("`w_comp` must contain positive finite numeric weights.")
  }
  w <- purrr::set_names(rep(1, length(series)), series)
  component_weight_names <- names(w_comp)
  if (is.null(component_weight_names) ||
      all(!is.na(component_weight_names) & component_weight_names == "")) {
    if (length(w_comp) == 1L) {
      w[component_names] <- w_comp
    } else if (length(w_comp) == length(component_names)) {
      w[component_names] <- w_comp
    } else {
      stop("An unnamed `w_comp` must be scalar or have one value per component series.")
    }
  } else {
    if (anyNA(component_weight_names) || any(component_weight_names == "") ||
        anyDuplicated(component_weight_names)) {
      stop("Named `w_comp` must have unique, non-empty component series names.")
    }
    unknown_names <- setdiff(component_weight_names, component_names)
    if (length(unknown_names) > 0L) {
      stop("Unknown component name(s) in `w_comp`: ", paste(unknown_names, collapse = ", "))
    }
    w[component_weight_names] <- w_comp
  }
  w[total_names] <- w_total

  # Scale levels to keep the constrained Denton system numerically stable.
  scale <- mean(abs(P))
  X_balanced <- P
  solve_high <- if (partial_period == "extrapolate") {
    seq_along(high_keys)
  } else {
    which(low_period_of_high %in% complete_low_periods)
  }
  X_balanced[, solve_high] <- ctbalance_pfd_reconcile(
    P = P[, solve_high, drop = FALSE] / scale,
    low_period_id = ifelse(
      low_period_of_high[solve_high] %in% complete_low_periods,
      low_period_of_high[solve_high], NA_character_
    ),
    low_periods = complete_low_periods,
    bench = B / scale,
    w = w
  ) * scale

  # Map the solution back to original rows and apply the requested incomplete-
  # low-period policy; all rows outside the selected panel remain unchanged.
  out <- tm
  if (keep_raw) {
    out$value.level_raw <- tm$value.level
    out$value.level_from_low_raw <- tm$value.level_from_low
  }
  d$high_value_balanced <- X_balanced[
    cbind(match(d$series, series), match(d$high_key, high_keys))
  ]
  d$low_value_balanced <- low_values$low_value_balanced[
    match(paste(d$series, d$low_period), paste(low_values$series, low_values$low_period))
  ]
  if (partial_period == "keep") {
    keep_rows <- d$low_period %in% incomplete_low_periods
    d$high_value_balanced[keep_rows] <- d$high_value[keep_rows]
    d$low_value_balanced[keep_rows] <- d$low_value[keep_rows]
  }
  out$value.level[d$.row] <- d$high_value_balanced
  out$value.level_from_low[d$.row] <- d$low_value_balanced
  if (partial_period == "drop" && length(incomplete_low_periods) > 0L) {
    out <- out |>
      dplyr::filter(
        !(.data$meta.disaggregation_group %in% c(.env$total_group, .env$comp_group) &
            as.character(.data$meta.low_freq_time) %in% incomplete_low_periods)
      )
  }

  # Store settings and before/after diagnostics alongside the balanced table.
  attr(out, "balancing") <- list(
    settings = list(
      w = w,
      partial_period = partial_period,
      total_group = total_group,
      comp_group = comp_group,
      high_frequency = stats::frequency(tm$time, singular = TRUE),
      low_frequency = stats::frequency(tm$meta.low_freq_time, singular = TRUE),
      periods_per_low = periods_per_low,
      balanced_high_periods = length(complete_high_keys),
      complete_low_periods = complete_low_periods,
      incomplete_low_periods = incomplete_low_periods,
      untouched_rows = sum(tm$meta.disaggregation_group %in% c(total_group, comp_group)) - nrow(d)
    ),
    before = ctbalance_check(tm, total_group, comp_group),
    after = ctbalance_check(out, total_group, comp_group)
  )
  out
}

#' Solve the constrained high-frequency Denton adjustment ratios
#'
#' @description Apply weighted first-difference Denton ratios subject to
#'   low-frequency benchmarks and high-frequency cross-sectional constraints. Pivoted QR
#'   removes redundant constraints before solving the system.
#' @param P Matrix of original high-frequency levels, with series in rows.
#' @param low_period_id Low-frequency label for each high-frequency observation;
#'   `NA` marks unbenchmarked low-frequency periods.
#' @param low_periods Low-frequency periods with benchmarks.
#' @param bench Matrix of low-frequency benchmark levels, one row per series.
#' @param w Positive Denton weight for each series.
#' @return Adjusted high-frequency levels in the shape of `P`.
#' @keywords internal
ctbalance_pfd_reconcile <- function(P, low_period_id, low_periods, bench, w) {
  ns <- nrow(P); nt <- ncol(P); n <- ns * nt
  col_of <- function(k, t) (k - 1L) * nt + t
  D <- diff(diag(nt))
  Q <- kronecker(diag(w, ns), crossprod(D))

  low_match <- match(low_period_id, low_periods)
  missing_periods <- setdiff(low_periods, low_period_id)
  if (length(missing_periods)) {
    stop("No high-frequency observations found for benchmark period(s): ",
         paste(missing_periods, collapse = ", "), ".")
  }
  t_cells <- expand.grid(t = which(!is.na(low_match)), k = seq_len(ns))
  A_t <- matrix(0, ns * length(low_periods), n)
  t_rows <- (t_cells$k - 1L) * length(low_periods) + low_match[t_cells$t]
  A_t[cbind(t_rows, col_of(t_cells$k, t_cells$t))] <- P[cbind(t_cells$k, t_cells$t)]
  b_t <- as.vector(t(bench))
  A_c <- matrix(0, nt, n)
  c_cells <- expand.grid(t = seq_len(nt), k = seq_len(ns))
  A_c[cbind(c_cells$t, col_of(c_cells$k, c_cells$t))] <-
    ifelse(c_cells$k == 1L, 1, -1) * P[cbind(c_cells$k, c_cells$t)]
  A <- rbind(A_t, A_c); b <- c(b_t, numeric(nt))
  qa <- qr(t(A)); keep <- sort(qa$pivot[seq_len(qa$rank)])
  A <- A[keep, , drop = FALSE]; b <- b[keep]
  K <- rbind(cbind(Q, t(A)), cbind(A, matrix(0, nrow(A), nrow(A))))
  ans <- tryCatch(solve(K, c(numeric(n), b)), error = function(e)
    stop("Balancing system is singular or infeasible: ", conditionMessage(e)))
  ratios <- matrix(ans[seq_len(n)], ns, nt, byrow = TRUE)
  P * ratios
}

#' Convert fiscal periods to sortable numeric keys
#'
#' @description Use the package's fiscal-period `as.Date()` method to preserve
#'   its frequency-aware ordering. Keys are used for sorting and matching only;
#'   continuity is checked with `is_continuous()`.
#' @param x Fiscal-period values.
#' @return Numeric representations of period end dates in input order.
#' @keywords internal
ctbalance_period_key <- function(x) {
  as.Date(x) |> as.numeric()
}

#' Calculate the number of high-frequency periods in one low-frequency period
#'
#' @param high_time High-frequency fiscal-period vector.
#' @param low_time Low-frequency fiscal-period vector.
#' @return Positive integer frequency ratio.
#' @keywords internal
ctbalance_periods_per_low <- function(high_time, low_time) {
  # Read both frequencies from the fiscal-period class rather than assuming a
  # fixed number or type of high-frequency observations.
  high_frequency <- stats::frequency(high_time, singular = TRUE)
  low_frequency <- stats::frequency(low_time, singular = TRUE)
  months_per_period <- c(month = 1L, quarter = 3L, halfyear = 6L, year = 12L)

  if (is.na(high_frequency) || is.na(low_frequency) ||
      !high_frequency %in% names(months_per_period) ||
      !low_frequency %in% names(months_per_period)) {
    stop("High and low time columns must have recognized, single fiscal-period frequencies.")
  }

  # Divide each low-period duration by the high-period duration to get the ratio.
  ratio <- unname(months_per_period[[low_frequency]] / months_per_period[[high_frequency]])
  if (ratio < 1 || ratio != as.integer(ratio)) {
    stop("`meta.low_freq_time` must be lower frequency than or equal to `time`.")
  }
  as.integer(ratio)
}

#' Summarise cross-sectional and temporal discrepancies
#'
#' @param tm Linked tally data with high-frequency values and low-frequency benchmarks.
#' @param total_group,comp_group Group labels for the total and components.
#' @return A tibble of maximum absolute and percentage gaps by accounting check.
#' @keywords internal
ctbalance_check <- function(tm, total_group, comp_group) {
  # Filter to the identity under review and mark totals/components with opposite signs.
  x <- tibble::as_tibble(tm) |>
    dplyr::filter(meta.disaggregation_group %in% c(.env$total_group, .env$comp_group)) |>
    dplyr::mutate(sgn = dplyr::if_else(
      .data$meta.disaggregation_group == .env$total_group, 1, -1
    ))
  expected_n <- 1L + dplyr::n_distinct(x$meta.name[x$sgn < 0])
  # Check cross-sectional additivity separately at every high-frequency period.
  q_id <- x |>
    dplyr::group_by(meta.low_freq_time, time) |>
    dplyr::filter(dplyr::n_distinct(meta.name) == expected_n) |>
    dplyr::summarise(gap = sum(sgn * value.level),
                     pct = 100 * gap / sum(value.level[sgn > 0]), .groups = "drop") |>
    dplyr::mutate(check = "high-frequency: total - sum(components)")
  # Check cross-sectional additivity once per low-frequency period.
  a_id <- x |>
    dplyr::distinct(meta.low_freq_time, meta.name, sgn, value.level_from_low) |>
    dplyr::group_by(meta.low_freq_time) |>
    dplyr::filter(dplyr::n_distinct(meta.name) == expected_n) |>
    dplyr::summarise(gap = sum(sgn * value.level_from_low),
                     pct = 100 * gap / sum(value.level_from_low[sgn > 0]), .groups = "drop") |>
    dplyr::mutate(check = "low-frequency: total - sum(components)")
  # Include temporal sums only for complete and continuous low-frequency periods.
  periods_per_low <- ctbalance_periods_per_low(tm$time, tm$meta.low_freq_time)
  temp <- x |>
    dplyr::group_by(.data$meta.low_freq_time, .data$meta.name) |>
    dplyr::summarise(
      n_high_periods = dplyr::n_distinct(.data$time),
      high_periods = list(unique(.data$time)),
      high_value_sum = sum(.data$value.level),
      low_value = dplyr::first(.data$value.level_from_low),
      .groups = "drop"
    ) |>
    dplyr::mutate(
      high_periods_contiguous = purrr::map_lgl(.data$high_periods, is_continuous)
    ) |>
    dplyr::filter(
      .data$n_high_periods == periods_per_low,
      .data$high_periods_contiguous
    ) |>
    dplyr::mutate(
      gap = .data$high_value_sum - .data$low_value,
      pct = 100 * .data$gap / .data$low_value,
      check = "temporal: high-frequency sum - low-frequency value"
    )
  dplyr::bind_rows(
    dplyr::select(q_id, check, gap, pct),
    dplyr::select(a_id, check, gap, pct),
    dplyr::select(temp, check, gap, pct)
  ) |>
    dplyr::group_by(check) |>
    dplyr::summarise(n = dplyr::n(), max_abs_gap = max(abs(gap), na.rm = TRUE),
                     max_abs_pct = max(abs(pct), na.rm = TRUE), .groups = "drop")
}

#' Summarise level and growth-rate impacts of balancing
#'
#' @param bal Balanced data returned with `keep_raw = TRUE`.
#' @param by_low_frequency If `TRUE`, return one impact summary per
#'   `meta.name`, disaggregation group, and low-frequency period. If `FALSE`,
#'   return one summary per series and disaggregation group across all periods.
#' @return A tibble of maximum absolute level, high-frequency growth, and
#'   low-frequency growth impacts, with `meta.low_freq_time` included when
#'   `by_low_frequency = TRUE`.
#' @keywords internal
ctbalance_impact <- function(bal, by_low_frequency = FALSE) {
  if (!("value.level_raw" %in% names(bal))) stop("Run balance_temporal_tally_data(..., keep_raw = TRUE).")

  # Select the columns that define one summary row.
  summary_by <- c("meta.name", "meta.disaggregation_group")
  if (by_low_frequency) {
    summary_by <- c(summary_by, "meta.low_freq_time")
  }

  # Compare growth between consecutive high-frequency observations.
  high_impact <- bal |>
    dplyr::mutate(.high_key = ctbalance_period_key(.data$time)) |>
    dplyr::arrange(.data$meta.name, .data$meta.disaggregation_group, .data$.high_key) |>
    dplyr::group_by(.data$meta.name, .data$meta.disaggregation_group) |>
    dplyr::mutate(
      value.level_change_pct = 100 * (.data$value.level / .data$value.level_raw - 1),
      value.high_growth_change_pp = 100 * (
        .data$value.level / dplyr::lag(.data$value.level) -
          .data$value.level_raw / dplyr::lag(.data$value.level_raw)
      )
    ) |>
    dplyr::ungroup() |>
    dplyr::group_by(dplyr::across(dplyr::all_of(summary_by))) |>
    dplyr::summarise(
      value.max_abs_level_change_pct = max(abs(.data$value.level_change_pct), na.rm = TRUE),
      value.max_abs_high_growth_change_pp = if (all(is.na(.data$value.high_growth_change_pp))) {
        NA_real_
      } else {
        max(abs(.data$value.high_growth_change_pp), na.rm = TRUE)
      },
      .groups = "drop"
    )

  # Compare low-frequency growth once per unique benchmark period.
  low_impact <- bal |>
    dplyr::distinct(
      .data$meta.name, .data$meta.disaggregation_group, .data$meta.low_freq_time,
      .data$value.level_from_low, .data$value.level_from_low_raw
    ) |>
    dplyr::mutate(.low_key = ctbalance_period_key(.data$meta.low_freq_time)) |>
    dplyr::arrange(.data$meta.name, .data$meta.disaggregation_group, .data$.low_key) |>
    dplyr::group_by(.data$meta.name, .data$meta.disaggregation_group) |>
    dplyr::mutate(
      value.low_growth_change_pp = 100 * (
        .data$value.level_from_low / dplyr::lag(.data$value.level_from_low) -
          .data$value.level_from_low_raw / dplyr::lag(.data$value.level_from_low_raw)
      )
    ) |>
    dplyr::ungroup() |>
    dplyr::group_by(dplyr::across(dplyr::all_of(summary_by))) |>
    dplyr::summarise(
      value.max_abs_low_growth_change_pp = if (all(is.na(.data$value.low_growth_change_pp))) {
        NA_real_
      } else {
        max(abs(.data$value.low_growth_change_pp), na.rm = TRUE)
      },
      .groups = "drop"
    )

  dplyr::left_join(
    high_impact, low_impact,
    by = summary_by
  ) |>
    dplyr::arrange(dplyr::desc(.data$value.max_abs_level_change_pct))
}

#' Solve the minimum-change balancing endpoint
#'
#' @description Minimise the unweighted sum of squared changes to high-frequency
#'   cells and unique low-frequency cells jointly, subject to temporal and
#'   cross-sectional additivity constraints.
#' @param tm High-frequency linked tally data.
#' @param total_group,comp_group Group labels for the total and components.
#' @param partial_period Incomplete low-frequency period treatment.
#' @param keep_raw Whether to copy original values to raw columns.
#' @return Balanced data with a `balancing` attribute.
#' @keywords internal
ctbalance_min_change_solution <- function(tm, total_group, comp_group,
                                          partial_period, keep_raw = TRUE) {
  # Read the linked frequencies and check required input fields.
  partial_period <- match.arg(partial_period, c("drop", "extrapolate", "keep"))
  need <- c("time", "meta.name", "meta.disaggregation_group", "value.level",
            "meta.low_freq_time", "value.level_from_low")
  miss <- setdiff(need, names(tm))
  if (length(miss) > 0L) stop("Missing columns: ", paste(miss, collapse = ", "))
  periods_per_low <- ctbalance_periods_per_low(tm$time, tm$meta.low_freq_time)

  # Make an explicit, tidy solver panel while retaining source row positions.
  d <- tm |>
    dplyr::mutate(.row = dplyr::row_number()) |>
    dplyr::filter(.data$meta.disaggregation_group %in% c(.env$total_group, .env$comp_group)) |>
    dplyr::transmute(
      .row,
      series = as.character(.data$meta.name),
      is_total = .data$meta.disaggregation_group == .env$total_group,
      high_period = .data$time,
      high_key = ctbalance_period_key(.data$time),
      low_period = as.character(.data$meta.low_freq_time),
      low_key = ctbalance_period_key(.data$meta.low_freq_time),
      high_value = as.numeric(.data$value.level),
      low_value = as.numeric(.data$value.level_from_low)
    )

  # Define the series panel and reject duplicate or non-finite observations.
  total_names <- unique(d$series[d$is_total])
  component_names <- sort(unique(d$series[!d$is_total]))
  if (length(total_names) != 1L || length(component_names) == 0L) {
    stop("Expected one total series and at least one component series.")
  }
  if (anyDuplicated(d[c("series", "high_key")])) {
    stop("Duplicate series-high-frequency-period rows.")
  }
  if (any(!is.finite(d$high_value)) || any(!is.finite(d$low_value))) {
    stop("High- and low-frequency values must be finite.")
  }
  series <- c(total_names, component_names)

  # Keep complete cross-sectional panels and detect gaps with fiscal_period logic.
  complete_high_keys <- d |>
    dplyr::group_by(.data$high_key) |>
    dplyr::summarise(
      complete_panel = dplyr::n_distinct(.data$series) == length(.env$series) &&
        setequal(.data$series, .env$series),
      .groups = "drop"
    ) |>
    dplyr::filter(.data$complete_panel) |>
    dplyr::pull(.data$high_key)
  if (length(complete_high_keys) == 0L) {
    stop("No high-frequency period has a complete total-plus-components panel.")
  }
  d <- d |> dplyr::filter(.data$high_key %in% complete_high_keys)
  if (!is_continuous(unique(d$high_period))) {
    stop("The complete high-frequency panel has missing periods between observations.")
  }
  low_period_panel <- d |>
    dplyr::distinct(.data$low_period, .data$low_key, .data$high_period) |>
    dplyr::group_by(.data$low_period, .data$low_key) |>
    dplyr::summarise(
      high_period_count = dplyr::n(),
      high_periods = list(.data$high_period),
      .groups = "drop"
    ) |>
    dplyr::mutate(
      high_periods_contiguous = purrr::map_lgl(.data$high_periods, is_continuous)
    )
  if (any(!low_period_panel$high_periods_contiguous)) {
    stop("High-frequency periods contain a gap within a low-frequency period.")
  }
  if (any(low_period_panel$high_period_count > periods_per_low)) {
    stop("A low-frequency period has more high-frequency periods than its frequency ratio allows.")
  }
  complete_low_periods <- low_period_panel |>
    dplyr::filter(.data$high_period_count == periods_per_low) |>
    dplyr::arrange(.data$low_key) |>
    dplyr::pull(.data$low_period)
  incomplete_low_periods <- low_period_panel |>
    dplyr::filter(.data$high_period_count < periods_per_low) |>
    dplyr::arrange(.data$low_key) |>
    dplyr::pull(.data$low_period)
  if (length(complete_low_periods) == 0L) {
    stop("No complete low-frequency period is available as a benchmark.")
  }

  # Determine which low-period cells participate in the minimum-change solve.
  solve_low_periods <- if (partial_period == "extrapolate") {
    low_period_panel |> dplyr::arrange(.data$low_key) |> dplyr::pull(.data$low_period)
  } else {
    complete_low_periods
  }
  solve_data <- d |> dplyr::filter(.data$low_period %in% solve_low_periods)
  high_keys <- sort(unique(solve_data$high_key))
  low_period_order <- low_period_panel |>
    dplyr::filter(.data$low_period %in% solve_low_periods) |>
    dplyr::arrange(.data$low_key) |>
    dplyr::pull(.data$low_period)
  n_series <- length(series)
  n_high <- length(high_keys)
  n_low <- length(low_period_order)

  # Store each original high and low value once in the objective vector.
  low_values <- solve_data |>
    dplyr::distinct(.data$series, .data$is_total, .data$low_period, .data$low_key, .data$low_value)
  if (anyDuplicated(low_values[c("series", "low_period")])) {
    stop("Low-frequency value is not constant within a series-low-frequency period.")
  }
  A0 <- matrix(NA_real_, n_series, n_low, dimnames = list(series, low_period_order))
  A0[cbind(match(low_values$series, series), match(low_values$low_period, low_period_order))] <- low_values$low_value
  if (anyNA(A0)) {
    missing_cells <- which(is.na(A0), arr.ind = TRUE)
    stop(
      "Missing low-frequency value(s) for ",
      paste(series[missing_cells[, 1]], low_period_order[missing_cells[, 2]], collapse = "; "),
      "."
    )
  }
  P0 <- matrix(NA_real_, n_series, n_high, dimnames = list(series, NULL))
  P0[cbind(match(solve_data$series, series), match(solve_data$high_key, high_keys))] <-
    solve_data$high_value
  if (anyNA(P0)) stop("Internal high-frequency panel construction failed.")
  low_period_by_high <- solve_data |>
    dplyr::distinct(.data$high_key, .data$low_period) |>
    dplyr::arrange(.data$high_key)
  if (anyDuplicated(low_period_by_high$high_key)) {
    stop("A high-frequency period maps to multiple low-frequency periods.")
  }
  low_period_of_high <- low_period_by_high$low_period

  # x has high-frequency cells and unique low-frequency cells, each once.
  high_index <- function(series_index, period_index) {
    (series_index - 1L) * n_high + period_index
  }
  low_index <- function(series_index, period_index) {
    n_series * n_high + (series_index - 1L) * n_low + period_index
  }
  n_variables <- n_series * n_high + n_series * n_low
  x_original <- c(as.vector(t(P0)), as.vector(t(A0)))

  # Sum every complete high-frequency sequence to its low-frequency cell.
  temporal_low_periods <- intersect(complete_low_periods, solve_low_periods)
  A_temporal <- matrix(0, n_series * length(temporal_low_periods), n_variables)
  n_temporal_periods <- length(temporal_low_periods)
  high_cells <- expand.grid(
    high = which(low_period_of_high %in% temporal_low_periods),
    series = seq_len(n_series)
  )
  temporal_rows <- (high_cells$series - 1L) * n_temporal_periods +
    match(low_period_of_high[high_cells$high], temporal_low_periods)
  A_temporal[cbind(temporal_rows, high_index(high_cells$series, high_cells$high))] <- 1
  low_cells <- expand.grid(period = seq_len(n_temporal_periods), series = seq_len(n_series))
  temporal_low_indices <- match(temporal_low_periods, low_period_order)
  A_temporal[cbind(
    (low_cells$series - 1L) * n_temporal_periods + low_cells$period,
    low_index(low_cells$series, temporal_low_indices[low_cells$period])
  )] <- -1

  # Enforce cross-sectional identities at every high and low period.
  A_high <- matrix(0, n_high, n_variables)
  high_cells <- expand.grid(high = seq_len(n_high), series = seq_len(n_series))
  A_high[cbind(high_cells$high, high_index(high_cells$series, high_cells$high))] <-
    ifelse(high_cells$series == 1L, 1, -1)
  A_low <- matrix(0, n_low, n_variables)
  low_cells <- expand.grid(period = seq_len(n_low), series = seq_len(n_series))
  A_low[cbind(low_cells$period, low_index(low_cells$series, low_cells$period))] <-
    ifelse(low_cells$series == 1L, 1, -1)
  A <- rbind(A_temporal, A_high, A_low)

  # Remove redundant constraints before projecting onto the balanced space.
  qr_constraints <- qr(t(A))
  keep_constraints <- sort(qr_constraints$pivot[seq_len(qr_constraints$rank)])
  A <- A[keep_constraints, , drop = FALSE]
  K <- rbind(
    cbind(diag(n_variables), t(A)),
    cbind(A, matrix(0, nrow(A), nrow(A)))
  )
  solution <- tryCatch(
    solve(K, c(x_original, rep(0, nrow(A)))),
    error = function(e) stop("Minimum-change balancing system is singular: ", conditionMessage(e))
  )
  x_balanced <- solution[seq_len(n_variables)]
  P_balanced <- matrix(x_balanced[seq_len(n_series * n_high)], n_series, n_high, byrow = TRUE)
  A_balanced <- matrix(
    x_balanced[n_series * n_high + seq_len(n_series * n_low)],
    n_series, n_low, byrow = TRUE
  )

  # Write adjusted values back, retaining raw columns and unselected rows.
  out <- tm
  if (keep_raw) {
    out$value.level_raw <- tm$value.level
    out$value.level_from_low_raw <- tm$value.level_from_low
  }
  solve_data$high_value_balanced <- P_balanced[
    cbind(match(solve_data$series, series), match(solve_data$high_key, high_keys))
  ]
  solve_data$low_value_balanced <- A_balanced[
    cbind(match(solve_data$series, series), match(solve_data$low_period, low_period_order))
  ]
  out$value.level[solve_data$.row] <- solve_data$high_value_balanced
  out$value.level_from_low[solve_data$.row] <- solve_data$low_value_balanced

  # Drop incomplete low periods only when requested by the caller.
  if (partial_period == "drop" && length(incomplete_low_periods) > 0L) {
    out <- out |>
      dplyr::filter(
        !(.data$meta.disaggregation_group %in% c(.env$total_group, .env$comp_group) &
            as.character(.data$meta.low_freq_time) %in% incomplete_low_periods)
      )
  }

  # Return the objective value and diagnostics for auditability.
  attr(out, "balancing") <- list(
    settings = list(
      objective = "minimize unweighted sum of squared cell changes",
      sum_squared_change = sum((x_balanced - x_original)^2),
      low_frequency_total_fixed = FALSE,
      partial_period = partial_period,
      total_group = total_group,
      comp_group = comp_group,
      balanced_high_periods = length(complete_high_keys),
      complete_low_periods = complete_low_periods,
      incomplete_low_periods = incomplete_low_periods,
      untouched_rows = sum(tm$meta.disaggregation_group %in% c(total_group, comp_group)) -
        nrow(solve_data)
    ),
    before = ctbalance_check(tm, total_group, comp_group),
    after = ctbalance_check(out, total_group, comp_group)
  )
  out
}




# ctbalance_check using temporal and cross sectional discrepancy
#  * here tl is output of get_temporal_tally_data using to_lower_frequency = false (to higher frequency)
ctbalance_check_self_method <- function(tl){

  # Input Validation

  hf_tally_cols <- c(
    "time", "value.level", "meta.release_tag", "meta.price_basis",
    "meta.name", "meta.disaggregation_group", "meta.low_freq_time",
    "value.level_from_low"
  )

  is_hf_tally <- is.data.frame(tl) && all(hf_tally_cols %in% names(tl)) &&
    (length(unique(tl[["time"]]))>length(unique(tl[["meta.low_freq_time"]])))

  if (!is_hf_tally) {
    stop(
      "Invalid input!",
      call. = FALSE
    )
  }

  # Check
  temporal_delta <- compute_temporal_discrepancy(tl, check_it = TRUE)

  for_a_freq_dat <- function(tld) {
    cross_delta <- tld |> aggregate(type = "discrepancy")

    cross_delta_only <- cross_delta |>
      attach_parent(parent_disaggregation_layer = "indicator") |>
      compute_metric(share_pct = TRUE) |>
      dplyr::filter(meta.name=="discrepancy") |>
      dplyr::group_by(time, meta.release_tag, meta.price_basis, meta.name, meta.disaggregation_group) |>
      dplyr::summarise(value.level_disc = value.level[1], value.level_disc_share_pct = value.share_pct[1], .groups = "drop")

    m0 <- cross_delta_only$value.level_disc_share_pct |> abs()

    list(
      score_1 = mean(m0),
      score_2 = mean(m0>1),
      data = cross_delta_only
    )
  }

  tl_hf <- tl |> dplyr::select(time, value.level, meta.release_tag, meta.price_basis, meta.name, meta.disaggregation_group) |>
    dplyr::distinct()

  tl_lf <- tl |> dplyr::select(time = meta.low_freq_time, value.level_from_low, meta.release_tag, meta.price_basis, meta.name, meta.disaggregation_group) |>
    dplyr::group_by(time, meta.release_tag, meta.price_basis, meta.name, meta.disaggregation_group) |>
    dplyr::summarise(value.level = value.level_from_low[1], .groups = "drop")

  d_hf <- for_a_freq_dat(tl_hf)
  d_lf <- for_a_freq_dat(tl_lf)

  report <- list()

  report$temporal_diagnostics <- temporal_delta[c("score_1", "score_2", "is_temporally_balanced")]

  # or sectoral
  report$cross_sectional_diagnostics <- list(
    hf = d_hf[c("score_1", "score_2")],
    lf = d_lf[c("score_1", "score_2")],
    overall = (d_hf$score_1+d_hf$score_2+d_lf$score_1+d_lf$score_1)/4
  )

  report$overall_score <- (report$temporal_diagnostics$score_1+report$temporal_diagnostics$score_2 + report$cross_sectional_diagnostics$overall)/3

  report$overall_score <- round(report$overall_score, 3)

  report$is_balanced <- report$overall_score==0

  report
}

