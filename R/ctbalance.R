# Cross-sectional and temporal balancing for IndiaTS tally data.
#
# `balance_temporal_tally_data()` is the only entry point intended for use by other package
# functions. The `ctbalance_*()` functions below are documented internal
# helpers. They solve the fixed-annual Denton endpoint, the minimum-change
# endpoint, diagnostics, and the constraints used by those endpoints.

#' Reconcile a temporally linked tally data frame
#'
#' @description
#' Balance quarterly values against annual values and enforce the cross-sectional
#' identity between one total series and its component series. Annual GVA remains
#' fixed when `balance_weight = 1`, which is the default. Lower weights blend in a
#' minimum-change solution that permits annual values, including annual GVA, to move.
#'
#' @param tm A quarterly-layout data frame of temporally linked tally data. It
#'   must contain `time`, `meta.name`, `meta.disaggregation_group`,
#'   `meta.low_freq_time`, quarterly `value.level`, and annual
#'   `value.level_from_low`.
#' @param balance_weight Numeric value between 0 and 1. A value of 1 selects the
#'   Denton solution with fixed annual total; 0 selects the minimum-change
#'   solution; intermediate values linearly blend both solutions.
#' @param total_group,comp_group Disaggregation groups identifying the total and
#'   its components.
#' @param w_total,w_comp Denton path weights. Larger values make quarterly ratio
#'   movements more costly for the corresponding total or component series.
#' @param partial_year Treatment for incomplete fiscal years: `"extrapolate"`
#'   balances their cross-section and carries the ratio path; `"keep"` leaves
#'   incomplete-year rows unchanged; `"drop"` removes eligible incomplete-year rows.
#' @param keep_raw If `TRUE`, add raw quarterly and annual values to the result.
#'
#' @return A data frame with balanced values in the same annual value column
#'   supplied in `tm`. The `balancing` attribute contains settings and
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
    partial_year = c("extrapolate", "keep", "drop"),
    keep_raw = TRUE) {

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

  # Require the annual benchmark field used by linked tally data.
  if (!"value.level_from_low" %in% names(tm)) {
    stop("`tm` must contain `value.level_from_low`.")
  }
  if (keep_raw && "value.level_from_low_raw" %in% names(tm)) {
    stop("`tm` already contains `value.level_from_low_raw`; rename it before balancing.")
  }

  # Validate the blend parameter and normalize the partial-year choice once.
  partial_year <- match.arg(partial_year)
  if (length(balance_weight) != 1L || !is.finite(balance_weight) ||
      balance_weight < 0 || balance_weight > 1) {
    stop("`balance_weight` must be one finite number between 0 and 1.")
  }

  # Calculate only the endpoint solution needed at 0 or 1. For an intermediate
  # weight, calculate both endpoints with the same options and row selection.
  denton <- if (balance_weight > 0) {
    ctbalance_denton_solution(
      tm, total_group, comp_group, w_total, w_comp, partial_year, keep_raw = TRUE
    )
  } else {
    NULL
  }
  min_change <- if (balance_weight < 1) {
    ctbalance_min_change_solution(
      tm, total_group, comp_group, partial_year, keep_raw = TRUE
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
      all(vapply(row_keys, function(nm) {
        identical(as.character(denton[[nm]]), as.character(min_change[[nm]]))
      }, logical(1)))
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

  # Measure the balanced result using its annual benchmark column.
  after <- ctbalance_check(out, total_group, comp_group)

  # Store the blend controls and the diagnostics from the returned values.
  endpoint <- if (!is.null(denton)) denton else min_change
  before <- attr(endpoint, "balancing")$before
  attr(out, "balancing") <- list(
    settings = list(method = "Denton/minimum-change solution blend",
                    balance_weight = balance_weight,
                    min_change_weight = 1 - balance_weight,
                    annual_total_fixed = balance_weight == 1,
                    annual_value_column = "value.level_from_low",
                    partial_year = partial_year,
                    denton = if (!is.null(denton)) attr(denton, "balancing")$settings else NULL,
                    min_change = if (!is.null(min_change)) attr(min_change, "balancing")$settings else NULL),
    before = before,
    after = after
  )
  out
}

#' Solve the fixed-annual Denton endpoint for `balance_temporal_tally_data()`
#'
#' @description Prepare an eligible panel, prorate annual components to the
#'   fixed annual total, and solve all quarterly adjustment ratios together.
#' @param tm Internal data frame using `value.level_from_low` for annual values.
#' @param total_group,comp_group Total and component groups.
#' @param w_total,w_comp Denton path weights for the total and components.
#' @param partial_year Incomplete-year handling passed from `balance_temporal_tally_data()`.
#' @param keep_raw Whether original values are copied to raw columns.
#' @return A balanced data frame with a `balancing` attribute.
#' @keywords internal
ctbalance_denton_solution <- function(tm,
                                      total_group = "indicator",
                                      comp_group = "early_industry",
                                      w_total = 100,
                                      w_comp = 1,
                                      partial_year = c("extrapolate", "keep", "drop"),
                                      keep_raw = TRUE) {
  partial_year <- match.arg(partial_year)
  need <- c("time", "meta.name", "meta.disaggregation_group", "value.level",
            "meta.low_freq_time", "value.level_from_low")
  miss <- setdiff(need, names(tm))
  if (length(miss)) stop("Missing columns: ", paste(miss, collapse = ", "))

  # Limit the solver panel to the requested total and component series.
  use <- tm$meta.disaggregation_group %in% c(total_group, comp_group)
  d <- tibble::tibble(
    .row = which(use), series = as.character(tm$meta.name[use]),
    is_tot = tm$meta.disaggregation_group[use] == total_group,
    tkey = ctbalance_period_key(tm$time[use]),
    year = as.character(tm$meta.low_freq_time[use]),
    q = as.numeric(tm$value.level[use]), a = as.numeric(tm$value.level_from_low[use])
  )
  tot_name <- unique(d$series[d$is_tot])
  # Check that the selected series form a unique, finite, positive Denton panel.
  if (length(tot_name) != 1L) stop("Expected exactly one total series in group '", total_group, "'.")
  if (anyDuplicated(d[c("series", "tkey")])) stop("Duplicate series-quarter rows.")
  if (any(!is.finite(d$q)) || any(!is.finite(d$a))) stop("Quarterly and annual values must be finite.")
  if (any(d$q <= 0)) stop("Proportional Denton balancing requires strictly positive quarterly values.")

  # Quarter eligibility is determined by actual panel coverage. Ineligible
  # rows (for example early GVA-only years) stay in the returned table raw.
  comp_names <- sort(unique(d$series[!d$is_tot]))
  if (length(comp_names) < 1L) stop("No component series found.")
  expected <- c(tot_name, comp_names)
  # A quarter is eligible only if every selected series is represented once.
  by_time <- split(d$series, d$tkey)
  eligible_keys <- as.numeric(names(by_time)[vapply(by_time, function(z)
    length(unique(z)) == length(expected) && setequal(z, expected), logical(1))])
  if (!length(eligible_keys)) stop("No quarter has a complete total-plus-components panel.")
  d_use <- d[d$tkey %in% eligible_keys, , drop = FALSE]

  # Require a contiguous, fiscal-year quarter sequence within each eligible
  # year. A partial latest year is supported; isolated missing quarters are not.
  year_keys <- split(d_use$tkey, d_use$year)
  bad_years <- names(year_keys)[purrr::map_lgl(year_keys, function(ky) {
    ky <- sort(unique(ky))
    length(ky) > 4L || (length(ky) > 1L && any(diff(ky) != 1))
  })]
  if (length(bad_years))
    stop("Eligible quarters are not contiguous in fiscal year(s): ",
         paste(bad_years, collapse = ", "), ".")

  # Annual values must be constant within series-year and available for every
  # complete year. Keep IDs as character labels to avoid accidental reordering.
  ann <- d_use |>
    dplyr::distinct(series, is_tot, year, a)
  # Identify full versus partial fiscal years before building annual constraints.
  if (anyDuplicated(ann[c("series", "year")])) stop("Annual value is not constant within a series-year.")
  quarter_count <- vapply(split(d_use$tkey, d_use$year), function(z)
    length(unique(z)), integer(1))
  full_years <- names(quarter_count)[quarter_count == 4L]
  part_years <- names(quarter_count)[quarter_count < 4L]
  if (!length(full_years)) stop("No complete year to benchmark to.")

  ann <- ann |>
    dplyr::group_by(year) |>
    dplyr::mutate(
      n_tot = sum(is_tot),
      a_bal = dplyr::if_else(is_tot, a, a * sum(a[is_tot]) / sum(a[!is_tot]))
    ) |>
    dplyr::ungroup()
  if (any(ann$n_tot != 1L)) stop("Some year has no (or several) annual totals.")
  if (any(ann$year %in% full_years & is.na(ann$a_bal))) stop("Missing annual benchmark.")

  # Lay quarterly levels and annual benchmarks into consistently ordered matrices.
  series_lv <- c(tot_name, comp_names)
  tk <- sort(unique(d_use$tkey))
  P <- matrix(NA_real_, length(series_lv), length(tk), dimnames = list(series_lv, NULL))
  P[cbind(match(d_use$series, series_lv), match(d_use$tkey, tk))] <- d_use$q
  if (anyNA(P)) stop("Internal panel construction failed.")
  year_of_t <- d_use$year[match(tk, d_use$tkey)]
  if (anyNA(year_of_t)) stop("Each quarter must map to exactly one annual period.")

  solve_t <- if (partial_year == "extrapolate") seq_along(tk) else which(year_of_t %in% full_years)
  B <- matrix(NA_real_, length(series_lv), length(full_years), dimnames = list(series_lv, full_years))
  ab <- ann[ann$year %in% full_years, ]
  B[cbind(match(ab$series, series_lv), match(ab$year, full_years))] <- ab$a_bal
  if (anyNA(B)) stop("Missing annual value for a series in a complete year.")

  w <- rep(1, length(series_lv)); names(w) <- series_lv
  if (is.null(names(w_comp))) w[comp_names] <- rep_len(w_comp, length(comp_names))
  else w[intersect(names(w_comp), comp_names)] <- w_comp[intersect(names(w_comp), comp_names)]
  w[tot_name] <- w_total
  if (any(!is.finite(w)) || any(w <= 0)) stop("All Denton weights must be positive and finite.")

  # Scale the system for numerical stability, solve, then restore original units.
  scale <- mean(abs(P))
  X_bal <- P
  X_bal[, solve_t] <- ctbalance_pfd_reconcile(
    P = P[, solve_t, drop = FALSE] / scale,
    year_id = ifelse(year_of_t[solve_t] %in% full_years, year_of_t[solve_t], NA_character_),
    years = full_years, bench = B / scale, w = w
  ) * scale

  # Write adjusted rows back; unmatched panel rows and non-target groups are
  # retained unchanged. Partial-year annual sector figures are pro-rated only
  # in extrapolate mode.
  out <- tm
  if (keep_raw) {
    out$value.level_raw <- tm$value.level
    out$value.level_from_low_raw <- tm$value.level_from_low
  }
  row_idx <- d_use$.row
  d_use$q_bal <- X_bal[cbind(match(d_use$series, series_lv), match(d_use$tkey, tk))]
  d_use$a_bal <- ann$a_bal[match(paste(d_use$series, d_use$year), paste(ann$series, ann$year))]
  if (partial_year == "keep") {
    p <- d_use$year %in% part_years
    d_use$q_bal[p] <- d_use$q[p]; d_use$a_bal[p] <- d_use$a[p]
  }
  out$value.level[d_use$.row] <- d_use$q_bal
  out$value.level_from_low[d_use$.row] <- d_use$a_bal
  if (partial_year == "drop" && length(part_years))
    out <- out[!(out$meta.disaggregation_group %in% c(total_group, comp_group) &
                   as.character(out$meta.low_freq_time) %in% part_years &
                   ctbalance_period_key(out$time) %in% eligible_keys), , drop = FALSE]

  attr(out, "balancing") <- list(
    settings = list(w = w, partial_year = partial_year, total_group = total_group,
                    comp_group = comp_group, balanced_quarters = length(eligible_keys),
                    partial_years = part_years,
                    untouched_rows = sum(use) - nrow(d_use)),
    before = ctbalance_check(tm, total_group, comp_group),
    after = ctbalance_check(out, total_group, comp_group)
  )
  out
}

#' Solve the constrained Denton adjustment ratios
#'
#' @description Apply weighted first-difference Denton ratios subject to annual
#'   benchmark and quarterly cross-sectional additivity constraints. Pivoted QR
#'   removes redundant constraints before solving the system.
#' @param P Matrix of original quarterly levels, with series in rows.
#' @param year_id Fiscal-year label for each quarter; `NA` marks unbenchmarked quarters.
#' @param years Fiscal years with annual benchmarks.
#' @param bench Matrix of annual benchmark levels, one row per series.
#' @param w Positive Denton weight for each series.
#' @return Adjusted quarterly levels in the shape of `P`.
#' @keywords internal
ctbalance_pfd_reconcile <- function(P, year_id, years, bench, w) {
  ns <- nrow(P); nt <- ncol(P); n <- ns * nt
  col_of <- function(k, t) (k - 1L) * nt + t
  D <- diff(diag(nt))
  Q <- kronecker(diag(w, ns), crossprod(D))

  year_match <- match(year_id, years)
  missing_years <- setdiff(years, year_id)
  if (length(missing_years))
    stop("No quarters found for benchmark year(s): ", paste(missing_years, collapse = ", "), ".")
  t_cells <- expand.grid(t = which(!is.na(year_match)), k = seq_len(ns))
  A_t <- matrix(0, ns * length(years), n)
  t_rows <- (t_cells$k - 1L) * length(years) + year_match[t_cells$t]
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

#' Convert supported quarterly labels to sortable period keys
#'
#' @param x Quarterly date values or labels such as `"Q1:2011-12"`.
#' @return Numeric period keys in input order.
#' @keywords internal
ctbalance_period_key <- function(x) {
  s <- as.character(x)
  m <- regmatches(s, regexec("^Q([1-4]):(\\d{4})", s))
  if (all(lengths(m) == 3L))
    return(vapply(m, function(z) as.numeric(z[3]) * 4 + as.numeric(z[2]) - 1, numeric(1)))
  k <- tryCatch(suppressWarnings(as.numeric(as.Date(x))), error = function(e) NULL)
  if (!is.null(k) && length(k) == length(x) && !anyNA(k)) return(k)
  stop("Cannot order `time`; expected fscl_prd dates or labels like 'Q1:2011-12'.")
}

#' Summarise accounting discrepancies in a linked tally table
#'
#' @param tm Linked tally data with quarterly values and annual benchmarks.
#' @param total_group,comp_group Group labels for the total and components.
#' @return A tibble of maximum absolute and percentage gaps by accounting check.
#' @keywords internal
ctbalance_check <- function(tm, total_group = "indicator", comp_group = "early_industry") {
  x <- tibble::as_tibble(tm) |>
    dplyr::filter(meta.disaggregation_group %in% c(total_group, comp_group)) |>
    dplyr::mutate(sgn = dplyr::if_else(meta.disaggregation_group == total_group, 1, -1))
  expected_n <- 1L + dplyr::n_distinct(x$meta.name[x$sgn < 0])
  q_id <- x |>
    dplyr::group_by(meta.low_freq_time, time) |>
    dplyr::filter(dplyr::n_distinct(meta.name) == expected_n) |>
    dplyr::summarise(gap = sum(sgn * value.level),
                     pct = 100 * gap / sum(value.level[sgn > 0]), .groups = "drop") |>
    dplyr::mutate(check = "quarterly: total - sum(components)")
  a_id <- x |>
    dplyr::distinct(meta.low_freq_time, meta.name, sgn, value.level_from_low) |>
    dplyr::group_by(meta.low_freq_time) |>
    dplyr::filter(dplyr::n_distinct(meta.name) == expected_n) |>
    dplyr::summarise(gap = sum(sgn * value.level_from_low),
                     pct = 100 * gap / sum(value.level_from_low[sgn > 0]), .groups = "drop") |>
    dplyr::mutate(check = "annual: total - sum(components)")
  temp <- x |>
    dplyr::group_by(meta.low_freq_time, meta.name) |>
    dplyr::filter(dplyr::n() == 4L) |>
    dplyr::summarise(gap = sum(value.level) - dplyr::first(value.level_from_low),
                     pct = 100 * gap / dplyr::first(value.level_from_low), .groups = "drop") |>
    dplyr::mutate(check = "temporal: quarters - annual")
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
#' @return A tibble of maximum absolute level, quarter-on-quarter, and year-on-year impacts.
#' @keywords internal
ctbalance_impact <- function(bal) {
  if (!("value.level_raw" %in% names(bal))) stop("Run balance_temporal_tally_data(..., keep_raw = TRUE).")
  tibble::as_tibble(bal) |>
    dplyr::mutate(.k = ctbalance_period_key(time)) |>
    dplyr::arrange(meta.name, .k) |>
    dplyr::group_by(meta.name) |>
    dplyr::mutate(
      lvl_pct = 100 * (value.level / value.level_raw - 1),
      dqoq_pp = 100 * (value.level / dplyr::lag(value.level) -
                         value.level_raw / dplyr::lag(value.level_raw)),
      dyoy_pp = 100 * (value.level / dplyr::lag(value.level, 4) -
                         value.level_raw / dplyr::lag(value.level_raw, 4))
    ) |>
    dplyr::summarise(max_abs_level_pct = max(abs(lvl_pct), na.rm = TRUE),
                     max_abs_qoq_pp = max(abs(dqoq_pp), na.rm = TRUE),
                     max_abs_yoy_pp = max(abs(dyoy_pp), na.rm = TRUE), .groups = "drop") |>
    dplyr::arrange(dplyr::desc(max_abs_level_pct))
}

#' Solve the minimum-change balancing endpoint
#'
#' @description Minimise the unweighted sum of squared changes to quarterly
#'   cells and unique annual cells jointly, subject to temporal and
#'   cross-sectional additivity constraints.
#' @param tm Internal linked tally data using `value.level_from_low` for annual values.
#' @param total_group,comp_group Group labels for the total and components.
#' @param partial_year Incomplete-year treatment.
#' @param keep_raw Whether to copy original values to raw columns.
#' @return A balanced data frame with a `balancing` attribute.
#' @keywords internal
ctbalance_min_change_solution <- function(tm,
                                          total_group = "indicator",
                                          comp_group = "early_industry",
                                          partial_year = c("keep", "extrapolate", "drop"),
                                          keep_raw = TRUE) {
  partial_year <- match.arg(partial_year)
  need <- c("time", "meta.name", "meta.disaggregation_group", "value.level",
            "meta.low_freq_time", "value.level_from_low")
  miss <- setdiff(need, names(tm))
  if (length(miss)) stop("Missing columns: ", paste(miss, collapse = ", "))

  use <- tm$meta.disaggregation_group %in% c(total_group, comp_group)
  d <- tibble::tibble(
    .row = which(use), series = as.character(tm$meta.name[use]),
    is_tot = tm$meta.disaggregation_group[use] == total_group,
    tkey = ctbalance_period_key(tm$time[use]),
    year = as.character(tm$meta.low_freq_time[use]),
    q = as.numeric(tm$value.level[use]), a = as.numeric(tm$value.level_from_low[use])
  )
  total_names <- unique(d$series[d$is_tot])
  comp_names <- sort(unique(d$series[!d$is_tot]))
  if (length(total_names) != 1L || !length(comp_names))
    stop("Expected one total series and at least one component series.")
  if (anyDuplicated(d[c("series", "tkey")])) stop("Duplicate series-quarter rows.")
  if (any(!is.finite(d$q)) || any(!is.finite(d$a)))
    stop("Quarterly and annual values must be finite.")

  series <- c(total_names, comp_names)
  expected_n <- length(series)
  panel_by_time <- split(d$series, d$tkey)
  eligible_keys <- as.numeric(names(panel_by_time)[vapply(panel_by_time, function(z)
    length(unique(z)) == expected_n && setequal(z, series), logical(1))])
  if (!length(eligible_keys)) stop("No quarter has a complete total-plus-components panel.")
  d <- d[d$tkey %in% eligible_keys, , drop = FALSE]
  year_keys <- split(d$tkey, d$year)
  bad_years <- names(year_keys)[purrr::map_lgl(year_keys, function(ky) {
    ky <- sort(unique(ky))
    length(ky) > 4L || (length(ky) > 1L && any(diff(ky) != 1))
  })]
  if (length(bad_years))
    stop("Eligible quarters are not contiguous in fiscal year(s): ",
         paste(bad_years, collapse = ", "), ".")
  q_count <- vapply(split(d$tkey, d$year), function(z) length(unique(z)), integer(1))
  full_years <- names(q_count)[q_count == 4L]
  partial_years <- names(q_count)[q_count < 4L]
  if (!length(full_years)) stop("No complete year to benchmark to.")

  solve_years <- if (partial_year == "extrapolate") names(q_count) else full_years
  solve_rows <- d$year %in% solve_years
  ds <- d[solve_rows, , drop = FALSE]
  years <- solve_years
  tk <- sort(unique(ds$tkey))
  ny <- length(years); ns <- length(series); nt <- length(tk)

  ann <- ds |>
    dplyr::distinct(series, is_tot, year, a)
  if (anyDuplicated(ann[c("series", "year")]))
    stop("Annual value is not constant within a series-year.")
  A0 <- matrix(NA_real_, ns, ny, dimnames = list(series, years))
  A0[cbind(match(ann$series, series), match(ann$year, years))] <- ann$a
  if (anyNA(A0)) stop("Missing annual value for a series-year in the solve panel.")

  P0 <- matrix(NA_real_, ns, nt, dimnames = list(series, NULL))
  P0[cbind(match(ds$series, series), match(ds$tkey, tk))] <- ds$q
  if (anyNA(P0)) stop("Internal panel construction failed.")
  year_of_t <- ds$year[match(tk, ds$tkey)]

  # x contains quarterly cells first (series-major), followed by one annual
  # cell per series-year (also series-major); repeated annual input values are
  # counted only once in the objective.
  q_index <- function(k, t) (k - 1L) * nt + t
  a_index <- function(k, j) ns * nt + (k - 1L) * ny + j
  nvar <- ns * nt + ns * ny
  x0 <- c(as.vector(t(P0)), as.vector(t(A0)))

  temporal_years <- intersect(full_years, years)
  A_t <- matrix(0, ns * length(temporal_years), nvar)
  nt_year <- length(temporal_years)
  t_cells <- expand.grid(t = which(year_of_t %in% temporal_years), k = seq_len(ns))
  t_rows <- (t_cells$k - 1L) * nt_year + match(year_of_t[t_cells$t], temporal_years)
  A_t[cbind(t_rows, q_index(t_cells$k, t_cells$t))] <- 1
  a_cells <- expand.grid(j = seq_len(nt_year), k = seq_len(ns))
  A_t[cbind((a_cells$k - 1L) * nt_year + a_cells$j,
            a_index(a_cells$k, match(temporal_years[a_cells$j], years)))] <- -1
  A_q <- matrix(0, nt, nvar)
  q_cells <- expand.grid(t = seq_len(nt), k = seq_len(ns))
  A_q[cbind(q_cells$t, q_index(q_cells$k, q_cells$t))] <- ifelse(q_cells$k == 1L, 1, -1)
  A_a <- matrix(0, ny, nvar)
  ann_cells <- expand.grid(j = seq_len(ny), k = seq_len(ns))
  A_a[cbind(ann_cells$j, a_index(ann_cells$k, ann_cells$j))] <- ifelse(ann_cells$k == 1L, 1, -1)
  A <- rbind(A_t, A_q, A_a)
  rhs <- c(rep(0, nrow(A)))
  qa <- qr(t(A))
  keep <- sort(qa$pivot[seq_len(qa$rank)])
  A <- A[keep, , drop = FALSE]

  # Euclidean projection of the original values onto the constraint space.
  K <- rbind(cbind(diag(nvar), t(A)),
             cbind(A, matrix(0, nrow(A), nrow(A))))
  sol <- tryCatch(solve(K, c(x0, rhs[keep])), error = function(e)
    stop("Minimum-change balancing system is singular: ", conditionMessage(e)))
  x <- sol[seq_len(nvar)]
  P <- matrix(x[seq_len(ns * nt)], ns, nt, byrow = TRUE)
  A_bal <- matrix(x[ns * nt + seq_len(ns * ny)], ns, ny, byrow = TRUE)

  out <- tm
  if (keep_raw) {
    out$value.level_raw <- tm$value.level
    out$value.level_from_low_raw <- tm$value.level_from_low
  }
  ds$q_bal <- P[cbind(match(ds$series, series), match(ds$tkey, tk))]
  ds$a_bal <- A_bal[cbind(match(ds$series, series), match(ds$year, years))]
  out$value.level[ds$.row] <- ds$q_bal
  out$value.level_from_low[ds$.row] <- ds$a_bal

  if (partial_year == "drop" && length(partial_years))
    out <- out[!(out$meta.disaggregation_group %in% c(total_group, comp_group) &
                   as.character(out$meta.low_freq_time) %in% partial_years &
                   ctbalance_period_key(out$time) %in% eligible_keys), , drop = FALSE]

  attr(out, "balancing") <- list(
    settings = list(objective = "minimize unweighted sum of squared cell changes",
                    sum_squared_change = sum((x - x0)^2),
                    annual_total_fixed = FALSE, partial_year = partial_year,
                    total_group = total_group, comp_group = comp_group,
                    balanced_quarters = length(eligible_keys),
                    partial_years = partial_years,
                    untouched_rows = sum(use) - nrow(ds)),
    before = ctbalance_check(tm, total_group, comp_group),
    after = ctbalance_check(out, total_group, comp_group)
  )
  out
}

