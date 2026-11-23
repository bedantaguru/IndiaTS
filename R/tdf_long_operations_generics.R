

#' Aggregate a `tdf_long` Object
#'
#' @description
#' Aggregates a `tdf_long` object across time, across components, computes
#' component aggregation discrepancies, or enforces consistency across
#' disaggregation groups.
#'
#' @details
#' The function supports four modes of aggregation:
#'
#' \itemize{
#'   \item \strong{\code{type = "temporal"}} aggregates a higher-frequency series to
#'   a lower frequency (e.g., monthly to quarterly or quarterly to yearly). The target
#'   frequency can be specified using \code{to_freq}; if omitted, the next lower
#'   frequency is chosen automatically.
#'
#'   \item \strong{\code{type = "component"}} aggregates series across the hierarchy
#'   defined in the embedded \code{hmap}. This is useful for rolling up detailed
#'   classifications into higher-level aggregates (e.g., industry groups into total GVA).
#'
#'   \item \strong{\code{type = "discrepancy"}} computes the difference between actual
#'   indicator values and values reconstructed by aggregating their components.
#'   The resulting discrepancy series are appended to the data and hierarchy map.
#'
#'   \item \strong{\code{type = "consistent_component"}} reconciles disaggregation
#'   groups so that lower-level components add up consistently to higher-level
#'   aggregates. Controlled by \code{fixed_side_for_component_consistency}:
#'   \code{"upper"} rescales lower-level components proportionally to match the
#'   original indicator totals, while \code{"lower"} keeps the most granular
#'   components fixed and re-aggregates upwards.
#' }
#'
#' @param x A `tdf_long` object.
#' @param type Type of operation. One of `"temporal"` (default), `"component"`,
#'   `"discrepancy"`, or `"consistent_component"`.
#' @param to_freq Target frequency for temporal aggregation (e.g., `"quarter"`,
#'   `"halfyear"` or `"year"`). If `NULL`, the next lower frequency is selected
#'   automatically. Ignored when `type` is not `"temporal"`.
#' @param aggregate_function Function used to aggregate observations during temporal
#'   aggregation. Defaults to [base::sum].
#' @param on_incomplete_periods Logical. If `TRUE`, allows temporal aggregation
#'   over incomplete periods. Defaults to `FALSE`.
#' @param fixed_side_for_component_consistency Character. Which side of the
#'   hierarchy to hold fixed when `type = "consistent_component"`. One of
#'   `"upper"` (default) or `"lower"`. Ignored for other types.
#' @param silent Logical. If `TRUE`, suppresses informational messages.
#' @param ... Additional arguments passed to internal aggregation methods.
#'
#' @return
#' A `tdf_long` object containing the aggregated or reconciled series, or, for
#' `type = "discrepancy"`, the original data augmented with component
#' aggregation discrepancies and the corresponding hierarchy map.
#'
#' @export
#' @method aggregate tdf_long
#' @importFrom stats aggregate
aggregate.tdf_long <- function(
    x,
    type = c("temporal", "component", "discrepancy", "consistent_component"),
    to_freq = NULL,
    aggregate_function = sum,
    on_incomplete_periods = FALSE,
    fixed_side_for_component_consistency = c("upper","lower"),
    silent = FALSE, ...) {

  type <- match.arg(type)
  fixed_side_for_component_consistency <- match.arg(fixed_side_for_component_consistency)

  xl <- to_tdf_long_list(x)

  if (type == "component") {
    lo <- aggregate_component(xl, silent = silent)

  } else if (type == "discrepancy") {
    out <- component_discrepancy(x)
    # since here out is directly a tdf-long not routing via as_tdf_long
    return(out)

  } else if (type == "consistent_component") {

    return(
      make_consistent_disaggregation_groups(
        x,
        fixed = fixed_side_for_component_consistency)
    )

  } else {
    lo <- aggregate_temporal(
      xl,
      to_freq = to_freq,
      silent = silent,
      aggregate_function = aggregate_function,
      aggregate_on_incomplete = on_incomplete_periods
    )
  }

  as_tdf_long(lo)
}





#' @export
#' @importFrom dplyr group_by
group_by.tdf_long <- function(.data, ..., .add = FALSE, .drop = dplyr::group_by_drop_default(.data)) {
  # 1. Check if ... is empty
  if (...length() == 0) {

    # 2. Pass predefined unquoted column names directly to NextMethod
    NextMethod("group_by", .data,
               .data$time, .data$meta.release_tag, .data$meta.price_basis,
               .data$meta.name, .data$meta.disaggregation_group,
               .add = .add, .drop = .drop)

  } else {

    # 3. If the user provided their own groups, proceed normally
    NextMethod()

  }
}


#' @export
sort.tdf_long <- function(x, decreasing = FALSE, ...){
  if(decreasing){
    x |>
      dplyr::arrange(
        dplyr::desc(as.Date(.data$time)),
        .data$meta.name, .data$meta.disaggregation_group,
        .data$meta.release_tag, .data$meta.price_basis)
  } else {
    x |>
      dplyr::arrange(
        as.Date(.data$time),
        .data$meta.name, .data$meta.disaggregation_group,
        .data$meta.release_tag, .data$meta.price_basis)
  }

}
