
#' Temporally Link Time Series Data of Different Frequencies
#'
#' @description
#' Connects two \code{tdf_long} objects that contain the same data at different
#' frequencies (e.g., quarterly and annual series).
#'
#' @details
#' This function creates a temporal link between a high-frequency and a
#' low-frequency dataset. It is primarily used to prepare datasets for further
#' operations such as benchmarking, implied figure (Implicit) calculation, and other
#' mixed-frequency tasks.
#'
#' For example, it can be used to link quarterly and annual GDP/GVA series.
#' The function automatically identifies which input is high-frequency and which
#' is low-frequency, and adds a \code{meta.low_freq_time} column to the
#' high-frequency dataset to map it to the corresponding low-frequency period.
#'
#' @param tl1 A \code{tdf_long} object containing time series data.
#' @param tl2 A \code{tdf_long} object containing the same data at a different frequency.
#'
#' @return A list containing the two linked \code{tdf_long} objects, structurally
#' separated into \code{low_freq} and \code{high_freq} components.
#'
#' @export
temporal_link <- function(tl1, tl2){
  UseMethod("temporal_link")
}

#' @export
temporal_link.tdf_long <- function(tl1, tl2){
  if(!inherits(tl1,"tdf_long") || !inherits(tl2,"tdf_long")) {
    stop("Both inputs are required to be of <tdf_long> class", call. = FALSE)
  }
  tl1l <- to_tdf_long_list(tl1)
  tl2l <- to_tdf_long_list(tl2)
  tlll <- tdf_long_temporal_link(tl1l, tl2l)
  out <- tlll |> purrr::map(as_tdf_long)
  class(out) <- temporally_linked_tdf_long_class
  out
}

#' @export
temporal_link.tdf_long_list <- function(tl1, tl2){
  if(!inherits(tl1,"tdf_long_list") || !inherits(tl2,"tdf_long_list")) {
    stop("Both inputs are required to be of <tdf_long_list> class", call. = FALSE)
  }
  tdf_long_temporal_link(tl1, tl2)
}


# This functions adds meta.low_freq_time to High Frequency tdl
tdf_long_temporal_link <- function(tdl1 , tdl2){

  g1 <- tdl1$data |> dplyr::distinct(meta.name, meta.disaggregation_group)
  g2 <- tdl2$data |> dplyr::distinct(meta.name, meta.disaggregation_group)
  chk <- g1 |> dplyr::inner_join(g2, by = c("meta.name", "meta.disaggregation_group"))

  if(NROW(chk)==0){
    stop("Temporal link not possible as no common name present!", call. = FALSE)
  }

  fq1 <- frequency.tdf_long_list(tdl1)
  fq2 <- frequency.tdf_long_list(tdl2)

  if(fq1==fq2){
    stop("Both are of same frequency, no linking possible/needed!", call. = FALSE)
  }

  fi <- freq_info_for_two_freqs(fq1, fq2)

  linked_tdl <- list()

  if(fi$first_more_aggregated_than_second){
    linked_tdl$low_freq <- tdl1
    linked_tdl$high_freq <- tdl2
  } else {
    linked_tdl$low_freq <- tdl2
    linked_tdl$high_freq <- tdl1
  }

  # Add a column to the high frequency data that indicates which low frequency period it belongs to
  hf <- linked_tdl$high_freq$data

  hf <- hf %>%
    dplyr::mutate(
      meta.low_freq_time = fi$low_freq_info$converter(time)
    )

  linked_tdl$high_freq$data <- hf

  linked_tdl

}

linked_tdf_long_implied_figures <- function(linked_tdl){

  # Fill a missing high-frequency observation using the corresponding
  # low-frequency benchmark total.

  # For each low-frequency period, if exactly one high-frequency
  # observation is missing, the value is implied as:
  # low_frequency_total − sum(existing_high_frequency_values).

  # The function identifies such cases, computes the implied value,
  # creates the missing high-frequency row, and appends it to the
  # dataset while preserving primary-key uniqueness.

  # If no such case exists, the input object is returned unchanged.

  hf <- linked_tdl$high_freq$data
  lf <- linked_tdl$low_freq$data

  # Preserve original high-frequency column order so appended rows match structure
  hf_orig_cols <- colnames(hf)

  high_freq <- frequency.tdf_long_list(linked_tdl$high_freq)
  low_freq <- frequency.tdf_long_list(linked_tdl$low_freq)

  fi_this <- freq_info_for_two_freqs(low_freq, high_freq)

  # Count how many high-frequency observations exist inside each low-frequency benchmark group
  time_summary <- hf %>%
    group_by(
      meta.low_freq_time, meta.release_tag, meta.price_basis,
      meta.name, meta.disaggregation_group) %>%
    summarise(n = n(), .groups = "drop")

  # Identify groups where exactly one high-frequency observation is missing
  applicable_for_implied_calculation <- time_summary %>%
    filter(n == fi_this$high_to_low_ratio - 1)

  # If none qualify, no implied calculation can be performed
  if(NROW(applicable_for_implied_calculation) == 0) {
    message("No implied calculation possible as there are no low frequency periods with exactly one high frequency period missing.")
    return(linked_tdl)
  }

  # Keep only high-frequency rows belonging to groups eligible for implied calculation
  for_implied_calc_hf <- hf %>%
    inner_join(
      applicable_for_implied_calculation %>% select(-n),
      by = c("meta.low_freq_time", "meta.release_tag", "meta.price_basis",
             "meta.name", "meta.disaggregation_group"))

  # Generate the complete sequence of expected high-frequency times within each low-frequency benchmark period
  full_grid_time  <- complete_time_sequence_from_benchmark(
    for_implied_calc_hf$time,
    for_implied_calc_hf$meta.low_freq_time)
  colnames(full_grid_time) <- c("time", "meta.low_freq_time")

  # Build the full combination of metadata dimensions expected for those time points
  full_grid_part <- tidyr::expand_grid(
    meta.release_tag = unique(for_implied_calc_hf$meta.release_tag),
    meta.price_basis = unique(for_implied_calc_hf$meta.price_basis),
    meta.name = unique(for_implied_calc_hf$meta.name),
    meta.disaggregation_group = unique(for_implied_calc_hf$meta.disaggregation_group)
  )

  full_grid <- dplyr::cross_join(
    full_grid_time,
    full_grid_part
  )

  # Join full grid with existing high-frequency data to identify missing rows
  deficiency_map  <- full_grid %>%
    full_join(
      for_implied_calc_hf,
      by = colnames(full_grid)
    )

  # Rows with missing value.level correspond to the single missing high-frequency observation
  deficiency_map_missing <- deficiency_map %>%
    filter(is.na(value.level)) %>%
    select(time, meta.release_tag, meta.price_basis, meta.name,
           meta.disaggregation_group, meta.low_freq_time)

  # Compute observed partial totals of high-frequency values within each low-frequency benchmark
  deficiency_map_present_total <- deficiency_map %>%
    filter(!is.na(value.level)) %>%
    group_by(meta.low_freq_time, meta.release_tag, meta.price_basis,
             meta.name, meta.disaggregation_group) %>%
    summarise(value.partial_year_total = sum(value.level), .groups = "drop") %>%
    rename(time = meta.low_freq_time)

  # Attach corresponding low-frequency benchmark values
  deficiency_map_present_total <- deficiency_map_present_total %>%
    left_join(
      lf,
      by = c("time", "meta.release_tag", "meta.price_basis",
             "meta.name", "meta.disaggregation_group")
    )

  # Calculate implied value as: benchmark total minus observed partial high-frequency sum
  deficiency_map_present_total <- deficiency_map_present_total %>%
    mutate(value.implied = value.level - value.partial_year_total)

  # Prepare implied rows to match the high-frequency data structure
  deficiency_map_impl <- deficiency_map_present_total %>%
    select(-value.level, -value.partial_year_total) %>%
    rename(value.level = value.implied,
           meta.low_freq_time = time)

  # Retain only rows corresponding to the actual missing high-frequency observation
  deficiency_map_impl <- deficiency_map_impl %>%
    inner_join(
      deficiency_map_missing,
      by = c("meta.low_freq_time", "meta.release_tag", "meta.price_basis",
             "meta.name", "meta.disaggregation_group")
    )

  # Extract implied rows with the same column order as the original high-frequency dataset
  hf_part <- deficiency_map_impl[hf_orig_cols]

  # Preserve the original high-frequency data
  hf_pre <- hf[hf_orig_cols]

  # Append implied rows while ensuring primary-key uniqueness
  hf_pre <- hf_pre %>% rows_append_distinct(
    hf_part,
    primary_key = c("time", "meta.release_tag", "meta.price_basis",
                    "meta.name", "meta.disaggregation_group")
  )

  # Replace high-frequency data inside the linked structure with the augmented dataset
  linked_tdl$high_freq$data <- hf_pre

  # Return updated linked tdf_long_list object
  linked_tdl

}

linked_tdf_long_tally <- function(linked_tdl) {

  high_freq <- frequency.tdf_long_list(linked_tdl$high_freq)
  low_freq <- frequency.tdf_long_list(linked_tdl$low_freq)

  from_high_to_low <- aggregate_temporal(
    linked_tdl$high_freq,
    to_freq = low_freq,
    silent = TRUE)

  common <- from_high_to_low$data %>%
    select(time, meta.release_tag, meta.price_basis, meta.name, meta.disaggregation_group, value.level) %>%
    inner_join(
      linked_tdl$low_freq$data %>%
        select(time, meta.release_tag, meta.price_basis, meta.name, meta.disaggregation_group, value.level) ,
      by = c("time", "meta.release_tag", "meta.price_basis",
             "meta.name", "meta.disaggregation_group"),
      suffix = c("_from_high", "_from_low")
    )

  common <- common %>%
    mutate(
      value.level_ratio = value.level_from_high / value.level_from_low,
      value.divergence = (value.level_ratio - 1) %>% abs() %>% round(2)) %>%
    rename(value.level = value.level_from_low)

  lft <- linked_tdl$low_freq

  tdf_long_check_structure(common, lft$hmap)

  lft$data <- common

  lft

}


#' Compute Implied High-Frequency Estimates
#'
#' @description
#' Calculates missing high-frequency observations (e.g., a Q4 residual) by
#' subtracting existing high-frequency periods (e.g., Q1-Q3) from the
#' corresponding low-frequency benchmark total (e.g., Annual First Advance Estimates).
#'
#' @details
#' This function operates on a temporally linked pair of \code{tdf_long} objects.
#' It scans the data for low-frequency benchmark periods where exactly one
#' high-frequency observation is missing. When it finds such a case, it computes
#' the implied (residual) value for that missing period and appends it to the
#' high-frequency dataset while preserving primary-key uniqueness.
#'
#' If no such cases exist (i.e., high-frequency periods are fully complete or
#' missing more than one observation per benchmark group), the dataset is
#' returned unchanged.
#'
#' @param linked_tdf_long A named list containing two \code{tdf_long} objects.
#' Must specifically contain nodes named \code{"low_freq"} and \code{"high_freq"}.
#' This is typically the direct output of \code{temporal_link()}.
#'
#' @return A list identical in structure to the input \code{linked_tdf_long},
#' but with the newly calculated implied figures appended to the \code{high_freq}
#' \code{tdf_long} data frame.
#'
#' @keywords internal
compute_implied <- function(linked_tdf_long){

  validate_linked_tdf_long(linked_tdf_long)

  # Convert public tdf_long objects to internal tdf_long_list format
  ltdl <- linked_tdf_long |> purrr::map(to_tdf_long_list)

  # Perform the implied figure calculation
  ltdlo <- linked_tdf_long_implied_figures(ltdl)

  # Convert back to public tdf_long objects before returning
  ltdlo |> purrr::map(as_tdf_long)

}


#' Compute Temporal Discrepancy Between Linked Frequencies
#'
#' @description
#' Aggregates the high-frequency series to the low-frequency level and computes
#' level and percentage discrepancies against the low-frequency benchmark.
#'
#' @param linked_tdf_long A named list with \code{"low_freq"} and \code{"high_freq"}
#' \code{tdf_long} objects, typically returned by \code{temporal_link()}.
#' @param check_it Logical. If \code{FALSE} (default), returns the joined
#' discrepancy data frame. If \code{TRUE}, returns a list of balance diagnostics
#' (\code{score_1}, \code{score_2}, \code{is_temporally_balanced}) along with
#' \code{check_data}.
#'
#' @return A data frame containing \code{value.temporal_discrepancy} and
#' \code{value.temporal_discrepancy_pct} when \code{check_it = FALSE}, or a
#' diagnostic summary list when \code{check_it = TRUE}.
#'
#' @keywords internal
compute_temporal_discrepancy <- function(
    linked_tdf_long,
    check_it = FALSE){

  if (!inherits(linked_tdf_long, temporally_linked_tdf_long_class)) {
    # Check if it is output of get_temporal_tally_data() (temporal_tally_data either in high-freq or low-freq)
    hf_tally_cols <- c(
      "time", "value.level", "meta.release_tag", "meta.price_basis",
      "meta.name", "meta.disaggregation_group", "meta.low_freq_time",
      "value.level_from_low"
    )

    lf_tally_cols <- c(
      "time", "value.level", "meta.release_tag", "meta.release_order",
      "meta.price_basis", "meta.name", "meta.disaggregation_group",
      "value.level_from_high"
    )

    is_hf_tally <- is.data.frame(linked_tdf_long) && all(hf_tally_cols %in% names(linked_tdf_long)) && (length(unique(linked_tdf_long[["time"]]))>length(unique(linked_tdf_long[["meta.low_freq_time"]])))
    is_lf_tally <- is.data.frame(linked_tdf_long) && all(lf_tally_cols %in% names(linked_tdf_long))

    if (!is_hf_tally && !is_lf_tally) {
      stop(
        "`linked_tdf_long` must be of class <", temporally_linked_tdf_long_class,
        "> or a valid output of `get_temporal_tally_data()`.",
        call. = FALSE
      )
    }

    if(is_lf_tally) l_chk <- linked_tdf_long

    if(is_hf_tally) {
      h_to_l <- linked_tdf_long |>
        dplyr::select(time, meta.release_tag, meta.price_basis, meta.name, meta.disaggregation_group, value.level) |>
        dplyr::distinct()
      if(NROW(h_to_l)!=NROW(linked_tdf_long)){
        stop(
          "Duplicate high-frequency records found in `linked_tdf_long` (Note:Used as tdf) for the same ",
          "primary key (`time`, `meta.release_tag`, `meta.price_basis`, `meta.name`, `meta.disaggregation_group`).",
          call. = FALSE
        )
      }

      h_to_l <- h_to_l |> aggregate(
        type = "temporal",
        to_freq = frequency(linked_tdf_long$meta.low_freq_time, singular = TRUE))

      # This is not required :
      # h_to_l <- h_to_l |>
      #   dplyr::rename(value.level_from_high = value.level)

      h_to_l_from_l <- linked_tdf_long |>
        dplyr::select(-time) |>
        dplyr::mutate(time = meta.low_freq_time) |>
        dplyr::group_by(time, meta.release_tag, meta.price_basis,
                        meta.name, meta.disaggregation_group) |>
        dplyr::summarise(value.level = value.level_from_low[1], .groups = "drop")


      l_chk <- h_to_l_from_l |>
        dplyr::inner_join(
          h_to_l, by = c("time", "meta.release_tag",
                         "meta.price_basis", "meta.name", "meta.disaggregation_group"),
          suffix = c("","_from_high")
        )


    }

  } else {

    l_chk <- get_temporal_tally_data(linked_tdf_long, to_lower_frequency = TRUE)

  }


  l_chk <- l_chk |>
    dplyr::mutate(
      value.temporal_discrepancy = value.level_from_high - value.level,
      value.temporal_discrepancy_pct = value.temporal_discrepancy/value.level*100)

  if(!check_it) return(l_chk)

  # Else return cout as computed below

  abs_scr <- abs(l_chk$value.temporal_discrepancy_pct)

  cout <- list(
    score_1 = abs_scr |> mean(),
    score_2 = mean(abs_scr > 1)
  )

  cout$is_temporally_balanced <- cout$score_1 < 1 && cout$score_2 < 0.5 && max(abs_scr) < 2

  cout$check_data <- l_chk

  return(cout)

}


#' Join Linked High- and Low-Frequency Series for Temporal Tallying
#'
#' @description Aligns and joins the \code{low_freq} and \code{high_freq}
#' components of a temporally linked \code{tdf_long} pair onto a single common
#' frequency.
#'
#' @details The join behavior depends on \code{to_lower_frequency}:
#' \itemize{
#'   \item When \code{TRUE}, the \code{high_freq} series is temporally
#'   aggregated to match the frequency of \code{low_freq} (dropping
#'   \code{meta.release_order} and \code{meta.unit} if present), then inner
#'   joined to \code{low_freq} by \code{time}, \code{meta.release_tag},
#'   \code{meta.price_basis}, \code{meta.name}, and
#'   \code{meta.disaggregation_group}. Conflicting columns from the aggregated
#'   high-frequency series receive the \code{"_from_high"} suffix.
#'   \item When \code{FALSE}, \code{high_freq} is inner joined directly to
#'   \code{low_freq} by mapping \code{meta.low_freq_time} to \code{time} along
#'   with the same metadata keys. Conflicting columns from the low-frequency
#'   series receive the \code{"_from_low"} suffix.
#' }
#'
#' @param linked_tdf_long A named list containing \code{"low_freq"} and
#'   \code{"high_freq"} \code{tdf_long} objects, typically returned by
#'   \code{temporal_link()}.
#' @param to_lower_frequency Logical. If \code{TRUE}, aggregates the
#'   high-frequency series to the low-frequency level before joining. If
#'   \code{FALSE} (default), keeps the data at the high-frequency level and
#'   attaches the corresponding low-frequency values.
#'
#' @return A data frame containing the inner-joined observations at either the
#'   low-frequency level (with \code{"_from_high"} suffixed columns) or the
#'   high-frequency level (with \code{"_from_low"} suffixed columns).
#'
#' @keywords internal
get_temporal_tally_data <- function(linked_tdf_long, to_lower_frequency = FALSE) {

  validate_linked_tdf_long(linked_tdf_long)

  if(to_lower_frequency){

    lf <- frequency(linked_tdf_long$low_freq)
    h_to_l <- linked_tdf_long$high_freq |>
      aggregate(type = "temporal", to_freq = lf)


    # drop these if present
    h_to_l[["meta.release_order"]] <- NULL
    h_to_l[["meta.unit"]] <- NULL

    dtally <- linked_tdf_long$low_freq |>
      dplyr::inner_join(
        h_to_l,
        by = c("time", "meta.release_tag", "meta.price_basis", "meta.name",
               "meta.disaggregation_group"),
        suffix = c("","_from_high"))

    return(dtally)

  } else {
    dtally <- linked_tdf_long$high_freq |>
      dplyr::inner_join(
        linked_tdf_long$low_freq,
        by = c("meta.low_freq_time" = "time", "meta.release_tag", "meta.price_basis", "meta.name",
               "meta.disaggregation_group"),
        suffix = c("","_from_low"))

    return(dtally)
  }



}

validate_linked_tdf_long <- function(linked_tdf_long){
  # Validation: Ensure the input is a list with the exact required structure
  if (!is.list(linked_tdf_long) || !all(c("low_freq", "high_freq") %in% names(linked_tdf_long))) {
    stop("`linked_tdf_long` must be a named list containing exactly 'low_freq' and 'high_freq' elements. Expected output from `temporal_link()`.", call. = FALSE)
  }

  # Validation: Ensure both nodes are specifically of the public <tdf_long> class
  if (!inherits(linked_tdf_long$low_freq, "tdf_long") || !inherits(linked_tdf_long$high_freq, "tdf_long")) {
    stop("Both the 'low_freq' and 'high_freq' elements of the list must be of class <tdf_long>.", call. = FALSE)
  }

}


#' Resolve Cross-Sectional and Temporal Discrepancies in Linked Series
#'
#' @description
#' Reconciles both cross-sectional (component-to-total) and temporal
#' (high-frequency-to-low-frequency) discrepancies in a temporally linked
#' \code{tdf_long} pair.
#'
#' @details
#' The function first aligns the linked series at the high-frequency level via
#' \code{get_temporal_tally_data(linked_tdf_long, to_lower_frequency = FALSE)}
#' and checks coherence using \code{ctbalance_check_self_method()}. If the data
#' are already balanced, \code{linked_tdf_long} is returned unchanged.
#'
#' Otherwise, the function:
#' \enumerate{
#'   \item Verifies that \code{meta.disaggregation_group} contains exactly
#'   \code{"indicator"} and one other non-\code{NA} component group.
#'   \item Splits the high-frequency tally data by \code{meta.release_tag} and
#'   \code{meta.price_basis}, and balances each subset with
#'   \code{balance_temporal_tally_data()}.
#'   \item Merges the balanced records with any remaining original rows via
#'   \code{rows_append_distinct()} to preserve primary-key uniqueness.
#'   \item Reconstructs and updates the \code{low_freq} and \code{high_freq}
#'   elements of \code{linked_tdf_long}.
#' }
#'
#' @param linked_tdf_long A named list containing \code{"low_freq"} and
#'   \code{"high_freq"} \code{tdf_long} objects, typically returned by
#'   \code{temporal_link()}.
#'
#' @return The input \code{linked_tdf_long} object, returned unchanged if
#'   already balanced, or with its \code{low_freq} and \code{high_freq}
#'   components updated with the reconciled values.
#'
#' @keywords internal
resolve_cross_sectional_and_temporal_discrepancy <- function(linked_tdf_long) {

  tl_hf <- get_temporal_tally_data(linked_tdf_long, to_lower_frequency = FALSE)
  chk_disc <- ctbalance_check_self_method(tl_hf)
  if(chk_disc$is_balanced) {
    # Nothing to do it's already balanced
    return(linked_tdf_long)
  }

  tl_hf <- tl_hf |> dplyr::mutate(meta.rel_tag_n_pb = paste0(meta.release_tag, "+", meta.price_basis))

  tl_hf_l <- tl_hf |> split(tl_hf$meta.rel_tag_n_pb)

  dgs <- tl_hf$meta.disaggregation_group |> unique()

  non_indi <- dgs |> setdiff("indicator")

  chk <- length(non_indi) == 1 && length(dgs) == 2


  dgs <- tl_hf$meta.disaggregation_group |> unique()
  non_indi <- setdiff(dgs, c("indicator", NA))

  chk <- length(non_indi) == 1L && length(dgs) == 2L && "indicator" %in% dgs

  if (!chk) {
    stop(
      "`meta.disaggregation_group` must contain exactly \"indicator\" and one other ",
      "non-NA disaggregation group. Found: ",
      paste(dgs, collapse = ", "),
      call. = FALSE
    )
  }

  tl_hf_l_ctb <- tl_hf_l |>
    purrr::map(~balance_temporal_tally_data(
      .x, total_group = "indicator", comp_group = non_indi))

  tl_hf_l_ctb_d <- tl_hf_l_ctb |> dplyr::bind_rows()

  tl_hf_l_bal <- rows_append_distinct(
    dmain = tl_hf_l_ctb_d, dincre = tl_hf,
    primary_key = c("time", "meta.release_tag",
                    "meta.price_basis", "meta.name", "meta.disaggregation_group"))

  lfd <- tl_hf_l_bal |>
    dplyr::select(-time) |>
    dplyr::rename(time = meta.low_freq_time) |>
    dplyr::group_by(time, meta.release_tag, meta.price_basis, meta.name, meta.disaggregation_group) |>
    dplyr::summarise(value.level = value.level_from_low[1], .groups= "drop")

  hfd <- tl_hf_l_bal |>
    dplyr::group_by(time, meta.release_tag, meta.price_basis, meta.name, meta.disaggregation_group) |>
    dplyr::summarise(value.level = value.level[1], .groups= "drop")

  # update this as linked_tdf_long form
  linked_tdf_long$low_freq <- lfd
  linked_tdf_long$high_freq <- hfd

  return(linked_tdf_long)


}


# single dispatcher for most of the works

#' Temporal Operations on Linked Time Series
#'
#' @description
#' Runs one selected operation on a temporally linked pair of time series:
#' calculate implied high-frequency observations, return aligned tally data,
#' report temporal discrepancies, calculate balance diagnostics, or reconcile
#' cross-sectional and temporal discrepancies.
#'
#' @details
#' Exactly one of the six action arguments (`implied_figures`, `tally_data`,
#' `discrepancy`, `discrepancy_diagnostics`, `dual_discrepancy_diagnostics`,
#' or `resolve_dual_discrepancy`) must be `TRUE`. If none or more than one is
#' `TRUE`, the function raises an error. These flags select the operation; they
#' do not combine operations in a single call.
#'
#' When `tally_data = TRUE`, `tally_data_to_lower_frequency` controls the
#' frequency of the returned joined data. With its default `FALSE`, each
#' high-frequency row is joined to its matching low-frequency benchmark, and
#' low-frequency columns that overlap are suffixed with `_from_low`. With
#' `TRUE`, the high-frequency series is aggregated to the low-frequency
#' frequency and joined to the low-frequency observations; overlapping
#' aggregated columns are suffixed with `_from_high`. Both joins retain only
#' matching observations. This option has no effect for the other five actions.
#'
#' The `discrepancy` action compares the low-frequency value with the
#' aggregated value of its matched high-frequency observations (using the
#' temporal aggregation rules for the series). It adds
#' `value.temporal_discrepancy`
#' (aggregated high-frequency value minus low-frequency value) and
#' `value.temporal_discrepancy_pct` (that difference as a percentage of the
#' low-frequency value) to the low-frequency comparison data.
#'
#' The `discrepancy_diagnostics` action returns a list containing `score_1`,
#' the mean absolute percentage discrepancy; `score_2`, the share of
#' comparisons whose absolute percentage discrepancy is greater than 1%;
#' `is_temporally_balanced`, a logical flag; and `check_data`, the comparison
#' data with discrepancy columns. The flag is `TRUE` only when `score_1 < 1`,
#' `score_2 < 0.5`, and every absolute percentage discrepancy is below 2%.
#'
#' `dual_discrepancy_diagnostics` evaluates temporal discrepancy as well as
#' cross-sectional coherence at both frequencies. It returns a nested list
#' with temporal diagnostics, cross-sectional diagnostics for high and low
#' frequencies, an overall score, and an `is_balanced` flag. The score is a
#' diagnostic summary, not a revised data set.
#'
#' `resolve_dual_discrepancy` returns an updated linked pair after attempting
#' to reconcile cross-sectional component totals and temporal benchmarks. The
#' current resolver expects the data to contain the `indicator` total group
#' and exactly one component disaggregation group; it stops if that structure
#' is not present.
#'
#' @param linked_tdf_long A temporally linked object, typically returned by
#'   `temporal_link()`: a named list containing `low_freq` and `high_freq`,
#'   each a `tdf_long` object. The two members hold the benchmark series at the
#'   lower frequency and its linked observations at the higher frequency.
#' @param implied_figures Logical action flag, default `FALSE`. Set to `TRUE`
#'   to infer and append a missing high-frequency observation when the linked
#'   low-frequency benchmark and the other observations in that low-frequency
#'   period imply its value. Returns the linked pair with the inferred row(s)
#'   added to `high_freq`.
#' @param tally_data Logical action flag, default `FALSE`. Set to `TRUE` to
#'   return a data frame joining the high- and low-frequency values at the
#'   frequency selected by `tally_data_to_lower_frequency`.
#' @param tally_data_to_lower_frequency Logical setting for the `tally_data`
#'   action, default `FALSE`. `FALSE` returns high-frequency rows with their
#'   linked low-frequency values attached; `TRUE` first aggregates the
#'   high-frequency values to the low-frequency frequency. Ignored unless
#'   `tally_data = TRUE`.
#' @param discrepancy Logical action flag, default `FALSE`. Set to `TRUE` to
#'   return low-frequency comparisons with the aggregated high-frequency value
#'   and the absolute and percentage temporal discrepancy columns added.
#' @param discrepancy_diagnostics Logical action flag, default `FALSE`. Set
#'   to `TRUE` to return the temporal discrepancy scores, the pass/fail
#'   balance flag, and the comparison data used to calculate them.
#' @param dual_discrepancy_diagnostics Logical action flag, default `FALSE`.
#'   Set to `TRUE` to return a nested diagnostic summary of temporal and
#'   cross-sectional coherence at both frequencies, without changing the data.
#' @param resolve_dual_discrepancy Logical action flag, default `FALSE`. Set
#'   to `TRUE` to attempt to adjust the linked series so their temporal
#'   benchmarks and cross-sectional component totals agree. Returns the linked
#'   pair with the reconciled values.
#'
#' @return The result type depends on the single selected action:
#'   \itemize{
#'     \item `implied_figures`: a named linked list with the original
#'     `low_freq` member and the updated `high_freq` member.
#'     \item `tally_data`: a data frame at the selected comparison frequency,
#'     containing only observations matched by the join.
#'     \item `discrepancy`: a low-frequency comparison data frame with
#'     `value.temporal_discrepancy` and `value.temporal_discrepancy_pct`.
#'     \item `discrepancy_diagnostics`: a list with `score_1`, `score_2`,
#'     `is_temporally_balanced`, and `check_data`.
#'     \item `dual_discrepancy_diagnostics`: a nested list of temporal and
#'     cross-sectional diagnostics, an overall score, and `is_balanced`.
#'     \item `resolve_dual_discrepancy`: a linked list with reconciled
#'     `low_freq` and `high_freq` members.
#'   }
#'
#' @export
compute_temporal <- function(
    linked_tdf_long,
    implied_figures = FALSE,
    tally_data = FALSE,
    tally_data_to_lower_frequency = FALSE,
    discrepancy = FALSE,
    discrepancy_diagnostics = FALSE,
    dual_discrepancy_diagnostics = FALSE,
    resolve_dual_discrepancy = FALSE) {

  validate_linked_tdf_long(linked_tdf_long)

  actions <- c(
    implied_figures = isTRUE(implied_figures),
    tally_data = isTRUE(tally_data),
    discrepancy = isTRUE(discrepancy),
    discrepancy_diagnostics = isTRUE(discrepancy_diagnostics),
    dual_discrepancy_diagnostics = isTRUE(dual_discrepancy_diagnostics),
    resolve_dual_discrepancy = isTRUE(resolve_dual_discrepancy)
  )

  if (sum(actions) != 1L) {
    stop(
      "Exactly one action flag must be set to `TRUE` (found ", sum(actions), "): ",
      paste(names(actions), collapse = ", "), ".",
      call. = FALSE
    )
  }

  selected <- names(actions)[actions]

  switch(
    selected,
    implied_figures = compute_implied(linked_tdf_long),
    tally_data = get_temporal_tally_data(
      linked_tdf_long,
      to_lower_frequency = isTRUE(tally_data_to_lower_frequency)
    ),
    discrepancy = compute_temporal_discrepancy(linked_tdf_long, check_it = FALSE),
    discrepancy_diagnostics = compute_temporal_discrepancy(linked_tdf_long, check_it = TRUE),
    dual_discrepancy_diagnostics = get_temporal_tally_data(
      linked_tdf_long,
      to_lower_frequency = FALSE
    ) |>
      ctbalance_check_self_method(),
    resolve_dual_discrepancy = resolve_cross_sectional_and_temporal_discrepancy(linked_tdf_long)
  )
}
