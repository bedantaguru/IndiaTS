



# hmap : Hierarchy map


#' Manage and Extract Hierarchy Maps
#'
#' @description
#' `hmap()` is the dispatcher for interacting with the hierarchy map (`hmap`)
#' attached to a long-format time-series data frame (`tdl`). It can extract
#' the map, estimate or retrieve weights, inspect hierarchy structure, identify
#' disaggregation groups, check layer completeness, transfer names, or modify
#' and compact the hierarchy.
#'
#' @param tdl A long-format time-series data frame containing an `hmap` attribute.
#'   Wide-format `tdf` objects support direct map retrieval, weight retrieval,
#'   weight validation, disaggregation-group detection via
#'   `detect_disaggregation_group`, and hierarchy extraction via
#'   `extract_from_tdf`. Other hierarchy operations require conversion to `tdl`.
#' @param check_weight Logical. If `TRUE`, validates whether the attached
#'   aggregation weights are structurally consistent with the hierarchy map.
#'   Returns a single logical value.
#' @param weight Logical. If `TRUE`, returns the currently attached aggregation
#'   weights (`wtd`). If the `normalise_wtd` setting is enabled, the returned
#'   weights are normalised within each parent and parent-disaggregation-group
#'   combination.
#' @param retrieve_weight Logical. If `TRUE`, estimates aggregation weights
#'   using OLS regressions between parent and child series across the hierarchy.
#'   Additional estimation options can be supplied through `...`.
#' @param add_weight A data frame of custom weights to attach. Required columns:
#'   `meta.name`, `meta.parent`, `wtd`, `meta.disaggregation_group`, and
#'   `meta.parent_disaggregation_group`. Weights that do not match the available
#'   data and hierarchy are filtered out.
#' @param normalise_weight Logical. If `TRUE`, enables normalisation of weights
#'   when applying them via `add_weight`. The setting is stored in the hierarchy
#'   map and applied when retrieving weights via `weight = TRUE`.
#' @param get_stat Logical. If `TRUE`, returns hierarchy statistics, including
#'   parent-child mappings, waterfalls, and disaggregation-group ranks.
#' @param detect_disaggregation_group Character vector of series names. Returns
#'   the best-matching disaggregation group for the supplied names. Matching
#'   considers coverage, the number of matched names, and hierarchy rank.
#' @param add A data frame of new hierarchy mappings, a two-sided formula, a
#'   vector of formulas, or a named list of formulas. Data-frame mappings are
#'   merged into the existing hierarchy. Formula-based additions define
#'   parent-child relationships, with the LHS specifying the parent and the RHS
#'   specifying its components. A named list can specify multiple new
#'   disaggregation groups.
#' @param set A non-empty data frame that completely replaces the existing
#'   hierarchy map attached to `tdl`.
#' @param compact Logical. If `TRUE`, compacts the hierarchy map by retaining
#'   relevant disaggregation groups and mappings. The `data_filter` argument
#'   supplied through `...` determines whether the corresponding unmapped data
#'   are also removed from `tdl`.
#' @param delete Logical. If `TRUE`, removes the `hmap` attribute entirely
#'   from `tdl`.
#' @param prune_data Logical. If `TRUE`, reduces the data to the most granular
#'   disaggregation group required by the hierarchy, within each time,
#'   release-tag, and price-basis combination.
#' @param sync_data Logical. If `TRUE`, aggregates existing component values
#'   and populates the hierarchy's disaggregation layers.
#' @param resync_data Logical. If `TRUE`, requests a complete data reset by
#'   pruning the data and recalculating the hierarchy's aggregation layers.
#' @param prune_to_common_granular_disaggregation_group Logical. If `TRUE`,
#'   selects the most granular disaggregation group common across the relevant
#'   time, release-tag, and price-basis combinations.
#' @param add_disaggregation_group_rank Logical. If `TRUE`, appends a
#'   `meta.disaggregation_group_rank` column identifying each group's position
#'   in the hierarchy, without pruning the data.
#' @param set_settings A named list of hierarchy settings to append or update.
#'   Existing settings with the same names are replaced; unnamed entries are
#'   ignored.
#' @param get_settings Character vector of setting names to retrieve.
#'   Returns the first requested setting found in the attached hierarchy
#'   settings.
#' @param missing_summary Logical. If `TRUE`, returns a summary of missing
#'   observations across disaggregation groups and time periods, including
#'   information on partial missingness and series continuity for splicing.
#' @param extract_from_tdf Logical. If `TRUE` and `tdl` is a wide-format `tdf`,
#'   attempts to infer the hierarchy and aggregation weights automatically
#'   from the headline series and its components.
#' @param extract_from_tdf_and_convert_to_long Logical. When used with
#'   `extract_from_tdf = TRUE`, returns the converted long-format `tdl` object
#'   with the inferred hierarchy and weights attached, instead of returning
#'   only the hierarchy map.
#' @param transfer_names Logical. If `TRUE`, transfers names using the supplied
#'   `transfer_names_mapping` or the package's standard economic abbreviation
#'   dictionary when no custom mapping is supplied.
#' @param transfer_names_mapping A custom name mapping used when
#'   `transfer_names = TRUE` (or whenever a non-`NULL` mapping is supplied).
#'   May be a named vector mapping existing names to replacement names, or a
#'   data frame containing `meta.name` and at least one replacement-name column.
#'   If multiple replacement-name columns are supplied, the first is used. If
#'   `NULL` or empty, the package dictionary is used.
#' @param check_disaggregation_layer_completeness Logical. If `TRUE`, checks
#'   whether each disaggregation layer present in `tdl` contains all expected
#'   component series defined in the attached hierarchy map, for every `time`,
#'   `meta.release_tag`, and `meta.price_basis` combination.
#' @param detailed_layer_completeness_check Logical. Used when
#'   `check_disaggregation_layer_completeness = TRUE`. If `TRUE` (the default),
#'   always computes row-level missing-series details (`missed_data_details`)
#'   against `value.level`. If `FALSE`, skips the detailed join when no
#'   component-count mismatch is detected, returning `NULL` for
#'   `missed_data_details`.
#' @param ... Operation-specific arguments passed to underlying functions.
#'   For `retrieve_weight`: `allow_discrepancy` allows an OLS intercept,
#'   `rescale` rescales estimated weights when appropriate, and `force`
#'   allows estimation to continue when individual branches fail.
#'   For `compact`: `data_filter` controls whether unmapped data are removed
#'   from `tdl` alongside the compacted hierarchy. Defaults to `TRUE`.
#'
#' @details
#' **Operation Priority:**
#' `hmap()` evaluates at most one operation per call in the following priority:
#' `check_weight` > `weight` > `retrieve_weight` > `add_weight` > `get_stat` >
#' `detect_disaggregation_group` > `add` > `set` > `compact` > `delete` >
#' `prune_data` / `add_disaggregation_group_rank` /
#' `prune_to_common_granular_disaggregation_group` > `sync_data` >
#' `resync_data` > `set_settings` > `get_settings` > `missing_summary` >
#' `extract_from_tdf` > `transfer_names` >
#' `check_disaggregation_layer_completeness`.
#' If no operation is requested, the raw hierarchy map attached to `tdl`
#' is returned.
#'
#' For wide-format `tdf` objects, the function checks the supplied arguments
#' and rejects unsupported operations. Convert the object to `tdl` before
#' using other hierarchy-management operations.
#'
#' **Formula-Based Additions (`add`):**
#' Formulas define a parent on the left-hand side (LHS) and its components
#' on the right-hand side (RHS). Examples:
#' \itemize{
#'   \item **Single formula:** `add = Parent ~ Child1 + Child2`
#'   \item **Vector of formulas:** `add = c(Parent1 ~ C1 + C2, Parent2 ~ C3 + C4)`
#'   \item **Named list:** `add = list(custom_layer = Parent ~ C1 + C2)`
#' }
#' For unnamed formulas, the disaggregation-group name defaults to
#' `user_defined_disaggregation_group`. Unmentioned series in the target group
#' are mapped to themselves to preserve the existing mappings.
#'
#' **Key Concepts:**
#' \itemize{
#'   \item **Weights:** Estimated using OLS. By default, the regression excludes
#'   the intercept; `allow_discrepancy = TRUE` allows an intercept. Low
#'   R-squared values generate an informational message.
#'   \item **Waterfalls:** Ordered sequences of disaggregation groups used to
#'   traverse parent-child aggregation relationships. Hierarchy statistics
#'   also report disaggregation-group ranks.
#'   \item **Compacting:** Retains relevant hierarchy mappings. With
#'   `data_filter = TRUE`, corresponding unmapped data are removed from `tdl`.
#'   With `data_filter = FALSE`, the hierarchy is compacted while the original
#'   data are retained.
#'   \item **Data syncing and pruning:** `prune_data` reduces the data to the
#'   required granular layer, while `sync_data` aggregates components to populate
#'   other layers. `resync_data` requests both operations in sequence.
#'   \item **Name transfer:** `transfer_names` updates series names in the data,
#'   hierarchy map, and associated weight mappings according to the supplied
#'   mapping or the package dictionary.
#'   \item **Layer completeness:** `check_disaggregation_layer_completeness`
#'   compares the distinct series count in each present disaggregation layer
#'   against the expected count in the hierarchy map and optionally flags
#'   missing `value.level` entries.
#' }
#'
#' @return
#' Output depends on the requested operation:
#' \itemize{
#'   \item **Default:** The attached hierarchy-map data frame.
#'   \item **`check_weight`:** A logical value indicating whether the attached
#'   weights are structurally valid.
#'   \item **`weight` / `retrieve_weight`:** A data frame of existing or
#'   estimated aggregation weights.
#'   \item **`get_stat`:** A list containing `from_to_map`, `waterfalls`,
#'   and `rank_info`.
#'   \item **`detect_disaggregation_group`:** The name of the best-matching
#'   disaggregation group, or `NA` when no match is found.
#'   \item **`missing_summary`:** A list containing missing-observation,
#'   partial-missingness, and series-continuity summaries.
#'   \item **`extract_from_tdf`:** The inferred hierarchy map, or the converted
#'   `tdl` object when `extract_from_tdf_and_convert_to_long = TRUE`.
#'   \item **`add_weight`, `add`, `set`, `compact`, `delete`, `prune_data`,
#'   `sync_data`, `resync_data`, `set_settings`, and `transfer_names`:**
#'   The modified `tdl` object.
#'   \item **`get_settings`:** The requested setting value, if found.
#'   \item **`check_disaggregation_layer_completeness`:** A list with elements
#'   `any_missed` (logical), `missed_data` (data frame of incomplete
#'   `time`/`meta.release_tag`/`meta.price_basis`/`meta.disaggregation_group`
#'   combinations), and `missed_data_details` (data frame of rows with missing
#'   `value.level`, or `NULL` when `any_missed` is `FALSE` and
#'   `detailed_layer_completeness_check = FALSE`).
#' }
#'
#' @export
hmap <- function(
    tdl,
    check_weight = FALSE,
    weight = FALSE, retrieve_weight = FALSE, add_weight = NULL, normalise_weight = FALSE,
    get_stat = FALSE, detect_disaggregation_group = NULL,
    add = NULL, set = NULL, compact = FALSE, delete = FALSE,
    prune_data = FALSE, sync_data = FALSE, resync_data = FALSE,
    prune_to_common_granular_disaggregation_group = FALSE, add_disaggregation_group_rank = FALSE,
    set_settings = list(), get_settings = NULL, missing_summary = FALSE,
    extract_from_tdf = FALSE, extract_from_tdf_and_convert_to_long = FALSE,
    extract_from_tdf_only_if_missing = TRUE,
    transfer_names = FALSE,
    transfer_names_mapping = NULL,
    check_disaggregation_layer_completeness = FALSE,
    detailed_layer_completeness_check = TRUE,
    ...){


  # Type safety checks
  # Safety guard for wide-format tdf objects
  if (is_tdf(tdl)) {

    supported <- c("tdl", "check_weight", "weight",
                   "extract_from_tdf", "extract_from_tdf_and_convert_to_long",
                   "extract_from_tdf_only_if_missing",
                   "detect_disaggregation_group",
                   "delete")

    requested <- setdiff(
      names(as.list(match.call())[-1L]),
      supported
    )

    if (length(requested) > 0L) {
      stop("This operation is supported only for <time_df_long> (tdl/tdf_long) objects. ", call. = FALSE)
    }

  }

  # Get Hmap
  hm <- attr(tdl, "hmap")

  if(check_weight){
    return(hmap_check_wtd(hm))
  }

  if(weight){

    wtd <- attr(hm,"wtd")

    if(NROW(wtd)==0){
      message("No wait found!")
    }

    normalise <- isTRUE(attr(hm, "settings")$normalise_wtd)

    if(normalise){
      wtd <- wtd |>
        dplyr::group_by(meta.disaggregation_group, meta.parent, meta.parent_disaggregation_group) |>
        dplyr::mutate(wtd = wtd / sum(wtd)) |>
        dplyr::ungroup()
    }

    if(NROW(wtd)>0){
      wtd <- wtd |> dplyr::distinct()
    }

    return(wtd)
  }

  if(retrieve_weight){
    return(hmap_retrieve_weight_for_index_type(tdl, ...))
  }

  if(!is.null(add_weight) && is.data.frame(add_weight) && NROW(add_weight)>0){
    return(
      hmap_add_weight(tdl, wtd = add_weight, normalise = normalise_weight)
    )
  }

  if(get_stat){
    return(hmap_get_stats(hm))
  }

  if(!is.null(detect_disaggregation_group) && is.character(detect_disaggregation_group) && length(detect_disaggregation_group)>0){
    return(
      hmap_which_disaggregation_group(meta_names = detect_disaggregation_group, hmap = hm)
    )
  }

  if(!is.null(add) && is.data.frame(add) && NROW(add)>0){
    return(
      hmap_add_on_tdf_long(tdl, new_hmap = add)
    )
  }

  # alternative add mode where add is a list of formula type
  if(is.list(add) || inherits(add, "formula")){
    tdl_try <- tryCatch(
      hmap_add_on_tdf_long_from_formula(tdl, fin = add),
      error = function(e) e
    )

    if (inherits(tdl_try, "error")) {
      e <- tdl_try
      while (!is.null(e$parent)) {
        e <- e$parent
      }
      warning(
        "Trying to use formula ... See the error:\n",
        conditionMessage(e)
      )
    } else if(inherits(tdl_try, class(tdl))){
      return(tdl_try)
    }


  }


  if(!is.null(set) && is.data.frame(set) && NROW(set)>0){
    attr(tdl, "hmap") <- set
    return(tdl)
  }

  if(compact){
    return(
      hmap_compact(tdl, ...)
    )
  }

  if(delete){
    attr(tdl,"hmap") <- NULL
    return(tdl)
  }

  if(prune_data || add_disaggregation_group_rank || prune_to_common_granular_disaggregation_group){
    return(hmap_prune_data(
      tdl,
      only_add_disaggregation_group_rank = add_disaggregation_group_rank,
      common_granular = prune_to_common_granular_disaggregation_group))
  }

  if(sync_data){
    return(hmap_sync_data(tdl))
  }

  if(resync_data){
    return(hmap_resync_data(tdl))
  }

  if(length(set_settings)>0 && is.list(set_settings)){
    set_settings <- set_settings[!is.na(names(set_settings)) & nzchar(names(set_settings))]
    if(length(set_settings)>0){

      now_settings <- attr(hm, "settings")

      if (is.null(now_settings)) {
        now_settings <- list()
      }

      # Remove existing settings that are being replaced
      now_settings <- now_settings[
        !names(now_settings) %in% names(set_settings)
      ]

      # Append user-supplied settings
      now_settings <- c(
        now_settings,
        set_settings
      )

      attr(hm, "settings") <- now_settings

      attr(tdl, "hmap") <- hm

      return(tdl)
    }
  }

  if(length(get_settings)>0 && is.character(get_settings)){

    all_settings <- attr(hm, "settings")
    get_settings <- intersect(names(all_settings), get_settings)

    if(length(get_settings)>1) get_settings <- get_settings[1]

    if(length(get_settings)>0){
      return(all_settings[[get_settings]])
    }

  }

  if(missing_summary){
    return(hmap_missing_summary(tdl))
  }

  if(extract_from_tdf && is_tdf(tdl)){
    return(
      hmap_extract_from_tdf_headline_split(
        tdl,
        extract_and_convert_to_tdl = extract_from_tdf_and_convert_to_long,
        only_if_missing = extract_from_tdf_only_if_missing)
    )
  }

  if(transfer_names || !is.null(transfer_names_mapping)){
    return(hmap_transfer_names(tdl, mapping = transfer_names_mapping))
  }

  if(check_disaggregation_layer_completeness){
    tl <- list(data = dplyr::as_tibble(tdl), hmap = hm)
    return(check_component_disaggregation_layer_completeness(
      tl, detailed_check = detailed_layer_completeness_check))
  }

  hm
}



hmap_check_wtd <- function(hm){
  wtd <- attr(hm,"wtd")
  if(is.data.frame(wtd)){
    if(NROW(wtd)>0){
      req_cols <- c("meta.name", "meta.disaggregation_group", "meta.parent", "meta.parent_disaggregation_group",
                    "wtd")
      if(length(setdiff(req_cols, colnames(wtd)))==0){

        all_names <- unname(unlist(hm))
        all_dgs <- colnames(hm)

        wtd_trim <- wtd |>
          dplyr::filter(meta.name %in% all_names, meta.parent %in% all_names) |>
          dplyr::filter(meta.disaggregation_group %in% all_dgs, meta.parent_disaggregation_group %in% all_dgs)

        if(NROW(wtd_trim)==0) return(FALSE)

        all_valid_child_parent <-
          combn(NCOL(hm), 2) |>
          apply(MARGIN = 2,
                \(idx) hm[idx] |> apply(MARGIN = 1, paste0, collapse = " > ")) |>
          as.vector() |> unique()

        wtd_child_parent <- wtd_trim |> dplyr::select(meta.name, meta.parent) |>
          apply(MARGIN = 1, paste0, collapse = " > ") |> unique()

        chk1 <- setdiff(wtd_child_parent, all_valid_child_parent) |> length() == 0
        chk2 <- NROW(wtd) == NROW(dplyr::distinct(wtd))

        chk <- chk1 && chk2

        if(chk){
          return(TRUE)
        }
      }
    }
  }

  return(FALSE)
}

# returns a list summary
hmap_get_stats <- function(hmap){

  hmd <- colnames(hmap) %>%
    map(
      function(.x){
        hmap %>%
          group_by(.data[[.x]]) %>%
          summarise_all(n_distinct) %>%
          ungroup() %>%
          select(-1) %>%
          summarise_all(max) %>%
          pivot_longer(
            cols = everything(),
            names_to = "disaggregation_group", values_to = "ord") %>%
          mutate(hierarchy = .x)
      }) %>%
    bind_rows()

  hmd_upper <- hmd %>% filter(ord<=1) %>% select(-ord) %>%
    select(from = hierarchy, to = disaggregation_group)

  dg_lvl <- hmd_upper %>% group_by(from) %>% summarise(lvl_up = n(), .groups = "drop")

  hmd_upper_lvl <- hmd_upper %>%
    left_join(dg_lvl, by = c("from" = "from")) %>%
    left_join(dg_lvl, by = c("to" = "from"), suffix = c("_from", "_to"))

  # fill NA by 0
  hmd_upper_lvl <- hmd_upper_lvl %>%
    mutate(lvl_up_to = ifelse(is.na(lvl_up_to), 0, lvl_up_to)) %>%
    mutate(lvl_up_from = ifelse(is.na(lvl_up_from), 0, lvl_up_from))


  water_falls <- list()

  trails_front <- function(init){
    lvls <- c(init)
    repeat{
      next_lvl <- hmd_upper_lvl %>%
        filter(from == tail(lvls,1))

      if(NROW(next_lvl)==0) {
        break
      }

      next_lvl <- next_lvl %>%
        filter(lvl_up_to == max(lvl_up_to)) %>%
        pull(to)

      if(length(next_lvl)==0){
        break
      }
      lvls <- c(lvls, next_lvl[1])
    }
    lvls
  }

  trails_back <- function(end_point){
    lvls <- c(end_point)
    repeat{
      next_lvl <- hmd_upper_lvl %>%
        filter(to == head(lvls,1))

      if(NROW(next_lvl)==0) {
        break
      }

      prev_lvl <- next_lvl %>%
        filter(lvl_up_from == min(lvl_up_from)) %>%
        pull(from)

      if(length(prev_lvl)==0){
        break
      }
      lvls <- c(prev_lvl[1], lvls)
    }
    lvls
  }

  trails <- function(mid){
    t1 <- trails_front(mid)
    t2 <- trails_back(mid)
    if(length(t1)>1){
      c(t2, t1[-1])
    } else {
      t2
    }
  }

  water_falls[[1]] <- trails(hmd_upper_lvl$from[1])

  repeat{

    done_so_far <- unlist(water_falls) %>% unique()
    not_in <- hmd_upper_lvl %>% filter(!from %in% done_so_far) %>% pull(from) %>% unique()

    if(length(not_in)==0){
      break
    }

    this_trail <- trails(not_in[1])

    water_falls %>%
      map_lgl(function(nn) all(this_trail %in% nn)) %>%
      any() -> is_in

    if(!is_in){
      water_falls[[length(water_falls)+1]] <- this_trail
    }
  }


  hs <- list(from_to_map = hmd_upper_lvl, waterfalls = water_falls)

  dgs <- hmap |> colnames()

  dg_rnk <- dgs |> purrr::map_dbl(\(dg){
    wfs <- hs$waterfalls
    mean(wfs |> purrr::map(~which(.x == dg)) |> unlist())
  }) |>
    rank(ties.method = "first")

  dgt <- dplyr::tibble(
    meta.disaggregation_group = dgs,
    meta.disaggregation_group_rank = dg_rnk
  )

  hs$rank_info <- dgt

  hs

}

#
# Here disaggregation_group and disaggregation_layers are same thing, just
# different naming. We can use either of them.
# Returns a char-vector or single character
hmap_which_disaggregation_group <- function(meta_names, hmap, return_covs = FALSE, return_covs_df = FALSE){
  if(NROW(hmap)==0){
    return(NA_character_)
  }

  meta_names <- unique(meta_names)

  # Old logic
  # hmvec <- hmap %>% map_dbl(function(.x){
  #   length(intersect(.x, meta_names))/length(unique(.x))
  # })

  # New Logic : if match is exactly same then order based on rank
  hs <- hmap_get_stats(hmap)
  hm_df <- colnames(hmap) %>% map(function(.x){
    this_col <- hmap[[.x]]
    dplyr::tibble(
      dg_name = .x,
      n_match = length(intersect(this_col, meta_names)),
      n = length(unique(this_col)),
      rnk = hs$rank_info$meta.disaggregation_group_rank[
        hs$rank_info$meta.disaggregation_group == .x
      ]
    )
  }) |>
    dplyr::bind_rows()

  hm_df <- hm_df |> dplyr::mutate(match_frac = n_match/n)

  hmvec <- hm_df$match_frac
  names(hmvec) <- hm_df$dg_name

  if(max(hmvec) == 0){
    return(NA_character_)
  }
  if(return_covs) return(hmvec[hmvec>0])

  if(return_covs_df) return(
    hm_df |>
      dplyr::filter(n_match==max(n_match))
  )

  # This is old logic; which(hmvec==max(hmvec)) %>% names
  # It may be flawed if same number of match found in multiple dgs
  if(any(hm_df$match_frac==1)){
    this_dg <- hm_df |>
      dplyr::filter(match_frac==1) |>
      dplyr::filter(rnk == min(rnk))
    return(this_dg$dg_name[1])
  }

  # For other case
  this_dg <- hm_df |>
    dplyr::filter(n_match==max(n_match)) |>
    dplyr::filter(rnk == min(rnk)) |>
    dplyr::filter(match_frac == max(match_frac))

  return(this_dg$dg_name[1])

}

# tdl = tdf long

# Returns tdf_long_list (internal)
hmap_add <- function(tdl,  new_hmap){

  this_hmap <- tdl$hmap
  common_cols <- intersect(colnames(this_hmap), colnames(new_hmap))

  chk <- common_cols %>%
    map_lgl(function(cn){
      extra <- new_hmap[[cn]] %>% setdiff(this_hmap[[cn]])
      length(extra)==0
    })

  if(!all(chk)){
    stop("Not possible to merge!", call. = FALSE)
  }

  merged_hmap <-  this_hmap %>%
    left_join(new_hmap, by = common_cols, relationship = "many-to-many")

  merged_hmap <- merged_hmap %>%
    dplyr::mutate_all(~tidyr::replace_na(., "#NR"))

  tdl$hmap <- dplyr::distinct(merged_hmap)

  tdl

}

# Returns tdf_long
hmap_add_on_tdf_long <- function(tdl,  new_hmap){
  tdl_in <- tdf_long_make(dat = dplyr::as_tibble(tdl), hmap = attr(tdl,"hmap"), minimal = TRUE)
  int_out <- hmap_add(tdl_in, new_hmap)
  as_tdf_long(int_out)
}

# Returns tdf_long
hmap_add_weight <- function(tdl, wtd, normalise = FALSE){
  hm <- attr(tdl, "hmap")

  expected_cols <- c("meta.name", "meta.parent", "wtd", "meta.disaggregation_group",
                     "meta.parent_disaggregation_group")

  if(length(setdiff(expected_cols, colnames(wtd)))>0){
    stop("Expected columns not found in wtd!", call. = FALSE)
  }

  wtd_cleaned <- wtd |>
    dplyr::filter(!is.na(wtd)) |>
    dplyr::filter(meta.name %in% tdl$meta.name,
                  meta.disaggregation_group %in% tdl$meta.disaggregation_group) |>
    dplyr::filter(meta.parent %in% unlist(hm)) |>
    dplyr::filter(meta.parent_disaggregation_group %in% colnames(hm)) |>
    dplyr::group_by(meta.name, meta.disaggregation_group, meta.parent, meta.parent_disaggregation_group) |>
    dplyr::summarise_all(mean) |>
    dplyr::ungroup()


  if(NROW(wtd_cleaned)==0 && NROW(wtd)>0) warning("wtd may be malformed!", call. = FALSE)

  attr(hm, "wtd") <- wtd_cleaned
  sn <- attr(hm, "settings")
  sn$normalise_wtd <- normalise
  attr(hm, "settings") <- sn
  attr(tdl, "hmap") <- hm

  tdl
}

# Returns tdf_long
hmap_compact <- function(tdl, data_filter = TRUE){
  hm <- attr(tdl, "hmap")

  if(NROW(hm)>0){
    hm_clean <- hm[intersect(unique(tdl$meta.disaggregation_group), colnames(hm))]
    tdl_clean <- tdl[tdl$meta.disaggregation_group %in% colnames(hm_clean),]
    tdl_lst <- tdl |> dplyr::distinct(meta.name, meta.disaggregation_group)
    tdl_lst <- tdl_lst |> split(tdl_lst$meta.disaggregation_group)

    for(nn in tdl_lst){

      grp_col <- nn$meta.disaggregation_group[1]

      # 1. Filter hm_clean: keep rows where the hm_clean value exists in nn$meta.name
      hm_clean <- hm_clean[hm_clean[[grp_col]] %in% nn$meta.name, ]

      # 2. Filter tdl_clean:
      # Keep the row IF it belongs to a DIFFERENT group
      # OR (if it belongs to this group) its name survived the hm_clean filtering
      keep_rows <- (tdl_clean$meta.disaggregation_group != grp_col) |
        (tdl_clean$meta.name %in% hm_clean[[grp_col]])

      tdl_clean <- tdl_clean[keep_rows, ]
    }



    if(NROW(tdl_clean)<NROW(tdl)){
      if (!data_filter) message("H-map computation resulted in data loss. You can avoid this by setting `data_filter = TRUE`.")
      if(NROW(tdl_clean) == 0) stop("All data filtered!", call. = FALSE)
    }

    if(data_filter){
      tdl <- tdl_clean
    }


    attr(tdl, "hmap") <- dplyr::distinct(hm_clean)

  }

  tdl

}


# Returns hmap
hmap_retrieve_weight_for_index_type <- function(tdl, allow_discrepancy = FALSE, rescale= FALSE, force = TRUE){

  f_rel_tag <-  " ~ -1 + "

  if(allow_discrepancy) f_rel_tag <-  " ~ "

  hm <- hmap(tdl)

  hs <- hmap_get_stats(hm)

  #  Helper functions
  for_a_grp <- function(fg1){
    # This assumes two dgs have distinct names
    if(length(intersect(fg1[[1]], fg1[[2]]))!=0){
      stop("Common names in two disaggregation groups not supported!", call. = FALSE)
    }

    tdl_this <- tdl |> dplyr::filter(
      meta.disaggregation_group %in% names(fg1), meta.name %in% unname(unlist(fg1)))

    if(length(setdiff(tdl_this$meta.disaggregation_group, names(fg1)))!=0){
      stop("Not all disaggregation groups present for wtd estimation!", call. = FALSE)
    }

    name_dep <- intersect(fg1[[2]][1], tdl$meta.name) |> unique()
    name_indep <- intersect(unique(fg1[[1]]), tdl$meta.name) |> unique()

    if(length(name_dep)*length(name_indep)==0){
      stop("Not possible to estimate wtd as requird name missing!", call. = FALSE)
    }

    tdf_this <- tdl_this |> as_tdf()

    formula_this <- stats::as.formula(
      paste0(
        paste0("`",name_dep[1],"`"),
        f_rel_tag,
        paste0("`",name_indep,"`", collapse = " + ")
      )
    )

    xinfo <- stats::lm(formula = formula_this, data = tdf_this)

    coef_df <- data.frame(
      variable = names(stats::coef(xinfo)),
      coefficient = unname(stats::coef(xinfo))
    )

    r_squared <- summary(xinfo)$r.squared

    if(rescale){
      if(abs(sum(coef_df$coefficient)-1)<0.01){
        coef_df$coefficient <- coef_df$coefficient/sum(coef_df$coefficient)
      }
    }
    if(r_squared < 0.8){
      message("Low R-Sq (weight derivation might be wrong)!")
    }

    coef_df$variable <- stringr::str_remove_all(coef_df$variable, "`")

    colnames(coef_df) <- c(colnames(fg1)[1], "wtd")

    fg1_out <- fg1 |> dplyr::left_join(coef_df, by = colnames(fg1)[1])

    if(NROW(fg1_out) != NROW(fg1) || length(setdiff(fg1[[1]], fg1_out[[1]]))!=0){
      stop("Join failed due to name mismatch! (weight derivation failed).", call. = FALSE)
    }

    fg1_out
  }

  # Order it Important here in ft_dgs (has to be from waterfall)
  for_a_ft_dg <- function(ft_dgs){
    hm_this <- hm[ft_dgs] |> dplyr::distinct()

    # This is order dependent thus ft_dgs is order sensitive (order from waterfall)
    f_groups <- hm_this |> split(hm_this[[2]])

    f_all_grp <- f_groups |> purrr::map(for_a_grp) |> dplyr::bind_rows()

    f_all_grp$meta.disaggregation_group <- colnames(f_all_grp)[1]
    f_all_grp$meta.parent_disaggregation_group <- colnames(f_all_grp)[2]
    colnames(f_all_grp)[1:2] <- c("meta.name","meta.parent")

    f_all_grp
  }

  for_a_ft_dg_safe  <- function(ft_dgs){
    tryCatch(
      for_a_ft_dg(ft_dgs),
      error = function(e) NULL
    )
  }

  for_a_waterfall <- function(waterfall1){
    if(length(waterfall1)<2) stop("No layers to determine wtd!", call. = FALSE)

    ft_all_dgs <- dplyr::tibble(from = waterfall1[-length(waterfall1)], to = waterfall1[-1])

    for_a_ft_dg_this <- if(force) for_a_ft_dg_safe else for_a_ft_dg

    for_this_waterfall <- 1:NROW(ft_all_dgs) |> purrr::map(\(i){
      for_a_ft_dg_this(as.character(ft_all_dgs[i,]))
    }) |> dplyr::bind_rows()
  }

  for_a_waterfall_safe <- function(waterfall1){
    tryCatch(
      for_a_waterfall(waterfall1),
      error = function(e) NULL
    )
  }


  all_waterfalls <- hs$waterfalls |> purrr::map(\(wf){
    for_a_waterfall_this <- if(force) for_a_waterfall_safe else for_a_waterfall
    for_a_waterfall_this(wf)
  }) |> rows_append_distinct(
    primary_key = c("meta.name", "meta.parent", "meta.disaggregation_group",
                    "meta.parent_disaggregation_group"))


  all_waterfalls

}


hmap_normalize_form_in <- function(form_in) {

  as_named_list_of_formula_vector <- function(form_lst){

    chk1 <- as_formula_vector(form_lst)

    if(is_valid_formula_vector(chk1)) {
      form_lst <- list(user_defined_disaggregation_group = chk1)
    } else {
      lst2 <- form_lst |> purrr::map(as_formula_vector)
      chk2 <- lst2 |> purrr::map_lgl(is_valid_formula_vector)

      if(all(chk2)) {
        form_lst <- lst2
      } else {
        stop(
          "The input list must be a non-empty named list of formulas / vector of formulas.",
          call. = FALSE
        )
      }

    }

    if (!is.list(form_lst) || length(form_lst) == 0 || is.null(names(form_lst))) {
      stop(
        "The input list must be a non-empty named list",
        call. = FALSE
      )
    }

    if (any(names(form_lst) == "" | is.na(names(form_lst)))) {
      stop(
        "All elements of input list must have a name.",
        call. = FALSE
      )
    }

    form_lst

  }

  as_formula_vector <- function(x){

    if(is_two_sided_formula(x)) {
      return(c(x))
    }

    if(is_valid_formula_vector(x)) {
      return(x)
    }

    "invalid"

  }

  is_valid_formula_vector <- function(fv) {
    # A valid formula vector MUST be an unnamed list AND not empty
    if (is.list(fv) && length(fv) > 0 && is.null(names(fv))) {
      chk <- fv |> purrr::map_lgl(is_two_sided_formula)
      all(chk)
    } else {
      FALSE
    }
  }

  is_two_sided_formula <- function(form) {
    inherits(form, "formula") && length(form) == 3
  }

  as_named_list_of_formula_vector(form_in)

}


hmap_create_hmap_from_formula <- function(fin, present_hmap){

  # Create hmap from formulas

  fin <- hmap_normalize_form_in(fin)

  all_hmap_names <- present_hmap |>
    unlist() |>
    unname() |>
    unique()

  for_a_formula <- function(form, nname) {

    # Extract variable names from LHS and RHS
    parent_col <- all.vars(form[[2]]) |> unique()
    child_cols <- all.vars(form[[3]]) |> unique()

    if (length(parent_col) != 1) {
      stop(
        "There must be exactly one parent on the left side of the formula.",
        call. = FALSE
      )
    }

    parent_present <- all(parent_col %in% all_hmap_names)
    children_present <- all(child_cols %in% all_hmap_names)

    # Neither side is present in the existing hmap
    if (!parent_present && !children_present) {
      stop(
        paste0(
          "Formula `", nname,
          "` cannot be added: neither all child names nor the parent name ",
          "is present in the existing hierarchy map."
        ),
        call. = FALSE
      )
    }

    # Both sides are already present — relationship is ambiguous
    if (parent_present && children_present) {
      stop(
        paste0(
          "Formula `", nname,
          "` is ambiguous: both the parent and all child names are already ",
          "present in the existing hierarchy map."
        ),
        call. = FALSE
      )
    }

    if (parent_present) {

      # Parent exists
      p_dg <- hmap_which_disaggregation_group(
        meta_names = parent_col,
        hmap = present_hmap
      )

      cn_put <- c(p_dg, nname)

      message("Note: This case is not well explored. Contacting the author for clarification may be helpful.")

    } else {

      # Children exist
      c_dg <- hmap_which_disaggregation_group(
        meta_names = child_cols,
        hmap = present_hmap
      )

      cn_put <- c(nname, c_dg)

    }

    out_hm <- dplyr::tibble(
      col_parent = parent_col,
      col_child = child_cols
    )

    colnames(out_hm) <- cn_put

    out_hm

  }

  for_a_node_name <- function(nname){

    all_maps <- fin[[nname]] |> purrr::map(~for_a_formula(.x, nname)) |> dplyr::bind_rows()

    if(NCOL(all_maps)>2) {
      stop(
        paste0(
          "`", nname, "` combines multiple disaggregation layers: ",
          paste(setdiff(colnames(all_maps), nname), collapse = ", "),
          ". Please use a separate name for each re-aggregation layer."
        ),
        call. = FALSE
      )
    }

    cname <- intersect(colnames(all_maps), colnames(present_hmap))
    rnames <- unique(setdiff(present_hmap[[cname]], all_maps[[cname]]))

    rest <- dplyr::tibble(
      parent = rnames,
      child = rnames
    )

    colnames(rest) <- colnames(all_maps)

    all_maps_filled <- all_maps |> dplyr::bind_rows(rest) |> dplyr::distinct()

    all_maps_filled

  }

  hmap_new_lst <- names(fin) |>
    purrr::map(for_a_node_name)

  hmap_new_lst

}


hmap_add_on_tdf_long_from_formula <- function(tdl, fin){
  # Retrieve all hmaps from formula
  hms <- hmap_create_hmap_from_formula(fin, attr(tdl,"hmap"))

  tdl_out <- tdl

  for(hm1 in hms){
    tdl_out <- hmap_add_on_tdf_long(tdl_out, new_hmap = hm1)
  }

  tdl_out

}


hmap_prune_data <- function(tdl, only_add_disaggregation_group_rank = FALSE, common_granular = FALSE){

  # Prune to bare minimum to add up to main figures

  hm <- attr(tdl, "hmap")
  hs <- hmap_get_stats(hm)

  dgs <- tdl$meta.disaggregation_group |> unique()

  dgt <- hs$rank_info |>
    dplyr::filter(meta.disaggregation_group %in% dgs)

  tdl2 <- tdl |> dplyr::left_join(dgt, by = "meta.disaggregation_group")

  if(!only_add_disaggregation_group_rank){

    if(common_granular){
      tdl_gi <- tdl2 |>
        dplyr::group_by(time, meta.release_tag, meta.price_basis) |>
        dplyr::group_indices()

      tdl2_splits <- split(tdl2, tdl_gi)

      rnks_common <- tdl2_splits |> purrr::map(\(x) unique(x$meta.disaggregation_group_rank)) |> purrr::reduce(intersect)

      dgs_common <- tdl2_splits |> purrr::map(\(x) unique(x$meta.disaggregation_group)) |> purrr::reduce(intersect)

      dgt_common <- dgt |> dplyr::filter(meta.disaggregation_group %in% dgs_common)

      dgt_common_this <- dgt_common |> dplyr::filter(meta.disaggregation_group_rank == min(rnks_common))

      if(NROW(dgt_common_this) >1 ) dgt_common_this <- dgt_common_this[1,]

      if(NROW(dgt_common_this)!=1) stop("Pruning to 'common granular disaggregation group' not possible!", call. = FALSE)

      tdl2 <- tdl2 |> dplyr::group_by(time, meta.release_tag, meta.price_basis) |>
        dplyr::filter(meta.disaggregation_group == dgt_common_this$meta.disaggregation_group)

    } else {
      tdl2 <- tdl2 |> dplyr::group_by(time, meta.release_tag, meta.price_basis) |>
        dplyr::filter(meta.disaggregation_group_rank == min(meta.disaggregation_group_rank))
    }

    tdl2$meta.disaggregation_group_rank <- NULL

  }

  tdl2 |> dplyr::ungroup()
}

hmap_sync_data <- function(tdl){
  # Create all disaggregation layer values.
  aggregate(tdl, type = "component")
}

hmap_resync_data <- function(tdl){
  hmap_prune_data(tdl)
  hmap_sync_data(tdl)
}


# Special functions
hmap_missing_summary <- function(tdl){

  hm <- attr(tdl, "hmap")

  # Check data and see if all layers are proper in each time period

  key_df <- tdl |>
    dplyr::distinct(time, meta.release_tag, meta.price_basis)

  # for a dg
  for_a_dg <- function(dg){
    # Extend key_df to have all possible combination
    key_df_ext <- key_df |>
      dplyr::cross_join(
        dplyr::distinct(
          dplyr::tibble(meta.name = hm[[dg]], meta.disaggregation_group = dg, meta.n_names_in_dg = length(unique( hm[[dg]])))))

    k_chk <- tdl |>
      dplyr::right_join(
        key_df_ext,
        by = c("time","meta.release_tag","meta.price_basis","meta.name","meta.disaggregation_group")
      )

    value_col <- if ("value.level" %in% names(k_chk)) {
      "value.level"
    } else {
      grep("^value\\.", names(k_chk), value = TRUE)[1]
    }

    k_missed <- k_chk |>
      dplyr::filter(is.na(.data[[value_col]]))

    k_missed <- k_missed[c("time","meta.release_tag","meta.price_basis","meta.name","meta.disaggregation_group","meta.n_names_in_dg")] |>
      dplyr::distinct()

    k_missed$meta.full_dg_missed <- length(setdiff(hm[[dg]],k_missed$meta.name))==0

    k_missed
  }

  missing_hs <- colnames(hm) |> purrr::map(for_a_dg) |> dplyr::bind_rows() |> dplyr::as_tibble()

  partial_missing <- missing_hs |> dplyr::filter(!meta.full_dg_missed)

  lo <- list()

  lo$missing_info <- missing_hs
  lo$partial_missing <- partial_missing

  # Name continuity check for the purpose of splicing.
  # There should be at least one release tag across all time points

  n_splice_chk <- tdl |>
    dplyr::group_by(meta.name, meta.disaggregation_group, meta.release_tag, time) |>
    dplyr::mutate(meta.npbs_t = dplyr::n_distinct(meta.price_basis)) |>
    dplyr::group_by(meta.name, meta.disaggregation_group, meta.release_tag) |>
    dplyr::mutate(meta.npbs = dplyr::n_distinct(meta.price_basis),
                  meta.nts = dplyr::n_distinct(time[meta.npbs_t == 2])) |>
    dplyr::group_by(meta.name, meta.disaggregation_group) |>
    dplyr::mutate(meta.npbs_free = dplyr::n_distinct(meta.price_basis),
                  meta.nts_free = dplyr::n_distinct(time[meta.npbs_t == 2])) |>
    dplyr::ungroup() |>
    dplyr::select(meta.name, meta.disaggregation_group, meta.release_tag, meta.npbs, meta.npbs_free, meta.nts, meta.nts_free) |>
    dplyr::distinct() |>
    dplyr::as_tibble()

  lo$continuity_info_for_splicing <- n_splice_chk

  lo$discontinuity_info_for_splicing <- n_splice_chk |> dplyr::filter(meta.npbs<2 & meta.npbs_free < 2)

  lo
}

# from headline_split form of tdf retrieve the hmap or try to retrieve
hmap_extract_from_tdf_headline_split <- function(
    td,
    extract_and_convert_to_tdl = FALSE, only_if_missing = TRUE){


  hm <- attr(td, "hmap")

  if(!is.null(hm) && only_if_missing){
    if(extract_and_convert_to_tdl){
      return(as_tdf_long(td, .hmap = hm))
    } else {
      return(hm)
    }
  }

  # It survives hmap also if present
  cns <- colnames(td) |> setdiff("time") |> unique()
  dummy_hmap <- dplyr::tibble(
    # 1 position is at random and can be anything it will be rectified later
    lvl1 = cns[-1], indicator = cns[1]
  )
  med_time <- td$time[round(median(1:length(td$time)))]

  tdl <- as_tdf_long(td, .hmap = dummy_hmap)

  # Predict wtds based on recent 50 % data only
  tdl_this <- tdl |> dplyr::filter(time >= med_time)
  wts1 <- hmap(tdl_this, retrieve_weight = TRUE)
  if(any(wts1$wtd<0) && (sum(wts1$wtd>0)==1)){
    # This means it solvable
    same_side <- c(wts1$meta.name[wts1$wtd<0], dummy_hmap$indicator)
    same_side <- same_side |> unique()
    hmap2 <- dplyr::tibble(
      lvl1 = same_side, indicator = setdiff(cns, same_side)
    )

    tdl <- as_tdf_long(td, .hmap = hmap2)
    tdl_this <- tdl |> dplyr::filter(time >= med_time)
    wts2 <- hmap(tdl_this, retrieve_weight = TRUE)

    if(!all(wts2$wtd>0)){
      stop("Automatic hmap extraction failed!", call. = FALSE)
    }

    tdl <- hmap(tdl, add_weight = wts2, normalise_weight = round(abs(1-sum(wts2$wtd)), 2))

  } else if(all(wts1$wtd>0)){
    # it mean dummy hmap is actual hmap and the wtd is actual wtd (just add the wts)
    tdl <- hmap(tdl, add_weight = wts1, normalise_weight = round(abs(1-sum(wts1$wtd)), 2))
  } else {
    stop("Automatic hmap extraction failed!", call. = FALSE)
  }

  if(extract_and_convert_to_tdl) return(tdl)

  # Else return only hmap
  hmap(tdl)

}


hmap_transfer_names <- function(tdl, mapping = NULL){
  if(is.null(mapping) || length(mapping)==0 || NROW(mapping)==0) {
    message("No custom mapping supplied; using standard economic abbreviations from the package dictionary.")
    mapping <- econ_common_short_forms()
  }

  if(is.data.frame(mapping)){

    if (!"meta.name" %in% names(mapping)) {
      stop("`mapping` must contain a `meta.name` column.", call. = FALSE)
    }

    rename_col <- setdiff(names(mapping), "meta.name")

    if (length(rename_col) == 0L) {
      stop(
        "`mapping` must contain at least one column besides `meta.name`.",
        call. = FALSE
      )
    }

    if (length(rename_col) > 1L) {
      warning(
        "Multiple rename columns found; using the first: `",
        rename_col[1L], "`.",
        call. = FALSE
      )
    }

    mapping_nm <- mapping |>
      dplyr::filter(!is.na(.data$meta.name), .data$meta.name != "") |>
      dplyr::group_by(.data$meta.name) |>
      dplyr::summarise(
        .value = {
          x <- .data[[rename_col[1L]]]
          x <- x[!is.na(x)]
          if (length(x)) x[1L] else NA_character_
        },
        .groups = "drop"
      ) |>
      dplyr::select(.data$meta.name, .data$.value)

    mapping_nm <- stats::setNames(
      mapping_nm$.value,
      mapping_nm$meta.name
    )

    mapping <- mapping_nm
  }

  hm_this <- attr(tdl, "hmap")
  wt_this <- attr(hm_this, "wtd")

  hm_this2 <- econ_convert_names(hm_this, mapping)
  wt_this2 <- econ_convert_names(wt_this, mapping, only_these_cols = c("meta.name","meta.parent"))
  attr(hm_this2, "wtd") <- wt_this2
  tdl <- econ_convert_names(tdl, mapping, only_these_cols = "meta.name")

  attr(tdl, "hmap") <- hm_this2

  tdl

}
