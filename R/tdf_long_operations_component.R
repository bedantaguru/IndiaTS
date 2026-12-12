
aggregate_component <- function(tdl, n_iter = Inf, silent = FALSE){

  if(NROW(tdl$hmap)==0) stop("Here <hmap> not found! Aggregate operation on component is not defined.", call. = FALSE)

  tdf_long_check_structure(tdl)

  # Early exit for blank tdl
  if(NROW(tdl$data)==0) return(tdl)

  tdl_now <- tdl

  i <- 1

  repeat{

    st_before <- list(
      ndgs =  unique(tdl_now$data$meta.disaggregation_group) |> length(),
      ndgs2 = tdl_now$data |> dplyr::distinct(meta.name, meta.disaggregation_group) |> NROW(),
      nr = NROW(tdl_now$data)
    )

    agg_part <- aggregate_component_part(tdl_now)

    tdl_now <- agg_part$main_agg

    st_after <- list(
      ndgs =  unique(tdl_now$data$meta.disaggregation_group) |> length(),
      ndgs2 = tdl_now$data |> dplyr::distinct(meta.name, meta.disaggregation_group) |> NROW(),
      nr = NROW(tdl_now$data)
    )


    chk <- check_component_disaggregation_layer_completeness(tdl_now)

    if(!chk$any_missed) break()

    if(identical(st_before, st_after)) {
      if(chk$any_missed){
        message(
          "No further progress was made. Exiting the loop. ",
          "There may be incomplete or unresolved layers; please check the hierarchy carefully."
        )
      }
      break()
    }

    i <- i+1

    if(i>n_iter) {

      if(chk$any_missed && !silent){
        warning("Maximum number of iterations reached while aggregating component. Some disaggregation groups may not be fully aggregated.", call. = FALSE)
      }

      break()
    }

  }

  tdl_now

}

check_component_disaggregation_layer_completeness <- function(tdl, detailed_check = TRUE){

  # The arg detailed_check can be disabled for performance gain! But now not
  # focus on performance hence keeping it open (TRUE)

  dat_this <- tdl$data
  hmap_this <- tdl$hmap

  hm <- colnames(hmap_this) %>%
    map(function(cn) {
      hmap_this[cn] %>%
        distinct %>%
        purrr::set_names("meta.name") %>%
        mutate(meta.disaggregation_group = cn)
    }) %>%
    bind_rows()

  hma <- hm %>%
    group_by(meta.disaggregation_group) %>%
    summarise(n_names = n_distinct(meta.name), .groups = "drop")

  dta <- dat_this %>%
    group_by(time, meta.release_tag, meta.price_basis, meta.disaggregation_group) %>%
    summarise(n_names = n_distinct(meta.name), .groups = "drop")

  dta_chk <- dta %>%
    left_join(hma, by = "meta.disaggregation_group", suffix = c("","_expected"))

  dta_missed <- dta_chk %>% filter(n_names!=n_names_expected)

  is_any_missed <- (NROW(dta_missed)>0)


  missed_data_details <- NULL

  if(is_any_missed || detailed_check){
    hm_ext <- dat_this %>%
      distinct(time, meta.release_tag, meta.price_basis, meta.disaggregation_group) %>%
      dplyr::left_join(hm, by = "meta.disaggregation_group", relationship = "many-to-many")
    dat_this_common <- dat_this %>%
      full_join(hm_ext, by = colnames(hm_ext)) %>%
      distinct()
    missed_data_details <- dat_this_common %>% filter(is.na(value.level))
  }

  list(
    any_missed = is_any_missed,
    missed_data = dta_missed %>% select(-n_names, -n_names_expected),
    missed_data_details = missed_data_details
  )

}

aggregate_component_part <- function(tdl){

  hmap <- tdl$hmap

  if(NROW(hmap)==0){
    stop("Nothing to do here as no hmap is present!", call. = FALSE)
  }

  hmap_info <- hmap_get_stats(hmap)

  # For data tracking
  tdl$data$lineage <- ""
  if("meta.data_lineage" %in% colnames(tdl$data)){
    tdl$data$lineage <- tdl$data$meta.data_lineage
  }

  tdl_lst <- split(tdl$data, tdl$data$meta.disaggregation_group)

  tdf_agg_l <- tdl_lst %>%
    map(function(nd) {
      tdf_long_op_for_fixed_dg(nd, hmap = hmap, hmap_info = hmap_info)
    })

  tdf_agg_all <- tdf_agg_l %>% dplyr::bind_rows()

  tdf_agg_all <- tdf_agg_all %>%
    mutate(lineage_len = nchar(lineage))

  tdf_agg_min_lin <- tdf_agg_all %>%
    group_by(time, meta.release_tag, meta.price_basis, meta.name, meta.disaggregation_group) %>%
    dplyr::slice_min(order_by = lineage_len, n = 1, with_ties = FALSE) %>%
    ungroup()

  # lineage data is generated here but not used (kept only for debugging)
  # tdf_agg <- tdf_agg %>% rename(meta.data_lineage = lineage)
  tdf_agg <- tdf_agg_min_lin %>%
    mutate(meta.data_lineage = lineage) %>%
    select(-lineage, -lineage_len)

  # But this is already part of the below tdf_long_check_structure(tdf_agg, hmap)

  tdl_out <- tdf_long_make(
    dat = tdf_agg,
    hmap = hmap
  )

  list(
    main_agg = tdl_out,
    all_agg_dat = tdf_agg_all
  )

}

#' Attach a Parent Disaggregation Layer
#'
#' @description
#' Attaches parent disaggregation metadata to the current dataset. This utility
#' is essential for calculating relative macroeconomic metrics, such as a component's
#' share or its contribution to the growth of an aggregate measure
#' (e.g., calculating the contribution of a specific industry to overall GVA growth).
#'
#' @param .data A data frame or tibble (typically a `tdf_long` object) containing the component data.
#' @param parent_disaggregation_layer A character string specifying the name of the parent disaggregation layer to attach.
#' @param ... Additional arguments passed to specific S3 methods.
#'
#' @return An object of the same class as `.data` with the parent disaggregation layer metadata attached.
#' @export
attach_parent <- function(.data, parent_disaggregation_layer, ...){
  UseMethod("attach_parent")
}

#' @export
attach_parent.tdf_long <- function(.data, parent_disaggregation_layer, ...){
  tdl_interim <- to_tdf_long_list(.data)
  tdl_interim_out <- attach_parent(tdl_interim, parent_disaggregation_layer, ...)
  as_tdf_long(tdl_interim_out)
}

#' @export
attach_parent.tdf_long_list <- function(tdl, parent_disaggregation_layer, ...){

  tdf_long_check_shallow(tdl)

  hmap <- tdl$hmap

  if(NROW(hmap) == 0) {
    stop("Not possible to attach! (No H-map)", call. = FALSE)
  }

  hmap_info <- hmap_get_stats(hmap)

  if(missing(parent_disaggregation_layer)){
    parent_disaggregation_layer <- "indicator" %>% intersect(colnames(hmap))
    if(length(parent_disaggregation_layer)==0){
      stop("indicator column not found in hierarchy map (can not auto set). Please specify the parent_disaggregation_layer argument.", call. = FALSE)
    }
  }

  if(!parent_disaggregation_layer %in% colnames(hmap)){
    stop("Specified parent_disaggregation_layer not found in hierarchy map.", call. = FALSE)
  }

  dat <- tdl$data

  if("meta.parent" %in% colnames(dat)){
    dat <- dat %>% select(-meta.parent)
  }

  if("meta.parent_disaggregation_group" %in% colnames(dat)){
    dat <- dat %>% select(-meta.parent_disaggregation_group)
  }

  child_disaggregation_layers <- hmap_info$from_to_map %>%
    filter(to == parent_disaggregation_layer) %>%
    pull(from)

  this_layers <- c(child_disaggregation_layers, parent_disaggregation_layer)

  if(length(child_disaggregation_layers)==0){
    message("No child disaggregation layers found for the specified parent_disaggregation_layer in hierarchy map.")
  }

  # Note that attach parent dis-aggregation layer filters rows
  dat <- dat %>%
    filter(meta.disaggregation_group %in% this_layers)

  dat2 <- this_layers %>% map(
    function(dg){
      attach_parent_for_a_dg(dg, dat, hmap, parent_disaggregation_layer)
    }
  ) %>% bind_rows()

  tdl$data <- dat2

  tdl

}

attach_parent_for_a_dg <- function(dg, dat, hmap, parent_disaggregation_layer){
  dp <- dat %>% filter(meta.disaggregation_group == dg)
  this_map <- hmap[c(parent_disaggregation_layer,
                     dg)]
  colnames(this_map) <- c("meta.parent", "meta.name")
  this_map <- this_map %>%
    mutate(meta.parent_disaggregation_group = parent_disaggregation_layer)
  this_map <- distinct(this_map)

  dp <- dp %>%
    left_join(this_map, by = "meta.name")
  dp
}


tdf_long_op_for_fixed_dg <- function(nd, hmap, hmap_info){

  if(length(unique(nd$meta.disaggregation_group)) != 1){
    stop("Multiple disaggregation groups found in the data", call. = FALSE)
  }

  # For reverting back to original columns after aggregation
  nd_orig_cols <- colnames(nd)

  # If meta.parent present then remove it
  if("meta.parent" %in% nd_orig_cols){
    nd <- nd %>% select(-meta.parent)
  }


  if(!("meta.accumulation_rule" %in% nd_orig_cols)){
    # Create a dummy accumulation rule column if not present just to ensure that the code runs without error. This will be discarded later in the code.
    nd <- nd %>% mutate(meta.accumulation_rule = "sum")
  }

  if(!("meta.temporal_accumulation_rule" %in% nd_orig_cols)){
    # Create a dummy temporal accumulation rule column if not present just to ensure that the code runs without error. This will be discarded later in the code.
    nd <- nd %>% mutate(meta.temporal_accumulation_rule = "sum")
  }


  agg_fn <- switch(
    nd$meta.accumulation_rule[1],
    "sum" = sum,
    "mean" = mean,
    stop(paste0("Unknown accumulation rule: ", nd$meta.accumulation_rule[1]), call. = FALSE))

  if( "meta.unit" %in% nd_orig_cols){
    # Over multiple meta.names, there can be multiple units. But for a given
    # combination of time, meta.disaggregation_group, meta.price_basis and
    # meta.release_tag, there should be only one unit. This is checked here.

    unit_chk <- nd %>% group_by(time, meta.release_tag, meta.price_basis) %>%
      summarise(n_unit = n_distinct(meta.unit),.groups = "drop") %>%
      filter(n_unit > 1)
    if(NROW(unit_chk) > 0){
      stop("Multiple units found in a single combination of time, meta.disaggregation_group, meta.price_basis and meta.release_tag. Please ensure that each such combination has a unique unit.", call. = FALSE)
    }
  } else {
    # Create a dummy unit column if not present just to ensure that the code runs without error. This will be discarded later in the code.
    nd <- nd %>% mutate(meta.unit = "unit")
  }

  if(!("meta.release_date" %in% nd_orig_cols)){
    # A dummy release date is added here just to ensure that the code runs without error. This will be discarded later in the code.
    nd <- nd %>% mutate(meta.release_date = as.Date("2018-03-15"))
  }

  if(!("meta.release_order" %in% nd_orig_cols)){
    # A dummy release order is added here just to ensure that the code runs without error. This will be discarded later in the code.
    nd <- nd %>% mutate(meta.release_order = 1)
  }

  # This can be inferred again from data or directly nd$meta.disaggregation_group[1]
  hthis <- hmap_which_disaggregation_group(nd$meta.name, hmap = hmap)[1]

  h_to_do <- hmap_info$from_to_map %>%
    filter(from %in% hthis)


  if(NROW(h_to_do)>0){
    # It means some more aggregation is possible

    all_4_pks <- nd %>% distinct(time, meta.release_tag, meta.price_basis, meta.disaggregation_group)

    hs <- h_to_do$to %>%
      map(function(.x){
        tdf_long_op_for_taget_dg(
          .x,
          nd = nd, hmap = hmap,
          hthis = hthis, all_4_pks = all_4_pks, agg_fn = agg_fn,
          nd_orig_cols = nd_orig_cols)
      }) %>%
      # Here each node already have different meta.disaggregation_group and thus will not have any impact of rows_append_distinct. Both rbind and this are same.
      rows_append_distinct(
        primary_key = c("time", "meta.release_tag", "meta.price_basis",
                        "meta.name", "meta.disaggregation_group"))

    # Ideally here also nd and hs would have different dgs and thus rows_append_distinct may be same as rbind.
    final_variant <- rows_append_distinct(
      nd, hs,
      primary_key = c("time", "meta.release_tag", "meta.price_basis",
                      "meta.name", "meta.disaggregation_group")) %>%
      distinct()
  } else {
    final_variant <- nd
  }

  final_variant[intersect(nd_orig_cols, colnames(final_variant))]
}

# Here dg is target dg
tdf_long_op_for_taget_dg <- function(dg, nd, hmap, hthis, all_4_pks, agg_fn, nd_orig_cols){
  this_map <- hmap[c(hthis,dg)]
  colnames(this_map) <- c("meta.name", "meta.parent")
  this_map <- distinct(this_map)
  # This is for future compatibility
  this_map$meta.parent_disaggregation_group <- dg

  this_map_ext <- this_map %>% dplyr::cross_join(all_4_pks)

  nd_dg <- nd %>%
    full_join(
      this_map_ext,
      by = c("time", "meta.release_tag", "meta.price_basis",
             "meta.name", "meta.disaggregation_group"))

  # Which Parent can not be derived.
  any_missing <- nd_dg %>%
    group_by(time, meta.release_tag, meta.price_basis,
             meta.disaggregation_group, meta.parent) %>%
    summarise(v_check = agg_fn(value.level)) %>% filter(is.na(v_check))

  # Removing those parents
  nd_dg_rem_pk_with_missing <- nd_dg %>%
    anti_join(
      any_missing,
      by = c("time", "meta.release_tag", "meta.price_basis",
             "meta.disaggregation_group","meta.parent"))

  if(NROW(nd_dg_rem_pk_with_missing)==0) {
    return(tibble())
  }

  tdf_long_op_for_a_parent_in_fixed_dg(
    nd_dg_rem_pk_with_missing,
    hmap = hmap,
    nd_orig_cols = nd_orig_cols,
    agg_fn = agg_fn)
}

tdf_long_op_for_a_parent_in_fixed_dg <- function(nd_v, hmap, nd_orig_cols, agg_fn){
  if(nd_v$meta.parent[1] == "#root"){
    # no further aggregation possible or not defined.
    return(nd_v)
  }

  # Check if all categories are present or not
  hthis <- hmap_which_disaggregation_group(nd_v$meta.name, hmap = hmap)[1]
  expected_cats <- unique(hmap[[hthis]])
  actual_cats <- unique(nd_v$meta.name)
  missing_cats <- setdiff(expected_cats, actual_cats)
  extra_cats <- setdiff(actual_cats, expected_cats)
  if(length(missing_cats)>0){
    warning(
      paste0("These categories are expected based on hierarchy_map but not found in data for meta.disaggregation_group:- ", hthis, ": ",
             paste0(missing_cats, collapse = ", ")), call. = FALSE)
  }

  if(length(extra_cats)>0){
    warning(
      paste0("These categories are found in data but not expected based on hierarchy_map for meta.disaggregation_group:- ", hthis, ": ",
             paste0(extra_cats, collapse = ", ")), call. = FALSE)
  }

  # Weight infusion
  is_wtd <- hmap_check_wtd(hmap)

  if(is_wtd){
    # Wtd situation
    wtd <- attr(hmap, "wtd")
    normalise <- isTRUE(attr(hmap, "settings")$normalise_wtd)

    nd_v2 <- nd_v |>
      dplyr::left_join(
        wtd, by = c("meta.name", "meta.disaggregation_group", "meta.parent", "meta.parent_disaggregation_group"))

    nd_v2$wtd <- dplyr::if_else(is.na(nd_v2$wtd), 1L, nd_v2$wtd)

    if(normalise){
      nd_v2 <- nd_v2 |>
        dplyr::group_by(
          time, meta.release_tag, meta.price_basis,
          meta.disaggregation_group, meta.parent, meta.parent_disaggregation_group) |>
        dplyr::mutate(wtd = wtd / sum(wtd)) |>
        dplyr::ungroup()
    }

  } else {

    # No wtd situation
    nd_v2 <- nd_v

    nd_v2$wtd  <- 1L

  }

  nd_ag <- nd_v2 %>%
    rename(src = meta.name) %>%
    rename(meta.name = meta.parent) %>%
    group_by(time, meta.name, meta.disaggregation_group, meta.price_basis, meta.release_tag) %>%
    summarise(
      value.level = agg_fn(value.level*wtd),
      meta.unit = meta.unit[1],
      meta.release_date = max(meta.release_date),
      meta.release_order = max(meta.release_order),
      meta.accumulation_rule = meta.accumulation_rule[1],
      meta.temporal_accumulation_rule = meta.temporal_accumulation_rule[1],
      lineage = paste0(lineage[1], " > ", meta.disaggregation_group[1],":", paste0(unique(src), collapse = " + ")),
      .groups = "drop"
    ) %>%
    mutate(
      # no further aggregation possible or not defined.
      meta.parent = "#root"
    )


  hthis <- hmap_which_disaggregation_group(nd_ag$meta.name, hmap = hmap)[1]
  nd_ag <- nd_ag %>%
    mutate(
      meta.disaggregation_group = hthis
    )

  # remove the dummy release date and release order if they were added
  nd_ag <- nd_ag[intersect(nd_orig_cols, colnames(nd_ag))]
  nd_ag
}

# Discrepancy calculation
# note: this is written after tdl df form
component_discrepancy <- function(tdl, discrepancy_tag = "discrepancy"){

  hm <- hmap(tdl)
  non_indicators <- intersect(colnames(hm), tdl$meta.disaggregation_group) |> setdiff("indicator")

  indi_actual <- tdl |> dplyr::filter(meta.disaggregation_group == "indicator")

  for_a_dg <- function(dg){
    t_this <- tdl |> dplyr::filter(meta.disaggregation_group == dg)

    # No change if discrepancy_tag already there
    if(discrepancy_tag %in% t_this$meta.name) {
      return(
        t_this |> dplyr::filter(FALSE)
      )
    }

    attr(t_this, "hmap") <- hm[c(dg,"indicator")]
    agg <- aggregate(t_this, type = "component")
    agg_indi <- agg |> dplyr::filter(meta.disaggregation_group == "indicator")
    disc <- agg_indi |>
      dplyr::inner_join(
        indi_actual,
        by = c("time", "meta.release_tag", "meta.price_basis",
               "meta.name", "meta.disaggregation_group"),
        suffix = c("","_actual")
      )

    disc <- disc |>
      dplyr::mutate(value.level_calc = value.level) |>
      dplyr::mutate(value.level = value.level_actual - value.level_calc)

    disc$meta.name <- discrepancy_tag
    disc$meta.disaggregation_group <- dg

    disc[colnames(t_this)]
  }

  for_all_dgs <- non_indicators |> purrr::map(for_a_dg) |> dplyr::bind_rows()

  if(NROW(for_all_dgs)==0) {
    message("The <discrepancy> is already added!")
    return(tdl)
  }

  tdlo <- tdl |> dplyr::bind_rows(for_all_dgs)

  hmo <- dplyr::bind_rows(
    hm,
    as.list(stats::setNames(
      rep(discrepancy_tag, ncol(hm)),
      names(hm)
    ))
  )
  # replace for indicator
  hmo$indicator <- hm$indicator[1]

  attr(tdlo, "hmap") <- hmo

  tdlo


}



make_consistent_disaggregation_groups <- function(
    tdl,
    fixed = c("upper","lower")){
  tdll <- to_tdf_long_list(tdl)
  tl2 <- make_consistent_disaggregation_groups_legacy(
    tdll, fixed = fixed)
  as_tdf_long(tl2)
}

# Calculate higher or lower dgs from lower of higher dgs respectively
make_consistent_disaggregation_groups_legacy <- function(
    tdl,
    fixed = c("upper","lower")){

  hinfo <- hmap_get_stats(tdl$hmap)

  fixed <- match.arg(fixed)

  if(fixed == "lower"){
    make_consistent_dg_lower_fixed(tdl, hinfo = hinfo)
  } else {
    make_consistent_dg_upper_fixed(tdl, hinfo = hinfo)
  }

}

make_consistent_dg_lower_fixed <- function(tdl, hinfo){

  hid <- hinfo$from_to_map
  hid <- hid %>%
    distinct(dg = from, lvl = lvl_up_from) %>%
    bind_rows(hid %>% distinct(dg = to, lvl = lvl_up_to)) %>% distinct()
  hid <- hid %>% group_by(dg) %>% summarise(lvl = as.integer(mean(lvl)))
  hid <- hid %>% rename(meta.disaggregation_group = dg)

  td <- tdl$data

  td <- td  %>%
    left_join(
      hid,
      by = "meta.disaggregation_group"
    )

  rel_col <- c("meta.release_order","meta.release_date") |> intersect(colnames(td))

  if(length(rel_col)==0) {
    chk_rels <- td$meta.release_tag |> unique() |> length()
    if(chk_rels==1){
      td$meta.release_order <- 1L
      rel_col <- "meta.release_order"
    } else {
      stop("Multiple release tag present without sorting column!", call. = FALSE)
    }
  }


  td_granular_most_dgs <- td %>%
    group_by(time, meta.release_tag, meta.price_basis) %>%
    filter(lvl == max(lvl)) %>%
    ungroup()

  td_granular_most_dgs <- td_granular_most_dgs[c(
    "time",
    "meta.release_tag", "meta.price_basis", "meta.name", "meta.disaggregation_group",
    "value.level", rel_col
  )]

  tdl_interim <- tdl

  tdl_interim$data <- td_granular_most_dgs

  tdl_interim_filled <- aggregate_component(tdl_interim)

  tdl_interim_filled

}

make_consistent_dg_upper_fixed <- function(tdl, hinfo){

  # Quite Inefficient as just to compute indicator level discrepancy multiple time sum is happening.
  # But since wtd etc are there same route is taken may be aggregate_component can be tuned for only calculation up-to indicator.

  chk <- tdl$data |> dplyr::filter(meta.disaggregation_group == "indicator") |> dplyr::distinct(meta.name)

  if(NROW(chk)!=1) stop("Note: disaggregation_group == 'indicator' should have only one name (for this to work)!", call. = FALSE)

  tdl_1 <- make_consistent_dg_lower_fixed(tdl, hinfo)

  d1 <- tdl$data
  d2 <- tdl_1$data

  # note since meta.disaggregation_group == indicator its safe to assume only one name present
  # So instead of this :- join_cols <- c("time", "meta.release_tag", "meta.price_basis", "meta.name", "meta.disaggregation_group")
  join_cols <- c("time", "meta.release_tag", "meta.price_basis")

  d2 <- d2 |>
    dplyr::filter(meta.disaggregation_group == "indicator") |>
    dplyr::select(dplyr::all_of(join_cols), .added_up = value.level)

  d1_indi <- d1 |>
    dplyr::filter(meta.disaggregation_group == "indicator") |>
    dplyr::select(dplyr::all_of(join_cols), .original = value.level)

  d1_indi <- d1_indi |> dplyr::inner_join(d2, by = join_cols)

  d1_indi$.frac <- d1_indi$.original/d1_indi$.added_up

  d3 <- d1 |>
    dplyr::left_join(d1_indi, by = join_cols)

  d3$value.level <- d3$value.level*d3$.frac

  d3 <- d3[colnames(d1)]

  tdl$data <- d3

  make_consistent_dg_lower_fixed(tdl, hinfo)

}

make_consistent_dg_upper_fixed_legacy <- function(tdl, hinfo, waterfall_idx = NULL){



  if(is.null(waterfall_idx)){
    waterfall_idx <- map(hinfo$waterfalls, length) %>% unlist() %>% which.max()
  }

  this_waterfall <- hinfo$waterfalls[[waterfall_idx]]

  sub_sets <- matrix(
    c(this_waterfall[-length(this_waterfall)], this_waterfall[-1]), ncol = 2)


  adj_part <- 1:NROW(sub_sets) %>%
    map(function(i){
      make_consistent_dg_upper_fixed_two_dgs(
        tdl = tdl, hinfo = hinfo,
        dg_1 = sub_sets[i,1], dg_2 = sub_sets[i,2])
    }) %>%
    # Though bind_rows is safe here
    rows_append_distinct(
      primary_key = c("time", "meta.release_tag", "meta.price_basis",
                      "meta.name", "meta.disaggregation_group")
    )

  adj_part2 <- tdl$data %>% filter(meta.disaggregation_group == this_waterfall[length(this_waterfall)])

  adj_whole <- adj_part %>%
    # Though bind_rows is safe here
    rows_append_distinct(
      adj_part2,
      primary_key = c("time", "meta.release_tag", "meta.price_basis",
                      "meta.name", "meta.disaggregation_group")
    )

  tdl_out <- tdl

  tdl_out$data <- adj_whole

  tdl_out

}

make_consistent_dg_upper_fixed_two_dgs <- function(tdl, hinfo, dg_1, dg_2){

  chk <- hinfo$from_to_map %>% filter(from == dg_1, to == dg_2)

  if(NROW(chk)==0){
    stop("dg_1 must be more granular (lower aggregation level) than dg_2", call. = FALSE)
  }

  twp <- attach_parent(tdl, parent_disaggregation_layer = dg_2)

  d_dg1 <- twp$data %>%
    filter(meta.disaggregation_group == dg_1)

  d_dg2 <- twp$data %>%
    filter(meta.disaggregation_group == dg_2) %>%
    select(time,
           meta.release_tag, meta.price_basis,
           meta.parent, meta.parent_disaggregation_group,
           value.parent_level = value.level)

  d_dg1 <- d_dg1 %>%
    left_join(
      d_dg2,
      by = c("time",
             "meta.release_tag", "meta.price_basis", "meta.parent",
             "meta.parent_disaggregation_group"))

  d_dg1 <- d_dg1 %>%
    group_by(
      time,
      meta.release_tag, meta.price_basis,
      meta.parent, meta.parent_disaggregation_group) %>%
    mutate(value.level_adj = value.level*value.parent_level/sum(value.level)) %>%
    ungroup()

  d_dg1 %>%
    select(time, meta.release_tag, meta.price_basis, meta.name, meta.disaggregation_group, value.level = value.level_adj)

}



