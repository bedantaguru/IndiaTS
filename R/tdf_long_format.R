
#' @export
as_tdf_long <- function(.data, .hmap = NULL, ...){
  UseMethod("as_tdf_long")
}

#' @export
as_tdf_long.tbl <- function(.data, .hmap = NULL, convert_values = TRUE, ...){

  if(is.null(.hmap)){
    .hmap <- tibble::tibble()
  }

  d1 <- tdf_long_check_structure(dat = .data, hmap = .hmap)

  if(convert_values){
    d1 <- d1 |>
      dplyr::mutate(dplyr::across(tidyselect::starts_with("value."), as.numeric))
  }

  d2 <- tibble_with_attrs(d1, hmap = .hmap)
  class(d2) <- tdf_long_class
  d2
}

#' @export
as_tdf_long.data.frame <- as_tdf_long.tbl

#' @export
as_tdf_long.tdf <- function(.data, .hmap = NULL, value_col_name = "level", ...){

  if(length(value_col_name)!=1) stop("Invalid <value_col_name>", call. = FALSE)

  value_col_name <- value_col_name |>
    tolower() |>
    stringr::str_remove_all("value\\.")

  value_col_name_this <- paste0("value.", value_col_name)

  d1 <- .data |>
    tidyr::pivot_longer(cols = where(is.numeric), names_to = "meta.name", values_to = value_col_name_this)

  chk <- c(
    setdiff(colnames(d1), c("time", "meta.name", value_col_name_this)),
    setdiff(c("time", "meta.name", value_col_name_this), colnames(d1))
  )

  if(length(chk)!=0) stop("Unknown format of data!", call. = FALSE)

  d1 <- d1 |>
    dplyr::mutate(
      meta.release_tag = "#main",
      meta.release_order = 0,
      meta.price_basis = "AsIs")

  if(is.null(.hmap) && !is.null(hmap(.data))){
    # retrieve from .data itself
    .hmap <- hmap(.data)
  }

  if(is.data.frame(.hmap) && !is.null(.hmap)){
    d2 <- d1 |> dplyr::distinct(meta.name)
    d2$meta.disaggregation_group <- NA_character_

    all_names_in_hmap <- unique(as.character(as.matrix(.hmap)))

    extra_names <- setdiff(d2$meta.name, all_names_in_hmap)
    if (length(extra_names) > 0) {
      stop(
        "There are extra names apart from those present in hmap: ",
        paste(extra_names, collapse = ", "),
        call. = FALSE
      )
    }

    # Sequential name assignment

    while(anyNA(d2$meta.disaggregation_group)){

      dgn <- d2$meta.name[is.na(d2$meta.disaggregation_group)] |>
        hmap_which_disaggregation_group(hmap = .hmap)

      d2$meta.disaggregation_group[d2$meta.name %in% .hmap[[dgn]]] <- dgn

    }

    if(any(is.na(d2$meta.disaggregation_group))){
      stop("At least a name not mapped to a disaggregation group!", call. = FALSE)
    }

    d1 <- d1 |> dplyr::left_join(d2, by = "meta.name")

  } else {
    d1$meta.disaggregation_group <- "indicator"
  }

  # Filter value.level NA
  d1 <- d1[!is.na(d1[[value_col_name_this]]),]

  as_tdf_long.tbl(.data = d1, .hmap = .hmap, ...)

}

#' @export
as_tdf_long.tdf_long_list <- function(.data, ...){
  # Here .hmap will be completely ignored even if passed as .data is
  # tdf_long_list object This is porper but since tdf_long_list is already
  # validated entry this furthe check may be avoided : Kepping for reference :
  #
  # as_tdf_long.tbl(.data = dplyr::as_tibble(.data$data), .hmap =
  # dplyr::as_tibble(.data$hmap), ...)
  dout <- tibble_with_attrs(
    dplyr::as_tibble(.data$data),
    hmap = dplyr::as_tibble(.data$hmap))
  class(dout) <- tdf_long_class
  dout

}

# Helpers

to_tdf_long_list <- function(tdf_long_obj){
  tdf_long_make(
    dat = dplyr::as_tibble(tdf_long_obj),
    hmap = attr(tdf_long_obj, "hmap"),
    add_latest = FALSE,
    minimal = TRUE,
    retain_known_disaggregation_groups_only = FALSE)
}

# Functions for tdf_long_list (actual back-end it was initially designed for)
tdf_long_check_structure  <- function(
    dat, hmap,
    add_latest = FALSE,
    retain_known_disaggregation_groups_only = FALSE){

  if(is.list(dat) && !is.data.frame(dat)){
    if(!all(c("data", "hmap") %in% names(dat))){
      stop("When list supplied it should be a list with 'data' and 'hmap' elements.", call. = FALSE)
    }
    return(
      tdf_long_check_structure(
        dat = dat$data, hmap = dat$hmap,
        add_latest =  add_latest,
        retain_known_disaggregation_groups_only = retain_known_disaggregation_groups_only)
    )
  }

  if(!is.data.frame(dat)){
    stop("dat should be a data.frame or tibble.", call. = FALSE)
  }

  if(!is.data.frame(hmap)){
    stop("hmap should be a data.frame or tibble.", call. = FALSE)
  }

  value_cols <- colnames(dat)[colnames(dat) %>% str_detect("^value\\.")]
  meta_cols <- colnames(dat)[colnames(dat) %>% str_detect("^meta\\.")]

  if(length(value_cols)==0){
    stop("Input data.frame must have at least one column starting with 'value.'!", call. = FALSE)
  }

  if(!"time" %in% colnames(dat)){
    stop("Input data.frame must have a 'time' column!", call. = FALSE)
  }

  other_cols <- colnames(dat)[!(colnames(dat) %>% str_detect("^value\\.") | colnames(dat) %>% str_detect("^meta\\.") | colnames(dat) %>% str_detect("^time$"))]
  if(length(other_cols)>0){
    warning(paste0("These columns do not start with 'value.' or 'meta.' and are not 'time'. They will be ignored: ",
                   paste0(other_cols, collapse = ", ")))
  }

  # take only required columns
  dat <- dat[c("time", value_cols, meta_cols)]

  # Possible change of data
  dat2 <- tdf_long_cast_required_cols(dat)

  dat2 <- tdf_long_release_tag_task(dat2, add_latest = add_latest)

  # check if meta.name and meta.disaggregation_group values are present in hierarchy map
  dat2 <- tdf_long_hierarchy_map_task(dat2, hmap, retain_known_disaggregation_groups_only = retain_known_disaggregation_groups_only)

  # check time column
  dat2 <- tdf_long_time_task(dat2)

  return(invisible(dat2))

}

tdf_long_cast_required_cols <- function(dat){

  if(!("meta.name" %in% colnames(dat))){
    dat <- dat %>% mutate(`meta.name` = "indicator")
  }

  if(!"meta.disaggregation_group" %in% colnames(dat)){
    dat <- dat %>% mutate(`meta.disaggregation_group` = "indicator")
  }

  if(!"meta.price_basis" %in% colnames(dat)){
    dat <- dat %>% mutate(`meta.price_basis` = "as-is")
  }

  if(!"meta.release_tag" %in% colnames(dat)){
    dat <- dat %>% mutate(`meta.release_tag` = "as-is")
  }

  dat
}


tdf_long_release_tag_task <- function(dat, add_latest = FALSE){

  if(add_latest){
    dat2 <- dat %>% filter(meta.release_tag != "#main")
  } else {
    dat2 <- dat
  }

  if(NROW(dat2)==0) return(dat)

  chk <- dat2 %>% distinct() %>%
    group_by(time, meta.name, meta.disaggregation_group, meta.price_basis) %>%
    count() %>% filter(n>1)

  if(NROW(chk) > 0){

    chk2 <- dat2 %>%
      group_by(time, meta.name, meta.disaggregation_group, meta.price_basis, meta.release_tag) %>%
      cols_causing_group_variation()

    if(length(chk2) > 0){
      stop(
        paste0("The following columns have multiple values for the same combination of time, meta.name, meta.disaggregation_group, meta.price_basis and meta.release_tag. Please ensure that these columns have only one value for each unique combination of the grouping variables: ",
               paste0(chk2, collapse = ", ")), call. = FALSE)
    }



    if(add_latest){

      if(!("meta.release_date" %in% colnames(dat2)) & !("meta.release_order" %in% colnames(dat2))){
        stop("To determine the latest revision it is required to have either 'meta.release_date' or 'meta.release_order' column in the data. Please ensure that at least one of these columns is present to identify the latest revision.", call. = FALSE)
      }

      # if  meta.release_date exists then take the latest revision only based on release date otherwise take the latest revision based on release order
      if("meta.release_date" %in% colnames(dat2)){
        dpart <- dat2 %>% group_by(time, meta.name, meta.disaggregation_group, meta.price_basis) %>%
          slice_max(order_by = meta.release_date, n = 1, with_ties = FALSE) %>%
          ungroup()
      } else if("meta.release_order" %in% colnames(dat2)){
        # if release date is not there but release tag is there then take the latest revision based on release tag order (assuming release tag has a natural order in the data)
        dpart <- dat2 %>% group_by(time, meta.name, meta.disaggregation_group, meta.price_basis) %>%
          slice_max(order_by = meta.release_order, n = 1, with_ties = FALSE) %>%
          ungroup()
      }

      dpart <- dpart %>% mutate(meta.release_tag = "#main")
      dat2 <- bind_rows(dat2, dpart)

    }

  } else {
    if(add_latest){
      dat2 <- dat2 %>% mutate(meta.release_tag = "#main")
    }
  }

  return(dat2)

}


tdf_long_hierarchy_map_task <- function(
    dat, hmap,
    retain_known_disaggregation_groups_only = FALSE) {
  known_dgs <- colnames(hmap)
  data_dgs <- dat$meta.disaggregation_group %>% unique()

  if(is.data.frame(hmap)){
    if(NROW(hmap)==0){
      # Early return as there is nothing to validate
      # All next dependent methods will be skipping if hmap is empty
      return(dat)
    }
  }

  # Early exit nothing to validate
  if(NROW(dat)==0) return(dat)

  if(!("indicator" %in% colnames(hmap))){
    stop("Hierarchy map must have an 'indicator' column representing the indicator level. Please check the hierarchy_map.", call. = FALSE)
  }

  if(length(unique(hmap$indicator))!=1){
    stop("Hierarchy map 'indicator' column should have only one unique value representing the indicator level. Please check the hierarchy_map.", call. = FALSE)
  }

  if(length(intersect(known_dgs, data_dgs)) == 0){
    stop("None of the disaggregation groups in data are present in hierarchy_map. Please check the data and hierarchy_map.", call. = FALSE)
  }

  not_in_hmap_dgs <- setdiff(data_dgs, known_dgs)
  if(length(not_in_hmap_dgs) > 0){

    if(retain_known_disaggregation_groups_only){
      warning(paste0("These disaggregation groups are present in data but not in hierarchy_map. They will be filtered out: ",
                     paste0(not_in_hmap_dgs, collapse = ", ")), call. = FALSE)
      dat <- dat %>% filter(meta.disaggregation_group %in% known_dgs)
    } else{
      warning(paste0("These disaggregation groups are present in data but not in hierarchy_map: ",
                     paste0(not_in_hmap_dgs, collapse = ", ")), call. = FALSE)
    }

  }

  all_possible_names <- hmap %>% as.matrix() %>% as.character() %>%
    unique() %>% str_clean() %>% unique()

  all_dat_names <- dat$meta.name %>% unique() %>% str_clean() %>% unique()

  in_data_but_not_in_hmap <- setdiff(all_dat_names, all_possible_names)

  if(length(in_data_but_not_in_hmap) > 0){
    if(retain_known_disaggregation_groups_only){
      warning(paste0("These meta.name values are present in data but not in hierarchy_map. They will be filtered out: ",
                     paste0(in_data_but_not_in_hmap, collapse = ", ")), call. = FALSE)
      dat <- dat %>% filter(str_clean(meta.name) %in% all_possible_names)
    } else{
      warning(paste0("These meta.name values are present in data but not in hierarchy_map: ",
                     paste0(in_data_but_not_in_hmap, collapse = ", ")), call. = FALSE)
    }
  }

  return(dat)

}

tdf_long_time_task <- function(dat){

  if(NROW(dat)==0) return(dat)

  dat$time <- as_fiscal_period(dat$time)

  if(!is_continuous(dat$time)){
    stop("Time column should have continuous values without gaps. Please check the time column for any missing periods.", call. = FALSE)
  }

  fqs <- frequency(dat$time)
  if(length(unique(fqs))>1){
    stop("Multiple frequencies found in time column. Please ensure that all entries in time column have the same frequency.", call. = FALSE)
  }

  dat

}

tdf_long_make <- function(
    dat, hmap,
    add_latest = TRUE, retain_known_disaggregation_groups_only = TRUE,
    minimal = FALSE){

  if(is.list(dat) && !is.data.frame(dat)){
    if(!all(c("data", "hmap") %in% names(dat))){
      stop("When list supplied it should be a list with 'data' and 'hmap' elements.", call. = FALSE)
    }
    return(
      tdf_long_make(
        dat = dat$data, hmap = dat$hmap,
        add_latest =  add_latest,
        retain_known_disaggregation_groups_only = retain_known_disaggregation_groups_only,
        minimal = minimal)
    )
  }

  if(!minimal){
    dat2 <- tdf_long_check_structure(
      dat,
      hmap = hmap,
      add_latest = add_latest,
      retain_known_disaggregation_groups_only = retain_known_disaggregation_groups_only)

    obj <- list(data = dat2, hmap = hmap)
  } else {
    obj <- list(data = dat, hmap = hmap)
  }

  class(obj) <- tdf_long_list_class
  obj

}


tdf_long_check_shallow <- function(obj, return_result = FALSE){
  if(!is.list(obj)){
    if(return_result) return(FALSE)
    stop("Object should be a list with 'data' and 'hmap' elements.", call. = FALSE)
  }

  if(!all(c("data", "hmap") %in% names(obj))){
    if(return_result) return(FALSE)
    stop("Object should be a list with 'data' and 'hmap' elements.", call. = FALSE)
  }

  if(!is.data.frame(obj$data)){
    if(return_result) return(FALSE)
    stop("The 'data' element of the object should be a data.frame or tibble.", call. = FALSE)
  }

  if(!is.data.frame(obj$hmap)){
    if(return_result) return(FALSE)
    stop("The 'hmap' element of the object should be a data.frame or tibble.", call. = FALSE)
  }

  if(!inherits(obj, tdf_long_list_class)){
    warning(paste0("Object should have class ", paste0(tdf_long_list_class[1], collapse = ", ")), call. = FALSE)
  }

  return(invisible(TRUE))
}

is_valid_derived_tdf_long <- function(df_main, df_derived){

  if(NROW(df_main)!=NROW(df_derived)) return(FALSE)

  chk <- df_main |>
    dplyr::anti_join(
      df_derived,
      by = intersect(colnames(df_main), colnames(df_derived)))

  if(NROW(chk)>0) return(FALSE)

  chk <- df_derived |>
    dplyr::anti_join(
      df_main,
      by = intersect(colnames(df_main), colnames(df_derived)))

  if(NROW(chk)>0) return(FALSE)

  ats <- attributes(df_main)
  ats_der <- attributes(df_derived)

  if(!identical(ats$hmap, ats_der$hmap)) return(FALSE)

  if(length(setdiff(ats$class, ats_der$class))!=0) return(FALSE)

  return(TRUE)
}

