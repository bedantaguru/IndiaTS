
# es:eSankhyiki Read data from https://www.esankhyiki.gov.in/
# eSankhyiki is a software for data entry and management of statistical data. It is widely used in India for various statistical surveys and data collection activities.

es_load_predefined_data <- function(which_data) {
  fn <- get_extdata_path(paste0("es_", str_clean(which_data, no_space = TRUE)))
  if(file.exists(fn)){
    readRDS(fn)
  } else {
    stop("No predefined hmap found for the specified type: ", which_data)
  }
}

es_convert_gva_proc1 <- function(dn, hmap) {
  if(NROW(dn) == 0) return(tibble::tibble())

  dout <- es_convert_gva_proc1_part(dn, hmap)
  dout2 <- NULL
  it <- 0

  # Repeat for completeness attempt
  while(TRUE){

    d_not_done <- dn %>% anti_join(dout, by = "row_id")

    if(NROW(d_not_done)>0){
      tryCatch({
        dout2 <- es_convert_gva_proc1_part(d_not_done, hmap)
        dout <- rows_append_distinct(
          dout, dout2,
          primary_key = c("time", "revision", "price_basis", "meta.name", "meta.disaggregation_group"))
      }, error = function(e) NULL)
    }

    it <- it + 1
    if(NROW(d_not_done)==0) break()
    if(NROW(dout2)==0) break()
    if(it > 4) break()
  }


  if(NROW(d_not_done)>0){

    done_lvls <- dout |> dplyr::distinct(meta.name, meta.disaggregation_group) |>
      tidyr::pivot_wider(names_from = meta.disaggregation_group, values_from = meta.name, values_fn = list)

    hinf <- hmap_get_stats(hmap)

    upper_names <- names(done_lvls) |>
      purrr::map(\(nn){
        this_rnk <- hinf$rank_info |> dplyr::filter(meta.disaggregation_group==nn) |> pull(meta.disaggregation_group_rank) |> min()
        uppers <- hinf$rank_info |> dplyr::filter(meta.disaggregation_group_rank>this_rnk)
        if(length(uppers)==0){
          return(NULL)
        }
        sets <- c(nn, uppers$meta.disaggregation_group) |> unique()
        hthis <- hmap[sets]
        # cutout which are done already
        hthis <- hthis[hthis[[nn]] %in% done_lvls[[nn]][[1]],]

        hthis[[nn]] <- NULL
        hthis |> unlist() |> as.character() |> unique()
      })

    upper_names <- upper_names |> unlist() |> as.character() |> unique()

    d_not_done_in_upper <- d_not_done |> dplyr::filter(industry %in% upper_names)
    d_not_done_not_in_upper <- d_not_done |> dplyr::filter(!(industry %in% upper_names))


    if(NROW(d_not_done_not_in_upper)>0){
      stop("[Not Developed] If you see this please contact developers. ",
           "It means there are some rows that could not be mapped to any disaggregation group for time: ",
           unique(d_not_done_not_in_upper$time)[1], " and revision: ",
           unique(d_not_done_not_in_upper$revision)[1],
           ". Please check the input data and the hmap.", call. = FALSE)
    }

    if(NROW(d_not_done_in_upper)>0){
      message("Some intermediate-layer data have been omitted, as their granular details have already been captured and can be replicated from those figures. Number of rows omitted: ", NROW(d_not_done_in_upper))
    }


  }

  dout

}

es_convert_gva_proc1_part <- function(dn, hmap){
  if(NROW(dn) == 0) return(tibble::tibble())

  dout <- tibble::tibble()

  if("industry" %in% colnames(dn)){
    if("subindustry" %in% colnames(dn)){
      dn_ind <- dn %>% filter(is.na(subindustry))
    } else {
      dn_ind <- dn
    }

    chk <- dn_ind %>% group_by(industry, price_basis) %>%
      cols_causing_group_variation()

    if(length(chk)>0) {
      stop(
        "The combination of industry and price_basis is not unique. ",
        "Please check the input data for industry category (one example): ",
        paste0(unique(dn_ind$industry)[1], collapse = ", "), " and price basis: ",
        paste0(unique(dn_ind$price_basis)[1], collapse = ", "), call. = FALSE)
    }

    dgs <- hmap_which_disaggregation_group(dn_ind$industry, hmap)

    if(all(!is.na(dgs)) && length(dgs)>0){

      dn_ind_part <- dgs %>% map(
        function(dg){
          d0 <- dn_ind %>%
            filter(str_clean(industry) %in% str_clean(hmap[[dg]]))

          d0 <- d0 %>%
            mutate(meta.name = industry,
                   meta.disaggregation_group = dg) %>%
            select(-industry)

          not_preset <- str_clean(hmap[[dg]]) %>% setdiff(str_clean(d0$meta.name))

          if(length(not_preset)>0){
            stop("These industry categories are not present in the input data but are expected based on the hmap for disaggregation group:- ", dg, ":- ",
                 paste0(not_preset, collapse = ", "), call. = FALSE)
          }

          d0

        }
      ) %>% bind_rows()

      dn_ind_part <- dn_ind_part %>% select(time, revision, price_basis, meta.name, meta.disaggregation_group, value, row_id, unit)
      dout <- dout %>% bind_rows(dn_ind_part)

    }

  }

  if(("subindustry" %in% colnames(dn)) && ("industry" %in% colnames(dn))){
    dn_sub <- dn %>% filter(!is.na(subindustry))
    dgs <- hmap_which_disaggregation_group(dn_sub$subindustry, hmap)

    if(all(!is.na(dgs)) && length(dgs)>0){
      dn_sub_part <- dgs %>% map(
        function(dg){
          d0 <- dn_sub %>%
            filter(str_clean(subindustry) %in% str_clean(hmap[[dg]]))

          d0 <- d0 %>%
            mutate(meta.name = subindustry,
                   meta.disaggregation_group = dg) %>%
            select(-subindustry, -industry)

          not_preset <- str_clean(hmap[[dg]]) %>% setdiff(str_clean(d0$meta.name))

          if(length(not_preset)>0){
            # Search in industry level if not found in subindustry
            d1 <- dn_ind %>%
              filter(str_clean(industry) %in% str_clean(hmap[[dg]]))

            d1 <- d1 %>%
              mutate(meta.name = industry,
                     meta.disaggregation_group = dg) %>%
              select(-subindustry, -industry)

            d0 <- d0 %>%
              bind_rows(d1)

            not_preset <- str_clean(hmap[[dg]]) %>% setdiff(str_clean(d0$meta.name))

            # Now raise error as no way to get those
            if(length(not_preset)>0){
              stop("These subindustry categories are not present in the input data but are expected based on the hmap for disaggregation group:- ", dg, ":- ",
                   paste0(not_preset, collapse = ", "), call. = FALSE)

            }

          }

          d0


        }
      ) %>% bind_rows()

      dn_sub_part <- dn_sub_part %>% select(time, revision, price_basis, meta.name, meta.disaggregation_group, value, row_id, unit)
      dout <- dout %>% bind_rows(dn_sub_part)

    }

  }

  # institutional_sector processing can be added similarly if needed
  # TODO
  if("institutional_sector" %in% colnames(dn)){
    dn_inst <- dn %>%
      filter(is.na(industry) & is.na(subindustry) & !is.na(institutional_sector))

    dgs <- hmap_which_disaggregation_group(dn_sec$institutional_sector, hmap)

    if(!is.na(dgs) && length(dgs)>0){

      dn_inst_part <- dgs %>% map(
        function(dg){
          d0 <- dn_inst %>%
            filter(str_clean(institutional_sector) %in% str_clean(hmap[[dg]]))

          d0 <- d0 %>%
            mutate(meta.name = institutional_sector,
                   meta.disaggregation_group = dg) %>%
            select(-institutional_sector)

          not_preset <- str_clean(hmap[[dg]]) %>% setdiff(str_clean(d0$meta.name))

          if(length(not_preset)>0){
            stop("These institutional sector categories are not present in the input data but are expected based on the hmap for disaggregation group:- ", dg, ":- ",
                 paste0(not_preset, collapse = ", "), call. = FALSE)
          }

          d0

        }
      ) %>% bind_rows()

      dn_inst_part <- dn_inst_part %>%
        select(time, revision, price_basis, meta.name, meta.disaggregation_group, value, row_id, unit)
      dout <- dout %>% bind_rows(dn_inst_part)
    }

  }

  dout

}

es_gva_annual_revision_summary <- function(dat) {

  ds <- dat %>% distinct(year, base_year, revision, industry, subindustry, institutional_sector)
  ds <- ds %>% mutate(
    industry = str_clean(industry),
    subindustry = str_clean(subindustry),
    institutional_sector = str_clean(institutional_sector)
  )

  f_str <- function(x){
    x <- x[!is.na(x)] %>% unique()
    p1 <- x %>% sort() %>% paste0(collapse = "; ")
    paste0("(", length(x), ") : ", p1)
  }

  ds1 <- ds %>% group_by(year, base_year, revision) %>%
    summarise_all(f_str)

  ds2 <- ds1 %>%
    group_by(industry, subindustry, institutional_sector) %>%
    summarise_all(f_str)

  ds2

}






es_convert_gva_common <- function(
    dat,
    hmap = NULL,
    expected_cols,
    required_cols,
    can_keep_cols = character(0),
    cat_cols,
    freq_to_check = NULL,
    time_fn,                       # function(dat) returns vector 'time'
    remove_empty_cat_cols = FALSE, # logical: do annual-style rem_cats pruning
    use_rev_meta = FALSE,          # logical: attach rev_meta (annual)
    add_na_in_rev_meta =  TRUE,    # logical: treat NA as valid revision (back series)
    static_revision_tag = NULL,    # used for quarterly to set revision
    auto_discard_extra_cols  = TRUE# used for deletion of extra cols after checking no variation being caused by them
) {
  # load hmap if needed
  if (missing(hmap) || is.null(hmap)) {
    hmap <- es_load_predefined_data("hmap_gva")
  }

  na_block <- dat |>
    dplyr::filter(is.na(constant_price) | is.na(current_price))

  if (NROW(na_block) > 0L) {
    message(
      stringr::str_c(
        NROW(na_block),
        " row(s) contain NA in constant_price or current_price and will be removed."
      )
    )
    dat <- dat |>
      dplyr::filter(!is.na(constant_price), !is.na(current_price))
  }

  # column name cleaning
  colnames(dat) <- str_clean(colnames(dat), no_space = TRUE)

  # Init rev_meta
  rev_meta <- NULL

  # simple required/expected checks (fail early)
  if (!all(required_cols %in% colnames(dat))) {
    stop("Input data is missing some required columns.",
         "\nMissing columns are: ",
         paste0(setdiff(required_cols, colnames(dat)), collapse = ", "),
         call. = FALSE)
  }

  if(auto_discard_extra_cols) {
    extra_cols <- setdiff(colnames(dat), expected_cols)
    if(length(extra_cols)>0){
      grp_cols <- intersect(
        c("base_year", "year", "revision", "indicator",
          "industry", "subindustry", "institutional_sector", "quarter"),
        colnames(dat)
      )

      vars_this <- dat |> dplyr::group_by(dplyr::across(all_of(grp_cols))) |> cols_causing_group_variation()

      if(length(vars_this)==0) {
        # This means the extra columns holds no additional information and can be dropped safely.
        dat <- dat |> dplyr::select(-all_of(extra_cols))
      }

      # if not possible to drop it will be flagged in next step

    }
  }

  if (!all(colnames(dat) %in% expected_cols)) {
    stop("Input data has some unexpected columns.",
         "\nUnexpected columns are: ",
         paste0(setdiff(colnames(dat), expected_cols), collapse = ", "),
         call. = FALSE)
  }

  if (!is.null(freq_to_check) && ("frequency" %in% colnames(dat))) {
    freqs <- dat$frequency %>% unique
    if (length(freqs) > 1 || !all(tolower(freqs) == freq_to_check)) {
      stop(paste0("Frequency column found but it is not ", freq_to_check,
                  " for all rows."), call. = FALSE)
    }
  }

  # optional revision metadata validation (annual)
  if (use_rev_meta) {

    if(!("revision" %in% colnames(dat))) {
      stop("Revision metadata validation requested but no 'revision' column found in the data.", call. = FALSE)
    }

    rev_meta <- es_load_predefined_data("revision_meta")

    if(add_na_in_rev_meta){
      rev_meta_dlt <- rev_meta[1,]
      rev_meta_dlt$revision <- "AsIs"
      rev_meta_dlt$release_order <- 0
      rev_meta <- dplyr::bind_rows(rev_meta_dlt, rev_meta) |> dplyr::distinct()

      # Here modifying the data from NA to AsIS
      dat <- dat |> dplyr::mutate(revision = ifelse(is.na(revision), "AsIs", revision))

    }

    rev_meta <- rev_meta %>%
      mutate(revision_clean = str_clean(revision))


    non_present_revs <- dat$revision %>% str_clean %>% unique %>% setdiff(rev_meta$revision_clean)
    if (length(non_present_revs) > 0) {
      stop("These revisions found in the data are not present in the revision metadata. Please check the input data and the revision metadata. Revisions found: ",
           paste0(non_present_revs, collapse = ", "), call. = FALSE)
    }
  }

  # replacement "gross value added" -> "Gross Value Added"
  if (length(cat_cols) > 0) {
    dat <- dat %>%
      mutate(
        across(
          .cols = any_of(cat_cols),
          .fns = ~ ifelse(str_detect(tolower(.x), "gross value added"), "Gross Value Added", .x)
        )
      )
  } else {
    stop("At least one category column must be specified in cat_cols.", call. = FALSE)
  }

  # categories from hmap
  all_cats <- hmap %>% as.matrix %>% as.character %>% unique %>% str_clean %>% unique

  # filter rows that contain any category not in hmap (same as you had)
  d_filt <- dat %>%
    filter(
      if_any(
        .cols = any_of(cat_cols),
        .fns = ~ str_clean(.x) %in% all_cats
      )
    )

  # optional: remove category columns that are only NA/total (annual logic)
  rem_cats <- NULL
  if (remove_empty_cat_cols && length(cat_cols) > 0) {
    cat_state <- d_filt[cat_cols] %>% map_lgl(function(cl) {
      cls <- cl %>% str_clean %>% unique
      cls <- cls %>% setdiff("gross value added")
      cls <- cls[!is.na(cls)]
      length(cls) > 0
    })
    if (any(!cat_state)) {
      rem_cats <- names(which(!cat_state))
      d_filt <- d_filt %>% filter(if_all(any_of(rem_cats), is.na))
    }
  }

  final_cols <- intersect(c(required_cols, can_keep_cols), colnames(dat))
  if (!is.null(rem_cats)) final_cols <- setdiff(final_cols, rem_cats)

  d_final <- d_filt[final_cols] %>% distinct()

  key_cols <- c("base_year", "year", "quarter", "revision", cat_cols)
  key_cols_this <- intersect(key_cols, colnames(d_final))

  chk <- d_final %>% cols_causing_group_variation(group_colnames = key_cols_this)

  if(length(chk) > 0) {
    stop("There are columns that have multiple values for the same combination of key columns:",
         paste0(chk, collapse = ", "), call. = FALSE)
  }

  d_final <- d_final %>% mutate(across(where(is.character), ~ na_if(., "*")))

  # track rows
  d_final$row_id <- seq_len(nrow(d_final))

  # rename current/constant -> nominal/real
  d_final <- d_final %>% rename(nominal = current_price, real = constant_price)

  # pivot longer
  d <- d_final %>% pivot_longer(
    cols = c("nominal", "real"),
    names_to = "price_basis", values_to = "value")

  # append base_year to price_basis if present
  if ("base_year" %in% colnames(d_final)) {
    d <- d %>%
      mutate(price_basis = paste0(price_basis, " base_", base_year)) %>%
      select(-base_year)
  }

  # set revision: if revision column present keep it, else use static_revision_tag if provided
  if (!"revision" %in% colnames(d)) {
    if (!is.null(static_revision_tag)) {
      d <- d %>% mutate(revision = static_revision_tag)
    } else {
      d <- d %>% mutate(revision = "#main")
    }
  }

  # create time using provided function
  d <- d %>% mutate(time = time_fn(.))

  # unique-check prior to main processing
  cat_cols_present <- intersect(cat_cols, colnames(d))
  d_chk <- d[c("time", "revision", "price_basis", cat_cols_present)] %>% distinct()
  if (nrow(d_chk) != nrow(d)) {
    stop("There are duplicate rows found before main processing. Please check the input data and the processing steps.", call. = FALSE)
  }

  # main processing: split by time and revision
  # dl <- d %>% split(list(.$time, .$revision))
  dl <- split(d, interaction(d$time, d$revision, drop = TRUE))

  d_out <- dl %>% map(function(.x) {
    es_convert_gva_proc1(.x, hmap)
  }) %>% bind_rows()

  # rows not processed
  not_done <- d %>% anti_join(d_out, by = "row_id")

  # final tidy / renames
  d_out <- d_out %>%
    mutate(value = as.numeric(value)) %>%
    rename(time = time,
           meta.release_tag = revision,
           meta.unit = unit,
           meta.price_basis = price_basis,
           value.level = value) %>%
    select(time, meta.release_tag, meta.price_basis, meta.unit, meta.name, meta.disaggregation_group, value.level)

  d_chk <- d_out %>% distinct(time, meta.release_tag, meta.price_basis, meta.name, meta.disaggregation_group)
  if (nrow(d_chk) != nrow(d_out)) {
    stop("There are duplicate rows found in the output data. Please check the processing steps and the input data.", call. = FALSE)
  }

  # attach revision metadata if requested (annual)
  if (use_rev_meta) {
    d_out <- d_out %>%
      mutate(revision_clean = str_clean(meta.release_tag)) %>%
      left_join(rev_meta %>% select(-revision), by = "revision_clean") %>%
      rename(meta.release_order = release_order) %>%
      distinct(time, meta.release_tag, meta.release_order, meta.price_basis, meta.unit, meta.name, meta.disaggregation_group, value.level)
  } else {
    d_out <- d_out %>%
      mutate(meta.release_order = 1) %>%
      distinct(time, meta.release_tag, meta.release_order, meta.price_basis, meta.unit, meta.name, meta.disaggregation_group, value.level)
  }

  tlout <- list(data = d_out, hmap = hmap)
  if (NROW(not_done) > 0) {
    if(check_component_disaggregation_layer_completeness(tlout)$any_missed){
      warning("There are some rows that could not be processed. Please check the input data and the hmap.", call. = FALSE)
    } else {
      message(
        "There are some rows that could not be processed. Number of such rows: ",
        NROW(not_done),
        ". \nNote that these may be obtained from granular disaggregation groups already captured. However, you may investigate them further if required."
      )
    }

  }

  tlout

}

# Quarterly wrapper
es_convert_gva_qtr <- function(dat, hmap, static_revision_tag = "#main") {
  if (missing(hmap) || is.null(hmap)) {
    hmap <- es_load_predefined_data("hmap_gva")
  }

  expected_cols <- c("base_year", "series", "year", "indicator", "frequency", "revision",
                     "industry", "subindustry", "institutional_sector", "quarter",
                     "current_price", "constant_price", "unit")

  required_cols <- c("year", "quarter", "industry", "current_price", "constant_price")
  can_keep_cols <- c("base_year", "unit")
  cat_cols <- "industry"

  time_fn <- function(d) paste0(d$year, " ", d$quarter)

  es_convert_gva_common(dat = dat,
                        hmap = hmap,
                        expected_cols = expected_cols,
                        required_cols = required_cols,
                        can_keep_cols = can_keep_cols,
                        cat_cols = cat_cols,
                        time_fn = time_fn,
                        freq_to_check = "quarterly",
                        remove_empty_cat_cols = FALSE,
                        use_rev_meta = FALSE,
                        static_revision_tag = static_revision_tag)
}

# Annual wrapper
es_convert_gva_annual <- function(dat, hmap) {
  if (missing(hmap) || is.null(hmap)) {
    hmap <- es_load_predefined_data("hmap_gva")
  }

  expected_cols <- c("base_year", "series", "year", "indicator", "frequency", "revision",
                     "industry", "subindustry", "institutional_sector", "quarter",
                     "current_price", "constant_price", "unit")

  required_cols <- c("year", "revision",
                     "industry", "subindustry", "institutional_sector",
                     "current_price", "constant_price")

  can_keep_cols <- c("unit", "base_year")
  cat_cols <- c("industry", "subindustry", "institutional_sector")

  time_fn <- function(d) d$year

  es_convert_gva_common(dat = dat,
                        hmap = hmap,
                        expected_cols = expected_cols,
                        required_cols = required_cols,
                        can_keep_cols = can_keep_cols,
                        cat_cols = cat_cols,
                        time_fn = time_fn,
                        freq_to_check = "annual",
                        remove_empty_cat_cols = TRUE,
                        use_rev_meta = TRUE,
                        static_revision_tag = NULL)
}




#' Convert GVA Data to Long Time Series Format
#'
#' @description
#' A unified entry point for converting Gross Value Added (GVA) data sourced
#' from eSankhyiki into a standardised long-format time series. Supports both
#' quarterly and annual input data. Frequency can be supplied explicitly or
#' detected automatically from a `frequency` column in the data.
#'
#' @param dat A data frame containing raw GVA data. Must include columns
#'   appropriate for the frequency (see Details). If `freq` is not supplied,
#'   a `frequency` column must be present with a single unique value of either
#'   `"quarterly"` or `"annual"`.
#' @param hmap Optional. A named list used as the hierarchy/disaggregation map.
#'   If `NULL` or missing, the predefined `"hmap_gva"` map is loaded via
#'   \code{es_load_predefined_data()}. Only override this for custom mappings.
#' @param freq Optional. A string specifying the data frequency: `"quarterly"`
#'   or `"annual"`. If omitted, frequency is auto-detected from the
#'   `frequency` column in `dat`.
#'
#' @details
#' **Quarterly data** (`freq = "quarterly"`) requires columns:
#' `year`, `quarter`, `industry`, `current_price`, `constant_price`.
#' Optional columns: `base_year`, `unit`, `frequency`.
#'
#' **Annual data** (`freq = "annual"`) requires columns:
#' `base_year`, `year`, `revision`, `industry`, `subindustry`,
#' `institutional_sector`, `current_price`, `constant_price`.
#' Optional column: `unit`.
#'
#' In both cases, valid column names from the full expected set are:
#' `base_year`, `series`, `year`, `indicator`, `frequency`, `revision`,
#' `industry`, `subindustry`, `institutional_sector`, `quarter`,
#' `current_price`, `constant_price`, `unit`.
#' Any column outside this set will cause an error.
#'
#' The output is a standardised long-format object.
#'
#' @return A long-format time series object,
#'   containing columns such as `time`, `meta.release_tag`, `meta.release_order`,
#'   `meta.price_basis`, `meta.unit`, `meta.name`, `meta.disaggregation_group`,
#'   and `value.level`.
es_convert_gva <- function(dat, hmap, freq){
  if (missing(hmap) || is.null(hmap)) {
    hmap <- es_load_predefined_data("hmap_gva")
  }

  if(missing(freq)){
    # check and detect from "frequency" col
    if(!"frequency" %in% colnames(dat)){
      stop("Frequency not specified and no 'frequency' column found in the data. Please specify frequency as 'quarterly' or 'annual', or ensure there is a 'frequency' column in the data.", call. = FALSE)
    }

    freqs <- dat$frequency %>% unique
    if(length(freqs) != 1 || !all(tolower(freqs) %in% c("quarterly", "annual"))){
      stop("Multiple frequencies found in the data or frequency is not 'quarterly'/'annual'. Please check the 'frequency' column in the data.", call. = FALSE)
    }

    freq <- tolower(freqs[1])
  }

  if(freq == "quarterly"){
    tdl <- es_convert_gva_qtr(dat, hmap)
  } else if(freq == "annual"){
    tdl <- es_convert_gva_annual(dat, hmap)
  } else {
    stop("Unsupported frequency. Please specify frequency as 'quarterly' or 'annual'.", call. = FALSE)
  }

  tdf_long_make(tdl)

}

# Designed for Gross Value Added, Net Taxes on Products, Gross Domestic Product, Taxes on Products, Subsidies on Products
es_convert_gva_gdp_link <- function(dat, ...){

  dat$industry <- NULL
  dat$subindustry <- NULL


  hmap <- tibble::tribble(
    ~supply_to_demand_granular, ~supply_to_demand,       ~indicator,
    "Gross Value Added",        "Gross Value Added",     "Gross Domestic Product",
    "Taxes on Products",        "Net Taxes on Products", "Gross Domestic Product",
    "Subsidies on Products",     "Net Taxes on Products", "Gross Domestic Product"
  )

  wtd <- tibble::tribble(
    ~meta.name,                      ~meta.disaggregation_group,     ~meta.parent,              ~meta.parent_disaggregation_group, ~wtd,

    # Supply-side components -> aggregated supply-side components
    "Gross Value Added",             "supply_to_demand_granular",     "Gross Value Added",        "supply_to_demand",                1L,
    "Taxes on Products",             "supply_to_demand_granular",     "Net Taxes on Products",   "supply_to_demand",                1L,
    "Subsidies on Products",          "supply_to_demand_granular",     "Net Taxes on Products",   "supply_to_demand",               -1L,

    # Supply-side components -> Gross Domestic Product
    "Gross Value Added",             "supply_to_demand_granular",     "Gross Domestic Product",  "indicator",                       1L,
    "Taxes on Products",             "supply_to_demand_granular",     "Gross Domestic Product",  "indicator",                       1L,
    "Subsidies on Products",          "supply_to_demand_granular",     "Gross Domestic Product",  "indicator",                      -1L
  )

  # cleaning a bit

  dat <- dat |>
    dplyr::group_by(base_year, series, year, revision, quarter) |>
    dplyr::mutate(
      is_g1 = "Taxes on Products" %in% indicator,
      is_g2 = "Net Taxes on Products" %in% indicator) |>
    dplyr::ungroup()

  dups <- dat |> dplyr::filter(is_g1 & is_g2 & (indicator == "Net Taxes on Products"))

  dat2 <- dat |> dplyr::anti_join(dups, by = c("base_year", "series", "year", "revision", "quarter","indicator"))

  es_convert_gdp(dat2, hmap = hmap, wtd = wtd)

}

# TODO: This needs to be done nicely.
es_convert_gdp <- function(dat, hmap = NULL, freq,
                           # As Discrepancies ar not always given in ES
                           exclude_discrepancies = TRUE,
                           wtd = NULL) {

  if (missing(hmap) || is.null(hmap)) {
    hmap <- es_load_predefined_data("hmap_gdp")
    if(exclude_discrepancies){
      hmap <- hmap |> dplyr::filter(!(str_clean(demand_side_components) |> str_detect("discre")))
    }
  }

  if(missing(wtd) || is.null(wtd)){
    wtd <- tibble::tribble(
      ~meta.name,                     ~meta.disaggregation_group,      ~meta.parent,             ~meta.parent_disaggregation_group, ~wtd,
      "Export of Goods and Services", "demand_side_components",        "Net Export",             "demand_side_components_dense",      1L,
      "Import of Goods and Services", "demand_side_components",        "Net Export",             "demand_side_components_dense",     -1L,
      "Export of Goods and Services", "demand_side_components_legacy", "Net Export",             "demand_side_components_dense",      1L,
      "Import of Goods and Services", "demand_side_components_legacy", "Net Export",             "demand_side_components_dense",     -1L,
      "Export of Goods and Services", "demand_side_components",        "Gross Domestic Product", "indicator",                         1L,
      "Import of Goods and Services", "demand_side_components",        "Gross Domestic Product", "indicator",                        -1L,
      "Export of Goods and Services", "demand_side_components_legacy", "Gross Domestic Product", "indicator",                         1L,
      "Import of Goods and Services", "demand_side_components_legacy", "Gross Domestic Product", "indicator",                        -1L
    )
  }


  attr(hmap,"wtd") <- wtd

  if (missing(freq)) {
    if (!"frequency" %in% colnames(dat)) {
      stop(
        "Frequency not specified and no 'frequency' column found in the data. Please specify 'quarterly' or 'annual', or include a 'frequency' column.",
        call. = FALSE
      )
    }

    freqs <- dat$frequency %>% unique()

    if (length(freqs) != 1 || !tolower(freqs) %in% c("quarterly", "annual")) {
      stop(
        "Multiple or invalid frequencies found. 'frequency' column must contain a single value: 'quarterly' or 'annual'.",
        call. = FALSE
      )
    }

    freq <- tolower(freqs[[1]])
  } else {
    freq <- tolower(freq)
  }

  dat <- es_prepare_gdp_data(dat, hmap, freq)

  es_convert_gva(dat, hmap)

}

# TODO: This needs to be done nicely.
es_prepare_gdp_data <- function(dat, hmap, freq = c("quarterly", "annual")) {

  freq <- match.arg(freq)

  valid_inds <- hmap %>% unlist() %>% unique()

  dat <- dat %>%
    dplyr::mutate(
      industry = indicator,
      subindustry = NA_character_,
      indicator = "Gross Domestic Product"
    ) %>%
    dplyr::filter(industry %in% valid_inds)

  # GFCF handling
  dat <- dplyr::bind_rows(
    dat %>%
      dplyr::filter(
        industry == "Gross Fixed Capital Formation",
        is.na(institutional_sector) |
          institutional_sector == "Total Gross Fixed Capital Formation"
      ) %>%
      dplyr::mutate(institutional_sector = NA_character_),

    dat %>%
      dplyr::filter(industry != "Gross Fixed Capital Formation")
  )

  # Validation (inlined)
  grp_vars <- c("year", "base_year", "revision")
  if (freq == "quarterly") {
    grp_vars <- c(grp_vars, "quarter")
  }

  problematic <- dat %>%
    dplyr::filter(
      industry == "Gross Fixed Capital Formation",
      is.na(institutional_sector)
    ) %>%
    dplyr::group_by(dplyr::across(dplyr::all_of(grp_vars))) %>%
    cols_causing_group_variation()

  if (length(problematic) > 0) {
    stop(
      "GFCF has multiple observations within group; check institutional_sector aggregation.",
      call. = FALSE
    )
  }

  # Final cleanup
  dat %>%
    dplyr::mutate(institutional_sector = NA_character_)
}


# should be es_convert_to_tdf_long_list
es_convert_composite <- function(dat){
  hmgva <- es_load_predefined_data("hmap_gva")
  hmgdp <- es_load_predefined_data("hmap_gdp")


  is_gva <- FALSE
  is_gdp <- FALSE
  is_link <- FALSE

  colnames(dat) <- tolower(colnames(dat))

  if("industry" %in% colnames(dat)){
    if(length(unique(dat$indicator))<3 && length(unique(dat$industry))>7){
      chk <- mean(str_clean(dat$industry) %in% str_clean(hmgva |> unlist() |> as.character()))
      if(chk > 0.8) {
        is_gva <- TRUE
        is_gdp <- FALSE
      }
    }
  }

  if(("indicator" %in% colnames(dat)) && !("industry" %in% colnames(dat))){
    if(length(unique(dat$indicator))>7){
      chk <- mean(str_clean(dat$indicator) %in% str_clean(hmgdp |> unlist() |> as.character()))
      if(chk > 0.8) {
        is_gva <- FALSE
        is_gdp <- TRUE
      }
    }
  }

  # Check for GVA GDP Link
  if(("indicator" %in% colnames(dat))){
    if(length(unique(dat$indicator))>=3){
      chk <- mean(str_clean(dat$indicator) |> stringr::str_detect("gross|tax|subsidies"))
      if(chk > 0.8) {
        is_link <- TRUE
        is_gva <- FALSE
        is_gdp <- FALSE
      }
    }
  }

  if(is_link){
    return(
      es_convert_gva_gdp_link(dat)
    )
  }


  if(!is_gva && !is_gdp){
    stop("Unable to determine GVA or GDP!", call. = FALSE)
  }

  if(is_gva){
    return(
      es_convert_gva(dat)
    )
  } else if (is_gdp) {
    return(
      es_convert_gdp(dat)
    )
  }

}

#' Convert e-Sankhyiki GDP/GVA Data to TDF Long Format
#'
#' @description
#' Transforms raw annual or quarterly e-Sankhyiki data (such as Gross Value Added
#' or Gross Domestic Product) into a standardized \code{tdf_long} object.
#'
#' @param dat A data frame containing the raw e-Sankhyiki data.
#'
#' @return An object of class \code{tdf_long}.
#' @export
es_convert <- function(dat){
  as_tdf_long(es_convert_composite(dat))
}

