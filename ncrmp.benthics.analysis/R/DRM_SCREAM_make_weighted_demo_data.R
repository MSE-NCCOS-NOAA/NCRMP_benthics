## Function to calculate weighted coral density and species richness by strata and protected area for pre NCRMP
## DRM and SCREAM data from 1999 to 2013

# Purpose:
# support function to calculate weighted coral density and species richness


## Tag: data analysis


# outputs created in this file --------------
# strata level means

# Current weighting scheme:
# STRAT + PROT

# CallS:
# analysis ready data

# output gets called by:
# NCRMP_calculate_species_richness_diversity.R
#

# NCRMP Caribbean Benthic analytics team: Viehman, Bauer, Groves
# Last update: Oct 2026


##############################################################################################################################

#' Creates weighted demo data
#'
#' @param inputdata A dataframe
#' @param datatype A string indicating the datatype
#' @return A list of weighted strata and domain estimate dataframes
#' @importFrom magrittr "%>%"
#' @export
#'
DRM_SCREAM_make_weighted_demo_data <- function(inputdata, datatype){

  #### Input checks ####
  valid_datatypes <- c("richness", "density", "mortality", "disease")

  if (!datatype %in% valid_datatypes) {
    stop("datatype must be one of: ", paste(valid_datatypes, collapse = ", "))
  }

  required_cols <- c("REGION", "YEAR", "STRAT", "PROT")

  if (!all(required_cols %in% names(inputdata))) {
    stop("inputdata is missing one or more required columns: ",
         paste(setdiff(required_cols, names(inputdata)), collapse = ", "))
  }

  #### Read in ntot ####
  FL_NTOT <- dplyr::bind_rows(SEFL_2014_NTOT, FLK_2014_NTOT, Tort_2014_NTOT) %>%
    dplyr::mutate(ANALYSIS_STRATUM = paste(STRAT, "/ PROT =", PROT, sep = " "))

  #### Filter NTOT to only strata sampled that year ####
  tmp <- inputdata %>%
    dplyr::mutate(ANALYSIS_STRATUM = paste(STRAT, "/ PROT =", PROT, sep = " ")) %>%
    dplyr::group_by(YEAR, ANALYSIS_STRATUM) %>%
    dplyr::summarise(N = dplyr::n(), .groups = "drop")

  Years <- sort(unique(tmp$YEAR))
  ntot_all <- data.frame()

  for (i in Years) {
    sampled_strata <- tmp %>%
      dplyr::filter(YEAR == i) %>%
      dplyr::pull(ANALYSIS_STRATUM) %>%
      unique()

    ntot_i <- FL_NTOT %>%
      dplyr::mutate(YEAR = i) %>%
      dplyr::filter(ANALYSIS_STRATUM %in% sampled_strata) %>%
      dplyr::group_by(REGION, YEAR, ANALYSIS_STRATUM, PROT) %>%
      dplyr::summarise(NTOT = sum(NTOT), .groups = "drop") %>%
      dplyr::group_by(REGION, YEAR) %>%
      dplyr::mutate(ngrtot = sum(NTOT)) %>%
      dplyr::ungroup()

    ntot_all <- dplyr::bind_rows(ntot_all, ntot_i)
  }

  ntot <- ntot_all %>%
    dplyr::mutate(
      wh = NTOT / ngrtot,
      RUG_CD = dplyr::case_when(
        REGION == "SEFCRI" ~ as.character(substr(ANALYSIS_STRATUM, 5, 5)),
        TRUE ~ NA_character_
      ),
      REGION = dplyr::case_when(
        REGION == "FLA KEYS" ~ "FLK",
        REGION == "DRY TORT" ~ "Tortugas",
        REGION == "SEFCRI" ~ "SEFCRI",
        TRUE ~ REGION
      ),
      PROT = as.factor(PROT),
      RUG_CD = as.factor(RUG_CD)
    )

  join_keys <- c("REGION", "YEAR", "ANALYSIS_STRATUM")

  if (anyDuplicated(ntot[join_keys])) {
    stop("NTOT data contains duplicate REGION/YEAR/ANALYSIS_STRATUM rows.")
  }

  #### Generic helper ####
  calc_weighted_metric <- function(data, value_col, by_extra = NULL,
                                   mean_name, domain_mean_name,
                                   strata_output_name) {

    grouping_vars <- c("REGION", "YEAR", "ANALYSIS_STRATUM", "STRAT", "PROT", by_extra)

    metric_est <- data %>%
      dplyr::mutate(
        ANALYSIS_STRATUM = paste(STRAT, "/ PROT =", PROT, sep = " "),
        metric_value = .data[[value_col]]
      ) %>%
      dplyr::group_by(dplyr::across(dplyr::all_of(grouping_vars))) %>%
      dplyr::summarise(
        n = sum(!is.na(metric_value)),
        !!mean_name := if (all(is.na(metric_value))) NA_real_ else mean(metric_value, na.rm = TRUE),
        svar = if (sum(!is.na(metric_value)) >= 2) stats::var(metric_value, na.rm = TRUE) else NA_real_,
        .groups = "drop"
      ) %>%
      dplyr::full_join(ntot, by = c("REGION", "YEAR", "ANALYSIS_STRATUM", "PROT")) %>%
      dplyr::mutate(
        n = tidyr::replace_na(n, 0L),
        FPC = dplyr::if_else(n > 0, 1 - (n / NTOT), NA_real_),
        Var = dplyr::case_when(
          n > 0 & n == NTOT ~ 0,
          n >= 2 ~ FPC * svar / n,
          TRUE ~ NA_real_
        ),
        std = sqrt(svar),
        SE = sqrt(Var),
        CV_perc = dplyr::if_else(!is.na(.data[[mean_name]]) & .data[[mean_name]] > 0,
                                 100 * SE / .data[[mean_name]],
                                 NA_real_),
        whmean = wh * .data[[mean_name]],
        whvar = wh^2 * Var
      ) %>%
      dplyr::ungroup()

    strata_out <- metric_est %>%
      dplyr::select(
        REGION, YEAR, ANALYSIS_STRATUM, STRAT, RUG_CD, PROT,
        NTOT, ngrtot, wh, n,
        dplyr::all_of(mean_name),
        svar, std, FPC, Var, SE, CV_perc,
        dplyr::all_of(by_extra)
      )

    domain_group_vars <- c("REGION", "YEAR", by_extra)

    domain_out <- metric_est %>%
      dplyr::group_by(dplyr::across(dplyr::all_of(domain_group_vars))) %>%
      dplyr::summarise(
        !!domain_mean_name := sum(whmean, na.rm = TRUE),
        Var = sum(whvar, na.rm = TRUE),
        SE = sqrt(Var),
        CV_perc = dplyr::if_else(!is.na(.data[[domain_mean_name]]) & .data[[domain_mean_name]] > 0,
                                 100 * SE / .data[[domain_mean_name]],
                                 NA_real_),
        n_sites = sum(n, na.rm = TRUE),
        n_strat = dplyr::n_distinct(ANALYSIS_STRATUM),
        ngrtot = sum(NTOT),
        .groups = "drop"
      )

    output <- list(
      strata = strata_out,
      domain = domain_out
    )

    names(output)[1] <- strata_output_name
    output
  }

  #### Richness ####
  if (datatype == "richness") {

    if (!"SPP_RICHNESS" %in% names(inputdata)) {
      stop("inputdata must contain SPP_RICHNESS for datatype = 'richness'.")
    }

    out <- calc_weighted_metric(
      data = inputdata,
      value_col = "SPP_RICHNESS",
      by_extra = NULL,
      mean_name = "avspr",
      domain_mean_name = "avSpR",
      strata_output_name = "unwh_richness_strata"
    )

    return(list(
      unwh_richness_strata = out$unwh_richness_strata,
      Domain_est = out$domain
    ))
  }

  #### Density ####
  if (datatype == "density") {

    if (!"DENSITY" %in% names(inputdata)) {
      stop("inputdata must contain DENSITY for datatype = 'density'.")
    }

    out <- calc_weighted_metric(
      data = inputdata,
      value_col = "DENSITY",
      by_extra = NULL,
      mean_name = "avden",
      domain_mean_name = "avDen",
      strata_output_name = "density_strata"
    )

    return(list(
      density_strata = out$density_strata,
      Domain_est = out$domain
    ))
  }

  #### Mortality ####
  if (datatype == "mortality") {

    if (!all(c("avsitemort", "MORT_TYPE") %in% names(inputdata))) {
      stop("inputdata must contain avsitemort and MORT_TYPE for datatype = 'mortality'.")
    }

    out <- calc_weighted_metric(
      data = inputdata,
      value_col = "avsitemort",
      by_extra = "MORT_TYPE",
      mean_name = "avmort",
      domain_mean_name = "avMort",
      strata_output_name = "mortality_strata"
    )

    return(list(
      mortality_strata = out$mortality_strata,
      Domain_est = out$domain
    ))
  }

  #### Disease ####
  if (datatype == "disease") {

    if (!"DIS_PREV" %in% names(inputdata)) {
      stop("inputdata must contain DIS_PREV for datatype = 'disease'.")
    }

    out <- calc_weighted_metric(
      data = inputdata,
      value_col = "DIS_PREV",
      by_extra = NULL,
      mean_name = "avprev",
      domain_mean_name = "avPrev",
      strata_output_name = "unwh_dis_prev_strata"
    )

    return(list(
      unwh_dis_prev_strata = out$unwh_dis_prev_strata,
      Domain_est = out$domain
    ))
  }
}
