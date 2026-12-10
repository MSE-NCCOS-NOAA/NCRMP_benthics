## Function to calculate weighted invert density by strata

# Purpose:
# support function to calculate weighted invert density data


## Tag: data analysis


# outputs created in this file --------------
# invert_strata
# Domain est

# Current weighting scheme:
# STRAT + PROT (FL)
# STRAT (Carib/FGB)

# CallS:
# analysis ready data

# output gets called by:
# NCRMP_calculate_invert_density.R
#

# NCRMP Caribbean Benthic analytics team: Groves, Viehman, Williams, Krampitz, and Sturm
# Last update: Oct 2026


##############################################################################################################################

#' Creates weighted invertebrate density data
#'
#' Calculates weighted invertebrate density data collected by benthic assessment.
#' NCRMP utilizes a stratified random sampling design.
#' Regional estimates are weighted by the
#' number of grid cells of a stratum in the sample frame.
#' Function produces strata means and weighted regional estimates
#' for Diadema, lobster, and conch.
#'
#' Variance of the stratum mean is calculated with a finite population correction:
#' (1 - n / NTOT) * svar / n
#'
#' This is a one-stage stratified estimator applied to site-level densities.
#'
#' @param inputdata A dataframe of site-level invertebrate density containing
#' Diadema_dens, Lobster_dens, and Conch_dens.
#' @param region A string indicating the region. Options are: "SEFCRI", "FLK",
#' "Tortugas", "STX", "STTSTJ", "PRICO", and "FGB".
#' @param project A string indicating the project: "NCRMP" or "MIR". Default is NCRMP.
#' @return A list of dataframes, including a dataframe of strata means of invertebrate
#' density and a dataframe of weighted regional estimates of invertebrate density.
#' Unprefixed metrics refer to Diadema; lobster and conch metrics are prefixed.
#' @importFrom magrittr "%>%"
#' @export
#'
#'

NCRMP_make_weighted_invert_density_data <- function(inputdata, region, project = "NULL") {

  #### Define Regional Groups ####
  FL <- c("SEFCRI", "FLK", "Tortugas")
  FGB <- "FGB"
  Carib <- c("STTSTJ", "STX", "PRICO")

  if (project == "NULL") {
    project <- "NCRMP"
  }

  #### Input checks ####
  required_cols <- c("REGION", "YEAR", "STRAT", "PRIMARY_SAMPLE_UNIT",
                     "Diadema_dens", "Lobster_dens", "Conch_dens")

  if (region %in% FL) {
    required_cols <- c(required_cols, "PROT")
  }

  missing_cols <- setdiff(required_cols, names(inputdata))
  if (length(missing_cols) > 0) {
    stop("Missing required columns: ", paste(missing_cols, collapse = ", "))
  }

  inputdata <- dplyr::ungroup(inputdata)

  if (nrow(inputdata) == 0) {
    stop("inputdata contains no rows.")
  }

  if (any(inputdata$REGION != region, na.rm = TRUE) || any(is.na(inputdata$REGION))) {
    stop("inputdata must contain only the requested region.")
  }

  dup_sites <- inputdata %>%
    dplyr::count(REGION, YEAR, PRIMARY_SAMPLE_UNIT) %>%
    dplyr::filter(n > 1)

  if (nrow(dup_sites) > 0) {
    stop("Expected one row per REGION/YEAR/PRIMARY_SAMPLE_UNIT in inputdata.")
  }

  density_cols <- c("Diadema_dens", "Lobster_dens", "Conch_dens")
  for (col in density_cols) {
    x <- inputdata[[col]]
    if (!is.numeric(x)) {
      stop(col, " must be numeric.")
    }
    if (any(!is.na(x) & (!is.finite(x) | x < 0))) {
      stop(col, " contains non-finite or negative values.")
    }
  }

  #### Analysis stratum ####
  if (region %in% FL) {
    inputdata <- inputdata %>%
      dplyr::mutate(ANALYSIS_STRATUM = paste(STRAT, "/ PROT =", PROT, sep = " "))
  }

  if (region %in% FGB | region %in% Carib) {
    inputdata <- inputdata %>%
      dplyr::mutate(ANALYSIS_STRATUM = STRAT)
  }

  #### NTOT Data ####
  ntot <- load_NTOT(region = region, inputdata = inputdata, project = project) %>%
    dplyr::ungroup() %>%
    dplyr::mutate(
      REGION = region,
      ANALYSIS_STRATUM = as.character(ANALYSIS_STRATUM),
      STRAT = as.character(STRAT),
      PROT = as.character(PROT),
      wh = NTOT / ngrtot
    ) %>%
    dplyr::select(REGION, YEAR, ANALYSIS_STRATUM, STRAT, PROT, NTOT, ngrtot, wh)

  join_keys <- c("REGION", "YEAR", "ANALYSIS_STRATUM")

  if (anyDuplicated(ntot[join_keys])) {
    stop("load_NTOT() returned duplicate rows per REGION/YEAR/ANALYSIS_STRATUM.")
  }

  unmatched_sites <- inputdata %>%
    dplyr::distinct(REGION, YEAR, ANALYSIS_STRATUM) %>%
    dplyr::anti_join(ntot, by = join_keys)

  if (nrow(unmatched_sites) > 0) {
    stop("Some sampled strata have no matching NTOT row.")
  }

  #### Shared site counts ####
  strata_site_counts <- inputdata %>%
    dplyr::group_by(REGION, YEAR, ANALYSIS_STRATUM) %>%
    dplyr::summarise(n_sites_total = dplyr::n(), .groups = "drop")

  invert_strata <- ntot %>%
    dplyr::left_join(strata_site_counts, by = join_keys) %>%
    dplyr::mutate(
      n_sites_total = tidyr::replace_na(n_sites_total, 0L),
      RUG_CD = NA
    )

  if (any(invert_strata$n_sites_total > invert_strata$NTOT, na.rm = TRUE)) {
    stop("Sampled site counts exceed NTOT in at least one stratum.")
  }

  Domain_est <- invert_strata %>%
    dplyr::group_by(REGION, YEAR) %>%
    dplyr::summarise(
      ngrtot = sum(NTOT),
      n_sites_total = sum(n_sites_total),
      n_strat = sum(n_sites_total > 0),
      .groups = "drop"
    )

  #### Taxon estimator helper ####
  calc_taxon <- function(data, density_col, prefix = "") {

    taxon_summary <- data %>%
      dplyr::mutate(density_value = .data[[density_col]]) %>%
      dplyr::group_by(REGION, YEAR, ANALYSIS_STRATUM) %>%
      dplyr::summarise(
        n = sum(!is.na(density_value)),
        avden = if (all(is.na(density_value))) NA_real_ else mean(density_value, na.rm = TRUE),
        svar = if (sum(!is.na(density_value)) >= 2) stats::var(density_value, na.rm = TRUE) else NA_real_,
        .groups = "drop"
      )

    est <- ntot %>%
      dplyr::left_join(strata_site_counts, by = join_keys) %>%
      dplyr::left_join(taxon_summary, by = join_keys) %>%
      dplyr::mutate(
        n_sites_total = tidyr::replace_na(n_sites_total, 0L),
        n = tidyr::replace_na(n, 0L),
        n_missing = n_sites_total - n,
        FPC = dplyr::if_else(n > 0, 1 - (n / NTOT), NA_real_),
        Var = dplyr::case_when(
          n > 0 & n == NTOT ~ 0,
          n >= 2 ~ FPC * svar / n,
          TRUE ~ NA_real_
        ),
        std = sqrt(svar),
        SE = sqrt(Var),
        CV_perc = dplyr::if_else(!is.na(avden) & avden > 0, 100 * SE / avden, NA_real_),
        whavden = wh * avden,
        whvar = wh^2 * Var
      )

    strata_out <- est %>%
      dplyr::select(REGION, YEAR, ANALYSIS_STRATUM, n, n_missing, avden, svar, std, FPC, Var, SE, CV_perc)

    domain_out <- est %>%
      dplyr::group_by(REGION, YEAR) %>%
      dplyr::summarise(
        avDen = sum(whavden, na.rm = TRUE),
        Var = sum(whvar, na.rm = TRUE),
        SE = sqrt(Var),
        CV_perc = dplyr::if_else(!is.na(avDen) & avDen > 0, 100 * SE / avDen, NA_real_),
        n_sites = sum(n, na.rm = TRUE),
        n_missing = sum(n_missing, na.rm = TRUE),
        .groups = "drop"
      )

    if (prefix != "") {
      strata_metric_cols <- setdiff(names(strata_out), c("REGION", "YEAR", "ANALYSIS_STRATUM"))
      domain_metric_cols <- setdiff(names(domain_out), c("REGION", "YEAR"))

      names(strata_out)[names(strata_out) %in% strata_metric_cols] <- paste0(prefix, "_", strata_metric_cols)
      names(domain_out)[names(domain_out) %in% domain_metric_cols] <- paste0(prefix, "_", domain_metric_cols)
    }

    list(strata = strata_out, domain = domain_out)
  }

  #### Calculate all taxa ####
  diadema_est <- calc_taxon(inputdata, "Diadema_dens", prefix = "Diadema")
  lobster_est <- calc_taxon(inputdata, "Lobster_dens", prefix = "Lobster")
  conch_est   <- calc_taxon(inputdata, "Conch_dens", prefix = "Conch")

  #### Join strata outputs ####
  invert_strata <- invert_strata %>%
    dplyr::left_join(diadema_est$strata, by = c("REGION", "YEAR", "ANALYSIS_STRATUM")) %>%
    dplyr::left_join(lobster_est$strata, by = c("REGION", "YEAR", "ANALYSIS_STRATUM")) %>%
    dplyr::left_join(conch_est$strata, by = c("REGION", "YEAR", "ANALYSIS_STRATUM")) %>%
    dplyr::mutate(PROT = as.factor(PROT)) %>%
    dplyr::arrange(REGION, YEAR, ANALYSIS_STRATUM)

  #### Join domain outputs ####
  Domain_est <- Domain_est %>%
    dplyr::left_join(diadema_est$domain, by = c("REGION", "YEAR")) %>%
    dplyr::left_join(lobster_est$domain, by = c("REGION", "YEAR")) %>%
    dplyr::left_join(conch_est$domain, by = c("REGION", "YEAR")) %>%
    dplyr::arrange(REGION, YEAR)

  #### Export ####
  output <- list(
    "invert_strata" = invert_strata,
    "Domain_est" = Domain_est
  )

  return(output)
}
