
## Function to calculate weighted coral cover by species

# Purpose:
# creates csv files with weighted mean density & CVs.


## Tag: data analysis


# outputs created in this file --------------
# region_means
# strata_means
#


# CallS:
# analysis ready data

# output gets called by:
# NCRMP_colony_percent_cover
#



# NCRMP Caribbean Benthic analytics team: Groves, Viehman, Williams
# Last update: Oct 2026


##############################################################################################################################

#' Calculates weighted mean density & CVs of coral cover, by species
#'
#' Calculates weighted benthic cover data for individual coral species. NCRMP utilizes a stratified random
#' sampling design. Regional estimates of coral cover are weighted by the number of grid cells of a stratum
#' in the sample frame. Function calculates strata means, weighted strata means,
#' and weighted regional estimates for for coral cover from benthic cover data.
#' Support function called by [NCRMP_colony_percent cover()].
#'
#'
#'
#'
#' @param region A string indicating the region. Options are: "SEFCRI", "FLK", "Tortugas", "STX", "STTSTJ", "PRICO", and "FGB".
#' @param sppcvr A dataframe of site and species level percent cover data.
#' @param project A string indicating the project: "NCRMP" or "MIR".
#' @return A list of dataframes, including a dataframe of strata mean cover by coral species
#' and a dataframe of regional weighted mean cover by coral species
#' @importFrom magrittr "%>%"
#' @importFrom dplyr "mutate"
#' @importFrom dplyr "n"
#' @export
#'
#'
#'

NCRMP_make_weighted_species_coral_cover_data <- function(region, sppcvr, project = "NULL") {

  ####Load NTOT  ####
  ntot <- load_NTOT(region = region, inputdata = sppcvr,project = project)

  ####Filter Cover Cats####
  filter_cover_cats <- function(data){
    data %>%
      dplyr::filter(cover_group == "HARD CORALS") %>%
      dplyr::filter(!COVER_CAT_NAME %in% c("Solenastrea spp", "Siderastrea spp", "Scolymia spp",
                                           "Agaricia spp", "Diploria spp", "Orbicella spp",
                                           "Madracis spp", "Other coral", "Isophyllia spp",
                                           "Porites spp", "Meandrina spp", "Pseudodiploria spp",
                                           "Orbicella annularis species complex", "Tubastraea coccinea"))
  }

  #Filtered sppcvr dataset (reduce number of calls to above function)
  filtered_sppcvr <- filter_cover_cats(sppcvr)

  ####strata_means####
  strata_means <- filtered_sppcvr %>%
    dplyr::mutate(SPECIES_NAME = COVER_CAT_NAME, cvr = Percent_Cvr) %>%
    dplyr::group_by(REGION, YEAR, SPECIES_NAME, ANALYSIS_STRATUM) %>%
    dplyr::summarise(
      mean = if (all(is.na(cvr))) NA_real_ else mean(cvr, na.rm = TRUE),
      svar = if (sum(!is.na(cvr)) >= 2) stats::var(cvr, na.rm = TRUE) else NA_real_,
      N_LPI_CELLS_SAMPLED = sum(!is.na(cvr)),
      .groups = "drop"
    ) %>%
    dplyr::left_join(ntot, by = c("REGION", "YEAR", "ANALYSIS_STRATUM")) %>%
    dplyr::mutate(
      N_LPI_CELLS_SAMPLED = tidyr::replace_na(N_LPI_CELLS_SAMPLED, 0L),
      FPC = dplyr::if_else(N_LPI_CELLS_SAMPLED > 0, 1 - (N_LPI_CELLS_SAMPLED / NTOT), NA_real_),
      Var = dplyr::case_when(
        N_LPI_CELLS_SAMPLED > 0 & N_LPI_CELLS_SAMPLED == NTOT ~ 0,
        N_LPI_CELLS_SAMPLED >= 2 ~ FPC * svar / N_LPI_CELLS_SAMPLED,
        TRUE ~ NA_real_
      ),
      std = sqrt(svar),
      SE = sqrt(Var),
      CV_perc = dplyr::if_else(!is.na(mean) & mean > 0, (SE / mean) * 100, NA_real_),
      CV = dplyr::if_else(!is.na(mean) & mean > 0, (SE / mean), NA_real_)
    )

  ####region/population means####
  region_means <- strata_means %>%
    dplyr::mutate(
      wh_mean = wh * mean,
      wh_var = wh^2 * Var
    ) %>%
    dplyr::group_by(REGION, YEAR, SPECIES_NAME) %>%
    dplyr::summarise(
      avCvr = sum(wh_mean, na.rm = TRUE),
      Var = sum(wh_var, na.rm = TRUE),
      SE = sqrt(Var),
      CV_perc = dplyr::if_else(!is.na(avCvr) & avCvr > 0, (SE / avCvr) * 100, NA_real_),
      CV = dplyr::if_else(!is.na(avCvr) & avCvr > 0, (SE / avCvr), NA_real_),
      n_sites = sum(N_LPI_CELLS_SAMPLED, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    dplyr::mutate(
      STRAT_ANALYSIS = "ALL_STRAT",
      DEPTH_STRAT = "ALL_DEPTHS",
      HABITAT_CD = "ALL_HABS"
    ) %>%
    dplyr::select(REGION, YEAR, STRAT_ANALYSIS, SPECIES_NAME, avCvr, Var, SE, CV_perc, CV, n_sites, HABITAT_CD, DEPTH_STRAT)

  ####Strata Pres: Calculate n sites present for each species####
  strata_presence <- filtered_sppcvr %>%
    dplyr::mutate(SPECIES_NAME = COVER_CAT_NAME,
                  cvr = Percent_Cvr) %>%
    # remove sites where species not present
    dplyr::filter(cvr > 0) %>%
    dplyr::group_by(REGION, YEAR, SPECIES_NAME, ANALYSIS_STRATUM) %>%
    dplyr::summarize(n_sites = n(), .groups = "keep") %>%
    dplyr::ungroup()

  ####Region Presence####
  region_presence <- strata_presence %>%
    dplyr::group_by(REGION, YEAR, SPECIES_NAME) %>%
    dplyr::summarize(n_sites_present = sum(n_sites),
                     .groups = "keep") %>%
    dplyr::ungroup()

  ####Region Means####
  region_means <- dplyr::left_join(region_means, region_presence) %>%
    dplyr::select(REGION, YEAR, STRAT_ANALYSIS, SPECIES_NAME, avCvr, Var, SE, CV_perc, CV, n_sites_present, n_sites, HABITAT_CD, DEPTH_STRAT) %>%
    # drop rows with NA as species code
    tidyr::drop_na(SPECIES_NAME) %>%
    # exclude rows with -spp in name
    dplyr::filter(., !grepl('spp', SPECIES_NAME)) %>%
    dplyr::mutate(n_sites_present = tidyr::replace_na(n_sites_present, 0))

  ####Export####
  output <- list(
    "region_means" = region_means,
    "strata_means" = strata_means)

  return(output)
}
