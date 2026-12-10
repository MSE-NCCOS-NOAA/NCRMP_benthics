## Function to calculate weighted percent cover by strata and protected area and then at the regional level

# Purpose:
# support function to calculate weighted percent cover data


## Tag: data analysis


# outputs created in this file --------------
# unwh_cover_strata
# domain estimates

# Current weighting scheme:
# STRAT + PROT


# CallS:
# analysis ready data

# output gets called by:
# NCRMP_calculate_cover.R
#

# NCRMP Caribbean Benthic analytics team: Groves, viehman, Williams, Sturm, Krampitz
# Last update: Oct 2026


##############################################################################################################################

#' Creates weighted benthic cover data
#'
#' Calcualtes weighted benthic cover data. NCRMP utilizes a stratified random
#' sampling design. Regional estimates of benthic cover are weighted by the
#' number of grid cells of a stratum in the sample frame.
#' Function produces strata means, weighted strata means,
#' and weighted regional estimates for benthic cover data.
#' Support function called by [NCRMP_calculate_cover()].
#'
#'
#'
#'
#'
#' @param inputdata A dataframe of benthic cover data summarized by cover group at each site in a single region.
#' @param region A string indicating the region. Options are: "SEFCRI", "FLK", "Tortugas", "STX", "STTSTJ", "PRICO", and "FGB".
#' @param project A string indicating the project. "NCRMP" is the only option.
#' @return A list of dataframes, including a dataframe of strata means of cover groups
#' and a dataframe of weighted regional estimates of cover groups, for specified region.
#' @importFrom magrittr "%>%"
#' @export
#'
#'

NCRMP_make_weighted_LPI_data <- function(inputdata, region, project = "NULL"){

  #### load ntot   ####
  ntot <- load_NTOT(region = region,inputdata = inputdata,project = project)

  ### #processing cover data (used by both FL and non-FL regions) ####
  process_cover_data <- function(data, region_is_FL = TRUE) {

    if (region_is_FL) {
      grouping_vars <- c("YEAR", "ANALYSIS_STRATUM", "STRAT", "PROT", "cover_group")
      join_vars <- c("YEAR", "ANALYSIS_STRATUM", "STRAT", "PROT")
    } else {
      grouping_vars <- c("YEAR", "ANALYSIS_STRATUM", "STRAT", "cover_group")
      join_vars <- c("YEAR", "ANALYSIS_STRATUM", "STRAT")
    }

    cover_est <- data %>%
      dplyr::group_by(dplyr::across(dplyr::all_of(grouping_vars))) %>%
      dplyr::summarise(
        avcvr = if (all(is.na(Percent_Cvr))) NA_real_ else mean(Percent_Cvr, na.rm = TRUE),
        svar = if (sum(!is.na(Percent_Cvr)) >= 2) stats::var(Percent_Cvr, na.rm = TRUE) else NA_real_,
        n = sum(!is.na(Percent_Cvr)),
        MIN_DEPTH = mean(MIN_DEPTH, na.rm = TRUE),
        MAX_DEPTH = mean(MAX_DEPTH, na.rm = TRUE),
        DEPTH_M = (MIN_DEPTH + MAX_DEPTH) / 2,
        .groups = "drop"
      ) %>%
      dplyr::left_join(ntot, by = join_vars) %>%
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
        CV_perc = dplyr::if_else(!is.na(avcvr) & avcvr > 0, (SE / avcvr) * 100, NA_real_),
        whavcvr = wh * avcvr,
        whsvar = wh^2 * Var,
        PROT = if (region_is_FL) as.factor(PROT) else as.factor(NA)
      ) %>%
      dplyr::filter(cover_group != "NA")

    return(cover_est)
  }

  #####Process Cover Data (region dependent)####

  if (region %in% c("SEFCRI", "FLK", "Tortugas")) {
    cover_est <- process_cover_data(inputdata, region_is_FL = TRUE)
  }
  #Process cover data for FGB and Caribbean regions
  if (region == "FGB" | region %in% c("STTSTJ", "STX", "PRICO")) {
    cover_est <- process_cover_data(inputdata, region_is_FL = FALSE)
  }


  ####  strata_means   ####
  cover_strata <- cover_est %>%
    dplyr::select(REGION, YEAR, ANALYSIS_STRATUM, STRAT, PROT, DEPTH_M, cover_group, n, svar, FPC, avcvr, Var, SE, CV_perc) %>%
    dplyr::mutate(n = tidyr::replace_na(n, 0)) %>%
    # replace inf values so we can add the strata means
    dplyr::mutate(CV_perc = case_when(CV_perc == Inf ~ NA_real_, TRUE ~ CV_perc))

  ####  Domain Estimates   ####
  Domain_est <- cover_est %>%
    # replace inf values so we can add the strata means
    dplyr::mutate(CV_perc = case_when(CV_perc == Inf ~ NA_real_, TRUE ~ CV_perc)) %>%
    dplyr::group_by(REGION, YEAR, cover_group) %>%
    dplyr::summarise(avCvr = sum(whavcvr, na.rm = T),
                     Var = sum(whsvar, na.rm = T),
                     SE=sqrt(Var),
                     CV_perc=(SE/avCvr)*100,
                     n_sites = sum(n),
                     n_strat = length(unique(ANALYSIS_STRATUM)),
                     ngrtot = sum(NTOT) )  %>%
    dplyr::ungroup()

  #### Export   ####
  output <- list(
    "cover_strata" = cover_strata,
    "Domain_est" = Domain_est
  )
  return(output)
}
