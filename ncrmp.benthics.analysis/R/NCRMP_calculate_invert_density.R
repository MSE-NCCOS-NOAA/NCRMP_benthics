## Function to calculate invert density

# Purpose:
# creates csv files with Diadema, lobster, and conch density.
# Creates weighted strata and domain summaries.


## Tag: data analysis


# outputs created in this file --------------
# invert_density_site
# invert_strata
# Domain est


# CallS:
# analysis ready data

# output gets called by:
# Analysis Rmarkdown, etc.
#

# NCRMP Caribbean Benthic analytics team: Groves, Viehman, Williams
# Last update: Oct 2026


##############################################################################################################################

#' Creates summary dataframes of Diadema, lobster, and conch density from NCRMP benthic assessment.
#' NCRMP utilizes a stratified random sampling design.
#' Regional estimates are weighted by the number of
#' grid cells of a stratum in the sample frame.
#'
#' @param region A string indicating the region. Options are: "SEFCRI", "FLK", "Tortugas", "STX", "STTSTJ", "PRICO", and "FGB".
#' @param project A string indicating the project: "NCRMP" or "MIR". Default is NCRMP.
#' @return A list of dataframes including 1) invertebrate density at each site,
#' 2) mean invertebrate density by strata, and 3) weighted regional mean invertebrate density,
#' all for a given region.
#' @importFrom magrittr "%>%"
#' @export
#'
#'

NCRMP_calculate_invert_density <- function(region, project = "NULL") {

  if (project == "NULL") {
    project <- "NCRMP"
  }

  dat_2stage <- NULL

  #### Load in Data ####
  if(region == "SEFCRI"){
    dat_2stage <- SEFCRI_2014_2stage_inverts_ESAcorals
    dat_1stage <- dplyr::bind_rows(
      SEFCRI_2016_inverts_ESAcorals,
      SEFCRI_2018_inverts_ESAcorals,
      SEFCRI_2020_inverts_ESAcorals %>% dplyr::mutate(YEAR = 2020),
      SEFCRI_2022_inverts_ESAcorals,
      SEFCRI_2024_inverts_ESAcorals,
      SEFCRI_2026_inverts_ESAcorals
    )
  }

  #### Clean up FLK ####
  if(region == "FLK"){
    if(project == "NCRMP"){

      dat_2stage <- FLK_2014_2stage_inverts_ESAcorals %>%
        dplyr::mutate(YEAR = 2014)

      datasets <- list(
        FLK_2016_inverts_ESAcorals,
        FLK_2018_inverts_ESAcorals,
        FLK_2020_inverts_ESAcorals %>% dplyr::mutate(YEAR = 2020),
        FLK_2024_inverts_ESAcorals,
        FLK_2026_inverts_ESAcorals
      )

      updated_2022 <- update_protection_status(
        FLK_2022_inverts_ESAcorals,
        FLK_2020_sample_frame@data
      )

      dat_1stage <- dplyr::bind_rows(datasets, updated_2022)

      # PROT is recoded to 0 for FLK
      dat_1stage <- dat_1stage %>% dplyr::mutate(PROT = as.factor(0))
      dat_2stage <- dat_2stage %>% dplyr::mutate(PROT = as.factor(0))
    }

    if(project == "MIR"){
      dat_1stage <- MIR_2022_inverts_ESAcorals_DUMMY %>%
        dplyr::mutate(
          SURVEY = "MIR",
          DATE = paste(MONTH, DAY, YEAR, sep = "/" ),
          REGION = "FLK",
          SUB_REGION_NAME = MIR_zone
        )
    }
  }

  #### Clean up Tortugas ####
  if(region == "Tortugas"){

    one_stage <- list(
      TortugasMarq_2014_inverts_ESAcorals,
      TortugasMarq_2016_inverts_ESAcorals,
      Tortugas_2020_inverts_ESAcorals %>%
        dplyr::mutate(YEAR = 2020) %>%
        dplyr::mutate(
          STRAT = dplyr::case_when(
            STRAT == "T08" & PROT == 2 ~ "T09",
            TRUE ~ as.character(STRAT)
          )
        ),
      Tortugas_2022_inverts_ESAcorals,
      Tortugas_2024_inverts_ESAcorals,
      Tortugas_2026_inverts_ESAcorals
    )

    dat_2stage <- Tortugas_2018_inverts_ESAcorals
    dat_1stage <- dplyr::bind_rows(one_stage)
  }

  #### Clean up St. Thomas & St. John ####
  if(region == "STTSTJ"){
    datasets <- list(
      USVI_2013_inverts_ESAcorals %>% dplyr::filter(REGION == "STTSTJ"),
      USVI_2015_inverts_ESAcorals %>% dplyr::filter(!is.na(DIADEMA_NUM)) %>% dplyr::filter(REGION == "STTSTJ"),
      USVI_2017_inverts_ESAcorals %>% dplyr::filter(REGION == "STTSTJ"),
      USVI_2019_inverts_ESAcorals %>% dplyr::filter(REGION == "STTSTJ"),
      USVI_2021_inverts_ESAcorals %>% dplyr::filter(REGION == "STTSTJ"),
      USVI_2023_inverts_ESAcorals %>% dplyr::filter(REGION == "STTSTJ"),
      USVI_2025_inverts_ESAcorals %>% dplyr::filter(REGION == "STTSTJ")
    )

    dat_1stage <- dplyr::bind_rows(datasets) %>%
      dplyr::mutate(DIADEMA_NUM = as.numeric(DIADEMA_NUM))
  }

  #### Clean up   St. Croix ####
  if(region == "STX"){
    datasets <- list(
      USVI_2015_inverts_ESAcorals %>% dplyr::filter(DIADEMA_NUM != "N/A", STRAT != "BDRK_DEEP", REGION == "STX"),
      USVI_2017_inverts_ESAcorals %>% dplyr::filter(REGION == "STX"),
      USVI_2019_inverts_ESAcorals %>% dplyr::filter(REGION == "STX"),
      USVI_2021_inverts_ESAcorals %>% dplyr::filter(REGION == "STX"),
      USVI_2023_inverts_ESAcorals %>% dplyr::filter(REGION == "STX"),
      USVI_2025_inverts_ESAcorals %>% dplyr::filter(REGION == "STX")
    )
    )

    dat_1stage <- dplyr::bind_rows(datasets) %>%
      dplyr::mutate(DIADEMA_NUM = as.numeric(as.character(DIADEMA_NUM)))
  }

  #### Clean up St. Croix ####
  if(region == "STX"){
    datasets <- list(
      USVI_2015_inverts_ESAcorals %>%
        dplyr::filter(STRAT != "BDRK_DEEP", REGION == "STX"),
      USVI_2017_inverts_ESAcorals %>% dplyr::filter(REGION == "STX"),
      USVI_2019_inverts_ESAcorals %>% dplyr::filter(REGION == "STX"),
      USVI_2021_inverts_ESAcorals %>% dplyr::filter(REGION == "STX"),
      USVI_2023_inverts_ESAcorals %>% dplyr::filter(REGION == "STX"),
      USVI_2025_inverts_ESAcorals %>% dplyr::filter(REGION == "STX")
    )
    dat_1stage <- dplyr::bind_rows(datasets)
  }

  #### Clean up Puerto Rico ####
  if(region == "PRICO"){
    datasets <- list(
      PRICO_2014_inverts_ESAcorals,
      PRICO_2016_inverts_ESAcorals %>% dplyr::mutate(YEAR = 2016),
      PRICO_2019_inverts_ESAcorals,
      PRICO_2021_inverts_ESAcorals,
      PRICO_2023_inverts_ESAcorals,
      PRICO_2025_inverts_ESAcorals
    )

    datasets <- list(PRICO_2014_inverts_ESAcorals,
                     PRICO_2016_inverts_ESAcorals %>% dplyr::mutate(YEAR = 2016),
                     PRICO_2019_inverts_ESAcorals,
                     PRICO_2021_inverts_ESAcorals,
                     PRICO_2023_inverts_ESAcorals,
                     PRICO_2025_inverts_ESAcorals)

    #Combine data
    dat_1stage <- dplyr::bind_rows(datasets) %>%
      dplyr::mutate(ANALYSIS_STRATUM = STRAT)
  }

  #### Clean up FGB ####
  if(region == "FGB"){

    #helper function for cleaning up FGB data
    mutate_FGB <- function(data){
      data %>% dplyr::mutate(SURVEY = "NCRMP",
                            ANALYSIS_STRATUM = "FGBNMS",
                            STRAT = "FGBNMS",
                            REGION = "FGB",
                            MAPGRID_NR = as.factor(MAPGRID_NR))
    }

    datasets <- list(
      mutate_FGB(FGBNMS_2013_inverts_ESAcorals),
      mutate_FGB(FGBNMS_2015_inverts_ESAcorals),
      mutate_FGB(FGBNMS_2018_inverts_ESAcorals),
      mutate_FGB(FGBNMS_2022_inverts_ESAcorals),
      mutate_FGB(FGBNMS_2024_inverts_ESAcorals),
      mutate_FGB(FGBNMS_2026_inverts_ESAcorals)
    )

    dat_1stage <- dplyr::bind_rows(datasets)
  }

  #### Clean and standardize ####
  clean_data <- function(data) {
    data %>%
      dplyr::filter(
        SUB_REGION_NAME != "Marquesas",
        SUB_REGION_NAME != "Marquesas-Tortugas Trans"
      ) %>%
      dplyr::mutate(
        YEAR = as.numeric(YEAR),
        PROT = as.factor(PROT),
        DIADEMA_NUM = as.numeric(as.character(DIADEMA_NUM)),
        LOBSTER_NUM = as.numeric(as.character(LOBSTER_NUM)),
        CONCH_NUM = as.numeric(as.character(CONCH_NUM))
      )
  }

  mean_or_na <- function(x) {
    if (all(is.na(x))) NA_real_ else mean(x, na.rm = TRUE)
  }

  add_invert_density <- function(data) {
    data %>%
      dplyr::mutate(
        SURVEY_AREA_M2 = dplyr::case_when(
          REGION %in% c("SEFCRI", "FLK", "Tortugas") ~ 30,
          REGION %in% c("STTSTJ", "STX", "PRICO") & YEAR > 2014 ~ 30,
          REGION == "FGB" & YEAR >= 2015 ~ 30,
          TRUE ~ 50
        ),
        Diadema_dens = DIADEMA_NUM / SURVEY_AREA_M2,
        Lobster_dens = LOBSTER_NUM / SURVEY_AREA_M2,
        Conch_dens = CONCH_NUM / SURVEY_AREA_M2
      )
  }

  #### Calculate invert statistics ####
  #### Florida Regions ####
  if(project == "NCRMP" && region %in% c("SEFCRI", "FLK", "Tortugas")) {

    dat1_1stage <- dat_1stage %>%
      clean_data() %>%
      add_invert_density() %>%
      dplyr::select(
        YEAR, MONTH, DAY, REGION, SUB_REGION_NAME, PRIMARY_SAMPLE_UNIT,
        LAT_DEGREES, LON_DEGREES, MIN_DEPTH, MAX_DEPTH, STRAT, PROT,
        LOBSTER_NUM, CONCH_NUM, DIADEMA_NUM, SURVEY_AREA_M2,
        Diadema_dens, Lobster_dens, Conch_dens
      )

    dat1_2stage <- dat_2stage %>%
      clean_data() %>%
      add_invert_density() %>%
      dplyr::group_by(
        YEAR, MONTH, DAY, REGION, SUB_REGION_NAME, PRIMARY_SAMPLE_UNIT,
        LAT_DEGREES, LON_DEGREES, STRAT, PROT, SURVEY_AREA_M2
      ) %>%
      dplyr::summarise(
        MIN_DEPTH = mean_or_na(MIN_DEPTH),
        MAX_DEPTH = mean_or_na(MAX_DEPTH),
        LOBSTER_NUM = mean_or_na(LOBSTER_NUM),
        CONCH_NUM = mean_or_na(CONCH_NUM),
        DIADEMA_NUM = mean_or_na(DIADEMA_NUM),
        Diadema_dens = mean_or_na(Diadema_dens),
        Lobster_dens = mean_or_na(Lobster_dens),
        Conch_dens = mean_or_na(Conch_dens),
        .groups = "drop"
      )

    invert_density_site <- dplyr::bind_rows(dat1_1stage, dat1_2stage)

  } else {

    #### Non-Florida Regions ####
    invert_density_site <- dat_1stage %>%
      clean_data() %>%
      add_invert_density() %>%
      dplyr::select(
        YEAR, MONTH, DAY, REGION, SUB_REGION_NAME, PRIMARY_SAMPLE_UNIT,
        LAT_DEGREES, LON_DEGREES, MIN_DEPTH, MAX_DEPTH, STRAT, PROT,
        LOBSTER_NUM, CONCH_NUM, DIADEMA_NUM, SURVEY_AREA_M2,
        Diadema_dens, Lobster_dens, Conch_dens
      )
  }

  #### Helper to weight one taxon at a time ####
  #### Weight all three taxa together ####
  tmp <- NCRMP_make_weighted_invert_density_data(
    inputdata = dplyr::ungroup(invert_density_site),
    region = region,
    project = project
  )

  #### Export ####
  return(list(
    invert_density_site = invert_density_site,
    invert_strata = tmp$invert_strata,
    Domain_est = tmp$Domain_est
  ))
}
