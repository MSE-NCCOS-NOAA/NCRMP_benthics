## Function to calculate species domain estimates for disease prevalence & bleaching prevalence for NCRMP and NCRMP + DRM data (FL only).

# Purpose:
# creates csv files with disease/bleaching prevalence by species, region and year


## Tag: data analysis


# outputs created in this file --------------

# Species domain estimates

# Calls:
# NCRMP_REGION_YEARS_dis_ble_prev_species

# output gets called by:
# Analysis Rmarkdown, etc.
#

# NCRMP Caribbean Benthic analytics team: Groves, Viehman, Williams, Krampitz, and Sturm
# Last update: Oct 2026


##############################################################################################################################

#' Species domain estimates for disease prevalence & bleaching prevalence for NCRMP and NCRMP + DRM data
#'
#' Calculates regional domain estimates for disease and bleaching prevalence by species,
#' for a specified region. NCRMP utilizes a stratified random sampling design.
#' Regional estimates of prevalence are weighted by the number of
#' grid cells of a stratum in the sample frame.
#' Uses data summaries created by [NCRMP_DRM_calculate_disease_prevalence_colonies()] function
#' (disease and bleaching prevalence by species and site).
#'
#' @param project A string indicating the project, NCRMP, MIR, or NCRMP and DRM combined ("NCRMP_DRM").
#' @param region A string indicating the region. Options are: "SEFCRI", "FLK", "Tortugas", "STX", "STTSTJ", "PRICO", and "FGB".
#' @return A list of dataframes: 1) bleaching prevalence domain estimates and
#' 2) disease prevalence domain estimates, for all years of a given region.
#' @importFrom magrittr "%>%"
#' @export

## Calculate species-domain disease and bleaching prevalence with FPC-adjusted variance

NCRMP_DRM_calculate_dis_ble_prevalence_species_domain <-
  function(project, region) {

    ## Recode species codes to match the package's species conventions.
    species_recode <- function(data) {
      data %>%
        dplyr::mutate(
          SPECIES_CD = dplyr::recode(
            SPECIES_CD,
            "DIP CLIV" = "PSE CLIV",
            "DIP STRI" = "PSE STRI",
            "CLA ARBU" = "CLA ABRU",
            "ORB ANCX" = "ORB SPE."
          )
        )
    }

    ## Get the stored species/site prevalence dataset for the selected
    ## region and project.
    dat <- switch(
      region,
      "FLK" = switch(
        project,
        "NCRMP" = NCRMP_FLK_2014_26_dis_ble_prev_species,
        "MIR" = MIR_2022_dis_ble_prev_species_DUMMY,
        "NCRMP_DRM" = NCRMP_DRM_FLK_2014_26_dis_ble_prev_species,
        stop("Unknown project for FLK")
      ),
      "Tortugas" = switch(
        project,
        "NCRMP" = NCRMP_Tort_2014_26_dis_ble_prev_species,
        "NCRMP_DRM" = NCRMP_DRM_Tort_2014_26_dis_ble_prev_species,
        stop("Unknown project for Tortugas")
      ),
      "SEFCRI" = switch(
        project,
        "NCRMP_DRM" = NCRMP_DRM_SEFCRI_2014_26_dis_ble_prev_species,
        "NCRMP" = NCRMP_SEFCRI_2014_26_dis_ble_prev_species,
        stop("Unknown project for SEFCRI")
      ),
      "PRICO" = NCRMP_PRICO_2014_25_dis_ble_prev_species,
      "STTSTJ" = NCRMP_STTSTJ_2013_25_dis_ble_prev_species,
      "STX" = NCRMP_STX_2015_25_dis_ble_prev_species,
      "FGB" = NCRMP_FGBNMS_2013_26_dis_ble_prev_species,
      stop("Unknown region")
    )

    dat <- species_recode(dat) %>%
      dplyr::mutate(SPECIES_NAME = SPECIES_CD)

    required_data_cols <- c(
      "REGION", "YEAR", "STRAT", "SPECIES_CD",
      "PRIMARY_SAMPLE_UNIT", "DIS_PREV", "BLE_PREV"
    )
    missing_data_cols <- setdiff(required_data_cols, names(dat))

    if (length(missing_data_cols) > 0L) {
      stop(
        "Species prevalence data are missing required columns: ",
        paste(missing_data_cols, collapse = ", ")
      )
    }

    ## Load species-specific finite population sizes and weights.
    ntot <- load_NTOT_species(
      region = region,
      inputdata = dat,
      project = project
    ) %>%
      dplyr::ungroup()

    required_ntot_cols <- c(
      "REGION", "YEAR", "ANALYSIS_STRATUM",
      "SPECIES_CD", "NTOT", "wh"
    )
    missing_ntot_cols <- setdiff(required_ntot_cols, names(ntot))

    if (length(missing_ntot_cols) > 0L) {
      stop(
        "Species NTOT data are missing required columns: ",
        paste(missing_ntot_cols, collapse = ", ")
      )
    }

    ## Some non-Florida NTOT tables retain habitat/depth subdivisions,
    ## although the species prevalence estimates are summarized by
    ## ANALYSIS_STRATUM. Collapse those subdivisions to the same analysis
    ## stratum and sum their population counts and weights.
    ntot_strata <- ntot %>%
      dplyr::group_by(REGION, YEAR, ANALYSIS_STRATUM, SPECIES_CD) %>%
      dplyr::summarise(
        NTOT = sum(NTOT, na.rm = TRUE),
        wh = sum(wh, na.rm = TRUE),
        ngrtot = if (all(is.na(ngrtot))) {
          NA_real_
        } else {
          max(ngrtot, na.rm = TRUE)
        },
        .groups = "drop"
      )

    duplicate_ntot_keys <- ntot_strata %>%
      dplyr::count(REGION, YEAR, ANALYSIS_STRATUM, SPECIES_CD) %>%
      dplyr::filter(n != 1L)

    if (nrow(duplicate_ntot_keys) > 0L) {
      stop("NTOT data are not unique by region, year, analysis stratum, and species.")
    }

    ## Exclude aggregate/species-complex codes, matching the original function.
    excluded_species <- c(
      "ORB SPE.", "AGA SPE.", "MYC SPE.", "SCO SPE.",
      "MAD SPE.", "SID SPE.", "SOL SPE.", "PSE SPE.",
      "OTH CORA", "POR SPE.", "SCL SPE.", "OCU SPE.", "ISO SPE."
    )

    dat <- dat %>%
      dplyr::filter(!SPECIES_CD %in% excluded_species)

    ## Set the analysis stratum consistently by region.
    florida_regions <- c("SEFCRI", "FLK", "Tortugas")

    if (region %in% florida_regions) {
      dat <- dat %>%
        dplyr::mutate(
          ANALYSIS_STRATUM = paste(STRAT, "/ PROT =", PROT, sep = " ")
        )
    } else {
      dat <- dat %>%
        dplyr::mutate(ANALYSIS_STRATUM = STRAT)
    }

    ## Summarize one metric at a time, since disease and bleaching may
    ## have different missing observations and therefore different n.
    summarize_metric_strata <- function(data, metric_col, metric_prefix) {
      data %>%
        dplyr::group_by(
          REGION, YEAR, ANALYSIS_STRATUM, STRAT, SPECIES_CD
        ) %>%
        dplyr::summarise(
          mean_value = if (sum(!is.na(.data[[metric_col]])) == 0L) {
            NA_real_
          } else {
            mean(.data[[metric_col]], na.rm = TRUE)
          },
          svar = if (sum(!is.na(.data[[metric_col]])) >= 2L) {
            stats::var(.data[[metric_col]], na.rm = TRUE)
          } else {
            NA_real_
          },
          n_sampled = sum(!is.na(.data[[metric_col]])),
          .groups = "drop"
        ) %>%
        dplyr::left_join(
          ntot_strata,
          by = c("REGION", "YEAR", "ANALYSIS_STRATUM", "SPECIES_CD")
        ) %>%
        dplyr::mutate(
          FPC = dplyr::case_when(
            is.na(NTOT) | NTOT <= 0 | n_sampled <= 0 ~ NA_real_,
            n_sampled > NTOT ~ NA_real_,
            n_sampled == NTOT ~ 0,
            TRUE ~ 1 - (n_sampled / NTOT)
          ),
          variance_mean = dplyr::case_when(
            n_sampled == NTOT & !is.na(NTOT) & NTOT > 0 ~ 0,
            n_sampled >= 2L & !is.na(FPC) ~ FPC * svar / n_sampled,
            TRUE ~ NA_real_
          ),
          weighted_mean = wh * mean_value,
          weighted_variance = wh^2 * variance_mean
        ) %>%
        dplyr::rename(
          !!paste0("mean_", metric_prefix) := mean_value,
          !!paste0("svar_", metric_prefix) := svar,
          !!paste0("n_", metric_prefix) := n_sampled,
          !!paste0("FPC_", metric_prefix) := FPC,
          !!paste0("Var_", metric_prefix) := variance_mean,
          !!paste0("wh_mean_", metric_prefix) := weighted_mean,
          !!paste0("wh_Var_", metric_prefix) := weighted_variance
        )
    }

    disease_strata <- summarize_metric_strata(
      dat,
      metric_col = "DIS_PREV",
      metric_prefix = "disease"
    )

    bleaching_strata <- summarize_metric_strata(
      dat,
      metric_col = "BLE_PREV",
      metric_prefix = "bleaching"
    )

    ## Join the separately calculated metric summaries.
    domain_strata <- dplyr::full_join(
      disease_strata,
      bleaching_strata,
      by = c("REGION", "YEAR", "ANALYSIS_STRATUM", "STRAT", "SPECIES_CD"),
      suffix = c("_disease", "_bleaching")
    )

    ## Retain the original species-specific frame weighting behavior:
    ## domain means and variances are sums of weighted stratum contributions.
    DomainEst <- domain_strata %>%
      dplyr::group_by(REGION, YEAR, SPECIES_CD) %>%
      dplyr::summarise(
        avDisPrev = sum(wh_mean_disease, na.rm = TRUE),
        avBlePrev = sum(wh_mean_bleaching, na.rm = TRUE),
        VarD = sum(wh_Var_disease, na.rm = TRUE),
        VarB = sum(wh_Var_bleaching, na.rm = TRUE),
        SE_D = sqrt(VarD),
        SE_B = sqrt(VarB),
        n_sites = sum(n_disease, na.rm = TRUE),
        n_sites_bleaching = sum(n_bleaching, na.rm = TRUE),
        n_strat = dplyr::n_distinct(ANALYSIS_STRATUM),
        ngrtot = if (all(is.na(ngrtot_disease))) {
          NA_real_
        } else {
          sum(ngrtot_disease, na.rm = TRUE)
        },
        .groups = "drop"
      )

    ## Attach readable species names, preserving the package's output schema.
    species_lookup <- ncrmp_frrp_sppcodes %>%
      dplyr::filter(FRRP_name != "Undaria spp") %>%
      dplyr::select(fl_ncrmp_code, species_name) %>%
      dplyr::distinct()

    DomainEst <- DomainEst %>%
      dplyr::left_join(
        species_lookup,
        by = c("SPECIES_CD" = "fl_ncrmp_code")
      ) %>%
      dplyr::filter(!is.na(SPECIES_CD))

    DomainEst_bl <- DomainEst %>%
      dplyr::select(REGION, YEAR, species_name, avBlePrev, SE_B) %>%
      dplyr::filter(!is.na(species_name))

    DomainEst_dis <- DomainEst %>%
      dplyr::select(REGION, YEAR, species_name, avDisPrev, SE_D) %>%
      dplyr::filter(!is.na(species_name))

    ## Keep the existing NTOT diagnostic output name and structure.
    ntot_check <- ntot_strata %>%
      dplyr::group_by(YEAR, SPECIES_CD) %>%
      dplyr::summarise(
        wh_total = sum(wh, na.rm = TRUE),
        .groups = "drop"
      )

    #### Return output ####
    output <- list(
      DomainEst_bl = DomainEst_bl,
      DomainEst_dis = DomainEst_dis,
      ntot_check = ntot_check,
      strata_diagnostics = domain_strata
    )

    return(output)
  }


  ####get datasets for each region and project ####
  dat <- switch(region,
                "FLK" = switch(project,
                               "NCRMP" = NCRMP_FLK_2014_24_dis_ble_prev_species,
                               "MIR" = MIR_2022_dis_ble_prev_species_DUMMY,
                               "NCRMP_DRM" = NCRMP_DRM_FLK_2014_24_dis_ble_prev_species,
                               stop("Unknown project for FLK")),
                "Tortugas" = switch(project,
                                    "NCRMP" = NCRMP_Tort_2014_24_dis_ble_prev_species,
                                    "NCRMP_DRM" = NCRMP_DRM_Tort_2014_24_dis_ble_prev_species,
                                    stop("Unknown project for Tortugas")),
                "SEFCRI" = switch(project,
                                  "NCRMP_DRM" = NCRMP_DRM_SEFCRI_2014_24_dis_ble_prev_species,
                                  "NCRMP" = NCRMP_SEFCRI_2014_24_dis_ble_prev_species,
                                  stop("Unknown project for SEFCRI")),
                "PRICO" = NCRMP_PRICO_2014_23_dis_ble_prev_species,
                "STTSTJ" = NCRMP_STTSTJ_2013_23_dis_ble_prev_species,
                "STX" = NCRMP_STX_2015_23_dis_ble_prev_species,
                "FGB" = NCRMP_FGBNMS_2013_24_dis_ble_prev_species,
                stop("Unknown region")
  )

  dat <- species_recode(dat) %>%
    dplyr::mutate(SPECIES_NAME = SPECIES_CD)

  ntot <- load_NTOT_species(region = region, inputdata = dat, project = project)

  filter_corals <- function(data){
    exclude <- c("ORB SPE.", "AGA SPE.", "MYC SPE.", "SCO SPE.", "MAD SPE.", "SID SPE.",
                 "SOL SPE.", "PSE SPE.", "OTH CORA", "POR SPE.", "SCL SPE.", "OCU SPE.", "ISO SPE.")
    data <- data %>% dplyr::filter(!SPECIES_CD %in% exclude)
  }

  dat_ble_wide <- dat %>%
    dplyr::select(-Total_ble, -Total_dis, -Total_col, -DIS_PREV) %>%
    filter_corals()

  dat_dis_wide <- dat %>%
    dplyr::select(-Total_ble, -Total_dis, -Total_col, -BLE_PREV) %>%
    filter_corals()

  FL <- c("SEFCRI", "FLK", "Tortugas")

  help_summarize <- function(data){
    data %>%
      dplyr::summarise(
        avDprev = mean(DIS_PREV, na.rm = TRUE),
        avBprev = mean(BLE_PREV, na.rm = TRUE),
        svarD = var(DIS_PREV, na.rm = TRUE),
        svarB = var(BLE_PREV, na.rm = TRUE),
        n_sites = length(PRIMARY_SAMPLE_UNIT),
        .groups = "keep"
      ) %>%
      dplyr::mutate(svarD = dplyr::case_when(svarD == 0 ~ 0.00000001, TRUE ~ svarD),
                    stdD = sqrt(svarD),
                    svarB = dplyr::case_when(svarB == 0 ~ 0.00000001, TRUE ~ svarB),
                    stdB = sqrt(svarB))
  }

  if(region %in% FL) {
    dat1 <- dplyr::left_join(dat_dis_wide, dat_ble_wide) %>%
      dplyr::mutate(ANALYSIS_STRATUM = paste(STRAT, "/ PROT =", PROT, sep = " ")) %>%
      dplyr::group_by(YEAR, ANALYSIS_STRATUM, SPECIES_CD) %>%
      help_summarize()
  } else {
    dat1 <- dplyr::left_join(dat_dis_wide, dat_ble_wide) %>%
      dplyr::mutate(ANALYSIS_STRATUM = STRAT) %>%
      dplyr::group_by(YEAR, ANALYSIS_STRATUM, STRAT, SPECIES_CD) %>%
      help_summarize()
  }

  dat2 <- dplyr::left_join(dat1, ntot) %>%
    dplyr::mutate(whavDprev = wh * avDprev,
                  whavBprev = wh * avBprev,
                  whsvarD = wh^2 * svarD,
                  whsvarB = wh^2 * svarB,
                  whstdD = wh * stdD,
                  whstdB = wh * stdB,
                  n_sites = tidyr::replace_na(n_sites, 0)) %>%
    dplyr::ungroup()

  ntot_check <- dat2 %>%
    dplyr::group_by(YEAR, SPECIES_CD) %>%
    dplyr::summarize(wh_total = sum(wh))

  ncrmp_frrp_sppcodes2 <- ncrmp_frrp_sppcodes %>% dplyr::filter(FRRP_name != "Undaria spp")

  DomainEst <- dat2 %>%
    dplyr::group_by(REGION, YEAR, SPECIES_CD) %>%
    dplyr::summarise(avDisPrev = sum(whavDprev, na.rm = TRUE),
                     avBlePrev = sum(whavBprev, na.rm = TRUE),
                     VarD = sum(whsvarD, na.rm = TRUE),
                     VarB = sum(whsvarB, na.rm = TRUE),
                     SE_D = sqrt(VarD),
                     SE_B = sqrt(VarB),
                     n_sites = sum(n_sites),
                     n_strat = length(unique(ANALYSIS_STRATUM)),
                     ngrtot = sum(NTOT),
                     .groups = "keep") %>%
    dplyr::ungroup() %>%
    dplyr::left_join(ncrmp_frrp_sppcodes2 %>% dplyr::select(fl_ncrmp_code, species_name),
                     by = c("SPECIES_CD" = "fl_ncrmp_code")) %>%
    dplyr::filter(!is.na(SPECIES_CD))

  DomainEst_bl <- DomainEst %>%
    dplyr::select(REGION, YEAR, species_name, avBlePrev, SE_B) %>%
    dplyr::filter(!is.na(species_name))

  DomainEst_dis <- DomainEst %>%
    dplyr::select(REGION, YEAR, species_name, avDisPrev, SE_D) %>%
    dplyr::filter(!is.na(species_name))

  output <- list(
    "DomainEst_bl" = DomainEst_bl,
    "DomainEst_dis" = DomainEst_dis,
    "ntot_check" = ntot_check
  )

  return(output)
}
