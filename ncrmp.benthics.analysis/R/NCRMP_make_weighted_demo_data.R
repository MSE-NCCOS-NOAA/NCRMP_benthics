## Function to calculate weighted coral density, species richness, mortality and disease prevalence by strata and protected area

# Purpose:
# support function to calculate weighted coral density, species richness, mortality and disease prevalence


## Tag: data analysis


# outputs created in this file --------------
# density_strata
# richness_strata
# mortality_strata
# dis_prev_strata
# size_strata
# and Domain estimates for each of the above metric

# Weighting scheme:
# STRAT + PROT
# STRAT (Carib/FGB)


# Calls:
# analysis ready data

# output gets called by:
# NCRMP_calculate_species_richness_diversity.R
# NCRMP_DRM_calculate_colony_density.R
# NCRMP_DRM_calculate_mortality.R
# NCRMP_DRM_calculate_disease_prevalence.R
# NCRMP_DRM_calculate_mean_colony_size

# NCRMP Caribbean Benthic analytics team: Krampitz, Sturm, Groves, Viehman, Williams
# Last update: Oct 2026


##############################################################################################################################

#' Creates weighted coral demographic data
#'
#' Calculates weighted coral demographic data. NCRMP utilizes a stratified random
#' sampling design. Regional estimates of measures like density, mortality,
#' bleaching prevalence, etc. are weighted by the number of grid cells of a stratum
#' in the sample frame. Function produces strata means, weighted strata means,
#' and weighted regional estimates for various measures from coral demographic data.
#' Support function called by various other functions that run data summary calculations
#' such as [NCRMP_DRM_calculate_colony_density()] and [NCRMP_DRM_calculate_mortality()].
#'
#'
#'
#' @param project A string indicating the project, "NCRMP" or NCRMP and DRM combined ("NCRMP_DRM").
#' @param inputdata A dataframe A dataframe of coral demographic data. Can be in various forms.
#' @param region A string indicating the region.  Options are: "SEFCRI", "FLK", "Tortugas", "STX", "STTSTJ", "PRICO", and "FGB".
#' @param datatype A string indicating the datatype. String is based on the inputdata supplied.
#' @return A list of dataframes. Output varies by datatype.
#' @importFrom magrittr "%>%"
#' @export
#'
#'

NCRMP_make_weighted_demo_data <- function(project, inputdata, region, datatype, species_filter){

  #### Define regional groups   ####
  FL <- c("SEFCRI", "FLK", "Tortugas")
  FGB <- "FGB"
  Carib <- c("STTSTJ", "STX", "PRICO")

  #### Get NTOT   ####
  if(datatype == "mortality_species" | datatype == "size_species"){
    ntot <- load_NTOT_species(region = region, inputdata = inputdata, project = project)
  } else {
    ntot <- load_NTOT(region = region, inputdata = inputdata, project = project)
  }

  #### Richness   ####
  if (datatype == "richness") {

    inputdata <- inputdata %>%
      mutate(
        ANALYSIS_STRATUM = if (region %in% FL) {
          paste(STRAT, "/ PROT =", PROT)
        } else {
        ANALYSIS_STRATUM = STRAT
        }
      )

    grouping_vars <- if (region %in% FL) {
      c("YEAR", "ANALYSIS_STRATUM", "STRAT", "PROT")
    } else {
      c("YEAR", "ANALYSIS_STRATUM", "STRAT")
    }

    richness_est <- inputdata %>%
      group_by(across(all_of(grouping_vars))) %>%
      summarise(
        avspr = mean(SPP_RICHNESS, na.rm = TRUE),
        svar = var(SPP_RICHNESS, na.rm = TRUE),
        n = n_distinct(PRIMARY_SAMPLE_UNIT),
        .groups = "drop"
      ) %>%
      mutate(
        svar = ifelse(svar == 0, 1e-8, svar)
      ) %>%
      full_join(., ntot) %>%
      mutate(
        fpc = 1 - (n / NTOT),
        Var = fpc * (svar / n),
        std = sqrt(svar),
        SE = sqrt(Var),
        whavspr = wh * avspr,
        whvar = wh^2 * Var,
        n = tidyr::replace_na(n, 0),
        PROT = if (!"PROT" %in% colnames(.)) NA else PROT,
        RUG_CD = NA
      )

    richness_strata <- richness_est %>%
      select(REGION, YEAR, ANALYSIS_STRATUM, STRAT, RUG_CD, PROT, NTOT, n, avspr, Var, SE) %>%
      mutate(RUG_CD = as.factor(RUG_CD))

    Domain_est <- richness_est %>%
      group_by(REGION, YEAR) %>%
      summarise(
        avSpr = sum(whavspr, na.rm = TRUE),
        Var = sum(whvar, na.rm = TRUE),
        SE = sqrt(Var),
        n_sites = sum(n),
        n_strat = n_distinct(ANALYSIS_STRATUM),
        ngrtot = sum(NTOT, na.rm = TRUE),
        .groups = "drop"
      )

    return(list(
      richness_strata = richness_strata,
      Domain_est = Domain_est
    ))
  }

  #### HELPER: Calculate weighted density ####
  calc_density <- function(data){
    data %>%
      dplyr::summarise(
        avden = mean(DENSITY),
        svar = var(DENSITY),
        n = length(unique(PRIMARY_SAMPLE_UNIT))
      ) %>%
      dplyr::mutate(
        svar = dplyr::case_when(svar == 0 ~ 0.00000001, TRUE ~ svar)
      ) %>%
      dplyr::full_join(., ntot) %>%
      dplyr::mutate(
        fpc = 1 - (n / NTOT),
        Var = fpc * (svar / n),
        std = sqrt(svar),
        SE = sqrt(Var),
        CV_perc = (SE / avden) * 100,
        whavden = wh * avden,
        whvar = wh^2 * Var,
        n = tidyr::replace_na(n, 0),
        PROT = if (!"PROT" %in% colnames(.)) NA else PROT,
        RUG_CD = NA
      ) %>%
      dplyr::ungroup()
  }

  #### Density ####
  if(datatype == "density"){
    if(region %in% FL) {
      density_est <- inputdata %>%
        dplyr::mutate(ANALYSIS_STRATUM = paste(STRAT, "/ PROT =", PROT, sep = " ")) %>%
        dplyr::group_by(YEAR, ANALYSIS_STRATUM, STRAT, PROT) %>%
        calc_density()
    }

    if(region %in% FGB | region %in% Carib) {
      density_est <- inputdata %>%
        dplyr::mutate(ANALYSIS_STRATUM = STRAT) %>%
        dplyr::group_by(YEAR, ANALYSIS_STRATUM, STRAT) %>%
        calc_density()
    }

    density_strata <- density_est %>%
      dplyr::select(REGION, YEAR, ANALYSIS_STRATUM, STRAT, PROT, n, avden, Var, SE, CV_perc)

    calc_domain_estimates <- function(data){
      data %>%
        dplyr::summarise(
          avDen = sum(whavden, na.rm = TRUE),
          Var = sum(whvar, na.rm = TRUE),
          SE = sqrt(Var),
          CV_perc = (SE / avDen) * 100,
          n_sites = sum(n),
          n_strat = length(unique(ANALYSIS_STRATUM)),
          ngrtot = sum(NTOT)
        ) %>%
        dplyr::ungroup()
    }

    if(project == "NCRMP" || project == "NULL" || project == "NCRMP_DRM") {
      Domain_est <- density_est %>%
        dplyr::group_by(REGION, YEAR) %>%
        calc_domain_estimates()

      output <- list(
        "density_strata" = density_strata,
        "Domain_est" = Domain_est
      )

      return(output)
    }

    if(project == "MIR"){
      Domain_est <- density_est %>%
        dplyr::group_by(REGION, YEAR) %>%
        calc_domain_estimates()

      Domain_est_PROT <- density_est %>%
        dplyr::group_by(REGION, YEAR, PROT) %>%
        calc_domain_estimates()

      output <- list(
        "density_strata" = density_strata,
        "Domain_est" = Domain_est,
        "Domain_est_PROT" = Domain_est_PROT
      )

      return(output)
    }
  }

  #### Calculate mortality ####
  calc_mortality <- function(data){
    data %>%
      dplyr::summarise(
        avmort = mean(avsitemort),
        svar = var(avsitemort),
        n = length(unique(PRIMARY_SAMPLE_UNIT)),
        .groups = "keep"
      ) %>%
      dplyr::mutate(
        svar = dplyr::case_when(svar == 0 ~ 0.00000001, TRUE ~ svar)
      ) %>%
      dplyr::full_join(., ntot) %>%
      dplyr::mutate(
        fpc = 1 - (n / NTOT),
        Var = fpc * (svar / n),
        std = sqrt(svar),
        SE = sqrt(Var),
        CV_perc = (SE / avmort) * 100,
        whavmort = wh * avmort,
        whvar = wh^2 * Var,
        n = tidyr::replace_na(n, 0),
        PROT = NA,
        RUG_CD = NA
      ) %>%
      dplyr::ungroup()
  }

  if(datatype == "mortality"){

    if(region %in% FL) {
      mortality_est <- inputdata %>%
        dplyr::mutate(ANALYSIS_STRATUM = paste(STRAT, "/ PROT =", PROT, sep = " ")) %>%
        dplyr::group_by(YEAR, ANALYSIS_STRATUM, STRAT, PROT, MORT_TYPE) %>%
        calc_mortality()
    }

    if(region %in% FGB | region %in% Carib) {
      mortality_est <- inputdata %>%
        dplyr::mutate(ANALYSIS_STRATUM = STRAT) %>%
        dplyr::group_by(YEAR, ANALYSIS_STRATUM, STRAT, MORT_TYPE) %>%
        calc_mortality()
    }

    mortality_strata <- mortality_est %>%
      dplyr::select(REGION, YEAR, ANALYSIS_STRATUM, STRAT, PROT, n, avmort, Var, SE, CV_perc)

    Domain_est <- mortality_est %>%
      dplyr::group_by(REGION, YEAR) %>%
      dplyr::summarise(
        avMort = sum(whavmort, na.rm = TRUE),
        Var = sum(whvar, na.rm = TRUE),
        SE = sqrt(Var),
        CV_perc = (SE / avMort) * 100,
        n_sites = sum(n),
        n_strat = length(unique(ANALYSIS_STRATUM)),
        ngrtot = sum(NTOT),
        .groups = "keep"
      ) %>%
      dplyr::ungroup()

    output <- list(
      "mortality_strata" = mortality_strata,
      "Domain_est" = Domain_est
    )

    return(output)
  }

  #### Calculate mortality by species ####
  calc_mort_by_species <- function(data){
    data %>%
      dplyr::summarise(
        avmort = mean(avsitemort),
        svar = var(avsitemort),
        n = length(unique(PRIMARY_SAMPLE_UNIT)),
        .groups = "keep"
      ) %>%
      dplyr::mutate(
        svar = dplyr::case_when(svar == 0 ~ 0.00000001, TRUE ~ svar)
      ) %>%
      dplyr::full_join(., ntot) %>%
      dplyr::mutate(
        fpc = 1 - (n / NTOT),
        Var = fpc * (svar / n),
        std = sqrt(svar),
        SE = sqrt(Var),
        CV_perc = (SE / avmort) * 100,
        whavmort = wh * avmort,
        whvar = wh^2 * Var,
        n = tidyr::replace_na(n, 0),
        PROT = NA,
        RUG_CD = NA
      ) %>%
      dplyr::ungroup()
  }

  #### Mortality Species ####
  if(datatype == "mortality_species"){

    if(region %in% FL) {
      mortality_est <- inputdata %>%
        dplyr::mutate(ANALYSIS_STRATUM = paste(STRAT, "/ PROT =", PROT, sep = " ")) %>%
        dplyr::group_by(YEAR, ANALYSIS_STRATUM, STRAT, PROT, MORT_TYPE, SPECIES_CD, SPECIES_NAME) %>%
        calc_mort_by_species()
    }

    if(region %in% FGB | region %in% Carib) {
      mortality_est <- inputdata %>%
        dplyr::mutate(ANALYSIS_STRATUM = STRAT) %>%
        dplyr::group_by(YEAR, ANALYSIS_STRATUM, STRAT, MORT_TYPE, SPECIES_CD, SPECIES_NAME) %>%
        calc_mort_by_species()
    }

    mortality_strata_species <- mortality_est %>%
      dplyr::select(REGION, YEAR, ANALYSIS_STRATUM, STRAT, PROT, SPECIES_CD, SPECIES_NAME, n, avmort, Var, SE, CV_perc)

    ntot_check <- mortality_est %>%
      dplyr::group_by(YEAR, SPECIES_CD) %>%
      dplyr::summarize(wh_sum = sum(wh))

    Domain_est_species <- mortality_est %>%
      dplyr::group_by(REGION, YEAR, SPECIES_CD, SPECIES_NAME) %>%
      dplyr::summarise(
        avMort = sum(whavmort, na.rm = TRUE),
        Var = sum(whvar, na.rm = TRUE),
        SE = sqrt(Var),
        CV_perc = (SE / avMort) * 100,
        n_sites = sum(n),
        n_strat = length(unique(ANALYSIS_STRATUM)),
        ngrtot = sum(NTOT),
        .groups = "keep"
      ) %>%
      dplyr::ungroup()

    output <- list(
      "mortality_strata_species" = mortality_strata_species,
      "Domain_est_species" = Domain_est_species,
      "ntot_check" = ntot_check
    )

    return(output)
  }

  #### Diversity helper function ####
  diversity_helper_function <- function(data){
    data %>%
      dplyr::group_by(YEAR, ANALYSIS_STRATUM, STRAT) %>%
      dplyr::summarise(
        avSimp = mean(Simpson, na.rm = TRUE),
        avInvSimp = mean(Inv_Simpson, na.rm = TRUE),
        avShannon = mean(Shannon, na.rm = TRUE),
        svar_Simp = var(Simpson, na.rm = TRUE),
        svar_InvSimp = var(Inv_Simpson, na.rm = TRUE),
        svar_Shan = var(Shannon, na.rm = TRUE),
        n = length(Simpson)
      ) %>%
      dplyr::mutate(
        svar_Simp = dplyr::case_when(svar_Simp == 0 ~ 0.00000001, TRUE ~ svar_Simp),
        svar_InvSimp = dplyr::case_when(svar_InvSimp == 0 ~ 0.00000001, TRUE ~ svar_InvSimp),
        svar_Shan = dplyr::case_when(svar_Shan == 0 ~ 0.00000001, TRUE ~ svar_Shan)
      ) %>%
      dplyr::mutate(
        Var_Simp = svar_Simp / n,
        Var_InvSimp = svar_InvSimp / n,
        Var_Shan = svar_Shan / n,
        std_Simp = sqrt(svar_Simp),
        std_InvSimp = sqrt(svar_InvSimp),
        std_Shan = sqrt(svar_Shan),
        SE_Simp = sqrt(Var_Simp),
        SE_InvSimp = sqrt(Var_InvSimp),
        SE_Shan = sqrt(Var_Shan)
      )
  }

  #### Diversity Ntot Helper Function ####
  diversity_ntot_helper <- function(data){
    data %>%
      dplyr::mutate(
        fpc = 1 - (n / NTOT),
        Var_Simp = fpc * Var_Simp,
        Var_InvSimp = fpc * Var_InvSimp,
        Var_Shan = fpc * Var_Shan,
        SE_Simp = sqrt(Var_Simp),
        SE_InvSimp = sqrt(Var_InvSimp),
        SE_Shan = sqrt(Var_Shan),
        whavSimp = wh * avSimp,
        whavInvSimp = wh * avInvSimp,
        whavShan = wh * avShannon,
        whvar_Simp = wh^2 * Var_Simp,
        whvar_InvSimp = wh^2 * Var_InvSimp,
        whvar_Shan = wh^2 * Var_Shan,
        n = tidyr::replace_na(n, 0)
      )
  }

  #### Diversity ####
  if(datatype == "diversity"){

    if(region %in% FL) {
      diversity_est <- inputdata %>%
        dplyr::mutate(ANALYSIS_STRATUM = paste(STRAT, "/ PROT =", PROT, sep = " ")) %>%
        diversity_helper_function()

      diversity_est <- diversity_est %>%
        dplyr::full_join(., ntot) %>%
        diversity_ntot_helper() %>%
        dplyr::ungroup()
    }

    if(region %in% FGB | region %in% Carib) {
      diversity_est <- inputdata %>%
        dplyr::mutate(ANALYSIS_STRATUM = STRAT) %>%
        diversity_helper_function()

      diversity_est <- diversity_est %>%
        dplyr::full_join(., ntot) %>%
        diversity_ntot_helper() %>%
        dplyr::mutate(PROT = NA, RUG_CD = NA) %>%
        dplyr::ungroup()
    }

    diversity_strata <- diversity_est %>%
      dplyr::select(REGION, YEAR, ANALYSIS_STRATUM, STRAT, PROT, NTOT, n,
                    avSimp, avInvSimp, avShannon, Var_Simp, Var_InvSimp, Var_Shan,
                    SE_Simp, SE_InvSimp, SE_Shan)

    Domain_est <- diversity_est %>%
      dplyr::group_by(REGION, YEAR) %>%
      dplyr::summarise(
        avSimp = sum(whavSimp, na.rm = TRUE),
        avInvSimp = sum(whavInvSimp, na.rm = TRUE),
        avShan = sum(whavShan, na.rm = TRUE),
        Var_Simp = sum(whvar_Simp, na.rm = TRUE),
        Var_InvSimp = sum(whvar_InvSimp, na.rm = TRUE),
        Var_Shan = sum(whvar_Shan, na.rm = TRUE),
        SE_Simp = sqrt(Var_Simp),
        SE_InvSimp = sqrt(Var_InvSimp),
        SE_Shan = sqrt(Var_Shan),
        n_sites = sum(n),
        n_strat = length(unique(ANALYSIS_STRATUM)),
        ngrtot = sum(NTOT),
        .groups = "keep"
      ) %>%
      dplyr::ungroup()

    output <- list(
      "diversity_strata" = diversity_strata,
      "Domain_est_div" = Domain_est
    )

    return(output)
  }

  #### Calculate Disease ####
  calc_disease <- function(data){
    data %>%
      dplyr::summarise(
        avDprev = mean(DIS_PREV),
        avBprev = mean(BLE_PREV),
        svarD = var(DIS_PREV),
        svarB = var(BLE_PREV),
        n_sites = length(PRIMARY_SAMPLE_UNIT)
      ) %>%
      dplyr::mutate(
        svarD = dplyr::case_when(svarD == 0 ~ 0.00000001, TRUE ~ svarD)
      ) %>%
      dplyr::mutate(stdD = sqrt(svarD)) %>%
      dplyr::mutate(
        svarB = dplyr::case_when(svarB == 0 ~ 0.00000001, TRUE ~ svarB)
      ) %>%
      dplyr::mutate(stdB = sqrt(svarB)) %>%
      dplyr::full_join(., ntot) %>%
      dplyr::mutate(
        fpc = 1 - (n_sites / NTOT),
        VarD = fpc * (svarD / n_sites),
        VarB = fpc * (svarB / n_sites),
        whavDprev = wh * avDprev,
        whavBprev = wh * avBprev,
        whvarD = wh^2 * VarD,
        whvarB = wh^2 * VarB,
        whstdD = wh * stdD,
        whstdB = wh * stdB,
        n_sites = tidyr::replace_na(n_sites, 0)
      ) %>%
      dplyr::ungroup()
  }

  if(datatype == "disease"){

    if(region %in% FL) {
      disease_est <- inputdata %>%
        dplyr::mutate(ANALYSIS_STRATUM = paste(STRAT, "/ PROT =", PROT, sep = " ")) %>%
        dplyr::group_by(YEAR, ANALYSIS_STRATUM, STRAT, PROT) %>%
        calc_disease()
    }

    if(region %in% FGB | region %in% Carib) {
      disease_est <- inputdata %>%
        dplyr::mutate(ANALYSIS_STRATUM = STRAT) %>%
        dplyr::group_by(YEAR, ANALYSIS_STRATUM, STRAT) %>%
        calc_disease()
    }

    disease_est <- disease_est %>%
      dplyr::select(
        REGION, YEAR, ANALYSIS_STRATUM, STRAT, PROT, NTOT, ngrtot, wh, n_sites,
        avDprev, svarD, VarD, stdD, whavDprev, whvarD, whstdD,
        avBprev, svarB, VarB, stdB, whavBprev, whvarB, whstdB
      )

    dis_prev_strata <- disease_est %>%
      dplyr::select(REGION, YEAR, ANALYSIS_STRATUM, STRAT, PROT, NTOT, ngrtot, wh, n_sites, avDprev, svarD, VarD, stdD)

    ble_prev_strata <- disease_est %>%
      dplyr::select(REGION, YEAR, ANALYSIS_STRATUM, STRAT, PROT, NTOT, ngrtot, wh, n_sites, avBprev, svarB, VarB, stdB)

    Domain_est <- disease_est %>%
      dplyr::group_by(REGION, YEAR) %>%
      dplyr::summarise(
        avDisPrev = sum(whavDprev, na.rm = TRUE),
        avBlePrev = sum(whavBprev, na.rm = TRUE),
        VarD = sum(whvarD, na.rm = TRUE),
        VarB = sum(whvarB, na.rm = TRUE),
        SE_D = sqrt(VarD),
        SE_B = sqrt(VarB),
        n_sites = sum(n_sites),
        n_strat = length(unique(ANALYSIS_STRATUM)),
        ngrtot = sum(NTOT)
      ) %>%
      dplyr::ungroup()

    output <- list(
      "dis_prev_strata" = dis_prev_strata,
      "ble_prev_strata" = ble_prev_strata,
      "Domain_est" = Domain_est
    )

    return(output)
  }

  #### Helper Function: Calculate Size ####
  calc_size <- function(data){
    data %>%
      dplyr::summarise(
        avcm2 = mean(avg_cm2),
        avcm3 = mean(avg_cm3),
        av_maxdiam = mean(avg_maxdiam),
        svarcm2 = var(avg_cm2),
        svarcm3 = var(avg_cm3),
        svar_maxdiam = var(avg_maxdiam),
        n_sites = length(PRIMARY_SAMPLE_UNIT)
      ) %>%
      dplyr::mutate(svarcm2 = dplyr::case_when(svarcm2 == 0 ~ 0.00000001, TRUE ~ svarcm2)) %>%
      dplyr::mutate(stdcm2 = sqrt(svarcm2)) %>%
      dplyr::mutate(svarcm3 = dplyr::case_when(svarcm3 == 0 ~ 0.00000001, TRUE ~ svarcm3)) %>%
      dplyr::mutate(stdcm3 = sqrt(svarcm3)) %>%
      dplyr::mutate(svar_maxdiam = dplyr::case_when(svar_maxdiam == 0 ~ 0.00000001, TRUE ~ svar_maxdiam)) %>%
      dplyr::mutate(std_maxdiam = sqrt(svar_maxdiam)) %>%
      dplyr::full_join(., ntot) %>%
      dplyr::mutate(
        fpc = 1 - (n_sites / NTOT),
        Var_cm2 = fpc * (svarcm2 / n_sites),
        Var_cm3 = fpc * (svarcm3 / n_sites),
        Var_maxdiam = fpc * (svar_maxdiam / n_sites),
        whavcm2 = wh * avcm2,
        whavcm3 = wh * avcm3,
        whav_maxdiam = wh * av_maxdiam,
        whvarcm2 = wh^2 * Var_cm2,
        whvarcm3 = wh^2 * Var_cm3,
        whvar_maxdiam = wh^2 * Var_maxdiam,
        whstdcm2 = wh * stdcm2,
        whstdcm3 = wh * stdcm3,
        whstd_maxdiam = wh * std_maxdiam,
        n_sites = tidyr::replace_na(n_sites, 0)
      ) %>%
      dplyr::ungroup()
  }

  #### Datatype = Size ####
  if(datatype == "size"){

    if(region %in% FL && project == "NCRMP"){
      size_est <- inputdata %>%
        dplyr::mutate(ANALYSIS_STRATUM = paste(STRAT, "/ PROT =", PROT, sep = " ")) %>%
        dplyr::group_by(YEAR, ANALYSIS_STRATUM, STRAT, PROT) %>%
        calc_size()
    }

    if(region %in% FL && project == "NCRMP_DRM"){
      size_est <- inputdata %>%
        dplyr::mutate(ANALYSIS_STRATUM = paste(STRAT, "/ PROT =", PROT, sep = " ")) %>%
        dplyr::group_by(YEAR, ANALYSIS_STRATUM, STRAT, PROT) %>%
        dplyr::summarise(
          av_maxdiam = mean(avg_maxdiam),
          svar_maxdiam = var(avg_maxdiam),
          n_sites = length(PRIMARY_SAMPLE_UNIT)
        ) %>%
        dplyr::mutate(svar_maxdiam = dplyr::case_when(svar_maxdiam == 0 ~ 0.00000001, TRUE ~ svar_maxdiam)) %>%
        dplyr::mutate(std_maxdiam = sqrt(svar_maxdiam)) %>%
        dplyr::full_join(., ntot) %>%
        dplyr::mutate(
          fpc = 1 - (n_sites / NTOT),
          Var_maxdiam = fpc * (svar_maxdiam / n_sites),
          whav_maxdiam = wh * av_maxdiam,
          whvar_maxdiam = wh^2 * Var_maxdiam,
          whstd_maxdiam = wh * std_maxdiam,
          n_sites = tidyr::replace_na(n_sites, 0)
        ) %>%
        dplyr::ungroup()
    }

    if(region %in% FGB | region %in% Carib) {
      size_est <- inputdata %>%
        dplyr::mutate(ANALYSIS_STRATUM = STRAT) %>%
        dplyr::group_by(YEAR, ANALYSIS_STRATUM, STRAT) %>%
        calc_size()
    }

    if(project == "NCRMP"){
      size_est <- size_est %>%
        dplyr::select(REGION, YEAR, ANALYSIS_STRATUM, STRAT, PROT, NTOT, ngrtot, wh, n_sites,
                      avcm2, svarcm2, Var_cm2, stdcm2, whavcm2, whvarcm2, whstdcm2,
                      avcm3, svarcm3, Var_cm3, stdcm3, whavcm3, whvarcm3, whstdcm3,
                      av_maxdiam, svar_maxdiam, Var_maxdiam, std_maxdiam, whav_maxdiam, whvar_maxdiam, whstd_maxdiam)

      size_est_cm2_strata <- size_est %>%
        dplyr::select(REGION, YEAR, ANALYSIS_STRATUM, STRAT, PROT, NTOT, ngrtot, wh, n_sites, avcm2, svarcm2, Var_cm2, stdcm2)

      size_est_cm3_strata <- size_est %>%
        dplyr::select(REGION, YEAR, ANALYSIS_STRATUM, STRAT, PROT, NTOT, ngrtot, wh, n_sites, avcm3, svarcm3, Var_cm3, stdcm3)

      size_est_maxdiam_strata <- size_est %>%
        dplyr::select(REGION, YEAR, ANALYSIS_STRATUM, STRAT, PROT, NTOT, ngrtot, wh, n_sites, av_maxdiam, svar_maxdiam, Var_maxdiam, std_maxdiam)

      Domain_est <- size_est %>%
        dplyr::group_by(REGION, YEAR) %>%
        dplyr::summarise(
          avCm2 = sum(whavcm2, na.rm = TRUE),
          avCm3 = sum(whavcm3, na.rm = TRUE),
          avMaxdiam = sum(whav_maxdiam, na.rm = TRUE),
          Var_cm2 = sum(whvarcm2, na.rm = TRUE),
          Var_cm3 = sum(whvarcm3, na.rm = TRUE),
          Var_maxdiam = sum(whvar_maxdiam, na.rm = TRUE),
          SE_cm2 = sqrt(Var_cm2),
          SE_cm3 = sqrt(Var_cm3),
          SE_maxdiam = sqrt(Var_maxdiam),
          n_sites = sum(n_sites),
          n_strat = length(unique(ANALYSIS_STRATUM)),
          ngrtot = sum(NTOT)
        ) %>%
        dplyr::ungroup()
    }

    if(project == "NCRMP_DRM"){
      size_est <- size_est %>%
        dplyr::select(REGION, YEAR, ANALYSIS_STRATUM, STRAT, PROT, NTOT, ngrtot, wh, n_sites,
                      av_maxdiam, svar_maxdiam, Var_maxdiam, std_maxdiam, whav_maxdiam, whvar_maxdiam, whstd_maxdiam)

      size_est_maxdiam_strata <- size_est %>%
        dplyr::select(REGION, YEAR, ANALYSIS_STRATUM, STRAT, PROT, NTOT, ngrtot, wh, n_sites, av_maxdiam, svar_maxdiam, Var_maxdiam, std_maxdiam)

      Domain_est <- size_est %>%
        dplyr::group_by(REGION, YEAR) %>%
        dplyr::summarise(
          avMaxdiam = sum(whav_maxdiam, na.rm = TRUE),
          Var_maxdiam = sum(whvar_maxdiam, na.rm = TRUE),
          SE_maxdiam = sqrt(Var_maxdiam),
          n_sites = sum(n_sites),
          n_strat = length(unique(ANALYSIS_STRATUM)),
          ngrtot = sum(NTOT)
        ) %>%
        dplyr::ungroup()
    }

    if(project == "NCRMP"){
      output <- list(
        "size_est_cm2_strata" = size_est_cm2_strata,
        "size_est_cm3_strata" = size_est_cm3_strata,
        "size_est_maxdiam_strata" = size_est_maxdiam_strata,
        "Domain_est" = Domain_est
      )
    }

    if(project == "NCRMP_DRM"){
      output <- list(
        "size_est_maxdiam_strata" = size_est_maxdiam_strata,
        "Domain_est" = Domain_est
      )
    }

    return(output)
  }

  ### Helper: Size Species ####
  calc_size_species <- function(data) {
    data %>%
      dplyr::summarise(
        avcm2 = mean(avg_cm2, na.rm = TRUE),
        avcm3 = mean(avg_cm3, na.rm = TRUE),
        av_maxdiam = mean(avg_maxdiam),
        svarcm2 = var(avg_cm2, na.rm = TRUE),
        svarcm3 = var(avg_cm3, na.rm = TRUE),
        svar_maxdiam = var(avg_maxdiam),
        n_sites = length(PRIMARY_SAMPLE_UNIT)
      ) %>%
      dplyr::mutate(svarcm2 = dplyr::case_when(svarcm2 == 0 ~ 0.00000001, TRUE ~ svarcm2)) %>%
      dplyr::mutate(stdcm2 = sqrt(svarcm2)) %>%
      dplyr::mutate(svarcm3 = dplyr::case_when(svarcm3 == 0 ~ 0.00000001, TRUE ~ svarcm3)) %>%
      dplyr::mutate(stdcm3 = sqrt(svarcm3)) %>%
      dplyr::mutate(svar_maxdiam = dplyr::case_when(svar_maxdiam == 0 ~ 0.00000001, TRUE ~ svar_maxdiam)) %>%
      dplyr::mutate(std_maxdiam = sqrt(svar_maxdiam)) %>%
      dplyr::full_join(., ntot) %>%
      dplyr::mutate(
        fpc = 1 - (n_sites / NTOT),
        Var_cm2 = fpc * (svarcm2 / n_sites),
        Var_cm3 = fpc * (svarcm3 / n_sites),
        Var_maxdiam = fpc * (svar_maxdiam / n_sites),
        whavcm2 = wh * avcm2,
        whavcm3 = wh * avcm3,
        whav_maxdiam = wh * av_maxdiam,
        whvarcm2 = wh^2 * Var_cm2,
        whvarcm3 = wh^2 * Var_cm3,
        whvar_maxdiam = wh^2 * Var_maxdiam,
        whstdcm2 = wh * stdcm2,
        whstdcm3 = wh * stdcm3,
        whstd_maxdiam = wh * std_maxdiam,
        n_sites = tidyr::replace_na(n_sites, 0)
      ) %>%
      dplyr::ungroup()
  }

  #### Size Species ####
  if(datatype == "size_species"){

    if(region %in% FL && project == "NCRMP_DRM"){
      size_est <- inputdata %>%
        dplyr::mutate(ANALYSIS_STRATUM = paste(STRAT, "/ PROT =", PROT, sep = " ")) %>%
        dplyr::group_by(YEAR, ANALYSIS_STRATUM, STRAT, SPECIES_CD, SPECIES_NAME) %>%
        dplyr::summarise(
          av_maxdiam = mean(avg_maxdiam),
          svar_maxdiam = var(avg_maxdiam),
          n_sites = length(PRIMARY_SAMPLE_UNIT)
        ) %>%
        dplyr::mutate(svar_maxdiam = dplyr::case_when(svar_maxdiam == 0 ~ 0.00000001, TRUE ~ svar_maxdiam)) %>%
        dplyr::mutate(std_maxdiam = sqrt(svar_maxdiam)) %>%
        dplyr::full_join(., ntot) %>%
        dplyr::mutate(
          fpc = 1 - (n_sites / NTOT),
          Var_maxdiam = fpc * (svar_maxdiam / n_sites),
          whav_maxdiam = wh * av_maxdiam,
          whvar_maxdiam = wh^2 * Var_maxdiam,
          whstd_maxdiam = wh * std_maxdiam,
          n_sites = tidyr::replace_na(n_sites, 0)
        ) %>%
        dplyr::ungroup()
    }

    if(region %in% FL && project == "NCRMP"){
      size_est <- inputdata %>%
        dplyr::mutate(ANALYSIS_STRATUM = paste(STRAT, "/ PROT =", PROT, sep = " ")) %>%
        dplyr::group_by(YEAR, ANALYSIS_STRATUM, STRAT, SPECIES_CD, SPECIES_NAME) %>%
        calc_size_species()
    }

    if(region %in% FGB | region %in% Carib) {
      size_est <- inputdata %>%
        dplyr::mutate(ANALYSIS_STRATUM = STRAT) %>%
        dplyr::group_by(YEAR, ANALYSIS_STRATUM, STRAT, SPECIES_CD, SPECIES_NAME) %>%
        calc_size_species()
    }

    if(project == "NCRMP"){
      size_est_species <- size_est %>%
        dplyr::select(REGION, YEAR, SPECIES_CD, SPECIES_NAME, ANALYSIS_STRATUM, STRAT, PROT, NTOT, ngrtot, wh, n_sites,
                      avcm2, svarcm2, Var_cm2, stdcm2, whavcm2, whvarcm2, whstdcm2,
                      avcm3, svarcm3, Var_cm3, stdcm3, whavcm3, whvarcm3, whstdcm3,
                      av_maxdiam, svar_maxdiam, Var_maxdiam, std_maxdiam, whav_maxdiam, whvar_maxdiam, whstd_maxdiam)

      size_est_cm2_strata_species <- size_est_species %>%
        dplyr::select(REGION, YEAR, SPECIES_CD, SPECIES_NAME, ANALYSIS_STRATUM, STRAT, PROT, NTOT, ngrtot, wh, n_sites, avcm2, svarcm2, Var_cm2, stdcm2)

      size_est_cm3_strata_species <- size_est_species %>%
        dplyr::select(REGION, YEAR, SPECIES_CD, SPECIES_NAME, ANALYSIS_STRATUM, STRAT, PROT, NTOT, ngrtot, wh, n_sites, avcm3, svarcm3, Var_cm3, stdcm3)

      size_est_maxdiam_strata_species <- size_est_species %>%
        dplyr::select(REGION, YEAR, SPECIES_CD, SPECIES_NAME, ANALYSIS_STRATUM, STRAT, PROT, NTOT, ngrtot, wh, n_sites, av_maxdiam, svar_maxdiam, Var_maxdiam, std_maxdiam)

      ntot_check <- size_est_species %>%
        dplyr::group_by(YEAR, SPECIES_CD) %>%
        dplyr::summarize(wh_sum = sum(wh))

      Domain_est_species <- size_est_species %>%
        dplyr::group_by(REGION, YEAR, SPECIES_CD, SPECIES_NAME) %>%
        dplyr::summarise(
          avCm2 = sum(whavcm2, na.rm = TRUE),
          avCm3 = sum(whavcm3, na.rm = TRUE),
          avMaxdiam = sum(whav_maxdiam, na.rm = TRUE),
          Var_cm2 = sum(whvarcm2, na.rm = TRUE),
          Var_cm3 = sum(whvarcm3, na.rm = TRUE),
          Var_maxdiam = sum(whvar_maxdiam, na.rm = TRUE),
          SE_cm2 = sqrt(Var_cm2),
          SE_cm3 = sqrt(Var_cm3),
          SE_maxdiam = sqrt(Var_maxdiam),
          n_sites = sum(n_sites),
          n_strat = length(unique(ANALYSIS_STRATUM)),
          ngrtot = sum(NTOT)
        ) %>%
        dplyr::ungroup()
    }

    if(project == "NCRMP_DRM"){
      size_est_species <- size_est %>%
        dplyr::select(REGION, YEAR, SPECIES_CD, SPECIES_NAME, ANALYSIS_STRATUM, STRAT, PROT, NTOT, ngrtot, wh, n_sites,
                      av_maxdiam, svar_maxdiam, Var_maxdiam, std_maxdiam, whav_maxdiam, whvar_maxdiam, whstd_maxdiam)

      size_est_maxdiam_strata_species <- size_est_species %>%
        dplyr::select(REGION, YEAR, SPECIES_CD, SPECIES_NAME, ANALYSIS_STRATUM, STRAT, PROT, NTOT, ngrtot, wh, n_sites, av_maxdiam, svar_maxdiam, Var_maxdiam, std_maxdiam)

      ntot_check <- size_est_species %>%
        dplyr::group_by(YEAR, SPECIES_CD) %>%
        dplyr::summarize(wh_sum = sum(wh))

      Domain_est_species <- size_est_species %>%
        dplyr::group_by(REGION, YEAR, SPECIES_CD, SPECIES_NAME) %>%
        dplyr::summarise(
          avMaxdiam = sum(whav_maxdiam, na.rm = TRUE),
          Var_maxdiam = sum(whvar_maxdiam, na.rm = TRUE),
          SE_maxdiam = sqrt(Var_maxdiam),
          n_sites = sum(n_sites),
          n_strat = length(unique(ANALYSIS_STRATUM)),
          ngrtot = sum(NTOT)
        ) %>%
        dplyr::ungroup()
    }

    if(project == "NCRMP"){
      output <- list(
        "size_est_cm2_strata_species" = size_est_cm2_strata_species,
        "size_est_cm3_strata_species" = size_est_cm3_strata_species,
        "size_est_maxdiam_strata_species" = size_est_maxdiam_strata_species,
        "Domain_est_species" = Domain_est_species,
        "ntot_check" = ntot_check
      )
    }

    if(project == "NCRMP_DRM"){
      output <- list(
        "size_est_maxdiam_strata_species" = size_est_maxdiam_strata_species,
        "Domain_est_species" = Domain_est_species,
        "ntot_check" = ntot_check
      )
    }

    return(output)
  }
}
