################################################################################
## Survey-weighted species density and mortality trend tests
#
# Fits separate linear survey-weighted trends for density, old mortality, and
# recent mortality for each requested species.

make_species_mortality_site_data <- function(
    demos,
    species_code,
    mortality_column,
    region,
    project
) {
  site_keys <- c(
    "REGION", "YEAR", "PRIMARY_SAMPLE_UNIT", "STRAT", "PROT",
    "SPECIES_CD", "SPECIES_NAME"
  )

  required_columns <- c(site_keys, "N", mortality_column)
  missing_columns <- setdiff(required_columns, names(demos))
  if (length(missing_columns) > 0L) {
    stop(
      "Demographic data are missing mortality columns: ",
      paste(missing_columns, collapse = ", ")
    )
  }

  data <- demos |>
    dplyr::filter(
      SPECIES_CD == species_code,
      N == 1,
      !is.na(.data[[mortality_column]]),
      .data[[mortality_column]] <= 100
    )

  if ("SUB_REGION_NAME" %in% names(data)) {
    data <- data |>
      dplyr::filter(
        !SUB_REGION_NAME %in% c("Marquesas", "Marquesas-Tortugas Trans")
      )
  }

  two_stage <- project == "NCRMP_DRM" ||
    (project == "NCRMP" && region %in% c("SEFCRI", "Tortugas"))

  if (two_stage) {
    if (!"STATION_NR" %in% names(data)) {
      stop("STATION_NR is required to calculate site means for two-stage data.")
    }

    data <- data |>
      dplyr::group_by(
        dplyr::across(dplyr::all_of(c(site_keys, "STATION_NR")))
      ) |>
      dplyr::summarise(
        value = mean(.data[[mortality_column]]),
        .groups = "drop"
      ) |>
      dplyr::group_by(dplyr::across(dplyr::all_of(site_keys))) |>
      dplyr::summarise(value = mean(value), .groups = "drop")
  } else {
    data <- data |>
      dplyr::group_by(dplyr::across(dplyr::all_of(site_keys))) |>
      dplyr::summarise(
        value = mean(.data[[mortality_column]]),
        .groups = "drop"
      )
  }

  data |>
    dplyr::mutate(REGION = as.character(region))
}


make_species_survey_design <- function(site_data, region, project) {
  use_FL_stratum <- region %in% c("FLK", "SEFCRI", "Tortugas")

  required_columns <- c(
    "REGION", "YEAR", "PRIMARY_SAMPLE_UNIT", "STRAT", "PROT", "value"
  )
  missing_columns <- setdiff(required_columns, names(site_data))
  if (length(missing_columns) > 0L) {
    stop(
      "Site data are missing survey-design columns: ",
      paste(missing_columns, collapse = ", ")
    )
  }

  site_data <- site_data |>
    dplyr::mutate(
      REGION = as.character(REGION),
      YEAR = as.integer(as.character(YEAR)),
      year_num = YEAR,
      ANALYSIS_STRATUM = if (use_FL_stratum) {
        paste(STRAT, "/ PROT =", PROT)
      } else {
        as.character(STRAT)
      }
    ) |>
    dplyr::filter(!is.na(YEAR))

  ntot <- ncrmp.benthics.analysis::load_NTOT(
    region = region,
    inputdata = site_data,
    project = project
  ) |>
    dplyr::mutate(
      REGION = as.character(REGION),
      YEAR = as.integer(as.character(YEAR))
    ) |>
    dplyr::filter(YEAR %in% unique(site_data$YEAR))

  if (!use_FL_stratum) {
    ntot <- ntot |>
      dplyr::mutate(
        ANALYSIS_STRATUM = if (region == "FGB" &&
                               any(site_data$YEAR >= 2024L)) {
          as.character(ANALYSIS_STRATUM)
        } else {
          as.character(STRAT)
        }
      )
  }

  ntot <- ntot |>
    dplyr::group_by(REGION, YEAR, ANALYSIS_STRATUM) |>
    dplyr::summarise(NTOT = sum(NTOT, na.rm = TRUE), .groups = "drop")

  site_data <- site_data |>
    dplyr::left_join(
      ntot,
      by = c("REGION", "YEAR", "ANALYSIS_STRATUM")
    )

  if (anyNA(site_data$NTOT)) {
    stop("Some site records have no matching NTOT.")
  }

  duplicates <- site_data |>
    dplyr::count(YEAR, ANALYSIS_STRATUM, PRIMARY_SAMPLE_UNIT) |>
    dplyr::filter(n > 1L)

  if (nrow(duplicates) > 0L) {
    stop("Expected one site response per year, stratum, and PSU.")
  }

  site_data <- site_data |>
    dplyr::group_by(YEAR, ANALYSIS_STRATUM) |>
    dplyr::mutate(
      n_h = dplyr::n_distinct(PRIMARY_SAMPLE_UNIT),
      site_weight = NTOT / n_h,
      design_stratum = interaction(YEAR, ANALYSIS_STRATUM, drop = TRUE)
    ) |>
    dplyr::ungroup()

  if (any(site_data$NTOT < site_data$n_h) ||
      any(!is.finite(site_data$site_weight)) ||
      any(site_data$site_weight <= 0)) {
    stop("Invalid NTOT, sample count, or site weight in survey design.")
  }

  survey::svydesign(
    ids = ~PRIMARY_SAMPLE_UNIT,
    strata = ~design_stratum,
    weights = ~site_weight,
    fpc = ~NTOT,
    nest = TRUE,
    data = site_data
  )
}


fit_species_svy_trend <- function(
    site_data,
    region,
    project,
    species_code,
    species_name,
    metric
) {
  if (dplyr::n_distinct(site_data$YEAR) < 2L) {
    stop(
      "At least two years of data are needed for ",
      species_name, ": ", metric
    )
  }

  design <- make_species_survey_design(site_data, region, project)
  model <- survey::svyglm(
    value ~ year_num,
    design = design,
    family = gaussian()
  )

  coefficients <- stats::coef(summary(model))
  if (!"year_num" %in% rownames(coefficients)) {
    stop(
      "The year trend could not be estimated for ",
      species_name, ": ", metric
    )
  }

  ci <- stats::confint(model)["year_num", ]

  list(
    model = model,
    result = tibble::tibble(
      species_code = species_code,
      species_name = species_name,
      metric = metric,
      units = if (metric == "Density") {
        "colonies/m^2 per year"
      } else {
        "% per year"
      },
      estimate = coefficients["year_num", "Estimate"],
      conf_low = ci[[1]],
      conf_high = ci[[2]],
      p_value = coefficients["year_num", "Pr(>|t|)"]
    )
  )
}


#' Run survey-weighted species trend tests
#'
#' Fits survey-weighted linear trends in density, old mortality, and recent
#' mortality for each requested species.
#'
#' @param region NCRMP region code.
#' @param project Project name.
#' @param species Four distinct species codes to analyze.
#' @return A list containing the survey years, a results table, and fitted
#'   models.
#' @export
run_ncrmp_species_trend_tests <- function(
    region,
    project,
    species
) {
  if (length(species) != 4L ||
      anyNA(species) ||
      anyDuplicated(species)) {
    stop("Supply exactly four distinct, non-missing species codes.")
  }

  density_sites <- ncrmp.benthics.analysis::NCRMP_DRM_calculate_colony_density(
    project = project,
    region = region
  )$density_species

  mortality_results <- ncrmp.benthics.analysis::NCRMP_DRM_calculate_mortality(
    project = project,
    region = region
  )

  mortality_data <- dplyr::bind_rows(
    mortality_results$Domain_est_old_mort_species,
    mortality_results$Domain_est_rec_mort_species
  )

  trend_years <- sort(unique(c(
    as.integer(density_sites$YEAR),
    as.integer(mortality_data$YEAR)
  )))
  trend_years <- trend_years[!is.na(trend_years)]

  if (length(trend_years) < 2L) {
    stop("Fewer than two survey years are available for trend testing.")
  }

  size_data <- ncrmp.benthics.analysis::NCRMP_make_size_bins(
    region = region,
    project = project,
    years = trend_years,
    species_filter = species
  )

  demos <- size_data$demos
  if (!is.data.frame(demos)) {
    stop("The size-bin function did not return demographic data as a data frame.")
  }

  results <- list()
  models <- list()

  add_trend <- function(site_data, species_code, species_name, metric) {
    key <- paste(species_code, metric, sep = "__")
    fit <- fit_species_svy_trend(
      site_data = site_data,
      region = region,
      project = project,
      species_code = species_code,
      species_name = species_name,
      metric = metric
    )
    results[[key]] <<- fit$result
    models[[key]] <<- fit$model
  }

  for (species_code in species) {
    species_density <- density_sites |>
      dplyr::filter(
        SPECIES_CD == species_code,
        !is.na(DENSITY),
        !is.na(YEAR)
      ) |>
      dplyr::transmute(
        REGION, YEAR, PRIMARY_SAMPLE_UNIT, STRAT, PROT,
        SPECIES_CD, SPECIES_NAME,
        value = DENSITY
      )

    if (nrow(species_density) == 0L) {
      stop("No site density data for species code: ", species_code)
    }

    species_names <- unique(as.character(species_density$SPECIES_NAME))
    if (length(species_names) != 1L) {
      stop("Expected one species name for species code: ", species_code)
    }
    species_name <- species_names[[1]]

    add_trend(species_density, species_code, species_name, "Density")

    for (mortality in c("OLD_MORT", "RECENT_MORT")) {
      metric <- if (mortality == "OLD_MORT") {
        "Old mortality"
      } else {
        "Recent mortality"
      }

      species_mortality <- make_species_mortality_site_data(
        demos = demos,
        species_code = species_code,
        mortality_column = mortality,
        region = region,
        project = project
      )

      if (nrow(species_mortality) == 0L) {
        stop("No site data for ", metric, ", species ", species_code)
      }

      add_trend(species_mortality, species_code, species_name, metric)
    }
  }

  list(
    years = trend_years,
    results = dplyr::bind_rows(results),
    models = models
  )
}
