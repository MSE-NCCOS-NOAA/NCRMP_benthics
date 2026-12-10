#' Create NCRMP size-frequency plots
#'
#' @param region NCRMP region code.
#' @param project Project name.
#' @param size_years Three survey years for the size-frequency panels.
#' @param species Four species codes to plot.
#' @param loess_span Span used to smooth the size-frequency curves.
#' @return A list containing the plot data and plots.
#' @export
make_ncrmp_size_frequency_plots <- function(
    region,
    project,
    size_years,
    species,
    loess_span = 0.75
) {
  density_sites <- ncrmp.benthics.analysis::NCRMP_DRM_calculate_colony_density(
    project = project,
    region = region
  )$density_species

  density_data <- ncrmp.benthics.analysis::NCRMP_make_weighted_density_CV_data(
    region = region,
    sppdens = density_sites,
    project = project
  )

  mortality_results <- ncrmp.benthics.analysis::NCRMP_DRM_calculate_mortality(
    project = project,
    region = region
  )

  mortality_data <- dplyr::bind_rows(
    mortality_results$Domain_est_old_mort_species,
    mortality_results$Domain_est_rec_mort_species
  )

  frequency_data <- NCRMP_make_freq_curves(
    region = region,
    project = project,
    years = size_years,
    species_filter = species
  )

  plots <- NCRMP_plot_freq_curves(
    frequency_data = frequency_data,
    density_data = density_data,
    mortality_data = mortality_data,
    size_years = size_years,
    species_filter = species,
    loess_span = loess_span
  )

  list(
    frequency_data = frequency_data,
    density_data = density_data,
    mortality_data = mortality_data,
    plots = plots
  )
}

#' Combine NCRMP size-frequency plots into one figure
#'
#' @param plots List of species plots returned by
#'   [make_ncrmp_size_frequency_plots()].
#' @return A combined patchwork figure.
#' @export
make_ncrmp_size_frequency_figure <- function(plots) {
  make_header <- function(label) {
    ggplot2::ggplot() +
      ggplot2::annotate(
        "text",
        x = 1,
        y = 1,
        label = label,
        fontface = "bold",
        size = 4
      ) +
      ggplot2::xlim(0, 2) +
      ggplot2::ylim(0, 2) +
      ggplot2::theme_void() +
      ggplot2::theme(
        plot.margin = ggplot2::margin(0, 0, 0, 0, unit = "pt")
      )
  }

  headers <- patchwork::wrap_plots(
    make_header("Size distribution"),
    make_header("Mortality"),
    make_header("Density"),
    ncol = 3
  )

  species_rows <- patchwork::wrap_plots(
    plots,
    ncol = 1,
    guides = "collect"
  )

  patchwork::wrap_plots(
    headers,
    species_rows,
    ncol = 1,
    heights = c(0.035, 1),
    guides = "collect"
  ) &
    ggplot2::theme(
      legend.position = "bottom",
      legend.justification = "center",
      legend.box.just = "center"
    )
}
