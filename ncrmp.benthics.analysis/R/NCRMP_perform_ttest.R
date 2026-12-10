
## Function to perform pair-wise, two-tailed t-tests on NCRMP domain estimates by year

# Purpose:
# create output with t-test results

## Tag: data analysis


# outputs created in this file --------------
#


# CallS:
# Subjurisdiction domain estimates

# output gets called by:
# Analysis Rmarkdown, etc.
#

# NCRMP Caribbean Benthic analytics team: Groves, Viehman, Williams, Krampitz, Sturm
# Last update: Sept 2024


##############################################################################################################################

#' Performs t-test comparing estimates
#'
#' Function to perform t-test on various summaries of NCRMP data.
#' Typically, comparisons are made between yearly domain estimates (e.g. mean
#' coral cover by year) in a single region. But comparisons could be made between
#' inside/outside a protected area.
#'
#' @param dataframe A dataframe of yearly domain estimates for a single subjurisdiction.
#' @param metric1 The metric you are testing: density, hard coral cover, macroalgae cover, disease prevalence, bleaching prevalence.
#' @param metric2 The column name of the metric you are testing: avCvr, avDen, etc.
#' @param alpha The alpha level you want to test, ex. 0.05
#' @param test_type You can compare domain estimates between years or inside/ outside a protected area for a single year, enter "Years" or "PROT"
#' @param n_years You must specify the number of sampling years completed in the subjurisdiction if test_type = "Years", currently 4 for St. Thomas & St. John and 3 for all other regions.
#' @return A dataframe and test results as a list.
#' @importFrom magrittr "%>%"
#' @export
#'
#'

NCRMP_perform_ttest <- function(dataframe, metric1, metric2, alpha, n_years, return_dataframe) {

  in_range <- function(x, lower, upper) {
    range = c(lower, upper)
    stopifnot(length(range) == 2L)
    range[1] < x & x < range[2]
  }

  # Filter data based on cover_group
  if (metric1 == "coral_cover") {
    d <- dataframe %>% dplyr::filter(cover_group == "HARD CORALS")
  } else if (metric1 == "macroalgae_cover") {
    d <- dataframe %>% dplyr::filter(cover_group == "MACROALGAE")
  } else if (metric1 == "gorgonian_cover"){
    d <- dataframe %>% dplyr::filter(cover_group == "SOFT CORALS")
  } else {
    d <- dataframe
  }

  # Check columns
  must_have <- c(metric2, "Var", "n_sites", "n_strat")
  for (i in must_have) {
    if (!i %in% colnames(d)) {
      stop(paste("Column", i, "not in dataframe"))
    }
  }

  # Compute statistics
  d$df       <- d$n_sites - d$n_strat
  d$t_value  <- abs(qt(alpha / 2, d$df))
  d$LCI      <- d[[metric2]] - (sqrt(d$Var) * d$t_value)
  d$UCI      <- d[[metric2]] + (sqrt(d$Var) * d$t_value)

  # Check if all years are included
  all_years <- unique(d$YEAR)
  if (length(all_years) < 2) {
    stop("Not enough years to perform t-tests")
  }

  # Perform pairwise comparisons
  comparisons <- combn(all_years, 2, simplify = FALSE)
  results <- list()

  for (comp in comparisons) {
    year1 <- comp[1]
    year2 <- comp[2]

    row1 <- d %>% dplyr::filter(YEAR == year1)
    row2 <- d %>% dplyr::filter(YEAR == year2)

    if (nrow(row1) == 0 || nrow(row2) == 0) {
      next
    }

    is_not_significant <- in_range(row1[[metric2]], row2$LCI, row2$UCI) && in_range(row2[[metric2]], row1$LCI, row1$UCI)

    result <- if (is_not_significant) {
      paste(metric2, year1, year2, "NOT significant at alpha =", alpha)
    } else {
      paste(metric2, year1, year2, "Significantly different p <", alpha)
    }

    results <- c(results, result)
  }

  if (return_dataframe) {
    return(d)
  } else {
    print(results)
  }
}

