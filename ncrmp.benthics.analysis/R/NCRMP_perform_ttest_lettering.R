## Function to perform pair-wise, two-tailed t-tests on NCRMP domain estimates by year
## with automated lettering based on CI overlap logic.

# NCRMP Caribbean Benthic analytics team
# Updated: Oct 2024 (Integrated multcomp lettering)

NCRMP_perform_ttest_lettering <- function(dataframe, metric1, metric2, alpha, n_years, return_dataframe) {

  library(dplyr)
  library(multcompView)

  in_range <- function(x, lower, upper) {
    range = c(lower, upper)
    stopifnot(length(range) == 2L)
    range[1] < x & x < range[2]
  }

  # 1. Filter data based on cover_group (Matching your original script)
  if (metric1 == "coral_cover") {
    d <- dataframe %>% dplyr::filter(cover_group == "HARD CORALS")
  } else if (metric1 == "macroalgae_cover") {
    d <- dataframe %>% dplyr::filter(cover_group == "MACROALGAE")
  } else if (metric1 == "gorgonian_cover"){
    d <- dataframe %>% dplyr::filter(cover_group == "SOFT CORALS")
  } else {
    d <- dataframe
  }

  # 2. Check columns
  must_have <- c(metric2, "Var", "n_sites", "n_strat")
  for (i in must_have) {
    if (!i %in% colnames(d)) {
      stop(paste("Column", i, "not in dataframe"))
    }
  }

  # 3. Compute statistics (Original CI Overlap math)
  d$df       <- d$n_sites - d$n_strat
  d$t_value  <- abs(qt(alpha / 2, d$df))
  d$LCI      <- d[[metric2]] - (sqrt(d$Var) * d$t_value)
  d$UCI      <- d[[metric2]] + (sqrt(d$Var) * d$t_value)

  all_years <- sort(unique(d$YEAR))
  if (length(all_years) < 2) {
    stop("Not enough years to perform t-tests")
  }

  # 4. Perform pairwise comparisons and store significance for lettering
  comparisons <- combn(all_years, 2, simplify = FALSE)
  sig_vector <- c() # To store TRUE/FALSE for multcompView
  results_text <- list()

  for (comp in comparisons) {
    year1 <- comp[1]
    year2 <- comp[2]

    row1 <- d %>% dplyr::filter(YEAR == year1)
    row2 <- d %>% dplyr::filter(YEAR == year2)

    if (nrow(row1) == 0 || nrow(row2) == 0) next

    # Original Logic: If means fall within each other's CIs, they are NOT significant
    is_not_significant <- in_range(row1[[metric2]], row2$LCI, row2$UCI) &&
      in_range(row2[[metric2]], row1$LCI, row1$UCI)

    # multcompView needs TRUE for Significant, FALSE for Non-Significant
    is_significant <- !is_not_significant
    names(is_significant) <- paste0(year1, "-", year2)
    sig_vector <- c(sig_vector, is_significant)

    result <- if (is_not_significant) {
      paste(metric2, year1, year2, "NOT significant at alpha =", alpha)
    } else {
      paste(metric2, year1, year2, "Significantly different p <", alpha)
    }
    results_text <- c(results_text, result)
  }

  # 5. Generate Letters based on the sig_vector
  # multcompLetters4 converts the boolean comparisons into the 'a', 'b', 'ab' scheme
  cld <- multcompLetters(sig_vector)

  # Add letters to the dataframe
  d <- d %>%
    mutate(Letters = cld$Letters[as.character(YEAR)])

  # 6. Output
  if (return_dataframe) {
    return(d)
  } else {
    print(results_text)
    print("Letter Groupings:")
    print(d %>% select(YEAR, all_of(metric2), Letters))
  }
}
