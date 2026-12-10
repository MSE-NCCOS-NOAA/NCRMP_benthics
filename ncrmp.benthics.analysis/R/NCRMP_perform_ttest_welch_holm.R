## Function to perform pair-wise, two-tailed Welch's t-tests with Holm correction
## and automatic lettering (CLD) for NCRMP domain estimates.

# NCRMP Caribbean Benthic analytics team
# Updated: Oct 2024

NCRMP_perform_ttest_welch_holm <- function(dataframe, metric1, metric2, alpha = 0.05) {

  library(dplyr)
  library(multcompView)

  # 1. Filter data to specific group
  if ("cover_group" %in% colnames(dataframe)) {
    d <- dataframe %>% dplyr::filter(cover_group == metric1)
  } else {
    d <- dataframe
  }

  # 2. Check for required columns
  must_have <- c("YEAR", metric2, "Var", "n_sites")
  for (i in must_have) {
    if (!i %in% colnames(d)) {
      stop(paste("Column", i, "not in dataframe."))
    }
  }

  all_years <- sort(unique(d$YEAR))
  comparisons <- combn(as.character(all_years), 2, simplify = FALSE)

  # 3. Perform Pairwise Welch's Tests
  test_results <- lapply(comparisons, function(comp) {
    y1 <- comp[1]; y2 <- comp[2]
    r1 <- d[d$YEAR == y1, ]; r2 <- d[d$YEAR == y2, ]

    diff <- r1[[metric2]] - r2[[metric2]]
    se_diff <- sqrt(r1$Var + r2$Var)
    t_stat <- diff / se_diff

    # Welch-Satterthwaite Degrees of Freedom
    v1 <- r1$Var; v2 <- r2$Var
    n1 <- r1$n_sites; n2 <- r2$n_sites
    df_welch <- (v1 + v2)^2 / ( (v1^2 / (n1 - 1)) + (v2^2 / (n2 - 1)) )

    p_val <- 2 * pt(-abs(t_stat), df = df_welch)

    data.frame(
      Comparison = paste0(y1, "-", y2),
      Year1 = y1, Year2 = y2,
      Diff = diff,
      p_raw = p_val
    )
  }) %>% bind_rows()

  # 4. Apply Holm Correction (Sequentially Rejective)
  # This is less conservative than Bonferroni
  test_results$p_adj <- p.adjust(test_results$p_raw, method = "holm")
  test_results$Significant <- test_results$p_adj < alpha

  # 5. Generate Lettering Scheme (CLD)
  p_vec <- test_results$p_adj
  names(p_vec) <- test_results$Comparison
  cld <- multcompLetters(p_vec, threshold = alpha)

  # 6. Final Summary Table
  summary_table <- d %>%
    dplyr::select(YEAR, Mean = all_of(metric2), Var, n_sites) %>%
    dplyr::mutate(
      SE = sqrt(Var),
      Letters = cld$Letters[as.character(YEAR)]
    ) %>%
    dplyr::arrange(YEAR)

  return(list(
    Comparison_Table = test_results,
    Summary_Letters = summary_table
  ))
}
