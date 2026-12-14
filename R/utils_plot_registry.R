#' plot_registry
#'
#' @description A utils function
#'
#' @return The return value, if any, from executing the utility.
#'
#' @noRd
get_plot_registry <- function() {
  list(
    scatter = list(
      label = "Scatterplot",
      description = "X/Y scatterplot with optional colour and size aesthetics.",
      toolbar_ui = mod_plot_scatter_toolbar_ui,
      controls_ui = mod_plot_scatter_controls_ui,
      plot_ui = mod_plot_scatter_ui,
      server = mod_plot_scatter_server
    ),
    bar = list(
      label = "Bar chart",
      description = "Counts or proportions for a single categorical variable.",
      toolbar_ui = mod_plot_bar_toolbar_ui,
      controls_ui = mod_plot_bar_controls_ui,
      plot_ui = mod_plot_bar_ui,
      server = mod_plot_bar_server
    ),
    histogram = list(
      label = "Histogram",
      description = "Distribution of a numeric or date variable with optional grouping.",
      toolbar_ui = mod_plot_histogram_toolbar_ui,
      controls_ui = mod_plot_histogram_controls_ui,
      plot_ui = mod_plot_histogram_ui,
      server = mod_plot_histogram_server
    ),
    correlation = list(
      label = "Correlation matrix",
      description = "Pairwise Pearson / Spearman / Kendall correlations between numeric variables.",
      toolbar_ui = mod_plot_correlation_toolbar_ui,
      controls_ui = mod_plot_correlation_controls_ui,
      plot_ui = mod_plot_correlation_ui,
      server = mod_plot_correlation_server
    ),
    cat_assoc = list(
      label = "Categorical association matrix",
      description = "Pairwise Cram\u00e9r's V between categorical variables (0 = no association, 1 = perfect).",
      toolbar_ui = mod_plot_cat_assoc_toolbar_ui,
      controls_ui = mod_plot_cat_assoc_controls_ui,
      plot_ui = mod_plot_cat_assoc_ui,
      server = mod_plot_cat_assoc_server
    ),
    jaccard = list(
      label = "Jaccard similarity matrix",
      description = paste(
        "Jaccard similarity between categorical levels (co-occurrence of",
        "levels across observational units), with optional hierarchical clustering."
      ),
      toolbar_ui = mod_plot_jaccard_toolbar_ui,
      controls_ui = mod_plot_jaccard_controls_ui,
      plot_ui = mod_plot_jaccard_ui,
      server = mod_plot_jaccard_server
    ),
    mixed_assoc = list(
      label = "Mixed association matrix",
      description = "Eta / eta\u00b2 (correlation ratio) between numeric rows and categorical columns.",
      toolbar_ui = mod_plot_mixed_assoc_toolbar_ui,
      controls_ui = mod_plot_mixed_assoc_controls_ui,
      plot_ui = mod_plot_mixed_assoc_ui,
      server = mod_plot_mixed_assoc_server
    ),
    missing = list(
      label = "Missing data",
      description = "Visualise missingness patterns across variables.",
      toolbar_ui = mod_plot_missing_toolbar_ui,
      controls_ui = mod_plot_missing_controls_ui,
      plot_ui = mod_plot_missing_ui,
      server = mod_plot_missing_server
    ),
    splom = list(
      label = "Scatterplot matrix",
      description = "Pairwise scatterplots for selected numeric variables, with optional colour grouping.",
      toolbar_ui = mod_plot_splom_toolbar_ui,
      controls_ui = mod_plot_splom_controls_ui,
      plot_ui = mod_plot_splom_ui,
      server = mod_plot_splom_server
    ),
    splom_trends = list(
      label = "Scatterplot matrix (trends)",
      description = "Pairwise scatterplots with optional overall and stratified smooths; diagonal panels are blank.",
      toolbar_ui = mod_plot_splom_trends_toolbar_ui,
      controls_ui = mod_plot_splom_trends_controls_ui,
      plot_ui = mod_plot_splom_trends_ui,
      server = mod_plot_splom_trends_server
    ),
    dist_profile = list(
      label = "Distribution profile",
      description = "Density (half-eye) + boxplot + jittered points for a single numeric variable, with optional grouping.",
      toolbar_ui = mod_plot_dist_profile_toolbar_ui,
      controls_ui = mod_plot_dist_profile_controls_ui,
      plot_ui = mod_plot_dist_profile_ui,
      server = mod_plot_dist_profile_server
    ),
    table1 = list(
      label = "Table 1",
      description = "Summary statistics table (mean/SD, median/IQR, n/%) with optional stratification by a grouping variable.",
      controls_ui = mod_plot_table1_controls_ui,
      plot_ui = mod_plot_table1_ui,
      server = mod_plot_table1_server
    )
  )
}
