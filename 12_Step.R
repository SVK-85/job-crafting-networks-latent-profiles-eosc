#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                                  ┏┓┏┳┓┏┓┏┓  ┓┏┓                              #
#                                  ┗┓ ┃ ┣ ┃┃  ┃┏┛                              #
#                                  ┗┛ ┻ ┗┛┣┛  ┻┗━                              #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#         Exploratory latent profiles and comparisons across profiles          #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 12.1 Estimate one to seven latent profiles
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 12.1.1 Set the seed before imputation and estimation
set.seed(20261021)

# 12.1.2 Select the seven job crafting scores from Step 10
jc13_lpa <- jc11_scores %>%
  dplyr::select(
    JCQ_TC,
    JCQ_CC,
    JCQ_RC,
    JCS_ISJR,
    JCS_DHJD,
    JCS_ISOJR,
    JCS_ICJD
  ) %>%
  # 12.1.3 Impute missing indicator scores once with imputeData
  tidyLPA::single_imputation(method = "imputeData") %>%
  # 12.1.4 Fit model 1 with mclust for each requested profile count
  tidyLPA::estimate_profiles(n_profiles = 1:7, models = 1, package = "mclust")

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 12.2 Review the candidate solutions and archive the fits
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 12.2.1 Order the fit statistics by the number of profiles
jc13_fit <- tidyLPA::get_fit(jc13_lpa) %>% dplyr::arrange(Classes)

# 12.2.2 Display selected fit and classification indices
print(
  dplyr::select(
    jc13_fit,
    Model,
    Classes,
    AIC,
    BIC,
    SABIC,
    Entropy,
    prob_min,
    n_min,
    BLRT_p
  ),
  width = Inf
)

# 12.2.3 Save the fitted models for all requested profile counts
saveRDS(jc13_lpa, file.path(output_dir_12, "1.Step12_tidyLPA_Models.rds"))

# 12.2.4 Export fit indices for all candidate profile solutions
readr::write_csv(
  jc13_fit,
  file.path(output_dir_12, "18.Step12_LPA_Fit_Indices.csv"),
  na = "NA"
)

# 12.2.5 Export average posterior classification probabilities by profile
jc13_app <- dplyr::bind_rows(lapply(seq_len(7L), function(k) {
  fit <- jc13_lpa[[paste0("model_1_class_", k)]]$model
  z <- as.matrix(fit$z)
  assignment <- fit$classification
  profiles <- seq_len(k)

  stopifnot(
    is.numeric(z),
    ncol(z) == k,
    nrow(z) > 0L,
    nrow(z) == length(assignment),
    is.numeric(assignment),
    all(assignment %in% profiles),
    all(is.finite(z)),
    all(z >= 0 & z <= 1),
    all(abs(rowSums(z) - 1) < 1e-8)
  )

  rows <- seq_len(nrow(z))
  assigned_prob <- z[cbind(rows, assignment)]
  modal_prob <- z[cbind(rows, max.col(z, ties.method = "first"))]
  stopifnot(all(assigned_prob == modal_prob))

  # Retain profiles with no modal assignments as N = 0 and APP = NA.
  n <- tabulate(assignment, nbins = k)
  groups <- factor(assignment, levels = profiles)
  app <- tapply(assigned_prob, groups, mean)

  data.frame(
    Model = 1L,
    Classes = k,
    Class = profiles,
    N = n,
    Proportion = n / length(assignment),
    APP = as.numeric(app)
  )
}))

readr::write_csv(
  jc13_app,
  file.path(output_dir_12, "19.Step12_LPA_APP_By_Profile.csv"),
  na = "NA"
)

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 12.3 Identify a provisional solution by BIC
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 12.3.1 Take the first minimum among finite BIC values
# Sorting by profile count favors fewer profiles in a tie.
jc13_best_fit <- jc13_fit %>%
  dplyr::filter(is.finite(BIC)) %>%
  dplyr::slice_min(BIC, n = 1, with_ties = FALSE)

# 12.3.2 Display the fit statistics and retain the profile count
print(jc13_best_fit, width = Inf)
jc13_best_k <- jc13_best_fit$Classes[1]

# 12.3.3 Retrieve the fitted model by position
# This assumes list positions correspond to profile counts 1–7.
jc13_best_model <- jc13_lpa[[jc13_best_k]]

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 12.4 Compare BIC with the analytic hierarchy process (AHP)
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 12.4.1 Compare the solutions on five information criteria
jc13_comparison <- tidyLPA::compare_solutions(
  jc13_lpa,
  statistics = c(
    "AIC",
    "AWE",
    "BIC",
    "CLC",
    "KIC"
  )
)
print(jc13_comparison)

# 12.4.2 Extract the fit statistics for the AHP recommendation
jc13_ahp_fit <- jc13_comparison$fits[jc13_comparison$AHP, ]
print(jc13_ahp_fit, width = Inf)

# 12.4.3 Display the BIC and AHP recommendations in a single table
jc13_selection_comparison <- dplyr::bind_rows(
  BIC = jc13_best_fit,
  AHP = jc13_ahp_fit,
  .id = "selection_criterion"
)
print(jc13_selection_comparison, width = Inf)

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 12.5 Set a common reference for the profile means
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 12.5.1 Retrieve the two- through seven-profile models by name
jc13_model2 <- jc13_lpa[["model_1_class_2"]]
jc13_model3 <- jc13_lpa[["model_1_class_3"]]
jc13_model4 <- jc13_lpa[["model_1_class_4"]]
jc13_model5 <- jc13_lpa[["model_1_class_5"]]
jc13_model6 <- jc13_lpa[["model_1_class_6"]]
jc13_model7 <- jc13_lpa[["model_1_class_7"]]

# 12.5.2 Order the crafting dimensions for display
jc13_vars <- c(
  "JCQ_TC",
  "JCQ_CC",
  "JCQ_RC",
  "JCS_ISJR",
  "JCS_DHJD",
  "JCS_ISOJR",
  "JCS_ICJD"
)

# 12.5.3 Use the five-profile data for reference means and SDs
# Outcome analyses use five profiles regardless of BIC or AHP.
jc13_model5_data <- tidyLPA::get_data(jc13_model5)
jc13_reference <- as.data.frame(psych::describe(jc13_model5_data[jc13_vars]))

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 12.6 Summarize class sizes for solutions with two to seven profiles
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 12.6.1 Count modal assignments within each solution
jc13_sizes2 <- tidyLPA::get_data(jc13_model2) %>%
  dplyr::count(Class, name = "N") %>%
  dplyr::mutate(Classes = 2L)
jc13_sizes3 <- tidyLPA::get_data(jc13_model3) %>%
  dplyr::count(Class, name = "N") %>%
  dplyr::mutate(Classes = 3L)
jc13_sizes4 <- tidyLPA::get_data(jc13_model4) %>%
  dplyr::count(Class, name = "N") %>%
  dplyr::mutate(Classes = 4L)
# Reuse the five-profile data underlying the reference statistics.
jc13_sizes5 <- jc13_model5_data %>%
  dplyr::count(Class, name = "N") %>%
  dplyr::mutate(Classes = 5L)
jc13_sizes6 <- tidyLPA::get_data(jc13_model6) %>%
  dplyr::count(Class, name = "N") %>%
  dplyr::mutate(Classes = 6L)
jc13_sizes7 <- tidyLPA::get_data(jc13_model7) %>%
  dplyr::count(Class, name = "N") %>%
  dplyr::mutate(Classes = 7L)

# 12.6.2 Compute each class proportion within its own solution
jc13_sizes <- dplyr::bind_rows(
  jc13_sizes2,
  jc13_sizes3,
  jc13_sizes4,
  jc13_sizes5,
  jc13_sizes6,
  jc13_sizes7
) %>%
  dplyr::group_by(Classes) %>%
  dplyr::mutate(Proportion = as.numeric(proportions(N))) %>%
  dplyr::ungroup() %>%
  dplyr::select(Classes, Class, N, Proportion)

# 12.6.3 Format percentages to one decimal place
jc13_percent_label <- scales::label_percent(accuracy = 0.1)
jc13_sizes$Percentage <- jc13_percent_label(jc13_sizes$Proportion)
print(jc13_sizes, n = Inf)

# 12.6.4 Export counts, proportions and percentage labels
readr::write_csv(
  jc13_sizes,
  file.path(output_dir_12, "2.Step12_2_to_7_Profile_Counts.csv")
)

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 12.7 Standardize the estimated means for two to seven profiles
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 12.7.1 Extract the model 1 means for each class and indicator
jc13_means <- tidyLPA::get_estimates(jc13_lpa) %>%
  dplyr::filter(Model == 1, Classes %in% 2:7, Category == "Means")

# 12.7.2 Match reference means and SDs by indicator name
jc13_means$Mean_z <- as.numeric(scale(
  t(jc13_means$Estimate),
  center = jc13_reference[jc13_means$Parameter, "mean"],
  scale = jc13_reference[jc13_means$Parameter, "sd"]
))

# 12.7.3 Export raw and standardized means together
readr::write_csv(
  dplyr::select(
    jc13_means,
    Model,
    Classes,
    Class,
    Parameter,
    Mean_raw = Estimate,
    Mean_z
  ),
  file.path(output_dir_12, "3.Step12_2_to_7_Profile_Means_Z.csv")
)

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 12.8 Plot standardized job crafting means across profiles
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 12.8.1 Include the one-profile fit in the plotting data
jc13_plot_means <- tidyLPA::get_estimates(jc13_lpa) %>%
  dplyr::filter(Model == 1, Classes %in% 1:7, Category == "Means")

# 12.8.2 Standardize the plotting means against the same reference
jc13_plot_means$Mean_z <- as.numeric(scale(
  t(jc13_plot_means$Estimate),
  center = jc13_reference[jc13_plot_means$Parameter, "mean"],
  scale = jc13_reference[jc13_plot_means$Parameter, "sd"]
))

# 12.8.3 Limit the display to two SDs on either side of the mean
jc13_z_limits <- c(-2, 2)

# 12.8.4 Assign labels, colors, patterns and angles by dimension
jc13_profile_labels <- c(
  JCQ_TC = "JCQ-9 TC",
  JCQ_CC = "JCQ-9 CC",
  JCQ_RC = "JCQ-9 RC",
  JCS_ISJR = "JCS-12 ISJR",
  JCS_DHJD = "JCS-12 DHJD",
  JCS_ISOJR = "JCS-12 ISOJR",
  JCS_ICJD = "JCS-12 ICJD"
)
jc13_profile_colors <- c(
  JCQ_TC = "#A6CEE3",
  JCQ_CC = "#6EAED6",
  JCQ_RC = "#347EB4",
  JCS_ISJR = "#FFE08A",
  JCS_DHJD = "#FFC04D",
  JCS_ISOJR = "#F49A35",
  JCS_ICJD = "#DE741F"
)
jc13_profile_patterns <- c(
  JCQ_TC = "stripe",
  JCQ_CC = "stripe",
  JCQ_RC = "stripe",
  JCS_ISJR = "stripe",
  JCS_DHJD = "crosshatch",
  JCS_ISOJR = "circle",
  JCS_ICJD = "wave"
)
jc13_profile_angles <- c(
  JCQ_TC = 45,
  JCQ_CC = 135,
  JCQ_RC = 90,
  JCS_ISJR = 0,
  JCS_DHJD = 45,
  JCS_ISOJR = 0,
  JCS_ICJD = 0
)

# 12.8.5 Build a grouped bar chart for a given profile count
jc13_profile_plot <- function(k) {
  ggplot2::ggplot(
    dplyr::filter(jc13_plot_means, Classes == k),
    ggplot2::aes(
      x = factor(Class, levels = seq_len(k)),
      y = Mean_z,
      fill = factor(Parameter, levels = jc13_vars),
      pattern = factor(Parameter, levels = jc13_vars),
      pattern_angle = factor(Parameter, levels = jc13_vars)
    )
  ) +
    ggplot2::geom_hline(yintercept = 0, colour = "grey45", linewidth = 0.45) +
    ggpattern::geom_col_pattern(
      position = ggplot2::position_dodge(width = 0.84),
      width = 0.78,
      colour = "grey30",
      linewidth = 0.2,
      pattern_fill = "grey20",
      pattern_colour = "grey20",
      pattern_alpha = 0.55,
      pattern_density = 0.18,
      pattern_spacing = 0.012,
      pattern_size = 0.12
    ) +
    ggplot2::scale_x_discrete(
      labels = if (k == 5L) {
        c(
          "1" = "Approach-oriented\ncrafters",
          "2" = "Low cognitive\ncrafters",
          "3" = "High all-round\ncrafters",
          "4" = "Low behavioral\ncrafters",
          "5" = "Minimal\ncrafters"
        )
      } else {
        paste("Profile", seq_len(k))
      },
      expand = ggplot2::expansion(add = 0.55)
    ) +
    ggplot2::scale_y_continuous(
      breaks = -2:2,
      labels = c("-2", "-1", "0", "+1", "+2"),
      expand = ggplot2::expansion(mult = 0)
    ) +
    ggplot2::scale_fill_manual(
      values = jc13_profile_colors,
      breaks = jc13_vars,
      labels = jc13_profile_labels,
      name = NULL,
      drop = FALSE
    ) +
    ggpattern::scale_pattern_manual(
      values = jc13_profile_patterns,
      breaks = jc13_vars,
      guide = "none"
    ) +
    ggpattern::scale_pattern_angle_manual(
      values = jc13_profile_angles,
      breaks = jc13_vars,
      guide = "none"
    ) +
    ggplot2::guides(
      fill = ggplot2::guide_legend(
        override.aes = list(
          pattern = unname(jc13_profile_patterns[jc13_vars]),
          pattern_angle = unname(jc13_profile_angles[jc13_vars])
        )
      )
    ) +
    ggplot2::coord_cartesian(ylim = jc13_z_limits) +
    ggplot2::labs(
      x = NULL,
      y = NULL,
      title = NULL,
      subtitle = NULL,
      caption = NULL
    ) +
    ggplot2::theme_minimal(base_size = 16, base_family = "sans") +
    ggplot2::theme(
      panel.grid.major.x = ggplot2::element_blank(),
      panel.grid.major.y = ggplot2::element_line(
        colour = "grey90",
        linewidth = 0.3
      ),
      panel.grid.minor = ggplot2::element_blank(),
      axis.line.y = ggplot2::element_line(colour = "grey45", linewidth = 0.3),
      axis.text.x = ggplot2::element_text(size = 16, colour = "grey20"),
      axis.text.y = ggplot2::element_text(size = 14, colour = "grey20"),
      legend.position = "right",
      legend.title = ggplot2::element_blank(),
      legend.text = ggplot2::element_text(size = 14),
      legend.key.size = grid::unit(5, "mm"),
      legend.box.spacing = grid::unit(6, "mm"),
      plot.margin = ggplot2::margin(6, 8, 6, 8, unit = "mm")
    )
}

# 12.8.6 Display and save the two- through seven-profile charts as PDFs
for (k in 2:7) {
  jc13_plot <- jc13_profile_plot(k)
  print(jc13_plot)
  ggplot2::ggsave(
    file.path(
      output_dir_12,
      paste0(k + 2, ".Step12_", k, "_Profiles_Bars.pdf")
    ),
    jc13_plot,
    width = 320,
    height = 180,
    units = "mm",
    device = grDevices::cairo_pdf,
    bg = "white"
  )
}

# 12.8.7 Display the BIC choice only if it has at least two profiles
if (jc13_best_k >= 2) {
  jc13_plot <- jc13_profile_plot(jc13_best_k)
  print(jc13_plot)
}

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 12.9 Describe outcomes by modal assignment to five profiles
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 12.9.1 Retrieve UWES-3 and WAMI totals in that order
jc13_outcome_names <- c("UWES3_total", "WAMI_total")
jc13_outcome_scores <- jc11_scores[jc13_outcome_names]
jc13_outcomes <- jc13_outcome_scores

# 12.9.2 Attach assignments from the five-profile model by position
# This assumes the fitted data retain the Step 10 row order.
jc13_outcomes$Class <- factor(jc13_model5_data$Class, levels = 1:5)

# 12.9.3 Count all assignments before checking outcome availability
jc13_outcome_sizes <- jc13_outcomes %>%
  dplyr::count(Class, name = "N_profile")

# 12.9.4 Standardize each outcome across participants
jc13_outcomes_long <- jc13_outcomes %>%
  tidyr::pivot_longer(
    cols = dplyr::all_of(jc13_outcome_names),
    names_to = "Outcome",
    values_to = "Score"
  ) %>%
  dplyr::group_by(Outcome) %>%
  dplyr::mutate(Score_z = as.numeric(scale(Score))) %>%
  dplyr::ungroup() %>%
  dplyr::mutate(Outcome = factor(Outcome, levels = jc13_outcome_names))

# 12.9.5 Record the available-case mean and SD for each outcome
jc13_outcome_reference <- jc13_outcomes_long %>%
  dplyr::group_by(Outcome) %>%
  dplyr::summarise(
    Reference_mean = mean(Score, na.rm = TRUE),
    Reference_sd = sd(Score, na.rm = TRUE),
    .groups = "drop"
  )

# 12.9.6 Summarize each outcome within each assigned profile
# N_profile counts assignments and N_valid counts available scores.
jc13_outcome_summary <- jc13_outcomes_long %>%
  dplyr::group_by(Class, Outcome) %>%
  dplyr::summarise(
    N_valid = psych::describe(Score, fast = TRUE)$n,
    Mean_raw = mean(Score, na.rm = TRUE),
    SD_raw = sd(Score, na.rm = TRUE),
    Mean_z = mean(Score_z, na.rm = TRUE),
    SD_z = sd(Score_z, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  dplyr::left_join(jc13_outcome_sizes, by = "Class") %>%
  dplyr::select(
    Class,
    Outcome,
    N_profile,
    N_valid,
    Mean_raw,
    SD_raw,
    Mean_z,
    SD_z
  )

# 12.9.7 Display and export the descriptive summaries
print(jc13_outcome_summary, n = Inf, width = Inf)
readr::write_csv(
  jc13_outcome_summary,
  file.path(output_dir_12, "10.Step12_5_Profiles_Outcome_Descriptives.csv"),
  na = "NA"
)

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 12.10 Plot outcome means by modal profile
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 12.10.1 Set outcome labels, colors and fill patterns
jc13_outcome_labels <- c(UWES3_total = "UWES-3", WAMI_total = "WAMI")
jc13_outcome_colors <- c(UWES3_total = "#A8D5BA", WAMI_total = "#E9A3A3")
jc13_outcome_patterns <- c(UWES3_total = "stripe", WAMI_total = "circle")
jc13_outcome_angles <- c(UWES3_total = 45, WAMI_total = 0)

# 12.10.2 Compare standardized means in the five assigned groups
# The bars show descriptive means before the BCH adjustment.
jc13_outcome_plot <- ggplot2::ggplot(
  jc13_outcome_summary,
  ggplot2::aes(
    x = Class,
    y = Mean_z,
    fill = Outcome,
    pattern = Outcome,
    pattern_angle = Outcome
  )
) +
  ggplot2::geom_hline(yintercept = 0, colour = "grey45", linewidth = 0.45) +
  ggpattern::geom_col_pattern(
    position = ggplot2::position_dodge(width = 0.84),
    width = 0.78,
    colour = "grey30",
    linewidth = 0.2,
    pattern_fill = "grey20",
    pattern_colour = "grey20",
    pattern_alpha = 0.55,
    pattern_density = 0.18,
    pattern_spacing = 0.012,
    pattern_size = 0.12
  ) +
  ggplot2::scale_x_discrete(
    labels = paste("Profile", 1:5),
    drop = FALSE,
    expand = ggplot2::expansion(add = 0.55)
  ) +
  ggplot2::scale_y_continuous(
    breaks = -2:2,
    labels = c("-2", "-1", "0", "+1", "+2"),
    expand = ggplot2::expansion(mult = 0)
  ) +
  ggplot2::scale_fill_manual(
    values = jc13_outcome_colors,
    breaks = jc13_outcome_names,
    labels = jc13_outcome_labels,
    name = NULL,
    drop = FALSE
  ) +
  ggpattern::scale_pattern_manual(
    values = jc13_outcome_patterns,
    breaks = jc13_outcome_names,
    guide = "none"
  ) +
  ggpattern::scale_pattern_angle_manual(
    values = jc13_outcome_angles,
    breaks = jc13_outcome_names,
    guide = "none"
  ) +
  ggplot2::guides(
    fill = ggplot2::guide_legend(
      override.aes = list(
        pattern = unname(jc13_outcome_patterns[jc13_outcome_names]),
        pattern_angle = unname(jc13_outcome_angles[jc13_outcome_names])
      )
    )
  ) +
  ggplot2::coord_cartesian(ylim = c(-2, 2)) +
  ggplot2::labs(
    x = NULL,
    y = NULL,
    title = NULL,
    subtitle = NULL,
    caption = NULL
  ) +
  ggplot2::theme_minimal(base_size = 16, base_family = "sans") +
  ggplot2::theme(
    panel.grid.major.x = ggplot2::element_blank(),
    panel.grid.major.y = ggplot2::element_line(
      colour = "grey90",
      linewidth = 0.3
    ),
    panel.grid.minor = ggplot2::element_blank(),
    axis.line.y = ggplot2::element_line(colour = "grey45", linewidth = 0.3),
    axis.text.x = ggplot2::element_text(size = 16, colour = "grey20"),
    axis.text.y = ggplot2::element_text(size = 14, colour = "grey20"),
    legend.position = "right",
    legend.title = ggplot2::element_blank(),
    legend.text = ggplot2::element_text(size = 14),
    legend.key.size = grid::unit(5, "mm"),
    legend.box.spacing = grid::unit(6, "mm"),
    plot.margin = ggplot2::margin(6, 8, 6, 8, unit = "mm")
  )

# 12.10.3 Display the grouped chart and save it as a PDF
print(jc13_outcome_plot)
ggplot2::ggsave(
  file.path(output_dir_12, "11.Step12_5_Profiles_Engagement_WAMI_Z.pdf"),
  jc13_outcome_plot,
  width = 320,
  height = 180,
  units = "mm",
  device = grDevices::cairo_pdf,
  bg = "white"
)

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 12.11 Attach profile assignments to the scored records
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 12.11.1 Check row counts and require a class for every model row
stopifnot(
  nrow(data_scored) == nrow(jc13_model5_data),
  !anyNA(jc13_model5_data$Class)
)

# 12.11.2 Append the five-profile assignments to a copy of the data
jc13_classified_data <- data_scored
jc13_classified_data$LPA_Profile_5 <- as.integer(jc13_model5_data$Class)

# 12.11.3 Export the scored records with their profile assignments
readr::write_csv(
  jc13_classified_data,
  file.path(output_dir_12, "12.Step12_Dataset_With_5_Profile_Assignments.csv"),
  na = "NA"
)

# 12.11.4 Split the classified records by modal profile
jc13_profile1_data <- jc13_classified_data %>%
  dplyr::filter(LPA_Profile_5 == 1L)
jc13_profile2_data <- jc13_classified_data %>%
  dplyr::filter(LPA_Profile_5 == 2L)
jc13_profile3_data <- jc13_classified_data %>%
  dplyr::filter(LPA_Profile_5 == 3L)
jc13_profile4_data <- jc13_classified_data %>%
  dplyr::filter(LPA_Profile_5 == 4L)
jc13_profile5_data <- jc13_classified_data %>%
  dplyr::filter(LPA_Profile_5 == 5L)

# 12.11.5 Collect the five subsets for the reporting archive
jc13_profile_datasets <- list(
  Profile_1 = jc13_profile1_data,
  Profile_2 = jc13_profile2_data,
  Profile_3 = jc13_profile3_data,
  Profile_4 = jc13_profile4_data,
  Profile_5 = jc13_profile5_data
)

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 12.12 Prepare the five-profile model for BCH comparisons
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 12.12.1 Retrieve the mclust model and its completed indicators
jc13_bch_mclust <- jc13_lpa[["model_1_class_5"]]$model
jc13_bch_indicators <- jc13_bch_mclust$data

# 12.12.2 Arrange the model parameters for LCPA
jc13_bch_parameters <- list(
  means = t(jc13_bch_mclust$parameters$mean),
  covs = jc13_bch_mclust$parameters$variance$sigma,
  P.Z = jc13_bch_mclust$parameters$pro
)

# 12.12.3 Recompute posterior class probabilities in LCPA
jc13_bch_posterior <- LCPA::get.P.Z.Xn.LPA(
  response = jc13_bch_indicators,
  means = jc13_bch_parameters$means,
  covs = jc13_bch_parameters$covs,
  P.Z = jc13_bch_parameters$P.Z
)

# 12.12.4 Cross-tabulate the two sets of modal assignments
# The first maximum breaks ties in the LCPA probabilities.
# The table reports agreement without enforcing a match.
jc13_bch_assignments <- table(
  mclust = jc13_bch_mclust$classification,
  LCPA = max.col(jc13_bch_posterior, ties.method = "first")
)
print(jc13_bch_assignments)

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 12.13 Estimate BCH comparisons for the two distal outcomes
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 12.13.1 Check that outcome and indicator row counts agree
jc13_bch_outcomes <- jc13_outcome_scores[jc13_outcome_names]
stopifnot(nrow(jc13_bch_indicators) == nrow(jc13_bch_outcomes))

# 12.13.2 Standardize UWES-3 and WAMI totals separately
jc13_bch_outcomes_z <- as.data.frame(scale(jc13_bch_outcomes))

# 12.13.3 Fit the Gaussian BCH model with analytic standard errors
# Keep the supplied profile order for subsequent contrasts.
jc13_bch_fit <- LCPA::LCPA(
  response = jc13_bch_indicators,
  L = 5,
  type.analysis = "ZY",
  type.model = "LPA",
  dependent.variables = jc13_bch_outcomes_z,
  family = "gaussian",
  control.model = list(
    params = jc13_bch_parameters,
    constraint = "E0",
    is.sort = FALSE
  ),
  method.3step = "BCH",
  CEP.error = TRUE,
  method.regression = "Analytic",
  method.SE = "Analytic",
  vis = TRUE
)

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 12.14 Review BCH estimates and adjust the omnibus tests
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 12.14.1 Inspect the model summary and both outcome tests
print(summary(jc13_bch_fit))
jc13_bch_uwes <- jc13_bch_fit$dependent.variables$t1$UWES3_total
jc13_bch_wami <- jc13_bch_fit$dependent.variables$t1$WAMI_total
print(jc13_bch_uwes$omnibus)
print(jc13_bch_wami$omnibus)

# 12.14.2 Tabulate standardized means and standard errors by profile
jc13_bch_means <- data.frame(
  Profile = 1:5,
  UWES3_mean_z = as.numeric(jc13_bch_uwes$estimate),
  UWES3_SE_z = as.numeric(jc13_bch_uwes$se),
  WAMI_mean_z = as.numeric(jc13_bch_wami$estimate),
  WAMI_SE_z = as.numeric(jc13_bch_wami$se)
)
print(jc13_bch_means)

# 12.14.3 Collect sample counts and omnibus Wald tests
jc13_bch_omnibus <- data.frame(
  Outcome = jc13_outcome_names,
  N_valid = c(jc13_bch_uwes$observations, jc13_bch_wami$observations),
  N_missing = c(jc13_bch_uwes$omitted, jc13_bch_wami$omitted),
  Wald = c(
    unname(jc13_bch_uwes$omnibus$statistic),
    unname(jc13_bch_wami$omnibus$statistic)
  ),
  df = c(
    unname(jc13_bch_uwes$omnibus$parameter),
    unname(jc13_bch_wami$omnibus$parameter)
  ),
  p_value = c(
    unname(jc13_bch_uwes$omnibus$p.value),
    unname(jc13_bch_wami$omnibus$p.value)
  )
)

# 12.14.4 Apply Holm's correction across the two outcome tests
jc13_bch_omnibus$p_Holm <- stats::p.adjust(
  jc13_bch_omnibus$p_value,
  method = "holm"
)
print(jc13_bch_omnibus)

# 12.14.5 Archive the fit, reference values, checks and estimates
saveRDS(
  list(
    model = jc13_bch_fit,
    outcome_reference = jc13_outcome_reference,
    assignment_check = jc13_bch_assignments,
    means_z = jc13_bch_means,
    omnibus = jc13_bch_omnibus
  ),
  file.path(output_dir_12, "13.Step12_LCPA_BCH_Analysis.rds")
)

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 12.15 Prepare pairwise comparisons of BCH means
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 12.15.1 Restore the archive if any required object is absent
if (
  !exists("jc13_bch_fit") ||
    !exists("jc13_outcome_reference") ||
    !exists("jc13_bch_omnibus")
) {
  jc13_bch_archive <- readRDS(file.path(
    output_dir_12,
    "13.Step12_LCPA_BCH_Analysis.rds"
  ))
  jc13_bch_fit <- jc13_bch_archive$model
  jc13_outcome_reference <- jc13_bch_archive$outcome_reference
  jc13_bch_omnibus <- jc13_bch_archive$omnibus
}

# 12.15.2 Check the outcome names and extract results in report order
jc13_outcome_names <- c("UWES3_total", "WAMI_total")
stopifnot(setequal(
  names(jc13_bch_fit$dependent.variables$t1),
  jc13_outcome_names
))
jc13_bch_uwes <- jc13_bch_fit$dependent.variables$t1$UWES3_total
jc13_bch_wami <- jc13_bch_fit$dependent.variables$t1$WAMI_total

# 12.15.3 Import each set of means with its full covariance matrix
# Labels A–E follow the fitted order. The tests use infinite df.
jc13_bch_uwes_emm <- emmeans::emmobj(
  bhat = jc13_bch_uwes$estimate,
  V = jc13_bch_uwes$vcov,
  levels = list(Profile = LETTERS[1:5]),
  df = Inf,
  estName = "mean_z"
)
jc13_bch_wami_emm <- emmeans::emmobj(
  bhat = jc13_bch_wami$estimate,
  V = jc13_bch_wami$vcov,
  levels = list(Profile = LETTERS[1:5]),
  df = Inf,
  estName = "mean_z"
)

# 12.15.4 Form all ten pairwise contrasts for each outcome
jc13_bch_uwes_pairs <- emmeans::contrast(jc13_bch_uwes_emm, method = "pairwise")
jc13_bch_wami_pairs <- emmeans::contrast(jc13_bch_wami_emm, method = "pairwise")

# 12.15.5 Report pointwise 95% intervals and unadjusted p-values
jc13_bch_pairwise <- dplyr::bind_rows(
  UWES3_total = as.data.frame(summary(
    jc13_bch_uwes_pairs,
    infer = c(TRUE, TRUE),
    level = 0.95,
    adjust = "none"
  )),
  WAMI_total = as.data.frame(summary(
    jc13_bch_wami_pairs,
    infer = c(TRUE, TRUE),
    level = 0.95,
    adjust = "none"
  )),
  .id = "Outcome"
) %>%
  tidyr::separate(
    contrast,
    into = c("Profile_1", "Profile_2"),
    sep = " - ",
    remove = FALSE
  ) %>%
  dplyr::group_by(Outcome) %>%
  # 12.15.6 Adjust p-values by Holm's method within each outcome
  dplyr::mutate(p_Holm = stats::p.adjust(p.value, method = "holm")) %>%
  # 12.15.7 Relabel contrasts and flag adjusted p-values below 0.05
  dplyr::ungroup() %>%
  dplyr::rename(
    difference_z = estimate,
    SE_difference_z = SE,
    CI95_lower_z_pointwise = asymp.LCL,
    CI95_upper_z_pointwise = asymp.UCL,
    Wald_z = z.ratio,
    p_value = p.value
  ) %>%
  dplyr::mutate(significant_Holm = p_Holm < 0.05)
print(jc13_bch_pairwise, n = 20, width = Inf)

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 12.16 Report BCH means in the original score units
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 12.16.1 Keep pairs that differ after Holm adjustment
jc13_bch_significant_pairs <- jc13_bch_pairwise %>%
  dplyr::filter(significant_Holm) %>%
  dplyr::select(Outcome, Profile_1, Profile_2)

# 12.16.2 List each significant comparison in both directions
# The letters identify profiles with significantly different means.
jc13_bch_table_letters <- dplyr::bind_rows(
  jc13_bch_significant_pairs %>%
    dplyr::rename(Profile = Profile_1, Other = Profile_2),
  jc13_bch_significant_pairs %>%
    dplyr::rename(Profile = Profile_2, Other = Profile_1)
) %>%
  dplyr::arrange(Outcome, Profile, Other) %>%
  dplyr::group_by(Outcome, Profile) %>%
  dplyr::summarise(
    differs_from = paste(Other, collapse = ","),
    .groups = "drop"
  )

# 12.16.3 Combine standardized means and pointwise 95% intervals
jc13_bch_table_means <- dplyr::bind_rows(
  UWES3_total = as.data.frame(summary(
    jc13_bch_uwes_emm,
    infer = c(TRUE, FALSE),
    level = 0.95,
    adjust = "none"
  )),
  WAMI_total = as.data.frame(summary(
    jc13_bch_wami_emm,
    infer = c(TRUE, FALSE),
    level = 0.95,
    adjust = "none"
  )),
  .id = "Outcome"
) %>%
  # 12.16.4 Attach comparison letters and map profiles A–E to 1–5
  dplyr::left_join(jc13_bch_table_letters, by = c("Outcome", "Profile")) %>%
  dplyr::mutate(
    Profile_number = match(Profile, LETTERS[1:5]),
    differs_from = tidyr::replace_na(differs_from, "")
  ) %>%
  dplyr::rename(
    SE_mean_z = SE,
    CI95_lower_z_pointwise = asymp.LCL,
    CI95_upper_z_pointwise = asymp.UCL
  ) %>%
  # 12.16.5 Restore the original scales for means, SEs and intervals
  dplyr::left_join(jc13_outcome_reference, by = "Outcome") %>%
  dplyr::mutate(
    Mean_raw = Reference_mean + Reference_sd * mean_z,
    SE_mean_raw = Reference_sd * SE_mean_z,
    CI95_lower_raw_pointwise = Reference_mean +
      Reference_sd * CI95_lower_z_pointwise,
    CI95_upper_raw_pointwise = Reference_mean +
      Reference_sd * CI95_upper_z_pointwise
  )

# 12.16.6 Mark omnibus Wald statistics by Holm-adjusted significance
jc13_bch_table_overall <- jc13_bch_omnibus %>%
  dplyr::rename(omnibus_p_value = p_value, omnibus_p_Holm = p_Holm) %>%
  dplyr::mutate(
    Stars = dplyr::case_when(
      omnibus_p_Holm < 0.001 ~ "***",
      omnibus_p_Holm < 0.01 ~ "**",
      omnibus_p_Holm < 0.05 ~ "*",
      TRUE ~ ""
    ),
    Overall_test = paste0(sprintf("%.2f", Wald), Stars)
  ) %>%
  dplyr::select(-Stars)

# 12.16.7 Format raw means with letters and append the omnibus tests
jc13_bch_final_table <- jc13_bch_table_means %>%
  dplyr::mutate(
    Profile_column = paste0("Profile_", Profile_number, "_", Profile),
    Cell = dplyr::if_else(
      differs_from == "",
      sprintf("%.2f", Mean_raw),
      sprintf("%.2f [%s]", Mean_raw, differs_from)
    )
  ) %>%
  dplyr::select(Outcome, Profile_column, Cell) %>%
  tidyr::pivot_wider(names_from = Profile_column, values_from = Cell) %>%
  dplyr::left_join(jc13_bch_table_overall, by = "Outcome") %>%
  dplyr::select(
    Outcome,
    N_valid,
    N_missing,
    Profile_1_A,
    Profile_2_B,
    Profile_3_C,
    Profile_4_D,
    Profile_5_E,
    Overall_test,
    Wald,
    df,
    omnibus_p_value,
    omnibus_p_Holm
  )

# 12.16.8 Display and export the five-profile comparison table
print(jc13_bch_final_table, width = Inf)
readr::write_csv(
  jc13_bch_final_table,
  file.path(output_dir_12, "14.Step12_LCPA_BCH_Final_Table.csv"),
  na = "NA"
)

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 12.17 Describe demographics by modal profile
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 12.17.1 Select age, gender and education and check the row count
jc13_demo_data <- jc13_classified_data %>%
  dplyr::select(LPA_Profile_5, Age, Gender, Educational_level)
stopifnot(nrow(jc13_demo_data) == nrow(jc13_bch_fit$arguments$response))

# 12.17.2 Summarize available ages in years within each profile
jc13_demo_age_descriptives <- jc13_demo_data %>%
  dplyr::group_by(LPA_Profile_5) %>%
  dplyr::summarise(
    N_profile = dplyr::n(),
    N_valid = psych::describe(Age, fast = TRUE)$n,
    Mean_years = mean(Age, na.rm = TRUE),
    SD_years = sd(Age, na.rm = TRUE),
    .groups = "drop"
  )

# 12.17.3 Label the original gender and education codes
jc13_demo_original_labels <- data.frame(
  Variable = c(rep("Gender", 3), rep("Educational_level", 6)),
  Original_code = c(0:2, 0:5),
  Category_label = c(
    "Male",
    "Female",
    "Does not identify with the available options",
    "Incomplete primary",
    "Primary",
    "Lower secondary",
    "Upper secondary or advanced vocational",
    "University degree",
    "Postgraduate"
  )
)

# 12.17.4 Compute within-profile proportions for each variable
# Missing responses count toward the denominator.
jc13_demo_frequencies <- jc13_demo_data %>%
  tidyr::pivot_longer(
    cols = c(Gender, Educational_level),
    names_to = "Variable",
    values_to = "Original_code"
  ) %>%
  dplyr::count(LPA_Profile_5, Variable, Original_code, name = "N") %>%
  dplyr::group_by(LPA_Profile_5, Variable) %>%
  dplyr::mutate(Proportion = as.numeric(proportions(N))) %>%
  dplyr::ungroup() %>%
  dplyr::left_join(
    jc13_demo_original_labels,
    by = c("Variable", "Original_code")
  )

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 12.18 Prepare demographic variables for adjusted comparisons
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 12.18.1 Standardize age and recode the two categorical variables
# Gender code 2 becomes missing in the inferential analysis.
# Education codes 0–3 form one group. Codes 4 and 5 remain distinct.
jc13_demo_analysis <- jc13_demo_data %>%
  dplyr::transmute(
    Age = as.numeric(scale(Age)),
    Gender = dplyr::if_else(Gender %in% c(0, 1), Gender, NA_real_),
    Education = dplyr::case_when(
      Educational_level %in% 0:3 ~ 0,
      Educational_level == 4 ~ 1,
      Educational_level == 5 ~ 2,
      TRUE ~ NA_real_
    )
  )

# 12.18.2 Label the categories used in the fitted models
jc13_demo_labels <- data.frame(
  Variable = c("Gender", "Gender", rep("Education", 3)),
  Category = c("0", "1", "0", "1", "2"),
  Category_label = c(
    "Male",
    "Female",
    "Non-university education",
    "University degree",
    "Postgraduate"
  )
)

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 12.19 Compare demographics with classification error correction
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 12.19.1 Estimate standardized mean age with Gaussian BCH
jc13_demo_age_fit <- LCPA::LCPA(
  response = jc13_bch_fit$arguments$response,
  L = 5,
  type.analysis = "ZY",
  type.model = "LPA",
  dependent.variables = jc13_demo_analysis["Age"],
  family = "gaussian",
  control.model = list(
    params = jc13_bch_fit$params,
    constraint = "E0",
    is.sort = FALSE
  ),
  method.3step = "BCH",
  CEP.error = TRUE,
  method.regression = "Analytic",
  method.SE = "Analytic",
  vis = TRUE
)

# 12.19.2 Use corrected three-step ML for gender and education
jc13_demo_categorical_fit <- LCPA::LCPA(
  response = jc13_bch_fit$arguments$response,
  L = 5,
  type.analysis = "ZY",
  type.model = "LPA",
  dependent.variables = jc13_demo_analysis[c("Gender", "Education")],
  family = "categorical",
  control.model = list(
    params = jc13_bch_fit$params,
    constraint = "E0",
    is.sort = FALSE
  ),
  method.3step = "ML",
  CEP.error = TRUE,
  method.regression = "Analytic",
  method.SE = "Analytic",
  vis = TRUE
)

# 12.19.3 Inspect both models and extract results by variable
print(summary(jc13_demo_age_fit))
print(summary(jc13_demo_categorical_fit))
jc13_demo_age <- jc13_demo_age_fit$dependent.variables$t1$Age
jc13_demo_gender <- jc13_demo_categorical_fit$dependent.variables$t1$Gender
jc13_demo_education <-
  jc13_demo_categorical_fit$dependent.variables$t1$Education

# 12.19.4 Archive the fitted demographic models together
saveRDS(
  list(Age_BCH = jc13_demo_age_fit, Categorical_ML = jc13_demo_categorical_fit),
  file.path(output_dir_12, "15.Step12_Demographics_Models.rds")
)

# 12.19.5 Collect Wald tests, sample sizes and model diagnostics
jc13_demo_omnibus <- data.frame(
  Variable = c("Age", "Gender", "Education"),
  Method = c("BCH", "Corrected ML three-step", "Corrected ML three-step"),
  N_valid = c(
    jc13_demo_age$observations,
    jc13_demo_gender$observations,
    jc13_demo_education$observations
  ),
  N_omitted = c(
    jc13_demo_age$omitted,
    jc13_demo_gender$omitted,
    jc13_demo_education$omitted
  ),
  Wald = c(
    unname(jc13_demo_age$omnibus$statistic),
    unname(jc13_demo_gender$omnibus$statistic),
    unname(jc13_demo_education$omnibus$statistic)
  ),
  df = c(
    unname(jc13_demo_age$omnibus$parameter),
    unname(jc13_demo_gender$omnibus$parameter),
    unname(jc13_demo_education$omnibus$parameter)
  ),
  p_value = c(
    jc13_demo_age$omnibus$p.value,
    jc13_demo_gender$omnibus$p.value,
    jc13_demo_education$omnibus$p.value
  ),
  Converged = c(
    jc13_demo_age$converged,
    jc13_demo_gender$converged,
    jc13_demo_education$converged
  ),
  Admissible = c(
    jc13_demo_age$admissible,
    jc13_demo_gender$admissible,
    jc13_demo_education$admissible
  ),
  Class_shift = c(
    jc13_demo_age$class.shift,
    jc13_demo_gender$class.shift,
    jc13_demo_education$class.shift
  )
) %>%
  # 12.19.6 Apply Holm's correction across three demographic tests
  dplyr::mutate(p_Holm = stats::p.adjust(p_value, method = "holm"))
print(jc13_demo_omnibus)

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 12.20 Express BCH age estimates and differences in years
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 12.20.1 Recover the age reference and import the BCH covariance
jc13_demo_age_reference <- psych::describe(jc13_demo_data$Age, fast = TRUE)
jc13_demo_age_emm_z <- emmeans::emmobj(
  bhat = jc13_demo_age$estimate,
  V = jc13_demo_age$vcov,
  levels = list(Profile = LETTERS[1:5]),
  df = Inf
)

# 12.20.2 Rescale the fitted age means to years
jc13_demo_age_emm <- emmeans::contrast(
  jc13_demo_age_emm_z,
  method = "identity",
  scale = jc13_demo_age_reference$sd,
  offset = jc13_demo_age_reference$mean,
  name = "Profile"
)

# 12.20.3 Report means with pointwise 95% intervals
jc13_demo_age_means <- as.data.frame(summary(
  jc13_demo_age_emm,
  infer = c(TRUE, FALSE),
  level = 0.95,
  adjust = "none"
)) %>%
  dplyr::rename(
    Mean_years = estimate,
    SE_years = SE,
    CI95_lower_years_pointwise = asymp.LCL,
    CI95_upper_years_pointwise = asymp.UCL
  )

# 12.20.4 Compare age across profile pairs with Holm-adjusted tests
# The 95% intervals remain pointwise.
jc13_demo_age_pairs <- as.data.frame(summary(
  emmeans::contrast(jc13_demo_age_emm, method = "pairwise"),
  infer = c(TRUE, TRUE),
  level = 0.95,
  adjust = "none"
)) %>%
  dplyr::rename(
    Difference_years = estimate,
    SE_difference_years = SE,
    CI95_lower_years_pointwise = asymp.LCL,
    CI95_upper_years_pointwise = asymp.UCL,
    Wald_z = z.ratio,
    p_value = p.value
  ) %>%
  dplyr::mutate(p_Holm = stats::p.adjust(p_value, method = "holm"))

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 12.21 Compare categorical distributions across profiles
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 12.21.1 Organize results for gender and education
jc13_demo_categorical <- list(
  Gender = jc13_demo_gender,
  Education = jc13_demo_education
)
jc13_demo_probability_list <- list()
jc13_demo_pairwise_list <- list()

# 12.21.2 Test profile differences separately for each variable
for (variable in c("Gender", "Education")) {
  jc13_demo_result <- jc13_demo_categorical[[variable]]
  jc13_demo_ncat <- ncol(jc13_demo_result$estimate)
  # 12.21.2.1 Retain all category probabilities and standard errors
  jc13_demo_probability_list[[variable]] <- data.frame(
    Profile = rep(LETTERS[1:5], each = jc13_demo_ncat),
    Category = rep(
      colnames(
        jc13_demo_result$estimate
      ),
      times = 5
    ),
    Probability = as.vector(t(
      jc13_demo_result$estimate
    )),
    SE_probability = as.vector(t(
      jc13_demo_result$se
    ))
  )
  # 12.21.2.2 Drop the last category per profile before testing contrasts
  # The remaining probabilities determine the omitted one.
  jc13_demo_keep <- rep(seq_len(jc13_demo_ncat) < jc13_demo_ncat, times = 5)
  jc13_demo_probability_emm <- emmeans::emmobj(
    bhat = as.vector(t(jc13_demo_result$estimate))[jc13_demo_keep],
    V = jc13_demo_result$vcov[jc13_demo_keep, jc13_demo_keep],
    levels = list(
      Category = colnames(jc13_demo_result$estimate)[-jc13_demo_ncat],
      Profile = LETTERS[1:5]
    ),
    df = Inf
  )
  # 12.21.2.3 Contrast profiles within each retained category
  jc13_demo_distribution_contrasts <- emmeans::contrast(
    jc13_demo_probability_emm,
    method = "pairwise",
    by = "Category"
  )
  # 12.21.2.4 Test the category contrasts jointly for each profile pair
  jc13_demo_pairwise_list[[variable]] <- as.data.frame(emmeans::test(
    jc13_demo_distribution_contrasts,
    joint = TRUE,
    by = "contrast"
  ))
}

# 12.21.3 Attach category labels to the fitted probabilities
jc13_demo_probabilities <- dplyr::bind_rows(
  jc13_demo_probability_list,
  .id = "Variable"
) %>%
  dplyr::left_join(jc13_demo_labels, by = c("Variable", "Category"))

# 12.21.4 Adjust pairwise tests by Holm's method within each variable
jc13_demo_categorical_pairs <- dplyr::bind_rows(
  jc13_demo_pairwise_list,
  .id = "Variable"
) %>%
  dplyr::group_by(Variable) %>%
  dplyr::mutate(p_Holm = stats::p.adjust(p.value, method = "holm")) %>%
  dplyr::ungroup() %>%
  dplyr::select(
    Variable,
    contrast,
    df = df1,
    Wald_chisq = Chisq,
    p_value = p.value,
    p_Holm
  )

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 12.22 Report demographic results for the five profiles
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 12.22.1 Format fitted probabilities to the nearest 0.1%
jc13_demo_percent <- scales::label_percent(accuracy = 0.1)

# 12.22.2 Combine mean ages in years with category percentages
jc13_demo_final_table <- dplyr::bind_rows(
  jc13_demo_age_means %>%
    dplyr::transmute(
      Variable = "Age",
      Category_label = "Mean age (years)",
      Profile,
      Cell = sprintf("%.2f", Mean_years)
    ),
  jc13_demo_probabilities %>%
    dplyr::transmute(
      Variable,
      Category_label,
      Profile,
      Cell = jc13_demo_percent(Probability)
    )
) %>%
  # 12.22.3 Place profiles in columns and append omnibus results
  tidyr::pivot_wider(names_from = Profile, values_from = Cell) %>%
  dplyr::left_join(jc13_demo_omnibus, by = "Variable")

# 12.22.4 Display and export the demographic table
print(jc13_demo_final_table)
readr::write_csv(
  jc13_demo_final_table,
  file.path(output_dir_12, "16.Step12_Demographics_Final_Table.csv"),
  na = "NA"
)

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 12.23 Archive the numerical results and participant subsets
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 12.23.1 Collect outcome and demographic estimates with diagnostics
jc13_reporting <- list(
  Outcomes = list(
    reference = jc13_outcome_reference,
    descriptives = jc13_outcome_summary,
    pairwise = jc13_bch_pairwise,
    means_and_letters = jc13_bch_table_means,
    final_table = jc13_bch_final_table,
    note = NULL
  ),
  Demographics = list(
    age_descriptives = jc13_demo_age_descriptives,
    original_frequencies = jc13_demo_frequencies,
    original_labels = jc13_demo_original_labels,
    analysis_labels = jc13_demo_labels,
    omnibus = jc13_demo_omnibus,
    age_reference = jc13_demo_age_reference,
    age_means = jc13_demo_age_means,
    age_pairwise = jc13_demo_age_pairs,
    probabilities = jc13_demo_probabilities,
    categorical_pairwise = jc13_demo_categorical_pairs,
    final_table = jc13_demo_final_table,
    note = NULL
  ),
  Profile_datasets = jc13_profile_datasets
)

# 12.23.2 Save the reporting objects and five sets of scored records
saveRDS(
  jc13_reporting,
  file.path(output_dir_12, "17.Step12_Reporting_Objects.rds")
)
