#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                                ┏┓┏┳┓┏┓┏┓  ┓┏┓                                #
#                                ┗┓ ┃ ┣ ┃┃  ┃┃┃                                #
#                                ┗┛ ┻ ┗┛┣┛  ┻┗╋                                #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#           Bootstrap accuracy and stability of the observed network           #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 14.1 Configure resampling for the Step 13 network
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 14.1.1 Set the base seed and default to 2,000 replicates
ggm_seed <- 20261025L
ggm_boots <- getOption("jobcrafting.ggm.nBoots", 2000L)

# 14.1.2 Set the default worker count from available physical cores
# The default uses one to seven workers. Both counts accept overrides.
ggm_available_cores <- parallel::detectCores(logical = FALSE)
if (is.na(ggm_available_cores)) ggm_available_cores <- 1L
ggm_cores <- getOption(
  "jobcrafting.ggm.nCores",
  max(1L, min(7L, ggm_available_cores - 1L))
)

# 14.1.3 Reject invalid resampling counts before integer conversion
local({
  validate_count <- function(value, option) {
    number <- if (
      length(value) == 1L &&
        !is.object(value) &&
        is.null(dim(value)) &&
        typeof(value) %in% c("integer", "double", "character")
    ) {
      suppressWarnings(as.numeric(value))
    } else {
      NA_real_
    }
    if (
      !is.finite(number) ||
        number < 1 ||
        number > .Machine$integer.max ||
        number != trunc(number)
    ) {
      stop(option, " must be a positive whole number in R's integer range.")
    }
  }
  validate_count(ggm_boots, "jobcrafting.ggm.nBoots")
  validate_count(ggm_cores, "jobcrafting.ggm.nCores")
})
ggm_boots <- as.integer(ggm_boots)
ggm_cores <- as.integer(ggm_cores)

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 14.2 Assess case-dropping stability of expected influence (EI)
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 14.2.1 Initialize the undefined result for negligible EI variation
ggm_boot_case <- NULL
ggm_cs <- data.frame(
  statistic = "expectedInfluence",
  correlation = 0.7,
  probability = 0.95,
  CS = NA_real_,
  status = "Undefined: constant sample EI"
)

# 14.2.2 Resample only if the EI standard deviation exceeds tolerance
if (stats::sd(EI$ExpectedInfluence) > sqrt(.Machine$double.eps)) {
  set.seed(ggm_seed + 231L)
  # 14.2.2.1 Reuse the network fitted to raw scores with NPN processing
  # The case-dropping grid follows the bootnet defaults.
  ggm_boot_case <- bootnet::bootnet(
    network1,
    nCores = ggm_cores,
    nBoots = ggm_boots,
    type = "case",
    statistics = "expectedInfluence"
  )
  saveRDS(
    ggm_boot_case,
    file.path(output_dir_14, "1.Step14_Bootstrap_Case_EI.rds")
  )
  # 14.2.2.2 Estimate correlation stability at a threshold of 0.7
  ggm_cs_value <- bootnet::corStability(
    ggm_boot_case,
    cor = 0.7,
    statistics = "expectedInfluence"
  )
  ggm_cs$CS <- unname(ggm_cs_value["expectedInfluence"])
  ggm_cs$status <- "Estimated on the configured case-dropping grid"
  # 14.2.2.3 Export the case-dropping summary and stability plot
  ggm_case_summary <- as.data.frame(summary(
    ggm_boot_case,
    statistics = "expectedInfluence"
  ))
  readr::write_csv(
    ggm_case_summary,
    file.path(output_dir_14, "2.Step14_Case_EI_Stability_Summary.csv"),
    na = "NA"
  )
  ggm_case_plot <- plot(
    ggm_boot_case,
    statistics = "expectedInfluence",
    panels = FALSE
  )
  ggplot2::ggsave(
    file.path(output_dir_14, "3.Step14_Case_EI_Stability.pdf"),
    plot = ggm_case_plot,
    width = 9,
    height = 6,
    units = "in",
    device = grDevices::pdf,
    useDingbats = FALSE,
    bg = "white"
  )
  ggplot2::ggsave(
    file.path(output_dir_14, "4.Step14_Case_EI_Stability.png"),
    plot = ggm_case_plot,
    width = 9,
    height = 6,
    units = "in",
    dpi = 300,
    bg = "white"
  )
} else {
  warning("EI is constant: case-dropping correlation stability is undefined.")
}

# 14.2.3 Write the stability coefficient and its status
readr::write_csv(
  ggm_cs,
  file.path(output_dir_14, "5.Step14_EI_Correlation_Stability.csv"),
  na = "NA"
)

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 14.3 Bootstrap edges and EI together
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 14.3.1 Share nonparametric replicates across both statistics
set.seed(ggm_seed + 232L)
ggm_boot_nonparam <- bootnet::bootnet(
  network1,
  nCores = ggm_cores,
  nBoots = ggm_boots,
  type = "nonparametric",
  statistics = c("edge", "expectedInfluence")
)
saveRDS(
  ggm_boot_nonparam,
  file.path(output_dir_14, "6.Step14_Bootstrap_Nonparametric.rds")
)

# 14.3.2 Export the bootstrap summary and original sample statistics
ggm_boot_summary <- as.data.frame(summary(
  ggm_boot_nonparam,
  statistics = c("edge", "expectedInfluence")
))
readr::write_csv(
  ggm_boot_summary,
  file.path(output_dir_14, "7.Step14_Nonparametric_Summary.csv"),
  na = "NA"
)
readr::write_csv(
  as.data.frame(ggm_boot_nonparam$sampleTable),
  file.path(output_dir_14, "8.Step14_Bootstrap_Sample_Statistics.csv"),
  na = "NA"
)

# 14.3.3 Count distinct replicate names and nonfinite values
ggm_boot_diagnostics <- do.call(
  rbind,
  lapply(
    list(Case_EI = ggm_boot_case, Nonparametric = ggm_boot_nonparam),
    function(object) {
      # 14.3.3.1 Report zero draws when the case bootstrap was skipped
      if (is.null(object)) {
        return(data.frame(
          type = "case",
          requested = ggm_boots,
          completed = 0L,
          nonfinite_values = NA_integer_,
          status = "Skipped: constant sample EI"
        ))
      }
      data.frame(
        type = object$type,
        requested = ggm_boots,
        completed = length(unique(object$bootTable$name)),
        nonfinite_values = sum(!is.finite(object$bootTable$value)),
        status = "Completed; inspect any native bootstrap warnings"
      )
    }
  )
)
rownames(ggm_boot_diagnostics) <- NULL
readr::write_csv(
  ggm_boot_diagnostics,
  file.path(output_dir_14, "9.Step14_Bootstrap_Diagnostics.csv"),
  na = "NA"
)

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 14.4 Define pairwise bootstrap comparisons and their display
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 14.4.1 Compare pairs of estimates at pointwise alpha 0.05
# The exploratory tests use no adjustment for multiple comparisons.
ggm_difference_tests <- function(object, measure, ids) {
  # 14.4.1.1 Preserve the export schema when no pair is available
  empty <- data.frame(
    id1 = character(),
    id2 = character(),
    measure = character(),
    lower = numeric(),
    upper = numeric(),
    significant = logical(),
    sample_difference_y_minus_x = numeric()
  )
  if (length(ids) < 2L) return(empty)
  # 14.4.1.2 Compare each statistic with every subsequent statistic
  rows <- lapply(seq_len(length(ids) - 1L), function(index) {
    bootnet::differenceTest(
      object,
      x = ids[index],
      y = ids[(index + 1L):length(ids)],
      measure = measure,
      alpha = 0.05,
      verbose = FALSE
    )
  })
  results <- do.call(rbind, rows)
  # 14.4.1.3 Subtract the first sample estimate from the second
  original <- object$sampleTable[object$sampleTable$type == measure, ]
  values <- stats::setNames(original$value, original$id)
  results$sample_difference_y_minus_x <-
    unname(values[results$id2] - values[results$id1])
  rownames(results) <- NULL
  results
}

# 14.4.2 Build a symmetric plot from the exported test decisions
ggm_difference_plot <- function(
  tests,
  sample,
  show_values = FALSE,
  diagonal_colors = NULL
) {
  # 14.4.2.1 Order both axes by the original sample estimates
  sample <- sample[order(sample$value), c("id", "value")]
  ids <- as.character(sample$id)
  cells <- rbind(
    data.frame(
      id1 = tests$id1,
      id2 = tests$id2,
      significant = tests$significant
    ),
    data.frame(
      id1 = tests$id2,
      id2 = tests$id1,
      significant = tests$significant
    ),
    data.frame(id1 = ids, id2 = ids, significant = NA)
  )
  cells$status <- ifelse(
    cells$id1 == cells$id2,
    "Diagonal",
    ifelse(cells$significant, "Different", "Not different")
  )
  cells$id1 <- factor(cells$id1, levels = ids)
  cells$id2 <- factor(cells$id2, levels = ids)
  fill_values <- c(
    "Diagonal" = "white",
    "Different" = "black",
    "Not different" = "grey80"
  )
  # 14.4.2.2 Optionally color diagonal tiles by edge
  if (!is.null(diagonal_colors)) {
    diagonal_cells <- cells$id1 == cells$id2
    cells$status[diagonal_cells] <-
      as.character(cells$id1[diagonal_cells])
    fill_values <- c(fill_values, diagonal_colors[ids])
  }
  figure <- ggplot2::ggplot(
    cells,
    ggplot2::aes(x = id1, y = id2, fill = status)
  ) +
    ggplot2::geom_tile(color = "white", linewidth = 0.2) +
    ggplot2::scale_fill_manual(values = fill_values, guide = "none") +
    ggplot2::coord_fixed() +
    ggplot2::labs(x = NULL, y = NULL) +
    ggplot2::theme_minimal(base_size = 10) +
    ggplot2::theme(
      panel.grid = ggplot2::element_blank(),
      axis.text.x = ggplot2::element_text(angle = 90, hjust = 1, vjust = 0.5)
    )
  # 14.4.2.3 Optionally display sample estimates on the diagonal
  if (show_values) {
    diagonal <- data.frame(
      id1 = factor(ids, levels = ids),
      id2 = factor(ids, levels = ids),
      value = formatC(sample$value, digits = 2, format = "f")
    )
    figure <- figure +
      ggplot2::geom_text(
        data = diagonal,
        ggplot2::aes(x = id1, y = id2, label = value),
        inherit.aes = FALSE,
        size = 3
      )
  }
  figure
}

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 14.5 Compare expected influence across nodes
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 14.5.1 Compare all EI pairs using shared nonparametric replicates
ggm_ei_ids <- as.character(ggm_boot_nonparam$sampleTable$id[
  ggm_boot_nonparam$sampleTable$type == "expectedInfluence"
])
ggm_ei_differences <- ggm_difference_tests(
  ggm_boot_nonparam,
  "expectedInfluence",
  ggm_ei_ids
)
readr::write_csv(
  ggm_ei_differences,
  file.path(output_dir_14, "10.Step14_EI_Difference_Tests.csv"),
  na = "NA"
)

# 14.5.2 Display sample EI values on the diagonal
ggm_ei_difference_plot <- ggm_difference_plot(
  ggm_ei_differences,
  ggm_boot_nonparam$sampleTable[
    ggm_boot_nonparam$sampleTable$type == "expectedInfluence",
  ],
  show_values = TRUE
)
ggplot2::ggsave(
  file.path(output_dir_14, "11.Step14_EI_Differences.pdf"),
  plot = ggm_ei_difference_plot,
  width = 9,
  height = 7,
  units = "in",
  device = grDevices::pdf,
  useDingbats = FALSE,
  bg = "white"
)
ggplot2::ggsave(
  file.path(output_dir_14, "12.Step14_EI_Differences.png"),
  plot = ggm_ei_difference_plot,
  width = 9,
  height = 7,
  units = "in",
  dpi = 300,
  bg = "white"
)

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 14.6 Compare edges with nonzero sample weights
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 14.6.1 Restrict tests to edges retained in the original network
# Reuse the edge IDs from the nonparametric bootstrap.
ggm_edge_ids <- as.character(ggm_boot_nonparam$sampleTable$id[
  ggm_boot_nonparam$sampleTable$type == "edge" &
    ggm_boot_nonparam$sampleTable$value != 0
])
ggm_edge_differences <- ggm_difference_tests(
  ggm_boot_nonparam,
  "edge",
  ggm_edge_ids
)
readr::write_csv(
  ggm_edge_differences,
  file.path(output_dir_14, "13.Step14_Edge_Difference_Tests.csv"),
  na = "NA"
)

# 14.6.2 Draw a comparison matrix only when a pair exists
if (length(ggm_edge_ids) >= 2L) {
  # 14.6.2.1 Apply the Step 13 color theme to the sample graph
  ggm_edge_color_graph <- qgraph::qgraph(
    ggm_boot_nonparam$sample$graph,
    theme = "colorblind",
    DoNotPlot = TRUE
  )
  ggm_edge_color_from <- ggm_boot_nonparam$sample$labels[
    ggm_edge_color_graph$Edgelist$from
  ]
  ggm_edge_color_to <- ggm_boot_nonparam$sample$labels[
    ggm_edge_color_graph$Edgelist$to
  ]
  # 14.6.2.2 Match each undirected edge in both node orders
  ggm_edge_diagonal_colors <- stats::setNames(
    rep(ggm_edge_color_graph$graphAttributes$Edges$color, 2L),
    c(
      paste(ggm_edge_color_from, ggm_edge_color_to, sep = "--"),
      paste(ggm_edge_color_to, ggm_edge_color_from, sep = "--")
    )
  )
  # 14.6.2.3 Reserve edge colors for the diagonal tiles
  ggm_edge_difference_plot <- ggm_difference_plot(
    ggm_edge_differences,
    ggm_boot_nonparam$sampleTable[
      ggm_boot_nonparam$sampleTable$type == "edge" &
        ggm_boot_nonparam$sampleTable$id %in% ggm_edge_ids,
    ],
    diagonal_colors = ggm_edge_diagonal_colors
  )
  ggplot2::ggsave(
    file.path(output_dir_14, "14.Step14_Edge_Differences.pdf"),
    plot = ggm_edge_difference_plot,
    width = 10,
    height = 9,
    units = "in",
    device = grDevices::pdf,
    useDingbats = FALSE,
    bg = "white"
  )
  ggplot2::ggsave(
    file.path(output_dir_14, "15.Step14_Edge_Differences.png"),
    plot = ggm_edge_difference_plot,
    width = 10,
    height = 9,
    units = "in",
    dpi = 300,
    bg = "white"
  )
} else {
  message("Fewer than two nonzero edges: no edge-pair difference figure.")
}

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 14.7 Plot edge accuracy with percentile bootstrap intervals
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 14.7.1 Order edges by the original sample estimates
ggm_accuracy_plot <- plot(
  ggm_boot_nonparam,
  statistics = "edge",
  plot = "area",
  CIstyle = "quantiles",
  labels = TRUE,
  order = "sample",
  panels = FALSE
)

# 14.7.2 Export the interval plot as PDF and PNG
ggplot2::ggsave(
  file.path(output_dir_14, "16.Step14_Edge_Accuracy.pdf"),
  plot = ggm_accuracy_plot,
  width = 10,
  height = 8,
  units = "in",
  device = grDevices::pdf,
  useDingbats = FALSE,
  bg = "white"
)
ggplot2::ggsave(
  file.path(output_dir_14, "17.Step14_Edge_Accuracy.png"),
  plot = ggm_accuracy_plot,
  width = 10,
  height = 8,
  units = "in",
  dpi = 300,
  bg = "white"
)
