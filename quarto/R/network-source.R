#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                              ┓ ┏┏┓┏┳┓┓ ┏┏┓┳┓┓┏                               #
#                              ┃╲┃┣  ┃ ┃┃┃┃┃┣┛┣┫                               #
#                              ┛ ┗┗┛ ┻ ┗┻┛┗┛┛╰┛╰                               #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#      Network estimates and bootstrap diagnostics for Tables S18 to S25       #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 1. Read the network exports and establish node order
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 1.1 Read the verified Step 13–15 files with their original column names
public_networks <- function(root) {
  folders <- c(
    "13" = "Step13_Joint_GGM_on_JC_WAMI_UWES",
    "14" = "Step14_Joint_GGM_Bootstrap_and_Stability",
    "15" = "Step15_Joint_GGM_Bridge_Nodes"
  )
  csv <- function(step, filename) {
    path <- file.path(root, folders[[as.character(step)]], filename)
    utils::read.csv(path, fileEncoding = "UTF-8-BOM", check.names = FALSE,
                    stringsAsFactors = FALSE)
  }

  # 1.2 Round only for display and suppress minus signs on rounded zeros
  decimal <- function(x, digits = 3L, leading = FALSE) {
    stopifnot(is.numeric(x), length(x) > 0L, all(is.finite(x)))
    s <- formatC(abs(x), digits = digits, format = "f", decimal.mark = ".")
    if (!leading) s <- sub("^0[.]", ".", s)
    paste0(ifelse(x < 0 & grepl("[1-9]", s), "−", ""), s)
  }

  # 1.3 Check the order of interval limits and format binary decisions
  interval <- function(lo, hi) {
    stopifnot(length(lo) == length(hi), all(lo <= hi))
    paste0("[", decimal(lo), ", ", decimal(hi), "]")
  }
  flag <- function(x) {
    stopifnot(is.logical(x), !anyNA(x))
    ifelse(x, "Yes", "No")
  }

  # 1.4 Match the column count to the headings and reject missing cells
  cells <- function(headings, ...) {
    m <- unname(cbind(...))
    stopifnot(is.character(m), !anyNA(m), ncol(m) == length(headings))
    colnames(m) <- headings
    m
  }

  # 1.5 Align each export with the nine distinct nodes in the registry
  registry <- csv(13, "4.Step13_Node_Registry.csv")
  nodes <- registry$score
  labels <- registry$label
  stopifnot(length(nodes) == 9L, !anyNA(nodes), !anyDuplicated(nodes),
            !anyNA(labels), !anyDuplicated(labels))
  by_node <- function(x, id = "variable") {
    keys <- x[[id]]
    stopifnot(!anyDuplicated(keys), setequal(keys, nodes))
    x[match(nodes, keys), , drop = FALSE]
  }

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 2. Assemble edge weights and node statistics for Tables S18 and S19
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 2.1 Check the symmetric weight matrix against every edge in the list
  weights <- by_node(csv(13, "19.Step13_EBICglasso_Weights.csv"))
  w <- as.matrix(weights[, nodes])
  rownames(w) <- nodes
  edges <- csv(13, "20.Step13_EBICglasso_Edges.csv")
  ids <- paste(edges$node1, edges$node2, sep = "--")
  stopifnot(
    isSymmetric(w, tol = 0), all(diag(w) == 0),
    nrow(edges) == choose(length(nodes), 2L), !anyDuplicated(ids),
    all(match(edges$node1, nodes) < match(edges$node2, nodes)),
    all(w[cbind(edges$node1, edges$node2)] == edges$partial_correlation),
    all(edges$nonzero == (edges$partial_correlation != 0))
  )

  # 2.2 Show the lower triangle in S18 and mark the diagonal with dashes
  edge_labels <- paste(labels[match(edges$node1, nodes)],
                       labels[match(edges$node2, nodes)], sep = "–")
  shown <- matrix("", nrow(w), ncol(w))
  shown[lower.tri(w)] <- decimal(w[lower.tri(w)])
  diag(shown) <- "—"
  t18 <- cells(c("Node", labels), labels, shown)

  # 2.3 Verify expected influence against the signed row sums of the matrix
  central <- by_node(csv(13, "29.Step13_Centrality_Native.csv"))
  influence <- by_node(csv(13, "34.Step13_Expected_Influence.csv"))
  prediction <- by_node(csv(13, "23.Step13_MGM_Node_Predictability.csv"))
  boot <- csv(14, "7.Step14_Nonparametric_Summary.csv")
  ei <- by_node(boot[boot$type == "expectedInfluence", ], "id")
  stopifnot(
    all(central$ExpectedInfluence == influence$ExpectedInfluence),
    all(ei$sample == influence$ExpectedInfluence),
    all(abs(rowSums(w) - ei$sample) < 1e-12)
  )

  # 2.4 Omit closeness only for isolated nodes
  closeness <- rep("—", length(nodes))
  connected <- rowSums(abs(w)) > 0
  stopifnot(all(is.na(central$Closeness) == !connected))
  closeness[connected] <- decimal(central$Closeness[connected], 4L)

  # 2.5 Pair node estimates with unconditional percentile intervals in S19
  t19 <- cells(
    c("Node", "EI", "EI z", "EI 95% CI", "Strength", "Betweenness",
      "Closeness", "R²", "RMSE"),
    labels, decimal(ei$sample, leading = TRUE),
    decimal(influence$ExpectedInfluence_z, 2L, TRUE),
    interval(ei$q2.5, ei$q97.5), decimal(central$Strength, leading = TRUE),
    as.character(central$Betweenness), closeness, decimal(prediction$R2),
    decimal(prediction$RMSE, leading = TRUE)
  )

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 3. Summarize bootstrap uncertainty and differences for Tables S20–S22
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 3.1 Sort edges by sample weight and preserve the original order of ties
  diagnostics <- csv(14, "9.Step14_Bootstrap_Diagnostics.csv")
  types <- c("nonparametric", "person")
  stopifnot(nrow(diagnostics) == 2L, setequal(diagnostics$type, types))
  diagnostics <- diagnostics[match(types, diagnostics$type), ]
  a <- boot[boot$type == "edge", ]
  a <- a[order(-a$sample, method = "radix"), ]
  positions <- match(a$id, ids)
  stopifnot(
    !anyDuplicated(a$id), setequal(a$id, ids),
    all(a$sample == edges$partial_correlation[positions]),
    all(a$prop0 >= 0 & a$prop0 <= 1)
  )

  # 3.2 Recover zero counts before rounding percentages half up in S20
  n <- diagnostics$completed[1L]
  zeros <- round(n * a$prop0)
  stopifnot(n > 0L, all(abs(n * a$prop0 - zeros) < 1e-8))
  tenths <- floor((1000 * zeros + n / 2) / n)
  t20 <- cells(
    c("Edge", "Sample", "Bootstrap M", "SD", "95% percentile CI", "Zero (%)"),
    edge_labels[positions], decimal(a$sample), decimal(a$mean),
    decimal(a$sd), interval(a$q2.5, a$q97.5), decimal(tenths / 10, 1L, TRUE)
  )

  # 3.3 Check each contrast and its decision against the unrounded bounds
  # Use the second estimate minus the first for S21, S22 and S24.
  differences <- function(x, measure, keys, tags, values, names, zero = FALSE) {
    i <- match(x$id1, keys)
    j <- match(x$id2, keys)
    delta <- x$sample_difference_y_minus_x
    stopifnot(
      all(x$measure == measure), all(i < j),
      nrow(x) == choose(length(keys), 2L),
      !anyDuplicated(x[c("id1", "id2")]),
      all(abs(delta - (values[j] - values[i])) < 1e-12),
      all(x$significant == (x$lower > 0 | x$upper < 0))
    )
    cells(c(names, "95% CI", "Different?"), tags[i], tags[j],
          decimal(delta, leading = zero), interval(x$lower, x$upper),
          flag(x$significant))
  }

  # 3.4 Compare nonzero edges in S21 and all node pairs in S22
  keep <- edges$nonzero
  t21 <- differences(
    csv(14, "13.Step14_Edge_Difference_Tests.csv"), "edge",
    ids[keep], edge_labels[keep], edges$partial_correlation[keep],
    c("Edge 1", "Edge 2", "Difference")
  )
  t22 <- differences(
    csv(14, "10.Step14_EI_Difference_Tests.csv"), "expectedInfluence",
    nodes, labels, ei$sample, c("Node 1", "Node 2", "EI difference"), TRUE
  )

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 4. Check bridge expected influence for Tables S23 and S24
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 4.1 Sum cross-community weights and check the normalization denominator
  b <- by_node(csv(15, "1.Step15_Bridge_Centrality.csv"))
  selected <- csv(15, "2.Step15_Bridge_Nodes.csv")
  ci <- by_node(csv(15, "15.Step15_Bridge_EI_Bootstrap_Intervals.csv"), "id")
  across <- outer(b$community, b$community, "!=")
  raw <- rowSums(w * across)
  stopifnot(
    all(ci$type == "bridgeExpectedInfluence"),
    all(ci$sample == b$bridge_ei_1_normalized),
    all(abs(raw - b$bridge_ei_1_raw) < 1e-12),
    all(abs(raw / rowSums(across) - ci$sample) < 1e-12),
    setequal(nodes[b$is_bridge_node], selected$variable)
  )

  # 4.2 Pair bridge estimates with their bootstrap intervals in S23
  t23 <- cells(
    c("Node", "Community", "Raw BEI", "Normalized BEI", "Bootstrap M",
      "95% CI", "Rank¹", "Bridge?"),
    labels, sub("^Job ", "", b$community), decimal(b$bridge_ei_1_raw),
    decimal(b$bridge_ei_1_normalized), decimal(ci$mean),
    interval(ci$q2.5, ci$q97.5), as.character(b$rank_within_community),
    flag(b$is_bridge_node)
  )

  # 4.3 Compare node pairs on normalized bridge expected influence in S24
  t24 <- differences(
    csv(15, "18.Step15_Bridge_EI_Difference_Tests.csv"),
    "bridgeExpectedInfluence", nodes, labels, ci$sample,
    c("Node 1", "Node 2", "BEI difference")
  )

  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  ## 5. Report bootstrap counts and correlation stability in Table S25
  #-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
  # 5.1 Read the requested bootstrap count from the verified Step 15 script
  # The public exports omit completed counts for bridge statistics.
  script <- file.path(dirname(root), "15_Step.R")
  code <- trimws(readLines(script, warn = FALSE, encoding = "UTF-8"))
  pattern <- paste0(
    '^bridge_boots <- getOption\\("jobcrafting[.]bridge[.]nBoots", ',
    '([0-9]+)L?\\)$'
  )
  setting <- grep(pattern, code, value = TRUE)
  stopifnot(length(setting) == 1L, sum(code == "nBoots = bridge_boots,") == 2L)
  requested <- as.integer(sub(pattern, "\\1", setting))

  # 5.2 Check the statistic and scale for each stability coefficient
  cs <- csv(14, "5.Step14_EI_Correlation_Stability.csv")
  bridge_cs <- csv(15, "11.Step15_Bridge_EI_CS.csv")
  stopifnot(
    requested > 0L, all(diagnostics$requested >= diagnostics$completed),
    identical(cs$statistic, "expectedInfluence"),
    identical(bridge_cs$statistic, "bridgeExpectedInfluence"),
    isTRUE(bridge_cs$normalized)
  )

  # 5.3 Report available counts and mark unreported quantities with dashes
  count <- function(v) {
    format(v, trim = TRUE, big.mark = ",", decimal.mark = ".")
  }
  t25 <- cells(
    c("Statistic(s)", "Bootstrap type", "Requested", "Completed",
      "Nonfinite estimates", "CS"),
    c("Edges and EI", "EI", "Normalized BEI", "Normalized BEI"),
    rep(c("Nonparametric", "Case dropping"), 2L),
    count(c(diagnostics$requested, requested, requested)),
    c(count(diagnostics$completed), "—", "—"),
    c(count(diagnostics$nonfinite_values), "—", "—"),
    c("—", decimal(cs$CS), "—", decimal(bridge_cs$CS))
  )

  # 5.4 Return Tables S18–S25 in publication order
  list(T18 = t18, T19 = t19, T20 = t20, T21 = t21,
       T22 = t22, T23 = t23, T24 = t24, T25 = t25)
}
