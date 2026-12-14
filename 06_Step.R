#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                              ┏┓┏┳┓┏┓┏┓  ┏┓                                   #
#                              ┗┓ ┃ ┣ ┃┃  ┣┓                                   #
#                              ┗┛ ┻ ┗┛┣┛  ┗┛                                   #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#            Confirmatory factor analysis of the JCS-21 and JCS-12             #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 6.1 Fit four correlated factors to the JCS-21 (Model 2)
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 6.1.1 Specify the four domains and three residual covariances
# The project cites Bakker et al. (2018), Model M6.
# Item pairs 6–7, 8–9 and 15–16 have freely estimated residual covariances.
model2_jcs <- "jcs_structural =~ jcs_01 + jcs_02 + jcs_03 + jcs_04 + jcs_05
               jcs_hindering =~ jcs_06 + jcs_07 + jcs_08 + jcs_09 +
                                jcs_10 + jcs_11
               jcs_social =~ jcs_12 + jcs_13 + jcs_14 + jcs_15 + jcs_16
               jcs_challenging =~ jcs_17 + jcs_18 + jcs_19 + jcs_20 + jcs_21
               jcs_06 ~~ jcs_07
               jcs_08 ~~ jcs_09
               jcs_15 ~~ jcs_16"

# 6.1.2 Estimate the model with robust maximum likelihood
# The likelihood uses the available item responses from Step 03.
model2_jcs.fit <- lavaan::sem(
  model = model2_jcs,
  data = data,
  estimator = "MLR",
  std.lv = FALSE,
  missing = "ML"
)

# 6.1.3 Export estimates, confidence intervals and R-squared
readr::write_csv(
  lavaan::parameterEstimates(
    model2_jcs.fit,
    standardized = TRUE,
    ci = TRUE,
    rsquare = TRUE
  ),
  file.path(output_dir_06, "1.Step06_JCS_21_Parameters.csv"),
  na = "NA"
)

# 6.1.4 Save fit indices without explicit rounding
model2_jcs.fit_indices <- lavaan::fitMeasures(model2_jcs.fit)
readr::write_csv(
  data.frame(
    index = names(model2_jcs.fit_indices),
    value = as.numeric(model2_jcs.fit_indices)
  ),
  file.path(output_dir_06, "2.Step06_JCS_21_Fit_Indices.csv"),
  na = "NA"
)

# 6.1.5 Archive the fit and report its standardized solution
saveRDS(model2_jcs.fit, file.path(output_dir_06, "3.Step06_JCS_21_CFA.rds"))
utils::capture.output(
  summary(
    model2_jcs.fit,
    fit.measures = TRUE,
    standardized = TRUE,
    ci = TRUE,
    rsquare = TRUE
  ),
  file = file.path(output_dir_06, "4.Step06_JCS_21_CFA_Report.txt"),
  split = TRUE
)

# 6.1.6 Prepare the JCS-21 path diagram
# 6.1.6.1 Pair the item identifiers with abbreviated factor labels
varnames_custom2_jcs <- c(
  sprintf("jcs_%02d", 1:21),
  "ISJR",
  "DHJD",
  "ISOJR",
  "ICJD"
)
# 6.1.6.2 Extract standardized loadings and covariance matrices
lambdaEst2_jcs <- lavaan::lavInspect(model2_jcs.fit, "est.std")$lambda
psiEst2_jcs <- lavaan::lavInspect(model2_jcs.fit, "est.std")$psi
thetaEst2_jcs <- lavaan::lavInspect(model2_jcs.fit, "est.std")$theta
# 6.1.6.3 Represent the absence of regressions between factors
factors2_jcs <- lavaan::lavNames(model2_jcs.fit, type = "lv")
n_factors2_jcs <- length(factors2_jcs)
betaEst2_jcs <- matrix(
  0,
  nrow = n_factors2_jcs,
  ncol = n_factors2_jcs,
  dimnames = list(factors2_jcs, factors2_jcs)
)
# 6.1.6.4 Assemble the standardized LISREL representation
lisrel_object2_jcs <- semPlot::lisrelModel(
  LY = lambdaEst2_jcs,
  BE = betaEst2_jcs,
  PS = psiEst2_jcs,
  TE = thetaEst2_jcs
)
jcs_color_vector2_jcs <- rep("white", length(varnames_custom2_jcs))
names(jcs_color_vector2_jcs) <- varnames_custom2_jcs
# 6.1.6.5 Place the four factors to the left of the item column
layout_matrix_jcs2_jcs <- matrix(
  c(
    1,
    5.00,
    1,
    4.57,
    1,
    4.14,
    1,
    3.71,
    1,
    3.28,
    1,
    2.85,
    1,
    2.42,
    1,
    1.99,
    1,
    1.56,
    1,
    1.13,
    1,
    0.70,
    1,
    0.27,
    1,
    -0.16,
    1,
    -0.59,
    1,
    -1.02,
    1,
    -1.45,
    1,
    -1.88,
    1,
    -2.31,
    1,
    -2.74,
    1,
    -3.17,
    1,
    -3.60,
    0.5,
    4.14,
    0.5,
    1.78,
    0.5,
    -0.59,
    0.5,
    -2.74
  ),
  byrow = TRUE,
  ncol = 2
)
# 6.1.6.6 Convert the square figure dimensions to inches
width_in_inches <- 79.953 / 25.4
height_in_inches <- 79.953 / 25.4
grDevices::cairo_pdf(
  filename = file.path(output_dir_06, "5.Step06_JCS_21_CFA_Plot.pdf"),
  width = width_in_inches,
  height = height_in_inches,
  family = "sans",
  onefile = TRUE
)
# 6.1.6.7 Build the diagram before adjusting its edges
Plot_model2_jcs <- semPlot::semPaths(
  object = lisrel_object2_jcs,
  what = "path",
  whatLabels = "std",
  layout = layout_matrix_jcs2_jcs,
  nodeLabels = varnames_custom2_jcs,
  style = "lisrel",
  theme = "Borkulo",
  shapeMan = "rectangle",
  shapeLat = "circle",
  node.width = 4.0,
  node.height = 0.7,
  color = jcs_color_vector2_jcs,
  cardinal = FALSE,
  borders = TRUE,
  border.color = "darkblue",
  residuals = FALSE,
  sizeMan = 1.0,
  sizeLat = 1.0,
  edge.width = 1,
  asize = 1.5,
  esize = 1,
  weighted = FALSE,
  edge.label.cex = 0.35,
  label.cex = 0.7,
  curvePivot = TRUE,
  reorder = FALSE,
  normalize = FALSE,
  edge.color = "darkblue",
  fade = FALSE,
  DoNotPlot = TRUE,
  layoutScale = c(0.9, 1),
  layoutOffset = c(0.25, 0)
)
# 6.1.6.8 Identify loadings and factor correlations by their endpoints
# Nodes 1–21 represent items. The four factors follow in model order.
edge_from2_jcs <- Plot_model2_jcs$Edgelist$from
edge_to2_jcs <- Plot_model2_jcs$Edgelist$to
loading_edges2_jcs <- which(edge_from2_jcs > 21 & edge_to2_jcs <= 21)
latent_edges2_jcs <- which(
  edge_from2_jcs > 21 &
    edge_to2_jcs > edge_from2_jcs
)
Plot_model2_jcs$graphAttributes$Edges$edgeConnectPoints[
  loading_edges2_jcs,
  1
] <- -0.5 * pi
Plot_model2_jcs$graphAttributes$Edges$edgeConnectPoints[
  loading_edges2_jcs,
  2
] <- 1.5 * pi
# 6.1.6.9 Vary the curvature of the six factor correlations
Plot_model2_jcs$graphAttributes$Edges$curve[
  latent_edges2_jcs[c(1, 4, 6)]
] <- -1
Plot_model2_jcs$graphAttributes$Edges$curve[
  latent_edges2_jcs[c(2, 5)]
] <- -1.7
Plot_model2_jcs$graphAttributes$Edges$curve[
  latent_edges2_jcs[3]
] <- -2
# 6.1.6.10 Route residual covariances to the right of the items
residual_edges2_jcs <- which(
  edge_from2_jcs <= 21 &
    edge_to2_jcs <= 21 &
    edge_from2_jcs < edge_to2_jcs
)
Plot_model2_jcs$graphAttributes$Edges$edgeConnectPoints[
  residual_edges2_jcs,
  1
] <- 0.5 * pi
Plot_model2_jcs$graphAttributes$Edges$edgeConnectPoints[
  residual_edges2_jcs,
  2
] <- 0.5 * pi
Plot_model2_jcs$graphAttributes$Edges$curve[residual_edges2_jcs] <- 4
# 6.1.6.11 Render the diagram and close the PDF device
plot(Plot_model2_jcs, GLratio = 2)
dev.off()

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 6.2 Fit four correlated factors to the JCS-12 (Model 2a)
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 6.2.1 Retain three items per domain without residual covariances
# The short form uses the item numbering in Step 02.
# The project cites Sora et al. (2018), Table 2, for this selection.
model2a_jcs <- "ISJR =~ jcs_01 + jcs_02 + jcs_03
                DHJD =~ jcs_06 + jcs_07 + jcs_08
                ISOJR =~ jcs_12 + jcs_13 + jcs_14
                ICJD =~ jcs_17 + jcs_18 + jcs_19"

# 6.2.2 Estimate the model with robust maximum likelihood
model2a_jcs.fit <- lavaan::sem(
  model = model2a_jcs,
  data = data,
  estimator = "MLR",
  std.lv = FALSE,
  missing = "ML"
)

# 6.2.3 Export estimates, confidence intervals and R-squared
readr::write_csv(
  lavaan::parameterEstimates(
    model2a_jcs.fit,
    standardized = TRUE,
    ci = TRUE,
    rsquare = TRUE
  ),
  file.path(output_dir_06, "6.Step06_JCS_12_Parameters.csv"),
  na = "NA"
)

# 6.2.4 Save fit indices without explicit rounding
model2a_jcs.fit_indices <- lavaan::fitMeasures(model2a_jcs.fit)
readr::write_csv(
  data.frame(
    index = names(model2a_jcs.fit_indices),
    value = as.numeric(model2a_jcs.fit_indices)
  ),
  file.path(output_dir_06, "7.Step06_JCS_12_Fit_Indices.csv"),
  na = "NA"
)

# 6.2.5 Archive the fit and report its standardized solution
saveRDS(model2a_jcs.fit, file.path(output_dir_06, "8.Step06_JCS_12_CFA.rds"))
utils::capture.output(
  summary(
    model2a_jcs.fit,
    fit.measures = TRUE,
    standardized = TRUE,
    ci = TRUE,
    rsquare = TRUE
  ),
  file = file.path(output_dir_06, "9.Step06_JCS_12_CFA_Report.txt"),
  split = TRUE
)

# 6.2.6 Prepare the JCS-12 path diagram
# 6.2.6.1 Retain the item identifiers from the JCS-21
varnames_custom2a_jcs <- c(
  sprintf("jcs_%02d", c(1:3, 6:8, 12:14, 17:19)),
  "ISJR",
  "DHJD",
  "ISOJR",
  "ICJD"
)
# 6.2.6.2 Extract standardized loadings and covariance matrices
lambdaEst2a_jcs <- lavaan::lavInspect(model2a_jcs.fit, "est.std")$lambda
psiEst2a_jcs <- lavaan::lavInspect(model2a_jcs.fit, "est.std")$psi
thetaEst2a_jcs <- lavaan::lavInspect(model2a_jcs.fit, "est.std")$theta
# 6.2.6.3 Represent the absence of regressions between factors
factors2a_jcs <- lavaan::lavNames(model2a_jcs.fit, type = "lv")
n_factors2a_jcs <- length(factors2a_jcs)
betaEst2a_jcs <- matrix(
  0,
  nrow = n_factors2a_jcs,
  ncol = n_factors2a_jcs,
  dimnames = list(factors2a_jcs, factors2a_jcs)
)
# 6.2.6.4 Assemble the standardized LISREL representation
lisrel_object2a_jcs <- semPlot::lisrelModel(
  LY = lambdaEst2a_jcs,
  BE = betaEst2a_jcs,
  PS = psiEst2a_jcs,
  TE = thetaEst2a_jcs
)
jcs_color_vector2a_jcs <- rep("white", length(varnames_custom2a_jcs))
names(jcs_color_vector2a_jcs) <- varnames_custom2a_jcs
# 6.2.6.5 Place the four factors to the left of the item column
layout_matrix_jcs2a_jcs <- matrix(
  c(
    1,
    5.00,
    1,
    4.09,
    1,
    3.18,
    1,
    2.27,
    1,
    1.36,
    1,
    0.45,
    1,
    -0.45,
    1,
    -1.36,
    1,
    -2.27,
    1,
    -3.18,
    1,
    -4.09,
    1,
    -5.00,
    0.5,
    4.09,
    0.5,
    1.36,
    0.5,
    -1.36,
    0.5,
    -4.09
  ),
  byrow = TRUE,
  ncol = 2
)
# 6.2.6.6 Reuse the JCS-21 figure dimensions
grDevices::cairo_pdf(
  filename = file.path(output_dir_06, "10.Step06_JCS_12_CFA_Plot.pdf"),
  width = width_in_inches,
  height = height_in_inches,
  family = "sans",
  onefile = TRUE
)
# 6.2.6.7 Build the diagram before adjusting its edges
Plot_model2a_jcs <- semPlot::semPaths(
  object = lisrel_object2a_jcs,
  what = "path",
  whatLabels = "std",
  layout = layout_matrix_jcs2a_jcs,
  nodeLabels = varnames_custom2a_jcs,
  style = "lisrel",
  theme = "Borkulo",
  shapeMan = "rectangle",
  shapeLat = "circle",
  node.width = 4.0,
  node.height = 0.7,
  color = jcs_color_vector2a_jcs,
  cardinal = FALSE,
  borders = TRUE,
  border.color = "darkblue",
  residuals = FALSE,
  sizeMan = 1.0,
  sizeLat = 1.0,
  edge.width = 1,
  asize = 1.5,
  esize = 1,
  weighted = FALSE,
  edge.label.cex = 0.35,
  label.cex = 0.7,
  curvePivot = TRUE,
  reorder = FALSE,
  normalize = FALSE,
  edge.color = "darkblue",
  fade = FALSE,
  DoNotPlot = TRUE,
  layoutScale = c(0.9, 1),
  layoutOffset = c(0.25, 0)
)
# 6.2.6.8 Identify loadings and factor correlations by their endpoints
# Nodes 1–12 represent items. The four factors follow in model order.
edge_from2a_jcs <- Plot_model2a_jcs$Edgelist$from
edge_to2a_jcs <- Plot_model2a_jcs$Edgelist$to
loading_edges2a_jcs <- which(edge_from2a_jcs > 12 & edge_to2a_jcs <= 12)
latent_edges2a_jcs <- which(
  edge_from2a_jcs > 12 &
    edge_to2a_jcs > edge_from2a_jcs
)
Plot_model2a_jcs$graphAttributes$Edges$edgeConnectPoints[
  loading_edges2a_jcs,
  1
] <- -0.5 * pi
Plot_model2a_jcs$graphAttributes$Edges$edgeConnectPoints[
  loading_edges2a_jcs,
  2
] <- 1.5 * pi
# 6.2.6.9 Vary the curvature of the six factor correlations
Plot_model2a_jcs$graphAttributes$Edges$curve[
  latent_edges2a_jcs[c(1, 4, 6)]
] <- -1
Plot_model2a_jcs$graphAttributes$Edges$curve[
  latent_edges2a_jcs[c(2, 5)]
] <- -1.7
Plot_model2a_jcs$graphAttributes$Edges$curve[
  latent_edges2a_jcs[3]
] <- -2
# 6.2.6.10 Render the diagram and close the PDF device
plot(Plot_model2a_jcs, GLratio = 2)
dev.off()

# 6.2.7 Report the output directory for both JCS models
message(
  "JCS-21 and JCS-12 CFA results saved in: ",
  normalizePath(output_dir_06, winslash = "/")
)
