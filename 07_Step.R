#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                                 ┏┓┏┳┓┏┓┏┓  ━┓                                #
#                                 ┗┓ ┃ ┣ ┃┃   ┃                                #
#                                 ┗┛ ┻ ┗┛┣┛   ╹                                #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#       UWES-9 models, UWES-3 scalability and the WAMI-10 bifactor model       #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 7.1 Fit a single engagement factor to the UWES-9 (Model 0)
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 7.1.1 Specify all nine items as indicators of work engagement
# The project cites Schaufeli et al. (2006) and
# Dominguez-Salas et al. (2022) for Models 0 and 1.
model0_uwes9 <- "WorkEngagement =~ uwes_01 + uwes_02 + uwes_05 +
                                   uwes_03 + uwes_04 + uwes_07 +
                                   uwes_06 + uwes_08 + uwes_09"

# 7.1.2 Estimate the model with robust maximum likelihood
# All five UWES-9 models use ML to handle missing responses.
model0_uwes9.fit <- lavaan::sem(
  model = model0_uwes9,
  data = data,
  estimator = "MLR",
  std.lv = FALSE,
  missing = "ML"
)

# 7.1.3 Archive the fit and report its standardized solution
saveRDS(
  model0_uwes9.fit,
  file = file.path(output_dir_07, "1.Step07_UWES9_Model0_Fit.rds")
)
utils::capture.output(
  summary(
    model0_uwes9.fit,
    fit.measures = TRUE,
    standardized = TRUE,
    ci = TRUE,
    rsquare = TRUE
  ),
  file = file.path(output_dir_07, "2.Step07_UWES9_Model0_Report.txt"),
  split = TRUE
)
# 7.1.3.1 Export estimates, confidence intervals and R-squared
readr::write_csv(
  lavaan::parameterEstimates(
    model0_uwes9.fit,
    standardized = TRUE,
    ci = TRUE,
    rsquare = TRUE
  ),
  file.path(output_dir_07, "3.Step07_UWES9_Model0_Parameters.csv"),
  na = "NA"
)
# 7.1.3.2 Save fit indices without explicit rounding
model0_uwes9.fit_indices <- lavaan::fitMeasures(model0_uwes9.fit)
readr::write_csv(
  data.frame(
    index = names(model0_uwes9.fit_indices),
    value = as.numeric(model0_uwes9.fit_indices)
  ),
  file.path(output_dir_07, "4.Step07_UWES9_Model0_Fit_Indices.csv"),
  na = "NA"
)

# 7.1.4 Prepare the single-factor path diagram
# 7.1.4.1 Order the item labels as specified in the model
varnames_custom0_uwes9 <- c(
  "uwes_01",
  "uwes_02",
  "uwes_05",
  "uwes_03",
  "uwes_04",
  "uwes_07",
  "uwes_06",
  "uwes_08",
  "uwes_09",
  "WE"
)
# 7.1.4.2 Extract standardized loadings and covariance matrices
lambdaEst0_uwes9 <- lavaan::lavInspect(model0_uwes9.fit, "est.std")$lambda
psiEst0_uwes9 <- lavaan::lavInspect(model0_uwes9.fit, "est.std")$psi
thetaEst0_uwes9 <- lavaan::lavInspect(model0_uwes9.fit, "est.std")$theta
# 7.1.4.3 Build the LISREL representation with no latent regressions
factors0_uwes9 <- lavaan::lavNames(model0_uwes9.fit, type = "lv")
betaEst0_uwes9 <- matrix(
  0,
  nrow = length(factors0_uwes9),
  ncol = length(factors0_uwes9),
  dimnames = list(factors0_uwes9, factors0_uwes9)
)
lisrel_object0_uwes9 <- semPlot::lisrelModel(
  LY = lambdaEst0_uwes9,
  BE = betaEst0_uwes9,
  PS = psiEst0_uwes9,
  TE = thetaEst0_uwes9
)
uwes9_color_vector0 <- rep("white", length(varnames_custom0_uwes9))
names(uwes9_color_vector0) <- varnames_custom0_uwes9
# 7.1.4.4 Center the engagement factor opposite the nine items
layout_matrix_uwes9_0 <- matrix(
  c(
    1,
    4.00,
    1,
    3.00,
    1,
    2.00,
    1,
    1.00,
    1,
    0.00,
    1,
    -1.00,
    1,
    -2.00,
    1,
    -3.00,
    1,
    -4.00,
    0,
    0.00
  ),
  byrow = TRUE,
  ncol = 2
)
# 7.1.4.5 Convert the square figure dimensions to inches
width_in_inches <- 79.953 / 25.4
height_in_inches <- 79.953 / 25.4
grDevices::cairo_pdf(
  filename = file.path(output_dir_07, "5.Step07_UWES9_Model0_Plot.pdf"),
  width = width_in_inches,
  height = height_in_inches,
  family = "sans",
  onefile = TRUE
)
# 7.1.4.6 Build the diagram before adjusting its edges
Plot_model0_uwes9 <- semPlot::semPaths(
  object = lisrel_object0_uwes9,
  what = "path",
  whatLabels = "std",
  layout = layout_matrix_uwes9_0,
  nodeLabels = varnames_custom0_uwes9,
  style = "lisrel",
  theme = "Borkulo",
  shapeMan = "rectangle",
  shapeLat = "circle",
  node.width = 2.5,
  node.height = 1.0,
  color = uwes9_color_vector0,
  borders = TRUE,
  border.color = "darkblue",
  residuals = FALSE,
  covAtResiduals = FALSE,
  intercepts = FALSE,
  sizeMan = 1.2,
  sizeLat = 1.5,
  edge.width = 1,
  asize = 1.5,
  esize = 1,
  weighted = FALSE,
  edge.label.cex = 0.4,
  label.cex = 1.0,
  curvePivot = TRUE,
  reorder = FALSE,
  normalize = FALSE,
  edge.color = "darkblue",
  fade = FALSE,
  DoNotPlot = TRUE
)
# 7.1.4.7 Identify loadings by their endpoints and set path angles
# The first nine nodes represent items in all five diagrams.
edge_from0_uwes9 <- Plot_model0_uwes9$Edgelist$from
edge_to0_uwes9 <- Plot_model0_uwes9$Edgelist$to
loading_edges0_uwes9 <- which(
  edge_from0_uwes9 > 9 &
    edge_to0_uwes9 <= 9
)
Plot_model0_uwes9$graphAttributes$Edges$edgeConnectPoints[
  loading_edges0_uwes9,
  1
] <- -0.5 * pi
Plot_model0_uwes9$graphAttributes$Edges$edgeConnectPoints[
  loading_edges0_uwes9,
  2
] <- 1.5 * pi
# 7.1.4.8 Render the diagram and close the PDF device
plot(Plot_model0_uwes9)
dev.off()

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 7.2 Fit three correlated UWES-9 factors (Model 1)
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 7.2.1 Assign three items each to vigor, dedication and absorption
model1_uwes9 <- "Vigour =~ uwes_01 + uwes_02 + uwes_05
                Dedication =~ uwes_03 + uwes_04 + uwes_07
                Absorption =~ uwes_06 + uwes_08 + uwes_09"

# 7.2.2 Estimate the model with robust maximum likelihood
model1_uwes9.fit <- lavaan::sem(
  model = model1_uwes9,
  data = data,
  estimator = "MLR",
  std.lv = FALSE,
  missing = "ML"
)

# 7.2.3 Archive the fit and report its standardized solution
saveRDS(
  model1_uwes9.fit,
  file = file.path(output_dir_07, "6.Step07_UWES9_Model1_Fit.rds")
)
utils::capture.output(
  summary(
    model1_uwes9.fit,
    fit.measures = TRUE,
    standardized = TRUE,
    ci = TRUE,
    rsquare = TRUE
  ),
  file = file.path(output_dir_07, "7.Step07_UWES9_Model1_Report.txt"),
  split = TRUE
)
# 7.2.3.1 Export estimates, confidence intervals and R-squared
readr::write_csv(
  lavaan::parameterEstimates(
    model1_uwes9.fit,
    standardized = TRUE,
    ci = TRUE,
    rsquare = TRUE
  ),
  file.path(output_dir_07, "8.Step07_UWES9_Model1_Parameters.csv"),
  na = "NA"
)
# 7.2.3.2 Save fit indices without explicit rounding
model1_uwes9.fit_indices <- lavaan::fitMeasures(model1_uwes9.fit)
readr::write_csv(
  data.frame(
    index = names(model1_uwes9.fit_indices),
    value = as.numeric(model1_uwes9.fit_indices)
  ),
  file.path(output_dir_07, "9.Step07_UWES9_Model1_Fit_Indices.csv"),
  na = "NA"
)

# 7.2.4 Prepare the correlated three-factor path diagram
# 7.2.4.1 Label each item group and its corresponding factor
varnames_custom1_uwes9 <- c(
  "uwes_01",
  "uwes_02",
  "uwes_05",
  "uwes_03",
  "uwes_04",
  "uwes_07",
  "uwes_06",
  "uwes_08",
  "uwes_09",
  "VI",
  "DE",
  "AB"
)
# 7.2.4.2 Extract standardized loadings and covariance matrices
lambdaEst1_uwes9 <- lavaan::lavInspect(model1_uwes9.fit, "est.std")$lambda
psiEst1_uwes9 <- lavaan::lavInspect(model1_uwes9.fit, "est.std")$psi
thetaEst1_uwes9 <- lavaan::lavInspect(model1_uwes9.fit, "est.std")$theta
# 7.2.4.3 Build the LISREL representation with no latent regressions
factors1_uwes9 <- lavaan::lavNames(model1_uwes9.fit, type = "lv")
betaEst1_uwes9 <- matrix(
  0,
  nrow = length(factors1_uwes9),
  ncol = length(factors1_uwes9),
  dimnames = list(factors1_uwes9, factors1_uwes9)
)
lisrel_object1_uwes9 <- semPlot::lisrelModel(
  LY = lambdaEst1_uwes9,
  BE = betaEst1_uwes9,
  PS = psiEst1_uwes9,
  TE = thetaEst1_uwes9
)
uwes9_color_vector1 <- rep("white", length(varnames_custom1_uwes9))
names(uwes9_color_vector1) <- varnames_custom1_uwes9
# 7.2.4.4 Place each factor opposite its three indicators
layout_matrix_uwes9_1 <- matrix(
  c(
    1,
    4.00,
    1,
    3.00,
    1,
    2.00,
    1,
    1.00,
    1,
    0.00,
    1,
    -1.00,
    1,
    -2.00,
    1,
    -3.00,
    1,
    -4.00,
    0,
    3.00,
    0,
    0.00,
    0,
    -3.00
  ),
  byrow = TRUE,
  ncol = 2
)
# 7.2.4.5 Reuse the UWES-9 figure dimensions
grDevices::cairo_pdf(
  filename = file.path(output_dir_07, "10.Step07_UWES9_Model1_Plot.pdf"),
  width = width_in_inches,
  height = height_in_inches,
  family = "sans",
  onefile = TRUE
)
# 7.2.4.6 Build the diagram before adjusting its edges
Plot_model1_uwes9 <- semPlot::semPaths(
  object = lisrel_object1_uwes9,
  what = "path",
  whatLabels = "std",
  layout = layout_matrix_uwes9_1,
  nodeLabels = varnames_custom1_uwes9,
  style = "lisrel",
  theme = "Borkulo",
  shapeMan = "rectangle",
  shapeLat = "circle",
  node.width = 2.5,
  node.height = 1.0,
  color = uwes9_color_vector1,
  borders = TRUE,
  border.color = "darkblue",
  residuals = FALSE,
  covAtResiduals = FALSE,
  intercepts = FALSE,
  sizeMan = 1.2,
  sizeLat = 1.5,
  edge.width = 1,
  asize = 1.5,
  esize = 1,
  weighted = FALSE,
  edge.label.cex = 0.4,
  label.cex = 1.0,
  curvePivot = TRUE,
  reorder = FALSE,
  normalize = FALSE,
  edge.color = "darkblue",
  fade = FALSE,
  DoNotPlot = TRUE
)
# 7.2.4.7 Identify loadings by their endpoints and set path angles
edge_from1_uwes9 <- Plot_model1_uwes9$Edgelist$from
edge_to1_uwes9 <- Plot_model1_uwes9$Edgelist$to
loading_edges1_uwes9 <- which(
  edge_from1_uwes9 > 9 &
    edge_to1_uwes9 <= 9
)
Plot_model1_uwes9$graphAttributes$Edges$edgeConnectPoints[
  loading_edges1_uwes9,
  1
] <- -0.5 * pi
Plot_model1_uwes9$graphAttributes$Edges$edgeConnectPoints[
  loading_edges1_uwes9,
  2
] <- 1.5 * pi
# 7.2.4.8 Curve each factor correlation once
latent_edges1_uwes9 <- which(
  edge_from1_uwes9 > 9 &
    edge_to1_uwes9 > edge_from1_uwes9
)
Plot_model1_uwes9$graphAttributes$Edges$curve[
  latent_edges1_uwes9
] <- -1
# 7.2.4.9 Render the diagram and close the PDF device
plot(Plot_model1_uwes9)
dev.off()

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 7.3 Fit a higher-order UWES-9 model (Model 2)
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 7.3.1 Use the three domains as indicators of work engagement
# The project cites Dominguez-Salas et al. (2022) for Models 2–4.
model2_uwes9 <- "Vigour =~ uwes_01 + uwes_02 + uwes_05
                Dedication =~ uwes_03 + uwes_04 + uwes_07
                Absorption =~ uwes_06 + uwes_08 + uwes_09
                WorkEngagement =~ Vigour + Dedication + Absorption"

# 7.3.2 Estimate the model with robust maximum likelihood
model2_uwes9.fit <- lavaan::sem(
  model = model2_uwes9,
  data = data,
  estimator = "MLR",
  std.lv = FALSE,
  missing = "ML"
)

# 7.3.3 Archive the fit and report its standardized solution
saveRDS(
  model2_uwes9.fit,
  file = file.path(output_dir_07, "11.Step07_UWES9_Model2_Fit.rds")
)
utils::capture.output(
  summary(
    model2_uwes9.fit,
    fit.measures = TRUE,
    standardized = TRUE,
    ci = TRUE,
    rsquare = TRUE
  ),
  file = file.path(output_dir_07, "12.Step07_UWES9_Model2_Report.txt"),
  split = TRUE
)
# 7.3.3.1 Export estimates, confidence intervals and R-squared
readr::write_csv(
  lavaan::parameterEstimates(
    model2_uwes9.fit,
    standardized = TRUE,
    ci = TRUE,
    rsquare = TRUE
  ),
  file.path(output_dir_07, "13.Step07_UWES9_Model2_Parameters.csv"),
  na = "NA"
)
# 7.3.3.2 Save fit indices without explicit rounding
model2_uwes9.fit_indices <- lavaan::fitMeasures(model2_uwes9.fit)
readr::write_csv(
  data.frame(
    index = names(model2_uwes9.fit_indices),
    value = as.numeric(model2_uwes9.fit_indices)
  ),
  file.path(output_dir_07, "14.Step07_UWES9_Model2_Fit_Indices.csv"),
  na = "NA"
)

# 7.3.4 Prepare the higher-order path diagram
# 7.3.4.1 Label the engagement factor after the three domains
varnames_custom2_uwes9 <- c(
  "uwes_01",
  "uwes_02",
  "uwes_05",
  "uwes_03",
  "uwes_04",
  "uwes_07",
  "uwes_06",
  "uwes_08",
  "uwes_09",
  "VI",
  "DE",
  "AB",
  "WE"
)
# 7.3.4.2 Extract standardized loadings and covariance matrices
lambdaEst2_uwes9 <- lavaan::lavInspect(model2_uwes9.fit, "est.std")$lambda
psiEst2_uwes9 <- lavaan::lavInspect(model2_uwes9.fit, "est.std")$psi
thetaEst2_uwes9 <- lavaan::lavInspect(model2_uwes9.fit, "est.std")$theta
# 7.3.4.3 Retain second-order loadings in the LISREL beta matrix
betaEst2_uwes9 <- lavaan::lavInspect(model2_uwes9.fit, "est.std")$beta
lisrel_object2_uwes9 <- semPlot::lisrelModel(
  LY = lambdaEst2_uwes9,
  BE = betaEst2_uwes9,
  PS = psiEst2_uwes9,
  TE = thetaEst2_uwes9
)
uwes9_color_vector2 <- rep("white", length(varnames_custom2_uwes9))
names(uwes9_color_vector2) <- varnames_custom2_uwes9
# 7.3.4.4 Place engagement to the left of the three domains
layout_matrix_uwes9_2 <- matrix(
  c(
    1,
    4.00,
    1,
    3.00,
    1,
    2.00,
    1,
    1.00,
    1,
    0.00,
    1,
    -1.00,
    1,
    -2.00,
    1,
    -3.00,
    1,
    -4.00,
    0,
    3.00,
    0,
    0.00,
    0,
    -3.00,
    -1,
    0.00
  ),
  byrow = TRUE,
  ncol = 2
)
# 7.3.4.5 Reuse the UWES-9 figure dimensions
grDevices::cairo_pdf(
  filename = file.path(output_dir_07, "15.Step07_UWES9_Model2_Plot.pdf"),
  width = width_in_inches,
  height = height_in_inches,
  family = "sans",
  onefile = TRUE
)
# 7.3.4.6 Build the diagram before adjusting its edges
Plot_model2_uwes9 <- semPlot::semPaths(
  object = lisrel_object2_uwes9,
  what = "path",
  whatLabels = "std",
  layout = layout_matrix_uwes9_2,
  nodeLabels = varnames_custom2_uwes9,
  style = "lisrel",
  theme = "Borkulo",
  shapeMan = "rectangle",
  shapeLat = "circle",
  node.width = 2.5,
  node.height = 1.0,
  color = uwes9_color_vector2,
  borders = TRUE,
  border.color = "darkblue",
  residuals = FALSE,
  covAtResiduals = FALSE,
  intercepts = FALSE,
  sizeMan = 1.2,
  sizeLat = 1.5,
  edge.width = 1,
  asize = 1.5,
  esize = 1,
  weighted = FALSE,
  edge.label.cex = 0.4,
  label.cex = 1.0,
  curvePivot = TRUE,
  reorder = FALSE,
  normalize = FALSE,
  edge.color = "darkblue",
  fade = FALSE,
  DoNotPlot = TRUE
)
# 7.3.4.7 Set item loading angles using the path endpoints
edge_from2_uwes9 <- Plot_model2_uwes9$Edgelist$from
edge_to2_uwes9 <- Plot_model2_uwes9$Edgelist$to
loading_edges2_uwes9 <- which(
  edge_from2_uwes9 > 9 &
    edge_to2_uwes9 <= 9
)
Plot_model2_uwes9$graphAttributes$Edges$edgeConnectPoints[
  loading_edges2_uwes9,
  1
] <- -0.5 * pi
Plot_model2_uwes9$graphAttributes$Edges$edgeConnectPoints[
  loading_edges2_uwes9,
  2
] <- 1.5 * pi
# 7.3.4.8 Set the connection angles for paths between latent variables
higher_edges2_uwes9 <- which(
  edge_from2_uwes9 > 9 &
    edge_to2_uwes9 > 9
)
Plot_model2_uwes9$graphAttributes$Edges$edgeConnectPoints[
  higher_edges2_uwes9,
  1
] <- -0.5 * pi
Plot_model2_uwes9$graphAttributes$Edges$edgeConnectPoints[
  higher_edges2_uwes9,
  2
] <- 1.5 * pi
# 7.3.4.9 Render the diagram and close the PDF device
plot(Plot_model2_uwes9)
dev.off()

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 7.4 Fit two correlated UWES-9 factors (Model 3)
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 7.4.1 Combine vigor and dedication in one factor
# The remaining three items measure absorption.
model3_uwes9 <- "VigourDedication =~ uwes_01 + uwes_02 + uwes_05 +
                                     uwes_03 + uwes_04 + uwes_07
                Absorption =~ uwes_06 + uwes_08 + uwes_09"

# 7.4.2 Estimate the model with robust maximum likelihood
model3_uwes9.fit <- lavaan::sem(
  model = model3_uwes9,
  data = data,
  estimator = "MLR",
  std.lv = FALSE,
  missing = "ML"
)

# 7.4.3 Archive the fit and report its standardized solution
saveRDS(
  model3_uwes9.fit,
  file = file.path(output_dir_07, "16.Step07_UWES9_Model3_Fit.rds")
)
utils::capture.output(
  summary(
    model3_uwes9.fit,
    fit.measures = TRUE,
    standardized = TRUE,
    ci = TRUE,
    rsquare = TRUE
  ),
  file = file.path(output_dir_07, "17.Step07_UWES9_Model3_Report.txt"),
  split = TRUE
)
# 7.4.3.1 Export estimates, confidence intervals and R-squared
readr::write_csv(
  lavaan::parameterEstimates(
    model3_uwes9.fit,
    standardized = TRUE,
    ci = TRUE,
    rsquare = TRUE
  ),
  file.path(output_dir_07, "18.Step07_UWES9_Model3_Parameters.csv"),
  na = "NA"
)
# 7.4.3.2 Save fit indices without explicit rounding
model3_uwes9.fit_indices <- lavaan::fitMeasures(model3_uwes9.fit)
readr::write_csv(
  data.frame(
    index = names(model3_uwes9.fit_indices),
    value = as.numeric(model3_uwes9.fit_indices)
  ),
  file.path(output_dir_07, "19.Step07_UWES9_Model3_Fit_Indices.csv"),
  na = "NA"
)

# 7.4.4 Prepare the two-factor path diagram
# 7.4.4.1 Use one label for the combined vigor and dedication factor
varnames_custom3_uwes9 <- c(
  "uwes_01",
  "uwes_02",
  "uwes_05",
  "uwes_03",
  "uwes_04",
  "uwes_07",
  "uwes_06",
  "uwes_08",
  "uwes_09",
  "VI/DE",
  "AB"
)
# 7.4.4.2 Extract standardized loadings and covariance matrices
lambdaEst3_uwes9 <- lavaan::lavInspect(model3_uwes9.fit, "est.std")$lambda
psiEst3_uwes9 <- lavaan::lavInspect(model3_uwes9.fit, "est.std")$psi
thetaEst3_uwes9 <- lavaan::lavInspect(model3_uwes9.fit, "est.std")$theta
# 7.4.4.3 Build the LISREL representation with no latent regressions
factors3_uwes9 <- lavaan::lavNames(model3_uwes9.fit, type = "lv")
betaEst3_uwes9 <- matrix(
  0,
  nrow = length(factors3_uwes9),
  ncol = length(factors3_uwes9),
  dimnames = list(factors3_uwes9, factors3_uwes9)
)
lisrel_object3_uwes9 <- semPlot::lisrelModel(
  LY = lambdaEst3_uwes9,
  BE = betaEst3_uwes9,
  PS = psiEst3_uwes9,
  TE = thetaEst3_uwes9
)
uwes9_color_vector3 <- rep("white", length(varnames_custom3_uwes9))
names(uwes9_color_vector3) <- varnames_custom3_uwes9
# 7.4.4.4 Align the two factors with their six and three indicators
layout_matrix_uwes9_3 <- matrix(
  c(
    1,
    4.00,
    1,
    3.00,
    1,
    2.00,
    1,
    1.00,
    1,
    0.00,
    1,
    -1.00,
    1,
    -2.00,
    1,
    -3.00,
    1,
    -4.00,
    0,
    1.50,
    0,
    -3.00
  ),
  byrow = TRUE,
  ncol = 2
)
# 7.4.4.5 Reuse the UWES-9 figure dimensions
grDevices::cairo_pdf(
  filename = file.path(output_dir_07, "20.Step07_UWES9_Model3_Plot.pdf"),
  width = width_in_inches,
  height = height_in_inches,
  family = "sans",
  onefile = TRUE
)
# 7.4.4.6 Build the diagram before adjusting its edges
Plot_model3_uwes9 <- semPlot::semPaths(
  object = lisrel_object3_uwes9,
  what = "path",
  whatLabels = "std",
  layout = layout_matrix_uwes9_3,
  nodeLabels = varnames_custom3_uwes9,
  style = "lisrel",
  theme = "Borkulo",
  shapeMan = "rectangle",
  shapeLat = "circle",
  node.width = 2.5,
  node.height = 1.0,
  color = uwes9_color_vector3,
  borders = TRUE,
  border.color = "darkblue",
  residuals = FALSE,
  covAtResiduals = FALSE,
  intercepts = FALSE,
  sizeMan = 1.2,
  sizeLat = 1.5,
  edge.width = 1,
  asize = 1.5,
  esize = 1,
  weighted = FALSE,
  edge.label.cex = 0.4,
  label.cex = 1.0,
  curvePivot = TRUE,
  reorder = FALSE,
  normalize = FALSE,
  edge.color = "darkblue",
  fade = FALSE,
  DoNotPlot = TRUE
)
# 7.4.4.7 Identify loadings by their endpoints and set path angles
edge_from3_uwes9 <- Plot_model3_uwes9$Edgelist$from
edge_to3_uwes9 <- Plot_model3_uwes9$Edgelist$to
loading_edges3_uwes9 <- which(
  edge_from3_uwes9 > 9 &
    edge_to3_uwes9 <= 9
)
Plot_model3_uwes9$graphAttributes$Edges$edgeConnectPoints[
  loading_edges3_uwes9,
  1
] <- -0.5 * pi
Plot_model3_uwes9$graphAttributes$Edges$edgeConnectPoints[
  loading_edges3_uwes9,
  2
] <- 1.5 * pi
# 7.4.4.8 Curve the correlation between the two factors
latent_edges3_uwes9 <- which(
  edge_from3_uwes9 > 9 &
    edge_to3_uwes9 > edge_from3_uwes9
)
Plot_model3_uwes9$graphAttributes$Edges$curve[
  latent_edges3_uwes9
] <- -1
# 7.4.4.9 Render the diagram and close the PDF device
plot(Plot_model3_uwes9)
dev.off()

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 7.5 Fit three UWES-9 factors with correlated residuals (Model 4)
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 7.5.1 Free residual covariances for item pairs 1–2 and 8–9
# The three domains retain the item assignments from Model 1.
model4_uwes9 <- "Vigour  =~ uwes_01 + uwes_02 + uwes_05
                Dedication =~ uwes_03 + uwes_04 + uwes_07
                Absorption =~ uwes_06 + uwes_08 + uwes_09
                uwes_01 ~~ uwes_02
                uwes_08 ~~ uwes_09"

# 7.5.2 Estimate the model with robust maximum likelihood
model4_uwes9.fit <- lavaan::sem(
  model = model4_uwes9,
  data = data,
  estimator = "MLR",
  std.lv = FALSE,
  missing = "ML"
)

# 7.5.3 Archive the fit and report its standardized solution
saveRDS(
  model4_uwes9.fit,
  file = file.path(output_dir_07, "21.Step07_UWES9_Model4_Fit.rds")
)
utils::capture.output(
  summary(
    model4_uwes9.fit,
    fit.measures = TRUE,
    standardized = TRUE,
    ci = TRUE,
    rsquare = TRUE
  ),
  file = file.path(output_dir_07, "22.Step07_UWES9_Model4_Report.txt"),
  split = TRUE
)
# 7.5.3.1 Export estimates, confidence intervals and R-squared
readr::write_csv(
  lavaan::parameterEstimates(
    model4_uwes9.fit,
    standardized = TRUE,
    ci = TRUE,
    rsquare = TRUE
  ),
  file.path(output_dir_07, "23.Step07_UWES9_Model4_Parameters.csv"),
  na = "NA"
)
# 7.5.3.2 Save fit indices without explicit rounding
model4_uwes9.fit_indices <- lavaan::fitMeasures(model4_uwes9.fit)
readr::write_csv(
  data.frame(
    index = names(model4_uwes9.fit_indices),
    value = as.numeric(model4_uwes9.fit_indices)
  ),
  file.path(output_dir_07, "24.Step07_UWES9_Model4_Fit_Indices.csv"),
  na = "NA"
)

# 7.5.4 Prepare the modified three-factor path diagram
# 7.5.4.1 Retain the item and factor labels from Model 1
varnames_custom4_uwes9 <- c(
  "uwes_01",
  "uwes_02",
  "uwes_05",
  "uwes_03",
  "uwes_04",
  "uwes_07",
  "uwes_06",
  "uwes_08",
  "uwes_09",
  "VI",
  "DE",
  "AB"
)
# 7.5.4.2 Extract standardized loadings and covariance matrices
lambdaEst4_uwes9 <- lavaan::lavInspect(model4_uwes9.fit, "est.std")$lambda
psiEst4_uwes9 <- lavaan::lavInspect(model4_uwes9.fit, "est.std")$psi
thetaEst4_uwes9 <- lavaan::lavInspect(model4_uwes9.fit, "est.std")$theta
# 7.5.4.3 Build the LISREL representation with no latent regressions
factors4_uwes9 <- lavaan::lavNames(model4_uwes9.fit, type = "lv")
betaEst4_uwes9 <- matrix(
  0,
  nrow = length(factors4_uwes9),
  ncol = length(factors4_uwes9),
  dimnames = list(factors4_uwes9, factors4_uwes9)
)
lisrel_object4_uwes9 <- semPlot::lisrelModel(
  LY = lambdaEst4_uwes9,
  BE = betaEst4_uwes9,
  PS = psiEst4_uwes9,
  TE = thetaEst4_uwes9
)
uwes9_color_vector4 <- rep("white", length(varnames_custom4_uwes9))
names(uwes9_color_vector4) <- varnames_custom4_uwes9
# 7.5.4.4 Place each factor opposite its three indicators
layout_matrix_uwes9_4 <- matrix(
  c(
    1,
    4.00,
    1,
    3.00,
    1,
    2.00,
    1,
    1.00,
    1,
    0.00,
    1,
    -1.00,
    1,
    -2.00,
    1,
    -3.00,
    1,
    -4.00,
    0,
    3.00,
    0,
    0.00,
    0,
    -3.00
  ),
  byrow = TRUE,
  ncol = 2
)
# 7.5.4.5 Reuse the UWES-9 figure dimensions
grDevices::cairo_pdf(
  filename = file.path(output_dir_07, "25.Step07_UWES9_Model4_Plot.pdf"),
  width = width_in_inches,
  height = height_in_inches,
  family = "sans",
  onefile = TRUE
)
# 7.5.4.6 Build the diagram before adjusting its edges
Plot_model4_uwes9 <- semPlot::semPaths(
  object = lisrel_object4_uwes9,
  what = "path",
  whatLabels = "std",
  layout = layout_matrix_uwes9_4,
  nodeLabels = varnames_custom4_uwes9,
  style = "lisrel",
  theme = "Borkulo",
  shapeMan = "rectangle",
  shapeLat = "circle",
  node.width = 2.5,
  node.height = 1.0,
  color = uwes9_color_vector4,
  borders = TRUE,
  border.color = "darkblue",
  residuals = FALSE,
  covAtResiduals = FALSE,
  intercepts = FALSE,
  sizeMan = 1.2,
  sizeLat = 1.5,
  edge.width = 1,
  asize = 1.5,
  esize = 1,
  weighted = FALSE,
  edge.label.cex = 0.4,
  label.cex = 1.0,
  curvePivot = TRUE,
  reorder = FALSE,
  normalize = FALSE,
  edge.color = "darkblue",
  fade = FALSE,
  DoNotPlot = TRUE,
  layoutScale = c(0.9, 1),
  layoutOffset = c(-0.1, 0)
)
# 7.5.4.7 Identify loadings by their endpoints and set path angles
edge_from4_uwes9 <- Plot_model4_uwes9$Edgelist$from
edge_to4_uwes9 <- Plot_model4_uwes9$Edgelist$to
loading_edges4_uwes9 <- which(
  edge_from4_uwes9 > 9 &
    edge_to4_uwes9 <= 9
)
Plot_model4_uwes9$graphAttributes$Edges$edgeConnectPoints[
  loading_edges4_uwes9,
  1
] <- -0.5 * pi
Plot_model4_uwes9$graphAttributes$Edges$edgeConnectPoints[
  loading_edges4_uwes9,
  2
] <- 1.5 * pi
# 7.5.4.8 Curve each factor correlation once
latent_edges4_uwes9 <- which(
  edge_from4_uwes9 > 9 &
    edge_to4_uwes9 > edge_from4_uwes9
)
Plot_model4_uwes9$graphAttributes$Edges$curve[
  latent_edges4_uwes9
] <- -1
# 7.5.4.9 Route residual covariances to the right of the items
residual_edges4_uwes9 <- which(
  edge_from4_uwes9 <= 9 &
    edge_to4_uwes9 <= 9 &
    edge_from4_uwes9 < edge_to4_uwes9
)
Plot_model4_uwes9$graphAttributes$Edges$edgeConnectPoints[
  residual_edges4_uwes9,
  1
] <- 0.5 * pi
Plot_model4_uwes9$graphAttributes$Edges$edgeConnectPoints[
  residual_edges4_uwes9,
  2
] <- 0.5 * pi
Plot_model4_uwes9$graphAttributes$Edges$curve[
  residual_edges4_uwes9
] <- 4
# 7.5.4.10 Render the diagram and close the PDF device
plot(Plot_model4_uwes9)
dev.off()

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 7.6 Compare the five UWES-9 models
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 7.6.1 Select scaled tests, robust fit indices, SRMR, AIC and BIC
fit_indices_uwes9 <- c(
  "chisq.scaled",
  "df.scaled",
  "pvalue.scaled",
  "cfi.robust",
  "tli.robust",
  "rmsea.robust",
  "rmsea.ci.lower.robust",
  "rmsea.ci.upper.robust",
  "srmr",
  "aic",
  "bic"
)

# 7.6.2 Extract the same measures for Models 0–4
fit0_uwes9 <- lavaan::fitMeasures(model0_uwes9.fit, fit_indices_uwes9)
fit1_uwes9 <- lavaan::fitMeasures(model1_uwes9.fit, fit_indices_uwes9)
fit2_uwes9 <- lavaan::fitMeasures(model2_uwes9.fit, fit_indices_uwes9)
fit3_uwes9 <- lavaan::fitMeasures(model3_uwes9.fit, fit_indices_uwes9)
fit4_uwes9 <- lavaan::fitMeasures(model4_uwes9.fit, fit_indices_uwes9)

# 7.6.3 Match the comparison rows to the model identifiers
uwes9_fit_comparison <- data.frame(
  Model = c(
    "Model 0: Unidimensional",
    "Model 1: Three-factor correlated",
    "Model 2: Higher-order",
    "Model 3: Vigour/Dedication vs. Absorption",
    "Model 4: Three-factor modified"
  ),
  rbind(fit0_uwes9, fit1_uwes9, fit2_uwes9, fit3_uwes9, fit4_uwes9),
  row.names = NULL,
  check.names = FALSE
)

# 7.6.4 Record convergence and post-estimation checks separately
# The checks flag potential problems without selecting a model.
uwes9_fit_comparison$Converged <- c(
  lavaan::lavInspect(model0_uwes9.fit, "converged"),
  lavaan::lavInspect(model1_uwes9.fit, "converged"),
  lavaan::lavInspect(model2_uwes9.fit, "converged"),
  lavaan::lavInspect(model3_uwes9.fit, "converged"),
  lavaan::lavInspect(model4_uwes9.fit, "converged")
)
uwes9_fit_comparison$Post_Check <- c(
  lavaan::lavInspect(model0_uwes9.fit, "post.check"),
  lavaan::lavInspect(model1_uwes9.fit, "post.check"),
  lavaan::lavInspect(model2_uwes9.fit, "post.check"),
  lavaan::lavInspect(model3_uwes9.fit, "post.check"),
  lavaan::lavInspect(model4_uwes9.fit, "post.check")
)

# 7.6.5 Display the comparison and export the underlying values
print(uwes9_fit_comparison, row.names = FALSE)
readr::write_csv(
  uwes9_fit_comparison,
  file.path(output_dir_07, "26.Step07_UWES9_Model_Comparison.csv"),
  na = "NA"
)
message(
  "UWES-9 CFA results saved in: ",
  normalizePath(output_dir_07, winslash = "/")
)

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 7.7 Estimate Loevinger's scalability coefficients for the UWES-3
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 7.7.1 Retain complete responses on items 1, 3 and 8
# Only these three items determine inclusion in the Mokken analysis.
uwes3_items <- c("uwes_01", "uwes_03", "uwes_08")
uwes3_data <- stats::na.omit(as.data.frame(data[, uwes3_items, drop = FALSE]))

# 7.7.2 Estimate scalability and save the standard errors
utils::capture.output(
  uwes3_mokken <- mokken::coefH(
    X = uwes3_data,
    se = TRUE,
    nice.output = FALSE,
    results = TRUE
  ),
  file = file.path(output_dir_07, "27.Step07_UWES3_Mokken_Report.txt"),
  split = TRUE
)

# 7.7.3 Archive the Mokken result and export coefficient tables
saveRDS(uwes3_mokken, file.path(output_dir_07, "28.Step07_UWES3_Mokken.rds"))
# 7.7.3.1 Report scale H with the source and analysis sample sizes
uwes3_H_scale <- data.frame(
  scale = "UWES-3",
  n_source = nrow(data),
  n_analyzed = nrow(uwes3_data),
  H = as.numeric(uwes3_mokken$H),
  se = as.numeric(uwes3_mokken$se.H)
)
readr::write_csv(
  uwes3_H_scale,
  file.path(output_dir_07, "29.Step07_UWES3_Mokken_Scale.csv"),
  na = "NA"
)
# 7.7.3.2 Pair each item coefficient with its standard error
uwes3_H_items <- data.frame(
  variable = uwes3_items,
  Hi = as.numeric(uwes3_mokken$Hi),
  se = as.numeric(uwes3_mokken$se.Hi),
  row.names = NULL
)
readr::write_csv(
  uwes3_H_items,
  file.path(output_dir_07, "30.Step07_UWES3_Mokken_Items.csv"),
  na = "NA"
)
# 7.7.3.3 Use the upper triangle to report each item pair once
uwes3_pairs <- which(upper.tri(uwes3_mokken$Hij), arr.ind = TRUE)
uwes3_H_pairs <- data.frame(
  item1 = uwes3_items[uwes3_pairs[, 1]],
  item2 = uwes3_items[uwes3_pairs[, 2]],
  Hij = uwes3_mokken$Hij[uwes3_pairs],
  se = uwes3_mokken$se.Hij[uwes3_pairs]
)
readr::write_csv(
  uwes3_H_pairs,
  file.path(output_dir_07, "31.Step07_UWES3_Mokken_Pairs.csv"),
  na = "NA"
)

# 7.7.4 Display scale H and report the output directory
print(uwes3_H_scale, row.names = FALSE)
message(
  "UWES-3 Mokken results saved in: ",
  normalizePath(output_dir_07, winslash = "/")
)

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 7.8 Fit the orthogonal WAMI-10 bifactor model
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 7.8.1 Select all ten items in their stored direction
# Step 02 flags item 3 as reverse-keyed. Step 10 reverses a scoring copy.
wami_cfa_items <- c(
  "wami_01",
  "wami_02",
  "wami_03",
  "wami_04",
  "wami_05",
  "wami_06",
  "wami_07",
  "wami_08",
  "wami_09",
  "wami_10"
)
wami_cfa_data <- data[, wami_cfa_items]

# 7.8.2 Specify one general factor and two specific factors
# The project cites Carrasco et al. (2026), Figure 1 and Table 4,
# for Bi-F2 (DOI 10.1007/s44202-026-00586-x).
model_wami10_bifactor <- '
wami_general =~ wami_01 + wami_02 + wami_03 + wami_04 + wami_05 +
wami_06 + wami_07 + wami_08 + wami_09 + wami_10
wami_self =~ wami_01 + wami_02 + wami_04 + wami_05 + wami_07 + wami_08
wami_world =~ wami_03 + wami_06 + wami_09 + wami_10 '

# 7.8.3 Fit the model with MLR and FIML for missing responses
# Unit factor variances set the scale. All factors are orthogonal.
# The settings record robust ULS as the source study's estimator.
fit_wami10_bifactor <- lavaan::cfa(
  model = model_wami10_bifactor,
  data = wami_cfa_data,
  estimator = "MLR",
  missing = "fiml",
  meanstructure = TRUE,
  std.lv = TRUE,
  orthogonal = TRUE
)

# 7.8.4 Save the fitted object before requiring convergence
saveRDS(
  fit_wami10_bifactor,
  file.path(output_dir_07, "32.Step07_WAMI10_BiF2_Fit.rds")
)
if (!isTRUE(lavaan::lavInspect(fit_wami10_bifactor, "converged"))) {
  stop(
    "WAMI bifactor estimation did not converge; inspect the archived fit.",
    call. = FALSE
  )
}

# 7.8.5 Extract estimates and evaluate the solution
# 7.8.5.1 Request parameter estimates, 95% intervals and R-squared
wami_parameters <- as.data.frame(lavaan::parameterEstimates(
  fit_wami10_bifactor,
  standardized = TRUE,
  ci = TRUE,
  level = 0.95,
  rsquare = TRUE
))
# 7.8.5.2 Obtain 95% intervals for fully standardized estimates
# The standard errors here apply to the std.all solution.
wami_standardized <- as.data.frame(lavaan::standardizedSolution(
  fit_wami10_bifactor,
  type = "std.all",
  ci = TRUE,
  level = 0.95
))
# 7.8.5.3 Separate general loadings from specific loadings
wami_loadings <- wami_standardized[wami_standardized$op == "=~", ]
wami_loadings$component <- ifelse(
  wami_loadings$lhs == "wami_general",
  "General",
  "Specific"
)
rownames(wami_loadings) <- NULL
wami_general_loadings <- wami_loadings[wami_loadings$component == "General", ]
wami_specific_loadings <- wami_loadings[wami_loadings$component == "Specific", ]
rownames(wami_general_loadings) <- NULL
rownames(wami_specific_loadings) <- NULL
# 7.8.5.4 Retain all fit indices and select a subset for reporting
wami_fit_values <- lavaan::fitMeasures(fit_wami10_bifactor)
wami_fit_indices <- data.frame(
  index = names(wami_fit_values),
  value = as.numeric(wami_fit_values)
)
wami_robust_indices <- c(
  "npar",
  "chisq.scaled",
  "df.scaled",
  "pvalue.scaled",
  "cfi.robust",
  "tli.robust",
  "rmsea.robust",
  "rmsea.ci.lower.robust",
  "rmsea.ci.upper.robust",
  "srmr",
  "aic",
  "bic"
)
# 7.8.5.5 Inspect standard errors and the information matrix
wami_parameter_table <- lavaan::parTable(fit_wami10_bifactor)
wami_free_se <- wami_parameter_table$se[wami_parameter_table$free > 0L]
wami_information <- lavaan::lavInspect(fit_wami10_bifactor, "information")
# Symmetrization precedes the eigenvalue check for finite input.
wami_information_eigenvalues <- if (all(is.finite(wami_information))) {
  eigen(
    (wami_information + t(wami_information)) / 2,
    symmetric = TRUE,
    only.values = TRUE
  )$values
} else {
  NA_real_
}
# 7.8.5.6 Record sample counts and indicators of admissibility
# The post-estimation check evaluates solution admissibility.
wami_fit_checks <- data.frame(
  model = "WAMI10_BiF2",
  n_items = length(lavaan::lavNames(fit_wami10_bifactor, "ov")),
  n_input = nrow(wami_cfa_data),
  n_used = lavaan::lavInspect(fit_wami10_bifactor, "ntotal"),
  n_complete = sum(stats::complete.cases(wami_cfa_data)),
  Converged = lavaan::lavInspect(fit_wami10_bifactor, "converged"),
  Post_Check = isTRUE(lavaan::lavInspect(fit_wami10_bifactor, "post.check")),
  Finite_SE = length(wami_free_se) > 0L && all(is.finite(wami_free_se)),
  Information_PD = all(is.finite(wami_information_eigenvalues)) &&
    all(wami_information_eigenvalues > 0),
  Min_Information_Eigenvalue = min(wami_information_eigenvalues),
  Min_Residual_Variance = min(diag(
    lavaan::lavInspect(
      fit_wami10_bifactor,
      "est"
    )$theta
  ))
)
wami_fit_summary <- data.frame(
  wami_fit_checks,
  as.list(wami_fit_values[wami_robust_indices]),
  row.names = NULL,
  check.names = FALSE
)
# 7.8.5.7 Warn if a diagnostic fails after convergence
if (
  !all(unlist(wami_fit_checks[c("Post_Check", "Finite_SE", "Information_PD")]))
) {
  warning(
    "WAMI solution diagnostics require review; no model changes applied.",
    call. = FALSE
  )
}
# 7.8.5.8 Record the model settings, source and software versions
wami_cfa_settings <- list(
  estimator = "MLR",
  missing = "fiml",
  meanstructure = TRUE,
  std.lv = TRUE,
  orthogonal = TRUE,
  parameter_ci_level = 0.95,
  rmsea_ci_level = 0.90,
  item3_direction = "As stored in data; no direction inferred",
  reverse_scoring_applied_step07 = FALSE,
  analysis_role = "Re-estimation of the published Spanish bifactor structure",
  estimator_note = "MLR/FIML; the source study used ULS with robust methods",
  model_source = "Carrasco et al. (2026), Figure 1 and Table 4, Bi-F2",
  model_source_doi = "10.1007/s44202-026-00586-x",
  factor_labels = c(
    MW = "Meaningful Work",
    SP = "Self-perspective",
    WP = "World-perspective"
  ),
  r_version = as.character(getRversion()),
  lavaan_version = as.character(getNamespaceVersion("lavaan"))
)

# 7.8.6 Export the WAMI-10 estimates and diagnostics
# 7.8.6.1 Append loadings, diagnostics and settings to the fit report
utils::capture.output(
  summary(
    fit_wami10_bifactor,
    fit.measures = TRUE,
    standardized = TRUE,
    ci = TRUE,
    rsquare = TRUE
  ),
  file = file.path(output_dir_07, "33.Step07_WAMI10_BiF2_Report.txt"),
  split = TRUE
)
utils::capture.output(
  print(wami_fit_summary, row.names = FALSE),
  print(wami_general_loadings, row.names = FALSE),
  print(wami_specific_loadings, row.names = FALSE),
  print(wami_cfa_settings),
  file = file.path(output_dir_07, "33.Step07_WAMI10_BiF2_Report.txt"),
  append = TRUE,
  split = TRUE
)
# 7.8.6.2 Save the parameter table and fit indices
readr::write_csv(
  wami_parameters,
  file.path(output_dir_07, "34.Step07_WAMI10_BiF2_Parameters.csv"),
  na = "NA"
)
readr::write_csv(
  wami_fit_indices,
  file.path(output_dir_07, "35.Step07_WAMI10_BiF2_Fit_Indices.csv"),
  na = "NA"
)
# 7.8.6.3 Export the standardized solution and its loading subset
readr::write_csv(
  wami_standardized,
  file.path(output_dir_07, "37.Step07_WAMI10_BiF2_Standardized.csv"),
  na = "NA"
)
readr::write_csv(
  wami_loadings,
  file.path(output_dir_07, "38.Step07_WAMI10_BiF2_Loadings.csv"),
  na = "NA"
)
# 7.8.6.4 Archive the model and reporting objects together
wami_cfa <- list(
  models = list(WAMI10_BiF2 = model_wami10_bifactor),
  fits = list(WAMI10_BiF2 = fit_wami10_bifactor),
  fit_indices = wami_fit_summary,
  native_fit_indices = wami_fit_indices,
  parameters = wami_parameters,
  standardized = wami_standardized,
  loadings = wami_loadings,
  general_loadings = wami_general_loadings,
  specific_loadings = wami_specific_loadings,
  checks = wami_fit_checks,
  items = wami_cfa_items,
  settings = wami_cfa_settings
)
saveRDS(
  wami_cfa,
  file.path(output_dir_07, "39.Step07_WAMI10_BiF2_Reporting_Objects.rds")
)

# 7.8.7 Prepare the standardized bifactor diagram
# 7.8.7.1 Build the LISREL representation with no latent regressions
lambdaEst_wami <- lavaan::lavInspect(fit_wami10_bifactor, "est.std")$lambda
psiEst_wami <- lavaan::lavInspect(fit_wami10_bifactor, "est.std")$psi
thetaEst_wami <- lavaan::lavInspect(fit_wami10_bifactor, "est.std")$theta
factors_wami <- lavaan::lavNames(fit_wami10_bifactor, type = "lv")
betaEst_wami <- matrix(
  0,
  nrow = length(factors_wami),
  ncol = length(factors_wami),
  dimnames = list(factors_wami, factors_wami)
)
lisrel_object_wami <- semPlot::lisrelModel(
  LY = lambdaEst_wami,
  BE = betaEst_wami,
  PS = psiEst_wami,
  TE = thetaEst_wami
)
# 7.8.7.2 Match item and factor labels to the loading matrix
# The archived factor key defines MW, SP and WP for meaningful work,
# self-perspective and world-perspective, respectively.
node_names_wami <- c(rownames(lambdaEst_wami), colnames(lambdaEst_wami))
node_labels_wami <- c(
  stats::setNames(wami_cfa_items, wami_cfa_items),
  wami_general = "MW",
  wami_self = "SP",
  wami_world = "WP"
)[node_names_wami]
wami_color_vector <- rep("white", length(node_names_wami))
names(wami_color_vector) <- node_names_wami
# 7.8.7.3 Center items between the general and specific factors
layout_matrix_wami <- matrix(
  c(
    0,
    4.5,
    0,
    3.5,
    0,
    -1.5,
    0,
    2.5,
    0,
    1.5,
    0,
    -2.5,
    0,
    0.5,
    0,
    -0.5,
    0,
    -3.5,
    0,
    -4.5,
    -1.8,
    0,
    1.8,
    2,
    1.8,
    -3
  ),
  byrow = TRUE,
  ncol = 2
)
rownames(layout_matrix_wami) <- c(
  wami_cfa_items,
  "wami_general",
  "wami_self",
  "wami_world"
)
layout_matrix_wami <- layout_matrix_wami[node_names_wami, , drop = FALSE]
# 7.8.7.4 Open a square PDF device for the WAMI diagram
grDevices::cairo_pdf(
  filename = file.path(output_dir_07, "36.Step07_WAMI10_BiF2_Plot.pdf"),
  width = 79.953 / 25.4,
  height = 79.953 / 25.4,
  family = "sans",
  onefile = TRUE
)
tryCatch(
  {
    # 7.8.7.5 Build the diagram before adjusting its edges
    Plot_model_wami <- semPlot::semPaths(
      object = lisrel_object_wami,
      what = "path",
      whatLabels = "std",
      layout = layout_matrix_wami,
      nodeLabels = unname(node_labels_wami),
      style = "lisrel",
      theme = "Borkulo",
      shapeMan = "rectangle",
      shapeLat = "circle",
      node.width = 2.5,
      node.height = 1.0,
      color = wami_color_vector,
      borders = TRUE,
      border.color = "darkblue",
      residuals = FALSE,
      covAtResiduals = FALSE,
      intercepts = FALSE,
      sizeMan = 1.2,
      sizeLat = 1.5,
      edge.width = 1,
      asize = 1.5,
      esize = 1,
      weighted = FALSE,
      edge.label.cex = 0.4,
      edge.label.bg = "white",
      label.cex = 1.0,
      curvePivot = TRUE,
      reorder = FALSE,
      normalize = FALSE,
      edge.color = "darkblue",
      fade = FALSE,
      DoNotPlot = TRUE
    )
    # 7.8.7.6 Identify paths from latent factors to items
    edge_from_wami <- Plot_model_wami$Edgelist$from
    edge_to_wami <- Plot_model_wami$Edgelist$to
    loading_edges_wami <- which(
      edge_from_wami > length(wami_cfa_items) &
        edge_to_wami <= length(wami_cfa_items)
    )
    # 7.8.7.7 Route loadings according to the side of each factor
    factor_x_wami <- layout_matrix_wami[edge_from_wami[loading_edges_wami], 1]
    item_x_wami <- layout_matrix_wami[edge_to_wami[loading_edges_wami], 1]
    Plot_model_wami$graphAttributes$Edges$edgeConnectPoints[
      loading_edges_wami,
      1
    ] <- ifelse(factor_x_wami < item_x_wami, 0.5 * pi, 1.5 * pi)
    Plot_model_wami$graphAttributes$Edges$edgeConnectPoints[
      loading_edges_wami,
      2
    ] <- ifelse(factor_x_wami < item_x_wami, 1.5 * pi, 0.5 * pi)
    # 7.8.7.8 Render the diagram
    plot(Plot_model_wami)
  },
  finally = {
    # The device closes even if diagram preparation or drawing fails.
    grDevices::dev.off()
  }
)

# 7.8.8 Check that all eight WAMI files exist and are nonempty
wami_output_files <- file.path(
  output_dir_07,
  c(
    "32.Step07_WAMI10_BiF2_Fit.rds",
    "33.Step07_WAMI10_BiF2_Report.txt",
    "34.Step07_WAMI10_BiF2_Parameters.csv",
    "35.Step07_WAMI10_BiF2_Fit_Indices.csv",
    "36.Step07_WAMI10_BiF2_Plot.pdf",
    "37.Step07_WAMI10_BiF2_Standardized.csv",
    "38.Step07_WAMI10_BiF2_Loadings.csv",
    "39.Step07_WAMI10_BiF2_Reporting_Objects.rds"
  )
)
stopifnot(
  all(file.exists(wami_output_files)),
  all(file.info(wami_output_files)$size > 0)
)
message(
  "WAMI-10 bifactor CFA results saved in: ",
  normalizePath(output_dir_07, winslash = "/", mustWork = TRUE)
)
