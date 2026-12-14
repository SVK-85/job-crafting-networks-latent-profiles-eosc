#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                                  ┏┓┏┳┓┏┓┏┓  ┓┓                               #
#                                  ┗┓ ┃ ┣ ┃┃  ┃┃                               #
#                                  ┗┛ ┻ ┗┛┣┛  ┻┻                               #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#           Zero-order Pearson correlations between observed scores            #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 11.1 Estimate Pearson correlations among the nine Step 10 scores
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# Each pair uses its available cases and a 95% confidence interval.
# The tests use no adjustment for multiple comparisons.
jc12_correlations <- psych::corr.test(
  jc11_scores,
  use = "pairwise",
  method = "pearson",
  adjust = "none",
  alpha = 0.05,
  ci = TRUE,
  minlength = 20
)

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 11.2 Report the correlations and sample sizes by score pair
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 11.2.1 Retain the pair labels from the confidence interval table
jc12_table <- tibble::rownames_to_column(jc12_correlations$ci, var = "pair")

# 11.2.2 Count joint observations and match them by matrix position
# This assumes the interval rows follow lower-triangle order.
jc12_n <- psych::pairwiseCount(jc11_scores)
jc12_table$n <- jc12_n[lower.tri(jc12_correlations$r)]

# 11.2.3 Export and display the pairwise results
readr::write_csv(
  jc12_table,
  file.path(output_dir_11, "1.Step11_Zero_Order_Pearson_Correlations.csv"),
  na = "NA"
)
print(jc12_table)
