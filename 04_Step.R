#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                              ┏┓┏┳┓┏┓┏┓  ┏┓                                   #
#                              ┗┓ ┃ ┣ ┃┃  ┃┃                                   #
#                              ┗┛ ┻ ┗┛┣┛  ┗╋                                   #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                Instrument-level diagnostics for missing data                 #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 4.1 Run Little's test for each full instrument
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 4.1.1 Select all four item sets defined in Step 03
mcar_item_sets <- descriptive_sets[c("JCS", "JCQ", "WAMI", "UWES")]

# 4.1.2 Test the missing completely at random (MCAR) hypothesis
# Each test concerns one instrument. The joint pattern across
# instruments is outside the scope of these tests.
mcar_results <- lapply(mcar_item_sets, function(items) {
  block_data <- as.data.frame(data[, items, drop = FALSE])
  misty::na.test(
    block_data,
    print = "little",
    digits = 3,
    p.digits = 4,
    output = FALSE
  )
})

# 4.1.3 Combine the test statistics by instrument
mcar_summary <- do.call(
  rbind,
  lapply(names(mcar_results), function(name) {
    data.frame(
      instrument = name,
      mcar_results[[name]]$result$little,
      row.names = NULL
    )
  })
)

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 4.2 Report and archive the missingness diagnostics
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 4.2.1 Mirror the printed summary to a text file and the console
utils::capture.output(
  print(mcar_summary, row.names = FALSE),
  file = file.path(
    output_dir_04,
    "1.Step04_Full_Instrument_Little_MCAR_Report.txt"
  ),
  split = TRUE
)

# 4.2.2 Write the summary table to CSV
readr::write_csv(
  mcar_summary,
  file.path(output_dir_04, "2.Step04_Full_Instrument_Little_MCAR_Summary.csv"),
  na = "NA"
)

# 4.2.3 Save the item sets, test objects and summary together
saveRDS(
  list(
    item_sets = mcar_item_sets,
    results = mcar_results,
    summary = mcar_summary
  ),
  file.path(output_dir_04, "3.Step04_Full_Instrument_Little_MCAR.rds")
)
