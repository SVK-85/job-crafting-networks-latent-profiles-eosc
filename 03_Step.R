#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                              ┏┓┏┳┓┏┓┏┓  ┏┓                                   #
#                              ┗┓ ┃ ┣ ┃┃   ┫                                   #
#                              ┗┛ ┻ ┗┛┣┛  ┗┛                                   #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#         Response validation, missingness and descriptive statistics          #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 3.1 Check responses against the registered categories
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 3.1.1 Reload the Step 02 data and registry before counting changes
data <- readRDS(file.path(output_dir_02, "2.Step02_Analysis_Dataset.rds"))
variable_registry <- readRDS(file.path(
  output_dir_02,
  "6.Step02_Variable_Registry.rds"
))$variable_registry

# 3.1.2 Record missing values before validation
missing_before <- misty::na.descript(
  data,
  output = FALSE
)$result$L1$table.miss.l1

# 3.1.3 Recode invalid responses and count changes by variable
cleaning_report <- list()
for (block in variable_registry) {
  # 3.1.3.1 Use explicit ranges or the codes associated with value labels
  # The ID and age fields have no registered category restrictions.
  allowed <- block$allowed_values %||% unname(block$value_labels)
  for (variable in unname(block$variable_labels)) {
    values <- data[[variable]]
    invalid <- rep(FALSE, length(values))
    # 3.1.3.2 Flag only observed responses outside the allowed set
    if (!is.null(allowed)) {
      invalid <- !is.na(values) & !(values %in% allowed)
    }
    values[invalid] <- NA
    data[[variable]] <- values
    # 3.1.3.3 Record prior missingness separately from newly missing values
    cleaning_report[[variable]] <- data.frame(
      variable = variable,
      n_total = length(values),
      categories_checked = !is.null(allowed),
      n_missing_before = missing_before$nNA[
        match(variable, missing_before$Var)
      ],
      n_invalid_to_na = sum(invalid)
    )
  }
}

# 3.1.4 Combine the variable audits and match post-cleaning counts
cleaning_report <- do.call(rbind, cleaning_report)
rownames(cleaning_report) <- NULL
missing_after <- misty::na.descript(
  data,
  output = FALSE
)$result$L1$table.miss.l1
missing_index <- match(cleaning_report$variable, missing_after$Var)
cleaning_report$n_missing_after <- missing_after$nNA[missing_index]
cleaning_report$missing_percent <- missing_after$pNA[missing_index]

# 3.1.5 Export the audit with missing percentages after recoding
readr::write_csv(
  cleaning_report,
  file.path(output_dir_03, "1.Step03_Cleaning_and_Missing.csv"),
  na = "NA"
)

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 3.2 Archive the cleaned data for subsequent analyses
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 3.2.1 Preserve column attributes and row order in the RDS file
saveRDS(data, file.path(output_dir_03, "2.Step03_Analysis_Dataset.rds"))

# 3.2.2 Write a tabular copy with explicit NA markers
readr::write_csv(
  data,
  file.path(output_dir_03, "3.Step03_Analysis_Dataset.csv"),
  na = "NA"
)

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 3.3 Summarize item responses and participant age
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 3.3.1 Group the full item sets by instrument and retain age separately
descriptive_sets <- list(
  JCS = unname(variable_registry[["VAR4"]]$variable_labels),
  JCQ = unname(variable_registry[["VAR5"]]$variable_labels),
  WAMI = unname(variable_registry[["VAR6"]]$variable_labels),
  UWES = unname(variable_registry[["VAR7"]]$variable_labels),
  Age = "Age"
)

# 3.3.2 Describe each group and track response completeness
descriptive_participants <- list()
for (group in names(descriptive_sets)) {
  values <- as.data.frame(data[, descriptive_sets[[group]], drop = FALSE])
  # 3.3.2.1 Select age explicitly for the single-column group
  missing <- if (group == "Age") {
    misty::na.descript(values, Age, output = FALSE)$result$L1
  } else {
    misty::na.descript(values, output = FALSE)$result$L1
  }
  # 3.3.2.2 Compute descriptive statistics from available responses
  descriptives <- as.data.frame(psych::describe(values, na.rm = TRUE))
  descriptives <- data.frame(
    variable = rownames(descriptives),
    descriptives,
    row.names = NULL
  )
  descriptives$vars <- NULL
  # 3.3.2.3 Match missing counts and percentages by variable name
  missing_index <- match(descriptives$variable, missing$table.miss.l1$Var)
  descriptives$n_missing <- missing$table.miss.l1$nNA[missing_index]
  descriptives$missing_percent <- missing$table.miss.l1$pNA[missing_index]
  # 3.3.2.4 Write one table per group in descriptive set order
  readr::write_csv(
    descriptives,
    file.path(
      output_dir_03,
      paste0(
        match(group, names(descriptive_sets)) + 3L,
        ".Step03_",
        group,
        "_Descriptives.csv"
      )
    ),
    na = "NA"
  )
  # 3.3.2.5 Count incomplete cases and the subset missing all values
  # The overall missing percentage uses cells as the denominator.
  descriptive_participants[[group]] <- data.frame(
    group = group,
    n_variables = missing$no.var.l1,
    n_total = missing$no.cases.l1,
    n_complete = missing$no.complete.l1,
    n_with_missing = missing$no.incomplete.l1,
    n_all_missing = sum(rowSums(!is.na(values)) == 0),
    n_missing_cells = missing$no.missing.values.l1,
    missing_percent = missing$perc.missing.values.l1
  )
}

# 3.3.3 Combine, export and display the group summaries
descriptive_participants <- do.call(rbind, descriptive_participants)
rownames(descriptive_participants) <- NULL
readr::write_csv(
  descriptive_participants,
  file.path(output_dir_03, "9.Step03_Descriptive_Participants.csv"),
  na = "NA"
)
print(descriptive_participants, row.names = FALSE)

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 3.4 Summarize gender and education after cleaning
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 3.4.1 Count responses in the order of the registered categories
sociodemographic_frequencies <- list()
for (block in variable_registry[c("VAR2", "VAR3")]) {
  variable <- unname(block$variable_labels)
  values <- data[[variable]]
  # 3.4.1.1 Use the full set of codes as factor levels
  codes <- unname(block$value_labels)
  counts <- misty::freq(factor(values, levels = codes), output = FALSE)$result
  # 3.4.1.2 Report percentages for all cases and for valid responses
  frequencies <- data.frame(
    variable = variable,
    code = c(codes, NA_real_),
    category = c(names(block$value_labels), "Missing"),
    n = counts$Freq,
    percent_total = counts$Perc,
    percent_valid = counts$V.Perc
  )
  sociodemographic_frequencies[[variable]] <- frequencies
}

# 3.4.2 Export both frequency tables in long format
sociodemographic_frequencies <- do.call(rbind, sociodemographic_frequencies)
rownames(sociodemographic_frequencies) <- NULL
readr::write_csv(
  sociodemographic_frequencies,
  file.path(output_dir_03, "10.Step03_Sociodemographic_Frequencies.csv"),
  na = "NA"
)
