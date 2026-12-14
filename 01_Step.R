#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                              ┏┓┏┳┓┏┓┏┓  ┏                                    #
#                              ┗┓ ┃ ┣ ┃┃  ┃                                    #
#                              ┗┛ ┻ ┗┛┣┛  ┻                                    #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
#                     Figshare data import and provenance                      #
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 1.1 Download and import the original dataset
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 1.1.1 Define the Figshare file identifier
# The associated study is Letona-Ibañez et al. (2021), “Job crafting
# and work engagement: The mediating role of work meaning.”
# https://doi.org/10.3390/ijerph18105383
figshare_file_id <- "46740349"

# 1.1.2 Construct the dataset download URL
data_url <- paste0("https://ndownloader.figshare.com/files/", figshare_file_id)

# 1.1.3 Define the local path for the SPSS file
source_data_file <- file.path(output_dir_01, "1. BaseDatos814.sav")

# 1.1.4 Download the binary file only if the local copy is absent
if (!file.exists(source_data_file)) {
  utils::download.file(data_url, source_data_file, mode = "wb")
}

# 1.1.5 Import the SPSS data with variable and value labels
raw_imported_data <- haven::read_sav(source_data_file)

#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
## 1.2 Archive the imported data and record their provenance
#-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=-=#
# 1.2.1 Preserve the imported object and its attributes in RDS format
saveRDS(
  raw_imported_data,
  file.path(output_dir_01, "2. Step01_Imported_Data_With_SPSS_Labels.rds")
)

# 1.2.2 Export the original columns to CSV and Excel
# Missing values appear as NA in the CSV and as blank cells in Excel.
readr::write_csv(
  raw_imported_data,
  file.path(output_dir_01, "3. Step01_Original_Data.csv"),
  na = "NA"
)
writexl::write_xlsx(
  list(Data = raw_imported_data),
  file.path(output_dir_01, "4. Step01_Original_Data.xlsx")
)

# 1.2.3 Record the file digest, import time and dataset dimensions
# The MD5 digest identifies the local file at the time of import.
source_provenance <- data.frame(
  figshare_file_id = figshare_file_id,
  source_url = data_url,
  source_file = basename(source_data_file),
  md5 = unname(tools::md5sum(source_data_file)),
  imported_utc = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
  participants = nrow(raw_imported_data),
  variables = ncol(raw_imported_data)
)

# 1.2.4 Save and display the provenance record
readr::write_csv(
  source_provenance,
  file.path(output_dir_01, "5. Step01_Source_Provenance.csv")
)
print(source_provenance, row.names = FALSE)
