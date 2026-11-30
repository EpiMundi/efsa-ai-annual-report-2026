# Script loading anonymised data to run analysis to create rds data  for the anlaysis script to run

# Define the datasets available in the shared anonymised environment
shared_anonymised_data <- c("sentinel", "ohs", "aidc", "pop", "adis_birds", "adis_mammals", "pop_wb_records", "pop_wb_events")

# Function to verify presence, convert xlsx to rds, and load into the environment
load_and_convert_xlsx <- function(dataset_name) {
  xlsx_path <- paste0(local_dir, "/", dataset_name, ".xlsx")
  rds_path <- paste0(rds_folder, "/", dataset_name, ".rds")
  
  if (file.exists(xlsx_path)) {
    # Read the anonymised data from the downloaded Excel file
    data_obj <- read_excel(xlsx_path, guess_max = 20000000)
    
    # Save as RDS so existing cleaning scripts can run without modification
    saveRDS(data_obj, rds_path)
    
    # Assign the dataset to the global environment
    assign(dataset_name, data_obj, envir = .GlobalEnv)
    message(paste("Successfully loaded and converted to RDS:", dataset_name))
  } else {
    warning(paste("Excel file missing. Expected anonymised data at:", xlsx_path))
  }
}

# Execute loading process
lapply(shared_anonymised_data, load_and_convert_xlsx)