################################################################################
# FUNCTION: load_mappings_object
################################################################################

load_mappings_object <- function(wk_dir, file = "global_mappings_excel.R") {
  # Build the path to the R code directory
  # Assumes R scripts are in a subdirectory called "R"
  r_code_dir <- paste0(wk_dir, "/R")
  
  # Source the R script that defines the global_mappings R6 class
  # This script contains:
  # - MappingRetrieverExcel R6 class definition
  # - load_mappings() function that creates an instance
  # - Excel file reading and parsing logic
  source(file.path(r_code_dir, file))
  
  # Call load_mappings() to create and return the mappings object
  # This reads Excel files from the R code directory containing:
  # - Data source configurations
  # - Species name mappings
  # - Test method standardizations
  # - Country code conversions
  return(load_mappings(r_code_dir))
}

################################################################################
# FUNCTION: load_and_save_dataset
################################################################################

load_and_save_dataset <- function(key_data) {
  
  print(key_data)
  
  # ----- Get Dataset Specific Values from the Mappings
  file_to_load <- global_mappings$get_mapping_value_single(
    "data_source", 
    c("key_data", "key_param"), 
    c(key_data, "file_to_load"), 
    "value"
  )
  
  file_sheet_to_read <- global_mappings$get_mapping_value_single(
    "data_source", 
    c("key_data", "key_param"), 
    c(key_data, "file_sheet_to_read"), 
    "value"
  )
  
  rds_central_folder <- global_mappings$get_mapping_value_single(
    "data_source", 
    c("key_data", "key_param"), 
    c(key_data, "rds_central_folder"), 
    "value"
  )
  
  rds_filename <- global_mappings$get_mapping_value_single(
    "data_source", 
    c("key_data", "key_param"), 
    c(key_data, "rds_filename"), 
    "value"
  )
  
  file_type <- global_mappings$get_mapping_value_single(
    "data_source", 
    c("key_data", "key_param"), 
    c(key_data, "file_type"), 
    "value"
  )
  
  file_to_load <- paste0(file_to_load,".",file_type)
  
  file_type_delim <- global_mappings$get_mapping_value_single(
    "data_source", 
    c("key_data", "key_param"), 
    c(key_data, "file_type_delim"), 
    "value"
  )
  
  skip_rows <- as.integer(global_mappings$get_mapping_value_single(
    "data_source", 
    c("key_data", "key_param"), 
    c(key_data, "skip_rows"), 
    "value"
  ))
  
  # ---- Load File Based on Type ----
  # Use switch() to handle different file types
  # Each case returns a data frame that gets assigned to dt
  dt <- switch(file_type,
    # ---- Excel File (Not Zipped) ----
    "xlsx" = readxl::read_xlsx(
      file.path(local_dir, file_to_load),  # Full path to file
      sheet = file_sheet_to_read,                # Which sheet to read
      skip = skip_rows,                   # Rows to skip at start
      col_types = "text"                   # Read all columns as text (otherwise some read as logical when partially empty)
    ),
    
    # ---- CSV File (Not Zipped) ----
    "csv" = read.csv(
      file.path(local_dir, file_to_load),   # Full path to file
      sep = file_type_delim                     # Delimiter character
    ),
    
    # ---- Excel File (Inside ZIP) ----
    "zip_excel" = readxl::read_xlsx(
      unz(                               # unz() reads from ZIP
        file.path(local_dir, zip_file_to_load),  # ZIP archive path
        file_to_load                              # File inside ZIP
      ),
      sheet = file_sheet_to_read                 # Which sheet to read
    ),
    
    # ---- CSV File (Inside ZIP) ----
    "zip_csv" = read.csv(
      unz(                               # unz() reads from ZIP
        file.path(local_dir, zip_file_to_load),  # ZIP archive path
        file_to_load                              # File inside ZIP
      ),
      sep = file_type_delim                     # Delimiter character
    ),
    
    # ---- Default Case (Unknown Type) ----
    # Returns empty string which will cause an error
    # This catches typos in filetype parameter
    ""
  )
  
  # ---- Standardize Column Names ----
  # Make all column names lowercase and replace spaces with underscores
  # This ensures consistency across different data sources
  # 
  # Why standardize?
  # - Different countries use different conventions
  # - Some use "Sample ID", others "SampleID", others "sample_id"
  # - Standardizing makes code more robust
  # - No more errors like: "Column 'sampleid' not found" when it's actually 'SampleID'
  setnames(
    dt, 
    old = names(dt), 
    new = gsub(" ", "_", tolower(names(dt)))  # Apply transformations
  )
  
  # ---- Convert to data.table ----
  # Ensure we're working with data.table for efficiency
  # If ds is already a data.table, this is a no-op
  # If ds is a data.frame, this converts it
  dt <- as.data.table(dt)
  
  # ---- Save as RDS ----
  # Build full path: <working_directory>/<rds_folder>/<rds_filename>
  # saveRDS() saves the data.table as a compressed RDS file
  # Future sessions can load this instantly with: readRDS("<path>")
  saveRDS(
    dt,
    file = paste0(getwd(), "/", rds_folder, "/", rds_filename)
  )
  
}


################################################################################
# INTERNAL HELPER: .split_list
################################################################################

#' Split Comma-Separated String into Vector
#'
#' Internal helper function to parse comma-separated lists from configuration.
#' Splits on commas and trims whitespace from each element.
#'
#' @param x Character string. Comma-separated values.
#' @return Character vector. Individual values with whitespace removed.
#' @keywords internal
#' @examples
#' .split_list("file1.csv, file2.csv, file3.csv")
#' # Returns: c("file1.csv", "file2.csv", "file3.csv")
.split_list <- function(x) {
  # strsplit() splits on commas
  # unlist() converts list result to vector
  # trimws() removes leading/trailing whitespace from each element
  trimws(unlist(strsplit(x, ",", fixed = TRUE)))
}
