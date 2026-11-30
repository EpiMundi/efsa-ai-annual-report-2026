################################################################################
# Global Mappings Retriever
# 
# R6 class for managing Excel-based mapping tables used to harmonize AI surveillance
# data across different reporting formats and countries.
#
# Avian Influenza Surveillance Context:
# This script is part of a comprehensive system for monitoring Avian Influenza
# across Europe. AI surveillance is critical for early detection of outbreaks,
# understanding disease dynamics, and implementing effective control measures.
################################################################################

library(R6)
library(yaml)
library(data.table)
library(readxl)

MappingRetrieverExcel <- R6Class("MappingRetrieverExcel",
                                 public = list(
                                   # This list will hold one data.table per sheet from the Excel file.
                                   mappings = NULL,
                                   
                                   # Initialize: reads all sheets from the given Excel file and stores them as data.tables.
                                   initialize = function(xlsx_file) {
                                     sheets <- excel_sheets(xlsx_file)
                                     self$mappings <- lapply(sheets, function(s) {
                                       dt <- as.data.table(read_excel(xlsx_file, sheet = s))
                                       
                                       # Remove non-breaking spaces and trim whitespace in all character columns
                                       char_cols <- names(dt)[sapply(dt, is.character)]
                                       dt[, (char_cols) := lapply(.SD, function(x) gsub("\u00A0", " ", x)), .SDcols = char_cols]
                                       dt[, (char_cols) := lapply(.SD, trimws), .SDcols = char_cols]
                                       
                                       return(dt)
                                       
                                     })
                                     names(self$mappings) <- sheets
                                   },
                                   
                                   # Vectorized lookup method.
                                   # section: the name of the sheet/section in the Excel file (e.g., "SpeciesMapping")
                                   # keys_dt: a data.table of key values (e.g., .SD with columns that start with "key_")
                                   # target_cols: character vector of target column names to return (e.g., c("poultryCategory", "anotherTarget"))
                                   # Returns: a data.table with one row per row in keys_dt, where each target column is the joined mapping result.
                                   get_mapping_values_vectorized = function(section, key_columns, key_values, target_cols=NULL) {
                                     if (!(section %in% names(self$mappings))) {
                                       stop("Section (sheet) not found: ", section)
                                     }
                                     
                                     # Copy the mapping data from the given sheet.
                                     mapping_dt <- self$mappings[[section]]
                                     
                                     # Identify key columns by selecting those that start with "key_".
                                     required_keys <- grep("^key_", names(mapping_dt), value = TRUE)
                                     
                                     # Check that the number of key columns equals the number of key values.
                                     if (length(key_columns) != length(required_keys)) {
                                       stop("The number of key columns must match the number of required key values.", paste0("Number of required keys=",length(required_keys), "provided keys=",length(key_columns)))
                                     }
                                     
                                     if(!all(key_columns %in% names(key_values))){
                                       stop("The Provided key columns in the input data.table/dataframe, are not present")
                                     }
                                     # # Check that keys_dt has these required keys.
                                     # if (!all(required_keys %in% names(keys_dt))) {
                                     #   stop("The keys data.table must have the following columns: ", paste(required_keys, collapse = ", "))
                                     # }
                                     
                                     # Add an index column to key_values so that we can group after the join.
                                     
                                     if (is.null(target_cols)) {
                                       target_cols <- setdiff(names(mapping_dt), required_keys)
                                     }
                                     
                                     keys_dt2 <- key_values
                                     # Rename the provided key columns (by position) to match the mapping table's keys.
                                     # This assumes the order of key_columns matches the order of required_keys.
                                     setnames(keys_dt2, key_columns, required_keys)
                                     keys_dt2[, row_id := .I]
          
                                     #remove any trailing spaces
                                     keys_dt2[, (required_keys)   := lapply(.SD, trimws), .SDcols = required_keys]
                                     mapping_dt[, (required_keys) := lapply(.SD, trimws), .SDcols = required_keys]
                                     
                                     # Set keys on both mapping_dt and keys_dt2.
                                     setkeyv(mapping_dt, required_keys)
                                     setkeyv(keys_dt2, required_keys)

                                     # Join mapping_dt with keys_dt2. Allow cartesian joins if one key row matches multiple mapping rows.
                                     joined <- mapping_dt[keys_dt2, on = required_keys, nomatch = NA, allow.cartesian = TRUE]
                                     
                                    
                                     # Group by the row identifier and collapse target columns into a list (if there are multiple matches).
                                     #result <- joined[, lapply(.SD, function(x) list(x)), by = row_id, .SDcols = target_cols]
                                     
                                     setnames(joined,required_keys,key_columns)
                                     setnames(keys_dt2,required_keys,key_columns)
                                     result <- joined[, .SD,  .SDcols = c(target_cols,"row_id")]
                                     
                                     # Merge back with the original keys_dt2 (ordered by row_id).
                                     #out <- merge(keys_dt2, result, by = "row_id", all.x = TRUE)
                                     #out[, row_id := NULL]
                                     
                                     return(result)
                                   },
                                   
                                   #' Single-Row Lookup with Specified Key Columns and Values
                                   #' This function performs a lookup in the mapping for a given section based on one or more key columns 
                                   #' and their corresponding key values. It returns the target mapping values as a named list.
                                   #'
                                   #' @param section The mapping section (e.g., sheet name) to search in.
                                   #' @param key_columns A character vector of key column names to use for the lookup.
                                   #' @param key_values A vector of key values corresponding to the key_columns.
                                   #' @param target_cols A character vector of target column names to return.
                                   #'
                                   #' @return A named list containing the target values from the first row that matches the keys.
                                   #'         If no match is found, it returns a named list with NA for each target column.
                                   #'
                                   #' @examples
                                   #' \dontrun{
                                   #'   provided_keys <- c("species" = "Duck (as animal)", 
                                   #'                      "purpose" = "Egg production purpose", 
                                   #'                      "prod" = "Not Available")
                                   #'   # Alternatively, provide as vectors:
                                   #'   key_columns <- c("species", "purpose", "prod")
                                   #'   key_values <- c("Duck (as animal)", "Egg production purpose", "Not Available")
                                   #'
                                   #'   result <- mapping_obj$get_mapping_value_single("SpeciesMapping", 
                                   #'                                                    key_columns, 
                                   #'                                                    key_values, 
                                   #'                                                    target_cols = c("poultryCategory", "anotherTarget"))
                                   #'   print(result)
                                   #' }
                                   #'
                                   #' @export
                                   get_mapping_value_single = function(section, key_columns, key_values, target_cols=NULL) {
                                     if (!(section %in% names(self$mappings))) {
                                       stop("Section (sheet) not found: ", section)
                                     }
                                     
                                     mapping_dt <- self$mappings[[section]]
                                     
                                     # Check that the number of key columns equals the number of key values.
                                     if (length(key_columns) != length(key_values)) {
                                       stop("The number of key columns must match the number of key values.")
                                     }
                                     
                                     # Verify that each provided key column exists in the mapping.
                                     if (!all(key_columns %in% names(mapping_dt))) {
                                       stop("The following key columns are missing in the mapping sheet '", section, "': ", 
                                            paste(setdiff(key_columns, names(mapping_dt)), collapse = ", "))
                                     }
                                     # If target_cols is not provided, return all columns not in key_cols.
                                     if (is.null(target_cols)) {
                                       target_cols <- setdiff(names(mapping_dt), key_columns)
                                     }
                                     # Filter mapping_dt by each key column and corresponding key value.
                                     for (i in seq_along(key_columns)) {
                                       mapping_dt <- mapping_dt[get(key_columns[i]) == key_values[i]]
                                     }
                                     
                                     returnType_list <-length(target_cols)>1
                                     if (nrow(mapping_dt) == 0) {
                                       if (returnType_list) {
                                              return  ( (setNames(as.list(rep(NA, length(target_cols))), target_cols)))
                                       } else return  ( unlist(setNames(as.list(rep(NA, length(target_cols))), target_cols)))
                                     } else {
                                       if (returnType_list) return ((as.list(mapping_dt[1, ..target_cols]))) else return (unlist(as.list(mapping_dt[1, ..target_cols])))
                                         
                                     }
                                   },
                                   
                                   # List all mapping sections (sheet names) available.
                                   list_sections = 
                                     function() {
                                     return(names(self$mappings))
                                   },
                                   # List the keys and target columns used in a specific section.
                                   # section: the mapping section (sheet) name.
                                   # Returns: a list with 'keys' and 'target_cols' elements.
                                   list_keys = function(section) {
                                     if (!(section %in% names(self$mappings))) {
                                       stop("Section not found: ", section)
                                     }
                                     #mapping_dt <- copy(self$mappings[[section]])
                                     mapping_dt <- self$mappings[[section]]
                                     # Assume that the first row defines the keys and target columns.
                                     keys <- grep("^key_", names(mapping_dt), value = TRUE)
                                     
                                     return(keys)
                                   },
                                   # Get a dt of mapping used in a specific section.
                                   # section: the mapping section (sheet) name.
                                   # Returns: a data.table of the section mapping.
                                    get_sections_map = function(section) {
                                     if (!(section %in% names(self$mappings))) {
                                       stop("Section not found: ", section)
                                     }
                                     #mapping_dt <- copy(self$mappings[[section]])
                                     mapping_dt <- copy(self$mappings[[section]])
                                     
                                     return(mapping_dt)
                                   },
                                   
                                   # List the keys and target columns used in a specific section.
                                   # section: the mapping section (sheet) name.
                                   # Returns: a list with 'keys' and 'target_cols' elements.
                                   list_keys_and_target_cols = function(section) {
                                     if (!(section %in% names(self$mappings))) {
                                       stop("Section not found: ", section)
                                     }
                                     #mapping_dt <- copy(self$mappings[[section]])
                                     mapping_dt <- self$mappings[[section]]
                                     # Assume that the first row defines the keys and target columns.
                                     keys <- grep("^key_", names(mapping_dt), value = TRUE)
                                     # The target columns are those columns that do not start with "key_".
                                     target_cols <- setdiff(names(mapping_dt), keys)
                                     return(list(keys = keys, target_cols = target_cols))
                                   },
                                   
                                   # List the mappings for a specific section (or all mappings if section is NULL).
                                   list_mappings_by_section = function(section = NULL) {
                                     if (!is.null(section)) {
                                       if (!(section %in% names(self$mappings))) {
                                         stop("Section not found: ", section)
                                       }
                                       return(self$mappings[[section]])
                                     } else {
                                       return(self$mappings)
                                     }
                                   }
                                 )
)

load_mappings <-function(mapping_dir){
  
  # Read in the YAML file that contains parameters.
  # Make sure "params.yml" is in your working directory.
  #all_mappings <- read_yaml(file.path(mapping_dir,"global_mapping.yml"))[[1]]
  if (!exists("global_mappings", envir = .GlobalEnv)) {
    global_mappings <- MappingRetrieverExcel$new(file.path(mapping_dir,"global_mappings.xlsx"))
    assign("global_mappings",global_mappings, envir = .GlobalEnv)
    
  } else {
    global_mappings <- get("global_mappings", envir = .GlobalEnv)
  }
  # Build the global R6 object.
  
  return(global_mappings)
}



# Requires: data.table
# Assumes: your mapping object is a MappingRetrieverExcel instance as in your code.

#' Check mapping coverage for one or more mapping worksheets
#'
#' @param mapping_obj MappingRetrieverExcel instance (already loaded with your Excel)
#' @param sections character vector of sheet/section names to check (targeted worksheets)
#' @param data_dt data.table containing the dataset you want to decorate
#' @param name_strategy one of c("strip_key_prefix","exact","map"):
#'   - "strip_key_prefix": data has columns without "key_" (e.g., species), mapping has "key_species"
#'   - "exact": data uses the same names as mapping (including "key_")
#'   - "map": provide a named character vector `key_name_map` where names are mapping keys (e.g. "key_species")
#'            and values are the corresponding data column names (e.g. "species")
#' @param key_name_map named character vector used when name_strategy == "map"
#' @param ignore_case logical, case-insensitive match (default TRUE)
#' @param trim_ws logical, trim whitespace and normalize NBSP (default TRUE)
#' @param drop_na_keys logical, drop rows where any key is NA/"" before comparing (default TRUE)
#'
#' @return list with:
#'   - per_section: named list of data.tables of missing key combinations (one per section)
#'   - summary: data.table with per-section stats (n_data_keys, n_mapping_keys, n_missing, covered)
#'   - all_covered: TRUE if all sections have full coverage (no missing combos)
check_mapping_coverage <- function(mapping_obj, sections, data_dt,
                                   name_strategy = c("strip_key_prefix","exact","map"),
                                   key_name_map = NULL,
                                   ignore_case = TRUE,
                                   trim_ws = TRUE,
                                   drop_na_keys = TRUE,
                                   dc_col = "dc") {
  stopifnot(data.table::is.data.table(data_dt))
  name_strategy <- match.arg(name_strategy)
  
  if (!dc_col %in% names(data_dt)) {
    stop("The data.table must contain a '", dc_col, "' column.")
  }
  
  norm_char <- function(x) {
    if (!is.character(x)) return(x)
    if (trim_ws) {
      x <- gsub("\u00A0", " ", x, fixed = TRUE)
      x <- trimws(x)
    }
    if (ignore_case) x <- tolower(x)
    x
  }
  
  per_section_missing <- list()
  summary_rows <- list()
  
  for (section in sections) {
    if (!(section %in% mapping_obj$list_sections())) stop("Section not found: ", section)
    
    mapping_dt <- data.table::copy(mapping_obj$get_sections_map(section))
    required_keys <- grep("^key_", names(mapping_dt), value = TRUE)
    if (!length(required_keys)) stop("No key_ columns found in section: ", section)
    
    # Map data columns to mapping keys
    data_key_cols <- switch(
      name_strategy,
      strip_key_prefix = {
        dk <- sub("^key_", "", required_keys)
        missing <- setdiff(dk, names(data_dt))
        if (length(missing)) stop("Data missing key columns for '", section, "': ", paste(missing, collapse = ", "))
        dk
      },
      exact = {
        missing <- setdiff(required_keys, names(data_dt))
        if (length(missing)) stop("Data missing key columns (exact) for '", section, "': ", paste(missing, collapse = ", "))
        required_keys
      },
      map = {
        if (is.null(key_name_map) || !all(required_keys %in% names(key_name_map))) {
          stop("For name_strategy='map', provide key_name_map named by: ", paste(required_keys, collapse = ", "))
        }
        mapped <- unname(key_name_map[required_keys])
        missing <- setdiff(mapped, names(data_dt))
        if (length(missing)) stop("Data missing mapped key columns for '", section, "': ", paste(missing, collapse = ", "))
        mapped
      }
    )
    
    # Build normalized sets; keep dc but don't use it for matching
    data_keys <- data.table::copy(data_dt[, c(dc_col, data_key_cols), with = FALSE])
    data.table::setnames(data_keys, old = data_key_cols, new = required_keys)
    data_keys[, (required_keys) := lapply(.SD, norm_char), .SDcols = required_keys]
    
    mapping_keys <- data.table::copy(mapping_dt[, ..required_keys])
    mapping_keys[, (required_keys) := lapply(.SD, norm_char), .SDcols = required_keys]
    
    # Optionally drop rows with NA/"" in key columns (dc is not considered for dropping)
    if (drop_na_keys) {
      for (cc in required_keys) {
        if (is.character(data_keys[[cc]]))    data_keys[[cc]][data_keys[[cc]] == ""]       <- NA_character_
        if (is.character(mapping_keys[[cc]])) mapping_keys[[cc]][mapping_keys[[cc]] == ""] <- NA_character_
      }
      data_keys    <- data_keys[stats::complete.cases(data_keys[, ..required_keys])]
      mapping_keys <- mapping_keys[stats::complete.cases(mapping_keys[, ..required_keys])]
    }
    
    # Unique by dc + keys for data, by keys for mapping
    data_keys_unique    <- unique(data_keys,    by = c(dc_col, required_keys))
    mapping_keys_unique <- unique(mapping_keys, by = required_keys)
    
    # Anti-join: which data key-combos (per dc) are missing from mapping?
    # Keep dc in the result; match only on the key_ columns
    missing_dt <- data_keys_unique[!mapping_keys_unique, on = required_keys]
    
    # Per-dc counts
    n_data_by_dc <- data_keys_unique[, .(n_data_keys = .N), by = dc_col]
    n_miss_by_dc <- missing_dt[, .(n_missing = .N), by = dc_col]
    
    # Combine counts per dc; mapping size is same across dc
    summary_dc <- merge(n_data_by_dc, n_miss_by_dc, by = dc_col, all.x = TRUE)
    summary_dc[is.na(n_missing), n_missing := 0L]
    summary_dc[, section := section]
    summary_dc[, required_keys := paste(required_keys, collapse = ", ")]
    summary_dc[, n_mapping_keys := nrow(mapping_keys_unique)]
    summary_dc[, covered := (n_missing == 0L)]
    setcolorder(summary_dc, c("section", dc_col, "required_keys", "n_data_keys", "n_mapping_keys", "n_missing", "covered"))
    
    per_section_missing[[section]] <- missing_dt[]
    summary_rows[[section]] <- summary_dc[]
  }
  
  summary_dt <- data.table::rbindlist(summary_rows, use.names = TRUE)
  list(
    per_section = per_section_missing,  # each table includes `dc` + the key_ columns
    summary = summary_dt,               # one row per (section, dc)
    all_covered = all(summary_dt$covered)
  )
}


# for use in code dev... 
refresh_mappings <- function(mapping_dir) {
  global_mappings <- MappingRetrieverExcel$new(file.path(mapping_dir,"global_mappings.xlsx"))
  assign("global_mappings",global_mappings, envir = .GlobalEnv)
}

load_mappings(paste0(getwd(),"/R"))


