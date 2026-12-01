################################################################################
# MAIN FILE FOR LOADING LIBRARIES AND RUNNIG OTHER SCRIPTS

# PURPOSE: This is the master script that coordinates loading all surveillance 
#        data from various sources, cleaning and saving them as RDS files for analysis.

# This script processes several datasets:
# 1. One Health data
# 2. SENTINEL data
# 3. Wild bird population data
# 4. AIDC laboratory data
# 5. Poultry population data
# 5. ADIS/WAHIS cleaned data


# Created by: Camille Delavenne and Sara Sequeira from EpiMundi, participation of Anne Meyer 
# Specific credit to Kenneth Mulligan who coded the load function 

################################################################################

# LIBRARIES
library(readxl)         # For reading Excel files
library(writexl)         # For reading Excel files
library(data.table)     # For efficient data manipulation
library(purrr)          # For functional programming utilities
library(stringr)        # For string manipulation
library(flextable)      # For table visualisation
library(ggplot2)        # Data visualization for temporal trends and distributions
library(dplyr)          # Data transformation and summarization operations
library(sf)             # Spatial features handling for NUTS3 geographic data
library(scales)         # Scale functions for visualization formatting
library(RColorBrewer)   # Color palettes for choropleth maps
library(cowplot)        # Combining multiple plots into compound figures
library(classInt)       # Classification intervals for choropleth maps (Jenks natural breaks)
library(tidyr)          # Other data manipulation tools
library(ggspatial)      # Ggplot text spatial tools
library (ggtext)        # Ggplot figure annotation
library(shadowtext)     # Ggplot colors
library (lubridate)     # Date management 
library(patchwork)      # Combine and align plots
library(ggh4x)          # More facet options
library(digest)         # Anonnymisation
# devtools::install_github("davidsjoberg/ggsankey")  #  pak::pak("user/repo")
library(ggsankey)       # For Sankey diagrams, ggalluvial is too restrictive
library(treemapify)     # Tree map tool
library (bookdown)      # Creation of report
library (markdown)      # CReation of report
library(rmarkdown)      # CReation of report 


# Determine the directory paths
r_code_dir <- paste0(getwd(), "/R") # directory for R code
local_dir <- "data" # directory for raw data in original format
rds_folder <- "rds" # directory for raw data in RDS format
clean_folder <- "clean_data" # directory for cleaned data in RDS format
figure_folder <- "figures" # directory for the figures produced
figure_list <- list() # storage list for the figures

if (!dir.exists(rds_folder)) {
  dir.create(rds_folder, recursive = TRUE, showWarnings = FALSE)
}

if (!dir.exists(clean_folder)) {
  dir.create(clean_folder, recursive = TRUE, showWarnings = FALSE)
}

if (!dir.exists(figure_folder)) {
  dir.create(figure_folder, recursive = TRUE, showWarnings = FALSE)
}

# Load helper functions for:
# - Loading downloaded files into R
# - Saving as RDS format
source(file.path(r_code_dir, "load_functions.R"))



# Load the reference tables
country_reference_table <- read.csv("references/country_reference_table.csv", encoding="UTF-8")
country_code_reference_table <- read.csv("references/country_code_reference_table.csv", encoding="UTF-8")
ssd2_species_reference_table <- read.csv("references/ssd2_species_reference_table.csv", encoding="UTF-8")
sentinel_species_reference_table <- read.csv("references/sentinel_species_reference_table.csv", encoding="UTF-8")
method_reference_table <- read.csv("references/method_reference_table.csv")
matrix_reference_table <- read.csv("references/matrix_reference_table.csv")
pathogen_reference_table <- read.csv("references/pathogen_reference_table.csv")
poultry_category_reference_table <- read.csv("references/poultry_category_reference_table.csv")
prog_info_reference_table <- read.csv("references/prog_info_reference_table.csv")
target_group_reference_table <- read.csv("references/target_group_reference_table.csv")
subtype_wb_event_grouping <- read.csv("references/subtype_event_grouping.csv", encoding="UTF-8")
sentinel_node_reference_table <- read.csv("references/sentinel_node_reference_table.csv", encoding="UTF-8")
EFSA_target_list_group1 <- read.csv("references/EFSA_target_list_group1.csv")
ADIS_poultry_category <- read.csv("references/adis_poultry_category.csv")

# Year for which data is analysed
analysis_year <- 2025

# Load and save as RDS each raw data object
# Load the global mappings object
# This contains all configuration parameters including:
# - File names and formats
# - Column mappings and data standards
# Using mappings allows us to update configuration without changing code
#  global_mappings <- load_mappings_object(getwd())
#  key_data <- c("pop","sentinel","ohs","aidc","adis_birds","adis_mammals", "pop_wb_records", "pop_wb_events")
#  lapply(key_data,load_and_save_dataset)
#  rm(key_data)
# # # 
# # # # Script to anonymise the data
#   source("R/anonymise.R")

# Script loading anonymised data to run analysis
source("R/create_rds.R")

# Clean and aggregate domestic and wild data separately in each dataset, then combine into 2 datasets for analysis
source("R/clean_data_aidc.R")
source("R/clean_data_ohs.R")
source("R/clean_data_sentinel.R")

# Combine bird and mammal outbreak data (ADIS/WAHIS) and save
source("R/clean_data_adis.R")

# Prepare wildbird population data
source("R/clean_data_wb_pop.R")

# Summarize the population data and save
source("R/clean_data_pop.R")




# Wild animal data is aggregated at animal (or pool) level
set1 <- readRDS("clean_data/aidc_wild_aggregated_events.rds")
set1$data_source <- "AIDC"
set2 <- readRDS("clean_data/ohs_wild_aggregated_events.rds")
set2$data_source <- "OHS"
set3 <- readRDS("clean_data/sentinel_wild_aggregated_events.rds")
set3$data_source <- "Sentinel"

wild_data <- set1 |>
  bind_rows(set2) |>
  bind_rows(set3) |>
  mutate(n_tests=n_tests_sero+n_tests_viro,
         sampling_event_id=paste0(data_source,"/",sampling_event_id)
  )

table(wild_data$data_source)

saveRDS(wild_data, file = paste0("clean_data/", "all_wild_data.rds"))

# Domestic animal data is aggregated at establishment / date / poultry category level
set1 <- readRDS("clean_data/aidc_domestic_aggregated_events.rds")
set1$data_source <- "AIDC"
set2 <- readRDS("clean_data/ohs_domestic_aggregated_events.rds")
set2$data_source <- "OHS"

domestic_data <- set1 |>
  bind_rows(set2) 

table(domestic_data$data_source)

saveRDS(domestic_data, file = paste0("clean_data/", "all_domestic_data.rds"))

file.remove("clean_data/aidc_domestic_aggregated_events.rds")
file.remove("clean_data/ohs_domestic_aggregated_events.rds")
file.remove("clean_data/aidc_wild_aggregated_events.rds")
file.remove("clean_data/ohs_wild_aggregated_events.rds")
file.remove("clean_data/sentinel_wild_aggregated_events.rds")

# Clean up
rm(set1,set2,set3)

# Creating visualisations
## Data files
wild_data <- readRDS("clean_data/all_wild_data.rds")
domestic_data <- readRDS("clean_data/all_domestic_data.rds")
pop_data <- readRDS("clean_data/poultry_population_data.rds")
adis_data <- readRDS("clean_data/adis_combined_data.rds") 
wild_bird_pop_data <- readRDS("clean_data/wb_pop_data.rds")

wild_data <- wild_data |> left_join ((EFSA_target_list_group1 |> 
                                        mutate (Scientific.name = str_trim (Scientific.name)) |> 
                                        select (Scientific.name , Group) |>  
                                        unique ()), by = c ("scientific_name" = "Scientific.name")) |> rename ("target_list_group"="Group")

domestic_reporting_countries <- unique(domestic_data$country_code)
wild_reporting_countries <- unique(wild_data$country_code)
mammal_domestic_reporting_countries <- unique(domestic_data$country_code[grepl("mammals", domestic_data$species_type, ignore.case = TRUE)])
mammal_wild_reporting_countries <- unique(wild_data$country_code[grepl("mammals", wild_data$species_type, ignore.case = TRUE)])
mammal_reporting_countries <- unique(c(mammal_domestic_reporting_countries, mammal_wild_reporting_countries))
data_reporting_countries <- unique(c(domestic_reporting_countries, wild_reporting_countries))
pop_reporting_countries <- unique(pop_data$country_code)

setdiff(data_reporting_countries,pop_reporting_countries)
setdiff(pop_reporting_countries,data_reporting_countries)
# Also note that UA and GE are reporting only wild data, no domestic data
setdiff(wild_reporting_countries,domestic_reporting_countries)

## Mapping files
countries0 <- st_read(dsn=paste0("shapefiles/CNTR_RG_10M_2024_4326.shp"))
Nuts3 <- st_read(dsn=paste0("shapefiles/NUTS_RG_10M_2024_4326.shp"), layer ="NUTS_RG_10M_2024_4326")
Nuts3UK <- st_read(dsn=paste0("shapefiles/NUTS_RG_10M_2021_4326.shp"), layer ="NUTS_RG_10M_2021_4326")

### Definition geographical level used in figures
Nuts0 <- subset(Nuts3, LEVL_CODE == 0)
Nuts2 <- subset(Nuts3, LEVL_CODE == 2)
Nuts3 <- subset(Nuts3, LEVL_CODE == 3)

### Specific Kosovo delimitations
kosovo <- subset(Nuts0, CNTR_CODE == "XK" )

### Extracting Northern Ireland polygons and adding them to shapefiles (level 2 not required)
Nuts0UK <- subset(Nuts3UK, LEVL_CODE == 1  & NUTS_ID == "UKN")
Nuts3UK <- subset(Nuts3UK, LEVL_CODE == 3 & str_starts(NUTS_ID, "UKN" ))
Nuts0 <- bind_rows(Nuts0 , Nuts0UK)
Nuts3 <- bind_rows(Nuts3 , Nuts3UK)

# Keep only nuts of submitting countries
nuts0 <- Nuts0[Nuts0$CNTR_CODE %in% data_reporting_countries, ] 
nuts2 <- Nuts2[Nuts2$CNTR_CODE %in% data_reporting_countries, ]
nuts3 <- Nuts3[Nuts3$CNTR_CODE %in% data_reporting_countries, ]
nuts3$areaSqkm <- as.numeric(st_area(nuts3)*1e-6)

## Color palettes
### Species type 
species_type_palette <- c(
  "Wild birds"= "#149BED",
  "Domestic birds"= "#f6b9f5",
  "Mammals"= "#2a8b38"
)

### Programme funding 
surveillance_program_fund_palette <- c(
  "EU fully funded"="#0C5BB0",
  "EU co-funded"="#149BED",
  "EU not funded"="#FEC10B",
  "National programme"="#f1ded2",
  "Industry/Private"="#FA6B09",
  "SENTINEL"="#EC579A",
  "One Health"="#3db9a4",
  "Mixed EU and others"="#734ab2",
  "Missing information"="grey"
)


  # new colors (delete after)
density_map_palette <- c(
  "#fff582",
  "#fbcb4d",
  "#f99e21",
  "#f56903",
  "#ee0011",
  "#e9e9e9"
)


#### Sampling 
#all
sampling_map_palette <- c(
  "grey",  # for no sampling
  "#fff582",
  "#e1bf63",
  "#bd8d4a",
  "#955f34",
  "#6a3520",
  "#e9e9e9"
)

#sampling_map_palette_sero 

sampling_map_palette_sero <- c(
  "grey",  # for no sampling
  "#fff582",
  "#ffb56f",
  "#ff7883",
  "#d051a1",
  "#734ab2",
  "#e9e9e9"
)


#sampling_map_palette_viro
sampling_map_palette_viro <- c(
  "grey",  # for no sampling
  "#fff582",
  "#fec05e",
  "#f58951",
  "#e05054",
  "#BE005D",
  "#e9e9e9"
)


#### Positive (green gradient)
positive_map_palette <- c(
  "grey",  # for no sampling
  "#fff582",
  "#7edf86",
  "#00bcab",
  "#008fc4",
  "#0c5bb0",
  "#e9e9e9"  
)

#### HPAI positive (orange gradient)
hpai_map_palette <- c(
  "grey",  # for no sampling
  "#fff582",
  "#cbdb69",
  "#97c154",
  "#64a644",
  "#2A8B38",
  "#e9e9e9" 
)

### non-HPAI positive (blue gradient)
nhpai_map_palette <- c(
  "grey",  # for no sampling
  "#fff582",
  "#97ee8f",
  "#00dbbb",
  "#00bfe4",
  "#149bed",
  "#e9e9e9"  
)

### Surveillance stream

surveillance_activity_palette <- c(
"Planned"= "#3db9a4",
"Suspicion"="#002fa7",
"Outbreak-related"="#EC579A",
"Mixed"="#849bd8",
"Undefined" = "#e9e9e9"
)

### Surveillance type - for wild animals
surveillance_type_palette <- c(
  "Active" = "#3db9a4",
  #"Active - Passive" ="grey",
  "Passive" = "#002fa7",
  "SENTINEL"="#be005d",
  "Serology-only" = "#849bd8"
)


### Analysis type (methodology)
analysis_type_palette <- c(
  "Serology and virology" = "#149BED",
  "Serology" = "#849bd8",
  "Virology"= "#002fa7"
)

### Serology identification 
sero_results_palette <- c(
"H5" = "#FA6B09",
"H7" = "#3db9a4",
"H5 and H7" = "#f1ded2",
"Non-H5 or non-H7\nor unknown" = "#cae5ff",
"Non-H5 and non-H7" = "#FEC10B"
)

### Viral identification
viro_results_palette <- c(
  "HPAIV (H5N1)" = "#EE0011",
  "HPAIV (H5 or Hx)"="#FA6B09", 
  "LPAIV (all subtypes)"="#FEC10B",
  "A(non-H5, non-H7)"="#cae5ff",
  "A(H5)"="#002fa7",
  "A(Hx)"="grey"
)

### Color wild bird categories
wb_categories_palette <- c(
  "Colony-breeding seabirds" = "#2a8b38" ,
  "Waterfowl"= "#149BED",
  "Raptors"= "#FA6B09",
  "Others<sup>a</sup>" = "#849bd8",
  "Unspecified" = "#e9e9e9"
)

### Color sentinel nodes
sentinel_nodes_palette <- c(
  "Gulf of Finland" = "#cae5ff",
  "Southern Baltic Sea" = "#149BED",
  "Western Black Sea" = "#002fa7",
  "Eastern Black Sea" = "#849bd8",
  "Wadden sea" = "#be005d",
  "Lake Constance" = "#3db9a4",
  "Camargue" = "#f6b9f5",
  "Veneto regions" ="#734ab2",
  "Gulf of Cadiz" ="#EC579A",
  "All nodes" = "black")

levels_factor_sentinel_nodes<- c(  "Gulf of Finland","Southern Baltic Sea", "Western Black Sea", "Eastern Black Sea", "Wadden sea", "Lake Constance","Camargue","Veneto regions","Gulf of Cadiz")
### Other common variables
levels_factor_month <- c("Jan","Feb","Mar","Apr","May","Jun","Jul","Aug","Sep","Oct","Nov","Dec")
levels_factor_country_type <- c("EU","Non-EU")
levels_factor_country_type_all <- c("EU","Non-EU","All")
levels_factor_surveillance_activity <- c("Planned","Suspicion","Outbreak-related","Mixed", "Undefined")
levels_factor_surveillance_type <- c("Active","SENTINEL","Serology-only", "Passive") #for wild birds
levels_factor_sero_subtype <- c("H5","H7","H5 and H7","Non-H5 and non-H7","Non-H5 or non-H7\nor unknown")
levels_factor_analysis_type <- c("Serology","Virology","Serology and virology")
levels_factor_viro_subtype <- c( "HPAIV (H5N1)", "HPAIV (H5 or Hx)","LPAIV (all subtypes)","A(non-H5, non-H7)","A(H5)",  "A(Hx)")
levels_factor_poultry_group <- c("Broilers", "Breeding chickens", "Laying hens", "Game galliformes", "Unknown galliformes",
                                 "Fattening ducks and geese", "Breeding ducks and geese", "Foie gras ducks and geese",
                                 "Game waterfowl", "Unknown waterfowl","Fattening turkeys", "Breeding turkeys",
                                 "Growers all species", "For own consumption", "Others<sup>a</sup>")
levels_factor_poultry_group_markdown <- c( "Broilers", "Breeding chickens", "Laying hens", "Game<br>galliformes", "Unknown<br>galliformes",
                                           "Fattening<br>ducks and geese", "Breeding<br>ducks and geese", "Foie gras<br>ducks and geese", 
                                           "Game<br>waterfowl", "Unknown<br>waterfowl","Fattening turkeys", "Breeding turkeys", 
                                           "Growers<br>all species", "For own<br>consumption", "Others<sup>a</sup>")
levels_factor_species_group<- c( "Colony-breeding seabirds", "Raptors","Others<sup>a</sup>","Waterfowl", "Unspecified")
levels_factor_sentinel_nodes<- c(  "Gulf of Finland","Southern Baltic Sea", "Western Black Sea", "Eastern Black Sea", "Wadden sea", "Lake Constance","Camargue","Veneto regions","Gulf of Cadiz")

dark_nodes <- c("Wadden sea", "Western Black Sea", "Veneto regions", "Suspicion",  "Passive",  "Virology", "AIV detected", "A(H5N2)") 

## Formatting the scale
format_big_efsa <- function(x) {
  ifelse(abs(x) >= 10000,
         format(x, big.mark = ",", scientific = FALSE, trim = TRUE),
         as.character(x))
}

## Figure
source("R/figure_1.R") #overview
source("R/figure_2.R") #overview

source("R/table_1.R") #domestic pop
source("R/map_1.R") #domestic pop
source("R/table_2.R") #domestic sampling
source("R/figure_3.R") #domestic sampling
source("R/figure_4.R") #domestic sampling
source("R/map_2.R") #domestic sampling
source("R/figure_5.R") #domestic sampling results
source("R/figure_6.R") #domestic sampling results sero
source("R/figure_7.R") #domestic sampling results sero
source("R/map_3.R") #domestic sampling results sero
source("R/figure_8.R") #domestic sampling results  sero
source("R/figure_9.R") #domestic sampling results viro
source("R/map_4.R") #domestic sampling results viro
source("R/figure_10.R")  #domestic sampling results viro
source("R/figure_11.R") #domestic sampling results viro
source("R/map_5.R") #domestic outbreaks
source("R/figure_map5.R") #domestic outbreaks

source("R/map_6.R") #wild bird pop 
source("R/table_3.R") #wild bird sampling
source("R/figure_12.R") #wild bird sampling
source("R/figure_13.R") #wild bird sampling
source("R/figure_14.R") #wild bird sampling results
source("R/map_7.R") #wild bird sampling results
source("R/table_3_hpai_animals.R") #wild bird sampling results HP
source("R/map_8.R") #wild bird sampling results HP
source("R/figure_15.R") #wild bird sampling results HP
source("R/figure_16.R") #wild bird sampling results HP
source("R/map_9.R") #wild bird sampling results LP
source("R/figure_17.R") #wild bird sampling results LP
source("R/figure_18.R") #wild bird sampling results senti
source("R/figure_19.R") #wild bird sampling results senti
source("R/figure_20.R") #wild bird sampling results senti
source("R/map_10.R") #wild bird outbreaks
source("R/figure_map10.R") #wild bird outbreaks

source("R/table_4.R") #mammal sampling
source("R/figure_21.R") #mammal sampling
source("R/figure_22.R") #mammal sampling
source("R/map_11.R") #mammal sampling
source("R/figure_23.R") #mammal sampling results 
source("R/map_12.R") #mammal sampling results sero
source("R/figure_24.R") #mammal sampling results sero
source("R/figure_25.R") #mammal sampling results sero
source("R/table_4_hpai_animals.R") #mammal sampling results HP
source("R/map_13.R") #mammal sampling results viro
source("R/figure_26.R") #mammal sampling results viro
source("R/figure_27.R") #mammal sampling results  viro
source("R/map_14.R") #mammal outbreaks
source("R/figure_map14.R") #mammal outbreaks

source("R/figure_1_annexes.R") # overview
source("R/figure_2_annexes.R") # overview
source("R/figure_3_annex.R") #domestic sampling
source("R/figure_4_annex.R") #domestic sampling
source("R/figure_5_annex.R") #domestic sampling

source("R/figure_20_annexes.R") #Sentinel result for AIV detections in wild bird species (pathotype not HPAI)
source("R/table_5_annexes.R") #domestic birds outbreak-surveillance data comparison - not use in the report (only for internal checks; do not consider the total)
source("R/table_6_annexes.R") #wild birds outbreak-surveillance data comparison - not use in the report (only for internal checks; do not consider the total)
source("R/table_7_annexes.R") #mammals outbreak-surveillance data comparison - not use in the report (only for internal checks; do not consider the total)

# Write report ----------------------------------------------------
rmarkdown::render(file.path("Write_report.Rmd"),
                  output_file=(paste0("Output/HPAISurveillanceReport",Sys.Date(),".docx")) ) #

