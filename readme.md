# Avian Influenza Surveillance Data Analysis Pipeline

## Objectives
This repository contains the R scripts used to process, analyse, and report on Avian Influenza (AI) surveillance data across European countries for the 2025 reporting year. The pipeline integrates data from multiple sources—Avian Influenza Data Collection (AIDC), One Health Surveillance (OHS), SENTINEL surveillance data, wild bird observation data (EBP), poultry population data, and ADIS/WAHIS-WOAH outbreak data. 

The scripts perform data cleaning, spatial and temporal aggregation, and generate a comprehensive suite of figures, maps, tables, and an automated RMarkdown report.

**Note:** The data provided alongside this repository in the open data repository has been safely anonymised (coordinates rounded, sensitive identifiers hashed). The pipeline is configured to ingest this anonymised data directly.

---

## Authors and Acknowledgements
This work were authored by Camille Delavenne and Sara Sequeira of EpiMundi, with the participation of Anne Meyer. 

This work was mandated and validated by the EFSA BIOHAW team under framework contract EFSA/2025/OP/0014.

---

## Prerequisites and Setup

### 1. Folder Structure
Before running the scripts, ensure your working directory contains the following folder structure. The master script will attempt to create some of these, but it is best practice to have them ready:

```text
├── R/                 # Contains all individual R scripts (cleaning, figures, maps, tables)
├── references/        # Contains all reference CSV mapping tables
├── data/              # Place the downloaded anonymised .xlsx data files here
├── rds/               # (Auto-generated) Intermediate RDS files
├── clean_data/        # (Auto-generated) Aggregated and cleaned RDS files
├── figures/           # (Auto-generated) Output maps, charts, and tables (.png)
├── Output/            # (Auto-generated) Output CSV summaries and the final Word report
├── shapefiles/        # Place downloaded Eurostat/GISCO shapefiles here
├── error/             # (Auto-generated) Data checks outputs that were commented out (not requiered for a simple run)
└── 0_main.R           # The master execution script
```

### 2. Required R Packages
The pipeline requires several R packages for data manipulation, spatial analysis, and advanced plotting. Ensure you have a recent version of R (4.1+) installed. 

Run the following in your R console to install the required CRAN packages:

```r
install.packages(c(
  "readxl", "writexl", data.table", "purrr", "stringr", "flextable", "ggplot2", 
  "dplyr", "sf", "scales", "RColorBrewer", "cowplot", "classInt", 
  "tidyr", "ggspatial", "ggtext", "shadowtext", "lubridate", "patchwork", 
  "ggh4x", "digest", "treemapify", "bookdown", "markdown", "rmarkdown", "officer"
))

```


**Special Installation for `ggsankey`:**
The `ggsankey` package must be installed from GitHub:
```r
# install.packages("remotes")
remotes::install_github("davidsjoberg/ggsankey")
```
*(If you encounter versioning issues, please ensure your `sf` and `ggplot2` packages are fully updated, as spatial plotting requirements frequently change). Below are the exact packages and versions used to generate the report for validation.*


| Package | Version | Package | Version |
| :--- | :--- | :--- | :--- |
| **bookdown** | 0.46 | **patchwork** | 1.3.2 |
| **classInt** | 0.4-11 | **purrr** | 1.2.2 |
| **cowplot** | 1.2.0 | **RColorBrewer** | 1.1-3 |
| **data.table** | 1.18.4 | **readxl** | 1.5.0 |
| **digest** | 0.6.37 | **rmarkdown** | 2.31 |
| **dplyr** | 1.2.1 | **scales** | 1.4.0 |
| **flextable** | 0.9.11 | **sf** | 1.1-1 |
| **forcats** | 1.0.1 | **shadowtext** | 0.1.6 |
| **ggh4x** | 0.3.1 | **stringr** | 1.6.0 |
| **ggsankey** | 0.0.99999 | **tidyr** | 1.3.2 |
| **ggspatial** | 1.1.10 | **treemapify** | 2.6.0 |
| **ggtext** | 0.1.2 | **writexl** | 2.0.1 |
| **ggplot2** | 4.0.3 | **knitr** | 1.51 |
| **lubridate** | 1.9.5 | **officer** | 0.7.5 |
| **markdown** | 2.0 | | |

### 3. Downloading Eurostat/GISCO Shapefiles
To generate the choropleth maps, you must download the official NUTS and Country shapefiles from the Eurostat GISCO website. 

1. Go to the [GISCO NUTS distribution page](https://ec.europa.eu/eurostat/web/gisco/geodata/reference-data/administrative-units-statistical-units/nuts).
2. Download the **2024 NUTS** dataset,  the **2024 Countries** dataset and the **2021 NUTS** dataset (specifically for UK/Northern Ireland polygons).
3. **CRITICAL:** You must select the shapefiles with the **EPSG:4326 (WGS84)** projection and the **10M (1:10 Million)** and **03M (1:3 Million)** resolution levels as referenced in the scripts and extract the `.shp`, `.shx`, `.dbf`, and `.prj` files. See expected file names: 
*   `CNTR_RG_10M_2024_4326.shp`
*   `NUTS_RG_10M_2024_4326.shp`
*   `NUTS_RG_10M_2021_4326.shp`
*   `NUTS_RG_03M_2024_4326.shp`
6. Place the extracted files into the `shapefiles/` directory. Ensure the filenames match the ones called in `0_main.R` and `clean_data_adis.R` (e.g., `NUTS_RG_10M_2024_4326.shp`).

---

## Running the Pipeline

1. Download the anonymised datasets (`aidc.xlsx`, `ohs.xlsx`, `sentinel.xlsx`, `pop.xlsx`, `adis_birds.xlsx`, `adis_mammals.xlsx`, `pop_wb_events.xlsx`, `pop_wb_records.xlsx`) from the open repository and place them in the `data/` (for xlsx).
2. Open the R project or set your working directory to the root folder.
3. Open `0_main.R`. 
4. The script is designed to run end-to-end. The raw data ingestion steps have been configured to load the anonymised Excel files, convert them to RDS, and push them through the aggregation scripts automatically.
5. Execute `0_main.R`. The script will populate the `figures/` and `Output/` directories and finally compile the Word document using `Write_report.Rmd`. The figures mapping the outbreaks will presentt differences to the published figure due to the anonymisation step which rounded the geocoordinates.  


*(Be careful, the datasets are heavy and appropriate memory size must be available for data to load into R and the script to run).*
---

## Fast-Track Execution (Skipping Data Processing)

If you have already executed the pipeline once and no changes to the underlying data have occurred, you do not need to rerun the memory-intensive data cleaning scripts just to regenerate figures or update the report.

To fast-track figure generation:

1. Run the top of `0_main.R` up to the `analysis_year <- 2025` line. (This ensures all libraries, spatial files, and reference tables are loaded into your environment).
2. Skip the data ingestion, anonymisation, and `clean_data_*.R` scripts.
3. Resume running the script from the `# Creating visualisations section`. This will load the pre-cleaned data directly from the `clean_data/` folder and process all the visual outputs and the final RMarkdown report. 

---


## Data Exploration and Validation
Three scripts in the `R/` folder where used for diverse investigation such matching between ADIS and EFSA surveillance datasets, or look up specific anomalies. These can be run independently *after* the `clean_data_*.R` scripts have generated the aggregated data in your `clean_data/` folder. They will output CSV summaries to the `Output/` folder comparing surveillance records with ADIS/WAHIS-WOAH outbreak reports. These explorations were done on the non-anonymised dataset, and results or comparison may not be relevant anymore after anonymisation 

*   `explore_data_domestic_birds.R`
*   `explore_data_wild_birds.R`
*   `explore_data_mammals.R`

These scripts are not required to build the report. 

---

## Important Disclaimer for Reusing this Script with New Data

This pipeline and the associated RMarkdown report (`Write_report.Rmd`) were specifically tailored, formatted, and optimized for the **2025 data**. 

If you intend to reuse this pipeline for a different reporting year or a new set of raw data, please be aware of the following:
*   **Hardcoded Formatting & Text:** The automated RMarkdown report contains specific narrative text that relies on the current data state. 
*   **Map Classifications:** The intervals/breaks for the choropleth maps (e.g., in `map_1.R`, `map_7.R`, etc.) are hardcoded to best visualize the density and spread of the 2025 data. Different data distributions may render these maps blank or entirely saturated.
*   **Subtype Legends & Colors:** Visual legends and color palettes pull strictly from the factors present in the current data (e.g., specific HPAI subtypes like H5N1, H5N5). 
*   **Date Limits:** Several time-series charts (e.g., `figure_15.R`, `figure_24.R`, `figure_26.R`) restrict the X-axis limits explicitly for better visualisation. 

**Reusing these scripts for a new dataset will require extensive manual checks, adjustments to scale breaks, and updates to date limits and specific factor levels.**