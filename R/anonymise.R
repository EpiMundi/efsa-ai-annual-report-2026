################################################################################
# Annonymising data
#


# Created by: Camille Delavenne
################################################################################


# Hashing function: maintains relationships, skips genuine NAs and "N_A" strings
hash_value <- function(vec) {
  vapply(vec, function(x) {
    if (is.na(x) || x == "N_A") {
      return(x)
    }
    digest(as.character(x), algo = "sha256")
  }, character(1), USE.NAMES = FALSE)
}

# 1. Anonymise AIDC Data
aidc <- readRDS("rds/aidc.rds")
aidc_cols <- c("sampinfo_latitude", "sampinfo_longitude", "sampunitids_animalid", 
               "sampunitids_subunitid", "sampunitids_samphuntinground", "sampeventid", "sampid","sampmunicipality",
               "anportseq", "labid", "resid")

aidc <- aidc |> 
  mutate(across(any_of(aidc_cols), hash_value))
write_xlsx(aidc, "data/aidc.xlsx")

# 2. Anonymise One Health Surveillance (OHS) Data
ohs <- readRDS("rds/ohs.rds")
# OHS datasets append '_id' to standard EFSA identifiers
ohs_cols <- c("sampinfo_latitude_id", "sampinfo_longitude_id", "sampunitids_animalid_id", "sampeventid_id",
              "sampid_id", "sampunitids_samphuntingground_id", "sampmunicipality_id", "sampunitids_subunitid_id",
              "anportseq_id", "labid_id", "resid_id", "anmethrefid")

ohs <- ohs |> 
  mutate(across(any_of(ohs_cols), hash_value))
write_xlsx(ohs, "data/ohs.xlsx")

# 3. Anonymise Sentinel Data
sentinel <- readRDS("rds/sentinel.rds")

#Specific data management due to fake duplicates in coordinates
sentinel <- sentinel |>
# Recreate the date string temporarily for grouping
mutate(temp_date = paste(year_of_sampling, month_of_sampling, day_of_sampling, sep = "_")) |>
  mutate(latitude_of_sampling = replace_when(latitude_of_sampling,
                                 latitude_of_sampling=="3.723.844.374"~"37.23844374",
                                 latitude_of_sampling=="3723844374"~"37.23844374",
                                 latitude_of_sampling=="36975872"~"36.975872",
                                 latitude_of_sampling=="36983614"~"36.983614"
  )) |>
  mutate(longitude_of_sampling = replace_when(longitude_of_sampling,
                                  longitude_of_sampling=="-6.129.258.911"~"-6.129258911",
                                  longitude_of_sampling=="-6129258911"~"-6.129258911",
                                  longitude_of_sampling=="-6258754"~"-6.258754",
                                  longitude_of_sampling=="-6265006"~"-6.265006"
  )) |> 
  group_by(animal_identifier, temp_date, country_of_sampling) |> 
  mutate(n = length(unique(latitude_of_sampling))) |>
  ungroup() |> 
  mutate(
    latitude2  = first(na.omit(round(as.numeric(latitude_of_sampling), 2))), 
    longitude2 = first(na.omit(round(as.numeric(longitude_of_sampling), 2))), 
    .by = c(animal_identifier, temp_date)
  ) |> 
  mutate(
    latitude_of_sampling  = case_when(n > 1 ~ as.character(latitude2),
                                      .default = latitude_of_sampling),
    longitude_of_sampling = case_when(n > 1 ~ as.character(longitude2),
                                      .default = longitude_of_sampling)
  ) |> 
  select(-n, -longitude2, -latitude2, -temp_date) |> 
  select (-tr, -sex, -age_class, -body_mass, -total_head_length, -tarsus, -tarsus_method, -wing_length, -result_quantitive_value, -remarks, -monthly_report, -date, -week ) #remove information not used for the analysis proprietary of the SENTINEL project


sentinel_cols <- c("latitude_of_sampling", "longitude_of_sampling", 
                   "sample_taken_id_code", "laboratory_code", "animal_identifier")

sentinel <- sentinel |> 
  mutate(across(any_of(sentinel_cols), hash_value))
write_xlsx(sentinel, "data/sentinel.xlsx")


# 4. Anonymise Population Data
pop <- readRDS("rds/pop.rds")
pop_cols <- c("subunitxcoord", "subunitycoord", "subunit_id", "subunitid",
              "estabxcoord", "estabycoord", "estabid", "recordid")
pop <- pop |> mutate(across(any_of(pop_cols), hash_value))
write_xlsx(pop, "data/pop.xlsx")


pop <- readRDS("rds/pop_wb_events.rds")
write_xlsx(pop, "data/pop_wb_events.xlsx")

pop <- readRDS("rds/pop_wb_records.rds")
write_xlsx(pop, "data/pop_wb_records.xlsx")

# 5. Anonymise ADIS Birds Data
adis_birds <- readRDS("rds/adis_birds.rds") |> select (-1, -2)

adis_birds <- adis_birds  |> 
  filter (as.numeric(format(as.Date(epicurvedate,"%m/%d/%Y"),"%Y")) == analysis_year) |> 
  select ( -most_likely_source, -cases_outbreak, -cases_outbreak_correctedms, - dead_outbreak, -dead_outbreak_correctedms, -killed_outbreak,-killed_outbreak_correctedms,
          -slaughtered_outbreak, -slaughtered_outbreak_correctedms, -csp_m_nett, -csp_u_nett, -csp_de_nett, -csp_dfw_nett ) |>  #removing sensitive data no used in the analysis
  mutate(across(any_of(c("reference")), hash_value)) # removing sensitive data no used in the analysis

# reference file: detailed layer of NUTS3
Nuts3D <- st_read (dsn=paste0 ("shapefiles/NUTS_RG_03M_2024_4326.shp"), layer ="NUTS_RG_03M_2024_4326")
Nuts3D <- subset(Nuts3D, LEVL_CODE == 3)

data_to_repair_sf <- adis_birds  |>
  filter(is.na(nuts3)) |>
  filter(!is.na(longitude) &  !is.na(latitude)) |>
  mutate (longitude1 = longitude, 
          latitude1 =  latitude)

nrow(data_to_repair_sf)
summary(data_to_repair_sf$longitude)
summary(data_to_repair_sf$latitude)

data_to_repair_sf$latitude1 <- ifelse(data_to_repair_sf$latitude1==41799742,41.799742,data_to_repair_sf$latitude1) # latitude,format issue
summary(data_to_repair_sf$latitude1)

data_to_repair_sf<- st_as_sf(data_to_repair_sf,  coords = c("longitude1","latitude1"))
st_crs(data_to_repair_sf) <- 4326

# Exact matching (point inside polygon)
data_to_repair_sf  <- st_join(data_to_repair_sf , Nuts3D, join= st_within)|> 
  mutate(nuts3 = NUTS_ID) |>
  st_drop_geometry()

table(data_to_repair_sf$nuts3, useNA="ifany")

adis_birds <-  adis_birds |>
  filter(!is.na(nuts3))  |> 
  bind_rows(data_to_repair_sf |>
              select(names(adis_birds)))

# Someoutbreaks are located outside of the polygons (all just out of the coast line) => find the closest polygon instead for those
data_to_repair_sf <- adis_birds |>
  filter(is.na(nuts3)) |>
  filter(!is.na(longitude) | !is.na(latitude)) |>
  mutate (longitude1 = longitude, 
          latitude1 =  latitude)
nrow(data_to_repair_sf)
table(data_to_repair_sf$species_type)
data_to_repair_sf<- st_as_sf(data_to_repair_sf,  coords = c("longitude1","latitude1"))
st_crs(data_to_repair_sf) <- 4326


nearest_idx <- st_nearest_feature(data_to_repair_sf, Nuts3D)
data_to_repair_sf$nuts3 <- Nuts3D$NUTS_ID[nearest_idx]
table(data_to_repair_sf$nuts3, useNA="ifany")

# Check that the matching has worked in the case of neighbouring countries 
## Warning if keeping the Northern Ireland outbreaks => not in NUTS shapefile
data_to_repair_sf |>
  st_drop_geometry() |>
  mutate(nuts_start=str_sub(nuts3,1,2)) |>
  select(nuts_start, country_territory) |>
  unique() |>
  arrange(nuts_start)


data_to_repair_sf <- data_to_repair_sf |> 
  mutate (nuts3 = case_when (country_territory %in% c("United Kingdom", "United Kingdom (Northern Ireland)** (2021- )", "Moldova", "Ukraine", "Bosnia and Herzegovina") ~ NA, 
                              .default = nuts3))

adis_birds <-  adis_birds |>
  filter(!is.na(nuts3))  |> 
  bind_rows(data_to_repair_sf |>
              st_drop_geometry()
  ) |> 
  mutate(across(any_of(c("nuts3")), hash_value)) |> 
  mutate(
    latitude = 0,
    longitude = 0
  ) 


write_xlsx(adis_birds, "data/adis_birds.xlsx")

# 6. Anonymise ADIS Mammals Data
adis_mammals <- readRDS("rds/adis_mammals.rds")
# Removing administrative columns and specific descriptive fields, then hashing efsa_id
adis_mammals <- adis_mammals |> 
  filter (as.numeric(format(as.Date(suspicion.start.date,"%Y-%m-%d"),"%Y")) == analysis_year) |> 
  mutate(
    latitude = 0,
    longitude = 0
  ) |> 
  select(-any_of(c(
    "relatedreferencenumber",
    "administrative.division.level.1", "administrative.division.level.2", "administrative.division.level.3",
    "comment", 
    "specific.information.for.the.outbreak", 
    "most.likely.source.explanation", 
    "signspresentmortality",
     "signspresentclinicalsigns", 
    "signspresentdropfeedwaterintake", 
    "diseased",
    "dead", 
    "killed",
    "report.number", 
    "national.reference",
    "nuts3","nuts2", "nuts1", "region", "province", "municipality"
  ))) |>  #removing sensitive data no used in the analysis
  mutate(across(any_of(c("efsa_id")), hash_value)) 



write_xlsx(adis_mammals, "data/adis_mammals.xlsx")


# 7. saving in xlsx format the annonymised wild bird data
pop_wb_records <- readRDS("rds/pop_wb_records.rds")
write_xlsx(pop_wb_records, "data/pop_wb_records.xlsx")

pop_wb_events <- readRDS("rds/pop_wb_events.rds")
write_xlsx(pop_wb_events, "data/pop_wb_events.xlsx")
