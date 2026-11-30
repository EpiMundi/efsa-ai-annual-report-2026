################################################################################
# CLEAN DATA - ADIS 
#
# PURPOSE: cleaning the ADIS/WAHIS data

# Created by: Camille Delavenne, Anne Meyer

################################################################################

raw_data_1 <- readRDS("rds/adis_birds.rds")
raw_data_2 <- readRDS("rds/adis_mammals.rds")

###################################
# GENERIC CLEANING AND MATCHING
###################################

raw_data_1 <- raw_data_1 |> 
  mutate(date_event=as.Date(epicurvedate,"%Y-%m-%d"),
         year=epicurveyear,
         country=country_territory,
         nuts_code=nuts3,
         species_group=speciescategory,
         species_type=host,
         outbreak_id=reference,
         production_system_nett=p_t_nett,
         species_outbreak=speciescategory_outbreak,
         production_system_outbreak=speciesprodfinal,
         n_animals= case_when (host != "Poultry" ~ pmax (susceptible_species, cases_species, dead_species, killed_species, slaughtered_species, na.rm = T),
                              host == "Poultry" & is.na (susceptible_outbreak_correctedms) ~ susceptible_outbreak,
                              host != "Poultry" & !is.na (susceptible_outbreak_correctedms) ~ susceptible_outbreak_correctedms)
         )

raw_data_2 <- raw_data_2 |> 
  mutate(date_event=as.Date(suspicion.start.date,"%Y-%m-%d"), 
         year=as.numeric(format(date_event,"%Y")),
         scientific_name=scientificname,
         path="HPAI", # only HPAI reported in Mammals
         disease_type=disease.type,
         nuts_code=NA,
         species_group="Mammals",
         species_type=mammal.type,
         outbreak_id=coalesce(efsa_id, woah_id),
         production_system_nett=productiontype,
         species_nett=NA,
         species_outbreak=NA,
         production_system_outbreak=NA,
         n_animals= susceptibles
  )


raw_data <- raw_data_1 |>
  select(year, date_event, longitude, latitude, country, nuts_code, path, disease_type, scientific_name, 
         species_group, species_type, outbreak_id, production_system_nett, species_nett, production_system_outbreak, species_outbreak,n_animals, sampling_prog_type) |>
  bind_rows(
    raw_data_2 |>
      select(year, date_event, longitude, latitude, country, nuts_code, path, disease_type, scientific_name, 
             species_group, species_type, outbreak_id, production_system_nett, species_nett, production_system_outbreak, species_outbreak,n_animals)
  )

table(raw_data$year,useNA="ifany")
table(raw_data$species_type,useNA="ifany")

clean_data <- raw_data |>
  # keep analysis year only
  filter(year==analysis_year) |>
  # keep HPAI only
  filter(path=="HPAI") |>
  # countries
  # Some data from non EU: UK, Türkiye
  left_join(country_reference_table, by=c("country"="country_efsa")) |>
  # harmonise species type (domestic/wild) and keep difference captive/poultry
  mutate(
    domestic_bird_subtype=ifelse(species_type %in% c("Captive Birds","Poultry"), species_type, NA),
    species_type=recode(species_type,
                             "Pet"="Domestic mammals",
                             "Zoo"="Domestic mammals",
                             "Industrial"="Domestic mammals",
                             "Wild"="Wild mammals",
                             "Captive Birds"="Domestic birds",
                             "Poultry"="Domestic birds",
                             "Wild Birds"="Wild birds"
                            )) |>
  mutate (species_type = case_when( is.na (species_type) & scientific_name == "Felis catus" ~ "Domestic mammals",
                                    is.na (species_type) & scientific_name == "Vulpes vulpes" ~ "Wild mammals",
                                    .default = species_type)) |>  #cleaned based on information from EFSA/ECDC AI monitoring report June-March 2025 - might not be valid for the next data integration - to check harmonise species group
  mutate(species_group=ifelse(is.na(species_group), "Unspecified avian", species_group),
         species_group = recode(species_group,
                              "Raptor"="Raptors",
                             "Sea birds breeding on colonies"="Colony-breeding seabirds"
                             )) |>
  # typing result
  mutate(typing_result=ifelse(disease_type=="H5","H5Nx",
                              ifelse(disease_type=="H7","H7Nx",
                                     ifelse(disease_type=="A(Not typed)","Not typed",
                                            disease_type)))) |>
  select(-year,
         -country,
         -path,
         -disease_type)


# Data checks
nrow(clean_data)
summary(clean_data$date_event)

nrow(clean_data |> filter(is.na(typing_result)))
table(clean_data$typing_result, useNA='ifany')

summary(clean_data$n_animals)

table(clean_data$country_name, useNA='ifany')
table(clean_data$country_type, useNA='ifany')

# Retain outbreaks in EFSA-reporting countries only
clean_data <- clean_data |>
  filter(country_name %in% c(
    "Austria",
    "Belgium",
    "Bulgaria",
    "Croatia",
    "Cyprus",
    "Czechia",
    "Denmark",
    "Estonia",
    "Finland",
    "France",
    "Georgia",
    "Germany",
    "Greece",
    "Hungary",
    "Iceland",
    "Ireland",
    "Italy",
    "Latvia",
    "Lithuania",
    "Luxembourg",
    "Malta",
    "Netherlands",
    "Northern Ireland", # not in NUTS shapefile
    "Norway",
    "Poland",
    "Portugal",
    "Romania",
    "Slovakia",
    "Slovenia",
    "Spain",
    "Sweden",
    "Switzerland"
  ))


nrow(clean_data |> filter(is.na(species_type)))
table(clean_data$species_type, useNA='ifany')

nrow(clean_data |> filter(is.na(species_group)))
table(clean_data$species_group, useNA='ifany')
#write.csv(clean_data |> filter(is.na(species_group)) |> select(sampmatcode_source) |> unique, "error/aidc_missing_species_mappings.csv")

# Repair NUTS code where missing based on coordinates
nrow(clean_data |> filter(is.na(nuts_code)))
table(clean_data$nuts_code, useNA='ifany')
unique(nchar(clean_data$nuts_code))

# reference file: detailed layer of NUTS3
Nuts3D <- st_read (dsn=paste0 ("shapefiles/NUTS_RG_03M_2024_4326.shp"), layer ="NUTS_RG_03M_2024_4326")
Nuts3D <- subset(Nuts3D, LEVL_CODE == 3)

data_to_repair_sf <- clean_data |>
  filter(is.na(nuts_code)) |>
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

#ggplot() +
#  geom_sf(data = data_to_repair_sf, fill="white", color = "black", linewidth = 0.2) +
#  geom_sf(data = Nuts3D, color = "grey" ,linewidth = 0.2) +
#  theme_void() +
#  coord_sf(xlim = c(-25,38), ylim = c(35, 80))

# Exact matching (point inside polygon)
data_to_repair_sf  <- st_join(data_to_repair_sf , Nuts3D, join= st_within)|> 
  mutate(nuts_code = NUTS_ID) |>
  st_drop_geometry()

table(data_to_repair_sf$nuts_code, useNA="ifany")

clean_data <-  clean_data |>
  filter(!is.na(nuts_code))  |> 
  bind_rows(data_to_repair_sf |>
              select(names(clean_data)))

# Someoutbreaks are located outside of the polygons (all just out of the coast line) => find the closest polygon instead for those
data_to_repair_sf <- clean_data |>
  filter(is.na(nuts_code)) |>
  filter(!is.na(longitude) | !is.na(latitude)) |>
  mutate (longitude1 = longitude, 
          latitude1 =  latitude)
nrow(data_to_repair_sf)
table(data_to_repair_sf$species_type)
data_to_repair_sf<- st_as_sf(data_to_repair_sf,  coords = c("longitude1","latitude1"))
st_crs(data_to_repair_sf) <- 4326

#ggplot() +
#  geom_sf(data = data_to_repair_sf, fill="white", color = "black", linewidth = 0.2) +
#  geom_sf(data = Nuts3D, color = "grey" ,linewidth = 0.2) +
#  theme_void() +
#  coord_sf(xlim = c(-25,38), ylim = c(35, 80))

nearest_idx <- st_nearest_feature(data_to_repair_sf, Nuts3D)
data_to_repair_sf$nuts_code <- Nuts3D$NUTS_ID[nearest_idx]
table(data_to_repair_sf$nuts_code, useNA="ifany")

# Check that the matching has worked in the case of neighbouring countries 
## Warning if keeping the Northern Ireland outbreaks => not in NUTS shapefile
data_to_repair_sf |>
  st_drop_geometry() |>
  mutate(nuts_start=str_sub(nuts_code,1,2)) |>
  select(nuts_start, country_name) |>
  unique() |>
  arrange(nuts_start)
  
clean_data <-  clean_data |>
  filter(!is.na(nuts_code))  |> 
  bind_rows(data_to_repair_sf |>
              st_drop_geometry()
  )

nrow(clean_data)
nrow(clean_data |> filter(is.na(nuts_code)))
table(clean_data$nuts_code, useNA='ifany')
unique(nchar(clean_data$nuts_code))

# verify species mapping
table(clean_data$species_type, clean_data$domestic_bird_subtype, useNA='ifany')
table(clean_data$species_type, clean_data$species_group, useNA='ifany')

# create identifier for wild bird events, as location / date / species, as per other data sources
clean_data <- clean_data |>
  group_by(date_event, country_name, longitude, latitude, nuts_code, scientific_name, species_group, species_type, species_nett, species_outbreak) |>
  mutate(
    event_id=cur_group_id(),
    event_id=ifelse(species_type=="Domestic birds", NA, event_id) # event identifier for wild birds only
  )|>
  ungroup()

# Save clean dataset
saveRDS(clean_data, file = paste0("clean_data/", "adis_combined_data.rds"))

# Clean up
rm(clean_data,
   raw_data,
   raw_data_1,
   raw_data_2,
   data_to_repair_sf,
   Nuts3D,
   nearest_idx
   )
