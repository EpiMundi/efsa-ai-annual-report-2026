################################################################################
# CLEAN DATA - POP
#
# PURPOSE: cleaning the poultry population dataset

# Created by: Camille Delavenne
# Last modified by: Anne Meyer
# Last modified on: 2026-04-23

################################################################################

raw_data <- readRDS("rds/pop.rds")

###################################
# GENERIC CLEANING AND MATCHING
###################################

# Countries do not always provide up to date information for population
# Retaining the most recent available data for each country
most_recent <- raw_data |>
  filter (estabcountry_code != ".") |> 
  group_by(estabcountry_code) |>
  mutate(estabcountry_code = case_when(estabcountry_code = estabcountry_code == "XI" ~ "GB",
                   .default = estabcountry_code)) |>
  summarize(recordcensusy = max(recordcensusy)) |>
  ungroup()

# Establishment vs subunit NUTS are identical
raw_data |> filter(subunitarea_code!="N_A"&estabarea_code!=subunitarea_code) 
raw_data <- raw_data %>%
  filter (estabcountry_code != ".") |> 
  mutate(estabcountry_code = case_when(estabcountry_code = estabcountry_code == "XI" ~ "GB",
                                       .default = estabcountry_code)) 

clean_data <- 
  most_recent |> 
  left_join(raw_data,
            by=c("estabcountry_code","recordcensusy")
  ) |>
  # countries: some country names are malformed, using codes instead
  left_join(country_code_reference_table, by="estabcountry_code") |>
  # species 
  left_join(ssd2_species_reference_table |> select(sampmatcode_source_desc, common_name, scientific_name, species_group), by = c("subunitspecies_name"="sampmatcode_source_desc")) |>
  # poultry category
  left_join(poultry_category_reference_table, by = c(
    "subunitspecies_name"="sampmatcode_source",
    "subunitpurptype_name"="sampmatcode_fpurpose")) |>
  # establishments: creating unique identifiers by adding the country code
  mutate(
    establishment_id=paste0(estabcountry_code,"/",estabid)) |>
  # number of animals present
  mutate(n_animals_present=subunitactualnumber) |>
  # fields to keep for analysis
  select(
    # location and date
    recordcensusy,
    country_name,
    country_type,
    estabcountry_code,
    estabxcoord, 
    estabycoord, 
    estabarea_code,
    establishment_id,
    subunitid,
    # census information
    n_animals_present,
    # host
    common_name,
    subunitspecies_name,
    scientific_name,
    species_group,
    subunitpurptype_name,
    poultry_category
    ) |>
  rename(
    census_year=recordcensusy,
    country_code=estabcountry_code,
    latitude=estabycoord, 
    longitude=estabxcoord, 
    nuts_code=estabarea_code
       )

# Data checks
table(clean_data$country_name, clean_data$census_year, useNA = "ifany")
nrow(clean_data)

table(clean_data$country_name, useNA='ifany')
table(clean_data$country_code, useNA='ifany')
table(clean_data$country_type, useNA='ifany')

# Pop data from GB is actually from Northern Ireland only
clean_data$country_name <- replace_values(clean_data$country_name, "United Kingdom"~"Northern Ireland")
# Replacing with UK as the identifier given that it matches the NUTS references
clean_data$country_code <- replace_values(clean_data$country_code, "GB"~"UK")

# North Macedonia is reporting population data but no lab data at all => drop the population records for now
clean_data <- clean_data |> filter(country_code!="MK")

#Iceland issues with data quality => drop the population records for now
clean_data <- clean_data |> filter(country_code!="IS")

nrow(clean_data |> filter(is.na(nuts_code)))
table(clean_data$nuts_code, useNA='ifany')
unique(nchar(clean_data$nuts_code))

nrow(clean_data |> filter(is.na(species_group)))
table(clean_data$species_group, useNA='ifany')
#write.csv(clean_data |> filter(is.na(species_group)) |> select(subunitspecies_name) |> unique(), "error/pop_missing_species_mappings.csv")

nrow(clean_data |> filter(is.na(poultry_category)))
table(clean_data$poultry_category, useNA='ifany')
#write.csv(clean_data |> filter(is.na(poultry_category)) |> select(subunitspecies_name,subunitpurptype_name) |> unique(), "error/pop_missing_poultry_mappings.csv")
#write.csv(clean_data |> filter(country_name %in% c("")) |> select(country_name,subunitspecies_name,subunitpurptype_name) |> unique(), "error/pop_other_poultry.csv")

#clean_data |> 
#  group_by(country_name) |> 
#  summarize(n_establishments=n_distinct(establishment_id),
#            n_establishments_germinal=n_distinct(establishment_id[subunitpurptype_name=="Germinal production purpose"]),
#            n_animals_total=sum(n_animals_present),
#            n_animals_germinal=sum(n_animals_present[subunitpurptype_name=="Germinal production purpose"])
#  )

table(clean_data$n_animals_present)
clean_data$n_animals_present <- as.numeric(clean_data$n_animals_present)
summary(clean_data$n_animals_present)
clean_data |> filter(n_animals_present>90000000)

nrow(clean_data |> filter(is.na(establishment_id)))
nrow(clean_data |> filter(establishment_id=="N_A"))

# aggregate the different subunits in a single establishment count, keeping poultry categories separate
data_agg <- clean_data |>
  summarize(
    .by=c(census_year,
                  country_name, 
                  country_code,
                  country_type,
                  nuts_code,
                  longitude,
                  latitude,
                  establishment_id, 
                  poultry_category),
    n_animals_present=sum(n_animals_present, na.rm = T)
    ) |>
  # aggregate the poultry cats by establishments
  group_by(census_year,
           country_name, 
           country_code,
           country_type,
           nuts_code,
           longitude,
           latitude,
           establishment_id) |>
  mutate(
    n_poultry_categories=length(unique(poultry_category)),
    poultry_category_establishment=case_when(n_poultry_categories==1 ~ unique(poultry_category),
                                             .default = "Mixed")
  ) |>
  ungroup()

summary(data_agg$n_animals_present)
table(data_agg$poultry_category, useNA="ifany")
table(data_agg$poultry_category_establishment, useNA="ifany")
summary(data_agg$n_poultry_categories)

# Save clean dataset
saveRDS(data_agg, file = paste0("clean_data/", "poultry_population_data.rds"))

rm(data_agg,
   clean_data,
   raw_data)

