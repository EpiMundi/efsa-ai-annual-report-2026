################################################################################
# CLEAN DATA - ONE HEALTH SURVEILLANCE
#
# PURPOSE: cleaning the One Health Surveillance dataset

# Created by: Camille Delavenne
# Last modified by: Anne Meyer
# Last modified on: 2026-04-21

################################################################################

raw_data <- readRDS("rds/ohs.rds")
#table(raw_data$sampy_id)
#table(raw_data$paramcode_base_desc)

###################################
# GENERIC CLEANING AND MATCHING
###################################

clean_data <- raw_data |>
  select(-country_code) |>
  # keep AI/HPAI testing only (remove other diseases)
  filter(paramcode_base_desc %in% c("Highly Pathogenic Avian Influenza (HPAI)","Avian Influenza virus")) |>
  # keep analysis year only
  filter(sampy_id==analysis_year) |>
  # dates
  mutate(date_sampling = as.Date(paste0(sampy_id, "_", sampm_desc, "_", sampd_id),"%Y_%b_%d"), #environment needs to be running in English to identify month English abbreviation
         date_submission = as.Date(paste0(analysisy_id, "_", analysism_id, "_",analysisd_id),"%Y_%m_%d")) |>
  # results
  mutate(result_value=recode(resqualvalue_code, "POS"="Positive", "NEG"="Negative", "INC"="Inconclusive"),
         result_value=factor(result_value, levels=c("Positive", "Negative", "Inconclusive"))
         ) |>
  # pathogen type
  left_join(pathogen_reference_table, by="paramcode_base_desc") |>
  # H/N types
  mutate (typing_result = case_when(paramcode_anth_desc == "Not Available" & paramcode_antn_desc == "Not Available" ~  "Untyped",
                                    paramcode_anth_desc == "Not Available" & paramcode_antn_desc != "Not Available" ~  paste0("Hx", paramcode_antn_desc),
                                    paramcode_anth_desc != "Not Available" & paramcode_antn_desc == "Not Available" ~  paste0(paramcode_anth_desc, "Nx"),
                                    paramcode_anth_desc != "Not Available" & paramcode_antn_desc != "Not Available" ~  paste0(paramcode_anth_desc, paramcode_antn_desc)
                                )) |>
  # countries
  left_join(country_reference_table, by=c("country_desc"="country_efsa")) |>
  # species 
  mutate(sampmatcode_source_desc=str_replace(sampmatcode_source_desc,"  "," ")) |>
  left_join(ssd2_species_reference_table |> select(sampmatcode_source_desc, common_name, scientific_name, order, species_group), by = "sampmatcode_source_desc") |>
  # establishments
  mutate(
    sampunitids_subunitid=ifelse(sampunitids_subunitid_id=="N_A",NA,paste0(country_code,"/",sampunitids_subunitid_id)),
    establishment_id=ifelse(sampmatcode_prod_desc=="Wild or gathered or hunted","Not applicable (Wild)",sampunitids_subunitid)) |>
  # number of animals sampled
  mutate(n_animals_sampled=ifelse(sampmethod_desc=="Individual",1,sampsize_id)) |>
  # type of analysis method
  left_join(method_reference_table, by = "anmethcode_desc") |>
  # matrix types
  left_join(matrix_reference_table, by = c("sampmattype_desc","sampmatcode_base_desc","sampmatcode_prod_desc")) |>
  mutate(species_type=ifelse(species_group=="Mammals" & species_type=="Domestic animals","Domestic mammals",
                             ifelse(species_group=="Mammals" & species_type=="Wild animals","Wild mammals",       
                                    species_type))) |>
  mutate(species_type=recode(species_type, "Domestic animals"="Domestic birds","Wild animals"="Wild birds")) |>
  # surveillance goal
  left_join(prog_info_reference_table, by=c("proginfo_com_id"="proginfo_com")) |>
  left_join(target_group_reference_table, by=c("target_group_desc"="target_group")) |>
  # type of sample
  mutate(sample_type =  str_replace(sampmatcode_part_desc,fixed(" (as part-nature)"),"")) |>
  # fields to keep for analysis
  select(
    # sample identification
    establishment_id,
    sampeventid_id, 
    sampid_id,
    sampinfo_origsampid_id,
    sampunitids_animalid_id,
    resid_id, 
    sampmethod_desc,
    n_animals_sampled,
    sample_type,
    # location and date
    country_name,
    country_type,
    country_code,
    sampinfo_latitude_id, 
    sampinfo_longitude_id, 
    samparea_code,
    sampmattype_desc,
    date_sampling,
    date_submission,
    # program
    target_group_desc, 
    progtype_desc,
    surveillance_type,
    prog_info,
    acttaken_code,
    # analyses
    anmethcode_desc,
    analysis_type,
    pathogen, 
    paramcode_anth_desc, 
    paramcode_antn_desc, 
    result_value,
    typing_result,
    # host
    common_name,
    sampmatcode_source_desc,
    scientific_name,
    order,
    species_group,
    species_type,
    sampmatcode_fpurpose_desc
    ) |>
  rename(
    sampling_event_id=sampeventid_id, 
    sample_id=sampid_id, 
    animal_id=sampunitids_animalid_id,
    original_sample_id=sampinfo_origsampid_id,
    sampling_method=sampmethod_desc,
    latitude=sampinfo_latitude_id, 
    longitude=sampinfo_longitude_id, 
    nuts_code=samparea_code,
    antigen_h=paramcode_anth_desc, 
    antigen_n=paramcode_antn_desc,
    result_id=resid_id,
    test_type=anmethcode_desc,
    prog_type=progtype_desc,
    action_taken=acttaken_code,
    sampmatcode_source=sampmatcode_source_desc,
    target_group=target_group_desc,
    sampmatcode_fpurpose=sampmatcode_fpurpose_desc
  )

# Data checks
nrow(clean_data)
summary(clean_data$date_sampling)
summary(clean_data$date_submission)

nrow(clean_data |> filter(is.na(typing_result)))
table(clean_data$typing_result, useNA='ifany')

nrow(clean_data |> filter(is.na(analysis_type)))
table(clean_data$analysis_type, useNA='ifany')
#table(clean_data$anmethcode_desc, useNA='ifany')
#write.csv(clean_data |> filter(is.na(analysis_type)) |> select(anmethcode_desc) |> unique(), "error/ohs_missing_test_mappings.csv")

nrow(clean_data |> filter(is.na(nuts_code)))
table(clean_data$nuts_code, useNA='ifany')
unique(nchar(clean_data$nuts_code))

nrow(clean_data |> filter(is.na(pathogen)))
table(clean_data$pathogen, useNA='ifany')

nrow(clean_data |> filter(is.na(species_type)))
table(clean_data$species_type, useNA='ifany')
#write.csv(clean_data |> filter(is.na(species_type)) |> select(sampmattype_desc, sampmatcode_base_desc,sampmatcode_fpurpose_desc) |> unique(), "error/ohs_missing_matrix_mappings.csv")

nrow(clean_data |> filter(is.na(species_group)))
table(clean_data$species_group, useNA='ifany')
#write.csv(clean_data |> filter(is.na(species_group)) |> select(sampmatcode_source) |> unique(), "error/ohs_missing_species_mappings.csv")

nrow(clean_data |> filter(is.na(result_value)))
table(clean_data$result_value,useNA="ifany")

clean_data <- clean_data |> 
  filter(!species_type %in% c("Environment - farm/abattoir","Environment - nature") # Exclude environmental samples - 
  )

table(clean_data$species_type, useNA='ifany')
table(clean_data$species_group, useNA='ifany')

table(clean_data$sample_type, useNA='ifany')

table(clean_data$sampling_method,useNA="ifany")
table(clean_data$n_animals_sampled,useNA="ifany")
clean_data$n_animals_sampled <- as.numeric(clean_data$n_animals_sampled)

#clean_data$latitude <- as.numeric(clean_data$latitude) #Removed beacuse not used and annonymised
#clean_data$longitude <- as.numeric(clean_data$longitude) #Removed beacuse not used and annonymised

# verify after data acceptance that all domestic animals have an establishment_id
nrow(clean_data |> filter(is.na(establishment_id)))
nrow(clean_data |> filter(establishment_id=="N_A"))

table(clean_data$surveillance_type, useNA='ifany')
table(clean_data$target_group, useNA='ifany')
table(clean_data$prog_info, useNA='ifany')

###################################
# DOMESTIC ANIMALS 
###################################

# Number of visits per establishment (ranked by sampling dates)
domestic_data <- clean_data |>
  filter(species_type %in% c("Domestic birds","Domestic mammals")) |>
  group_by(country_name, nuts_code, establishment_id, species_type) |>
  mutate(
    n_events=n_distinct(date_sampling),
    establishment_event_id=dense_rank(date_sampling),
    # if birds AND mammals sampled in same event => consider as two events
    unique_identifier=paste0(establishment_id, "/", ifelse(species_type=="Domestic birds","b","m"),"/", str_pad(establishment_event_id, 2, pad = "0")),
    poultry_category="Not applicable (mammals)" # adding column to maintain compatibility with AIDC dataset
    )|>
  ungroup()

length(unique(domestic_data$unique_identifier)) 
length(unique(domestic_data$sampling_event_id)) 

# examples
#domestic_data |> 
#  group_by(unique_identifier) |> 
#  mutate(n_ids=n_distinct(sampling_event_id)) |> 
#  ungroup() |> 
#  filter(n_ids>1) |> 
#  select(establishment_id, date_sampling)

# => use the newly create unique identifier for sampling events instead
domestic_data <- domestic_data |>
  rename(efsa_sampling_event_id=sampling_event_id,
         sampling_event_id=unique_identifier)

length(unique(domestic_data$sampling_event_id)) 

# No cases of positive virology event followed by more sampling/testing in same establishment (to consider as a single event) like in AIDC
#domestic_data |> 
#  filter(analysis_type=="Viral detection"&result_value=="Positive") |>
#  select(species_type,establishment_id,date_sampling,sampling_event_id) |> 
#  unique() |>
#  left_join(
#    domestic_data |> 
#      select(species_type,establishment_id,date_sampling,sampling_event_id) |>
#      rename(follow_up_date_sampling=date_sampling,
#             follow_up_sampling_event_id=sampling_event_id) |> 
#      unique(),
#    by=c("establishment_id","species_type"),
#    relationship = "many-to-many"
#  )

# create aggregated data frame: one record per establishment and date (no domestic birds => no poultry cat here)
## serology
domestic_data_agg_serology <- domestic_data |>
  filter(analysis_type=="Serology") |>
  # detailed level: event + poultry category
  summarize(
    .by = c(species_type,
            country_name,
            country_code,
            country_type,
            nuts_code,
            longitude,
            latitude,
            establishment_id, 
            date_sampling,
            establishment_event_id, 
            sampling_event_id,
            poultry_category),
    serology_result=ifelse(sum(result_value=="Positive")>0,"Positive","Negative"),
    positive_serotype=ifelse(serology_result=="Negative",NA,
                          ifelse(sum(antigen_h=='H5'&result_value=="Positive")>0 & 
                            sum(antigen_h=='H7'&result_value=="Positive")>0,"H5 - H7",
                          ifelse(sum(antigen_h=='H5'&result_value=="Positive")>0,"H5",
                          ifelse(sum(antigen_h=='H7'&result_value=="Positive")>0,"H7",
                          "other")))),
    negative_serotype=ifelse(serology_result=="Negative",NA,
                             ifelse(sum(antigen_h=="H5")>0 & 
                               sum(antigen_h=='H5'&result_value=="Positive")==0 & 
                               sum(antigen_h=="H7")>0 &
                               sum(antigen_h=='H7'&result_value=="Positive")==0,"Non H5 - Non H7",
                              ifelse(sum(antigen_h=="H5")>0 & sum(antigen_h=="H7")==0 & sum(antigen_h=='H5'&result_value=="Positive")==0,"Non H5",
                              ifelse(sum(antigen_h=="H5")==0 & sum(antigen_h=="H7")>0 & sum(antigen_h=='H7'&result_value=="Positive")==0,"Non H7",
                                                  "No serotype")))),
    n_tests_sero=n() 
      )

table(domestic_data_agg_serology$serology_result, domestic_data_agg_serology$positive_serotype, useNA="ifany")
table(domestic_data_agg_serology$serology_result, domestic_data_agg_serology$negative_serotype, useNA="ifany")

## virology
domestic_data_agg_virology <- domestic_data |>
  filter(analysis_type=="Virology") |>
  # detailed level: event + poultry category
  summarize(
    .by = c(species_type,
            country_name,
            country_code,
            country_type,
            nuts_code,
            longitude,
            latitude,
            establishment_id, 
            date_sampling,
            establishment_event_id, 
            sampling_event_id,
            poultry_category),
    virology_result=ifelse(sum(result_value=="Positive")>0,"Positive","Negative"),
    pathogenicity=ifelse(virology_result=="Negative",NA,
                         ifelse(sum(pathogen=='HPAI'&result_value=="Positive")>0,"HPAI",
                                ifelse(sum(pathogen=='HPAI'&result_value=="Negative")>0,"LPAI",
                                              "Not defined"))),
    h_type=as.character(ifelse(virology_result=="Negative",NA,
                  paste(sort(unique(antigen_h[result_value=="Positive"])), collapse=" - "))),
    h_type=replace_when(h_type, h_type=="Not Available"~"Not typed"),
    h_type=str_remove(h_type," - Not Available"),
    n_type=as.character(ifelse(virology_result=="Negative",NA,paste(sort(unique(antigen_n[result_value=="Positive"])), collapse=" - "))),
    n_type=replace_when(n_type, n_type=="Not Available"~"Not typed"),
    n_type=str_remove(n_type," - Not Available"),
    negative_h5=ifelse(sum(antigen_h=="H5")>0 & sum(antigen_h=='H5'&result_value=="Positive")==0,TRUE,FALSE),
    negative_h7=ifelse(sum(antigen_h=="H7")>0 & sum(antigen_h=='H7'&result_value=="Positive")==0,TRUE,FALSE),
    negative_viro=as.character(ifelse(virology_result=="Negative",NA,
                         ifelse(negative_h5 & negative_h7, "Non H5 - Non H7",
                         ifelse(negative_h5, "Non H5",
                                ifelse(negative_h7, "Non H7", "Not typed"))))),
    n_tests_viro=n()
  ) |>
  select(-negative_h5, -negative_h7)

table(domestic_data_agg_virology$virology_result, domestic_data_agg_virology$pathogenicity, useNA="ifany")
table(domestic_data_agg_virology$h_type, useNA="ifany")
table(domestic_data_agg_virology$h_type, domestic_data_agg_virology$pathogenicity, useNA="ifany")
table(domestic_data_agg_virology$n_type, useNA="ifany")
table(domestic_data_agg_virology$negative_viro, useNA="ifany")

## generic information
domestic_data_agg_generic <- domestic_data |>
  summarize(
    .by = c(species_type,
            country_name,
            country_code,
            country_type,
            nuts_code,
            longitude,
            latitude,
            establishment_id, 
            date_sampling,
            establishment_event_id, 
            sampling_event_id,
            poultry_category),
    prog_info=paste(unique(sort(prog_info)), collapse = " - "),
    prog_type=paste(unique(sort(prog_type)), collapse = " - "),
    target_group=paste(unique(sort(target_group)), collapse = " - "),
    surveillance_type=paste(unique(sort(surveillance_type)), collapse = " - "),
    species=paste(unique(sort(sampmatcode_source)), collapse = " - "),
    production=paste(unique(sort(sampmatcode_fpurpose)), collapse = " - "),
    analysis_type=paste(unique(sort(analysis_type)), collapse = " - "),
    n_samples = n_distinct(sample_id)
  ) |>
  ungroup() 

table(domestic_data_agg_generic$prog_info, useNA="ifany")
table(domestic_data_agg_generic$prog_type, useNA="ifany")
table(domestic_data_agg_generic$target_group, useNA="ifany")
table(domestic_data_agg_generic$surveillance_type, useNA="ifany")
table(domestic_data_agg_generic$species, useNA="ifany")
table(domestic_data_agg_generic$production, useNA="ifany")
table(domestic_data_agg_generic$analysis_type, useNA="ifany")

domestic_data_agg_animals <- domestic_data |>
  summarize(
    .by= c(species_type,
           country_name,
           country_code,
           country_type, 
           nuts_code,
           longitude,
           latitude,
           establishment_id, 
           date_sampling, 
           establishment_event_id, 
           sampling_event_id,            
           poultry_category,
           efsa_sampling_event_id),
    n_animals_sampled = ifelse(unique (sampling_method) =="Individual",1,max(n_animals_sampled))
  ) |>
  summarize(
    .by= c(species_type,
           country_name,
           country_code,
           country_type, 
           nuts_code,
           longitude,
           latitude,
           establishment_id, 
           date_sampling, 
           establishment_event_id, 
           sampling_event_id,            
           poultry_category),
    n_animals_sampled=sum(n_animals_sampled)) 

domestic_data_agg <- domestic_data_agg_generic |>
  left_join(domestic_data_agg_animals,
            by=c("species_type","country_name","country_code","country_type","nuts_code","longitude","latitude","establishment_id","date_sampling","establishment_event_id","sampling_event_id",            
"poultry_category")) |>
  left_join(domestic_data_agg_serology,
            by=c("species_type","country_name","country_code","country_type","nuts_code","longitude","latitude","establishment_id","date_sampling","establishment_event_id","sampling_event_id",            
                 "poultry_category")) |>
  left_join(domestic_data_agg_virology,
            by=c("species_type","country_name","country_code","country_type","nuts_code","longitude","latitude","establishment_id","date_sampling","establishment_event_id","sampling_event_id",            
                 "poultry_category"))

rm(domestic_data_agg_generic,domestic_data_agg_serology,domestic_data_agg_virology,domestic_data_agg_animals
   )

domestic_data_agg <- domestic_data_agg |>
  mutate(serology_result=ifelse(is.na(serology_result),"Not tested",serology_result),
         virology_result=ifelse(is.na(virology_result),"Not tested",virology_result),
         n_tests_sero=ifelse(is.na(n_tests_sero),0,n_tests_sero),
         n_tests_viro=ifelse(is.na(n_tests_viro),0,n_tests_viro),
         initial_date_sampling=NA
  )

table(domestic_data_agg$serology_result,useNA = 'ifany')
table(domestic_data_agg$virology_result,useNA = 'ifany')
table(domestic_data_agg$serology_result,domestic_data_agg$virology_result,useNA = 'ifany')
summary(domestic_data_agg$n_tests_sero)
summary(domestic_data_agg$n_tests_viro)
summary(domestic_data_agg$n_animals_sampled)
table(domestic_data_agg$species_type,useNA = 'ifany')
table(domestic_data_agg$poultry_category,useNA = 'ifany')
table(domestic_data_agg$species,useNA = 'ifany')
table(domestic_data_agg$production,useNA = 'ifany')
table(domestic_data_agg$prog_info,useNA = 'ifany')
table(domestic_data_agg$prog_type,useNA = 'ifany')
table(domestic_data_agg$surveillance_type,useNA = 'ifany')

## Add aggregate, event-level variables for serology and virology results
domestic_data_agg <- domestic_data_agg |>
  group_by(species_type,
         country_name, 
         country_code,
         country_type,
         nuts_code,
         longitude,
         latitude,
         establishment_id, 
         sampling_event_id) |>
  mutate(
    # Viral detection
    virology_result_event=paste(unique(sort(virology_result)), collapse = " - "),
    virology_result_event=replace_when(virology_result_event, 
                                       grepl("Positive", virology_result_event) ~ "Positive",
                                       virology_result_event=="Negative - Not tested" ~ "Negative"),
    pathogenicity_event=paste(unique(sort(pathogenicity)), collapse = " - "),
    pathogenicity_event=replace_when(pathogenicity_event, 
                                     virology_result_event %in% c("Negative", "Not tested") ~ NA,
                                     grepl("HPAI", pathogenicity_event) ~ "HPAI",
                                     pathogenicity_event=="LPAI - Not defined" ~ "Not defined"
                                     ),
    h_type_event=paste(unique(sort(unlist(strsplit(h_type, " - ")))), collapse = " - "),
    h_type_event=replace_when(h_type_event, 
                              virology_result_event %in% c("Negative", "Not tested") ~ NA,
                              grepl("- Not typed", h_type_event) ~ str_remove(h_type_event," - Not typed")
                              ),
    n_type_event=paste(unique(sort(unlist(strsplit(n_type, " - ")))), collapse = " - "),
    n_type_event=replace_when(n_type_event, 
                              virology_result_event %in% c("Negative", "Not tested") ~ NA,
                              grepl("- Not typed", n_type_event) ~ str_remove(n_type_event," - Not typed")
                              ),
    subtype_event=paste0(replace_values(h_type_event, "Not typed" ~"Hx"),replace_values(n_type_event, "Not typed" ~"Nx")),
    subtype_event=replace_values(subtype_event,"NANA" ~ NA),
    subtype_group_event=case_when(
      pathogenicity_event=="HPAI" & subtype_event=="H5N1" ~ "HPAIV (H5N1)",
      pathogenicity_event=="HPAI" & h_type_event %in% c("H5","Not typed") ~ "HPAIV (H5 or Hx)",
      pathogenicity_event=="LPAI" ~ "LPAIV (all subtypes)",
      pathogenicity_event=="Not defined" & h_type_event=="H5" ~ "A(H5)",
      pathogenicity_event=="Not defined" & h_type_event=="Not typed" ~ "A(Hx)",
      pathogenicity_event=="Not defined" ~ "A(non-H5, non-H7)"),
    negative_viro_event=paste(unique(sort(unlist(strsplit(negative_viro, " - ")))), collapse = " - "),
    negative_viro_event=paste(unique(sort(unlist(strsplit(negative_viro, " - ")))), collapse = " - "),
    negative_viro_event=replace_when(negative_viro_event, 
                                     virology_result_event %in% c("Negative", "Not tested") ~ NA,
                                     grepl("- Not typed", negative_viro_event) ~ str_remove(negative_viro_event," - Not typed")
                                     ),
    n_tests_viro_event=sum(n_tests_viro),
    # Serology
    serology_result_event=paste(unique(sort(serology_result)), collapse = " - "),
        serology_result_event=replace_when(serology_result_event, 
                                           grepl("Positive", serology_result_event) ~ "Positive",
                                           serology_result_event=="Negative - Not tested" ~ "Negative"),
        positive_serotype_event=paste(unique(sort(unlist(strsplit(positive_serotype, " - ")))), collapse = " - "),
        positive_serotype_event=str_trim(replace_when(positive_serotype_event, 
                                             serology_result_event %in% c("Negative", "Not tested") ~ NA)),
        negative_serotype_event=paste(unique(sort(unlist(strsplit(negative_serotype, "-")))), collapse = " - "),
        negative_serotype_event=str_trim(replace_when(negative_serotype_event, 
                                             serology_result_event %in% c("Negative", "Not tested") ~ NA
                                             )),
        n_tests_sero_event=sum(n_tests_sero),
    # General info
        prog_info_event=paste(unique(sort(unlist(strsplit(prog_info, " - ")))), collapse = " - "),
        surveillance_activity_event=replace_when(prog_info_event,
                                            grepl(" - ",prog_info_event) ~ "Mixed",
                                            prog_info_event=="Planned surveillance" ~ "Planned",
                                            prog_info_event=="Reactive surveillance / outbreak-related" ~ "Outbreak-related",
                                            prog_info_event=="Reactive surveillance / suspicion" ~ "Suspicion"),
        prog_type_event=paste(unique(sort(unlist(strsplit(prog_type, " - ")))), collapse = " - "),
        target_group_event=paste(unique(sort(unlist(strsplit(target_group, " - ")))), collapse = " - "),
        surveillance_type_event=paste(unique(sort(unlist(strsplit(surveillance_type, " - ")))), collapse = " - "),
        species_event=paste(unique(sort(unlist(strsplit(species, " - ")))), collapse = " - "),
        production_event=paste(unique(sort(unlist(strsplit(production, " - ")))), collapse = " - "),
        analysis_type_event=paste(unique(sort(unlist(strsplit(analysis_type, " - ")))), collapse = " - "),
        poultry_category_event=paste(unique(sort(unlist(strsplit(poultry_category, " - ")))), collapse = " - "),
        poultry_category_event=replace_when(poultry_category_event, grepl(" - ", poultry_category_event) ~ "Mixed"),
        n_animals_sampled_event=sum(n_animals_sampled),
        n_samples_event = sum(n_samples)
      ) |>
  ungroup() |>
  mutate(n_tests=n_tests_sero+n_tests_viro,
         n_tests_event=n_tests_sero_event+n_tests_viro_event)

table(domestic_data_agg$virology_result_event, useNA="ifany")
table(domestic_data_agg$pathogenicity_event, useNA="ifany")
table(domestic_data_agg$h_type_event, useNA="ifany")
table(domestic_data_agg$n_type_event, useNA="ifany")
table(domestic_data_agg$negative_viro_event, useNA="ifany")
table(domestic_data_agg$subtype_event, useNA="ifany")
table(domestic_data_agg$subtype_group_event,domestic_data_agg$virology_result_event, useNA="ifany")

table(domestic_data_agg$serology_result_event, useNA="ifany")
table(domestic_data_agg$positive_serotype_event, useNA="ifany")
table(domestic_data_agg$negative_serotype_event, useNA="ifany")

table(domestic_data_agg$prog_info_event, useNA="ifany")
table(domestic_data_agg$surveillance_activity_event, useNA="ifany")
table(domestic_data_agg$prog_type_event, useNA="ifany")
table(domestic_data_agg$target_group_event, useNA="ifany")
table(domestic_data_agg$surveillance_type_event, useNA="ifany")
table(domestic_data_agg$species_event, useNA="ifany")
table(domestic_data_agg$production_event, useNA="ifany")
table(domestic_data_agg$analysis_type_event, useNA="ifany")
table(domestic_data_agg$poultry_category_event, useNA="ifany")

# Save clean dataset
saveRDS(domestic_data_agg, file = paste0("clean_data/", "ohs_domestic_aggregated_events.rds"))

###################################
# WILD ANIMALS 
###################################

wild_data <- clean_data |>
  filter(species_type %in% c("Wild birds","Wild mammals")) |>
  group_by(country_name, nuts_code, longitude, latitude, scientific_name, common_name, order, species_group, date_sampling) |>
  mutate(
    unique_identifier=cur_group_id() # existing sampling_event_id not adapted to our definition, recreate it
  )|>
  ungroup()

length(unique(wild_data$unique_identifier)) 
length(unique(wild_data$sampling_event_id)) 

# => use the newly create unique identifier for sampling events instead
wild_data <- wild_data |>
  rename(efsa_sampling_event_id=sampling_event_id,
         sampling_event_id=unique_identifier)

length(unique(wild_data$sampling_event_id)) 

# create aggregated data frame: one record per animal or pool (based on EFSA'sampeventid)
## serology
wild_data_agg_serology <- wild_data |>
  filter(analysis_type=="Serology") |>
  summarize(
    .by = c(species_type,
            country_name,
            country_code,
            country_type,
            nuts_code,
            longitude,
            latitude,
            date_sampling,
            sampling_event_id,
            scientific_name,
            common_name,
            order, 
            species_group,
            efsa_sampling_event_id),
    serology_result=ifelse(sum(result_value=="Positive")>0,"Positive","Negative"),
    positive_serotype=as.character(ifelse(serology_result=="Negative",NA,
                          ifelse(sum(antigen_h=='H5'&result_value=="Positive")>0 & 
                            sum(antigen_h=='H7'&result_value=="Positive")>0,"H5 - H7",
                          ifelse(sum(antigen_h=='H5'&result_value=="Positive")>0,"H5",
                          ifelse(sum(antigen_h=='H7'&result_value=="Positive")>0,"H7",
                          "other"))))),
    negative_serotype=as.character(ifelse(sum(antigen_h=="H5")>0 & 
                               sum(antigen_h=='H5'&result_value=="Positive")==0 & 
                               sum(antigen_h=="H7")>0 &
                               sum(antigen_h=='H7'&result_value=="Positive")==0,"Non H5 - Non H7",
                                    ifelse(sum(antigen_h=="H5")>0 & sum(antigen_h=="H7")==0 & sum(antigen_h=='H5'&result_value=="Positive")==0,"Non H5",
                                    ifelse(sum(antigen_h=="H5")==0 & sum(antigen_h=="H7")>0 & sum(antigen_h=='H7'&result_value=="Positive")==0,"Non H7",
                                                  "No serotype")))),
    n_tests_sero=n() 
  ) |>
  ungroup()

table(wild_data_agg_serology$serology_result, wild_data_agg_serology$positive_serotype, useNA="ifany")
table(wild_data_agg_serology$serology_result, wild_data_agg_serology$negative_serotype, useNA="ifany")

## virology
wild_data_agg_virology <- wild_data |>
  filter(analysis_type=="Virology") |>
  summarize(
    .by = c(species_type,
            country_name,
            country_code,
            country_type,
            nuts_code,
            longitude,
            latitude,
            date_sampling,
            sampling_event_id,
            scientific_name,
            common_name,
            order, 
            species_group,
            efsa_sampling_event_id),
    virology_result=ifelse(sum(result_value=="Positive")>0,"Positive","Negative"),
    pathogenicity=ifelse(virology_result=="Negative",NA,
                         ifelse(sum(pathogen=='HPAI'&result_value=="Positive")>0,"HPAI",
                                ifelse(sum(pathogen=='HPAI'&result_value=="Negative")>0,"LPAI",
                                       "Not defined"))),
    h_type=ifelse(virology_result=="Negative",NA,
                  paste(sort(unique(antigen_h[result_value=="Positive"])), collapse=" - ")),
    h_type=replace_when(h_type, h_type=="Not Available"~"Not typed"),
    h_type=str_remove(h_type," - Not Available"),
    n_type=ifelse(virology_result=="Negative",NA,paste(sort(unique(antigen_n[result_value=="Positive"])), collapse=" - ")),
    n_type=replace_when(n_type, n_type=="Not Available"~"Not typed"),
    n_type=str_remove(n_type," - Not Available"),
    negative_h5=ifelse(sum(antigen_h=="H5")>0 & sum(antigen_h=='H5'&result_value=="Positive")==0,TRUE,FALSE),
    negative_h7=ifelse(sum(antigen_h=="H7")>0 & sum(antigen_h=='H7'&result_value=="Positive")==0,TRUE,FALSE),
    negative_viro=ifelse(negative_h5 & negative_h7, "Non H5 - Non H7",
                         ifelse(negative_h5, "Non H5",
                                ifelse(negative_h7, "Non H7", "Not typed"))),
    subtype = ifelse(virology_result=="Negative",NA,
                     paste(sort(unique(typing_result[result_value=="Positive"])), collapse=" - ")),
    subtype =replace_when(subtype, 
                          grepl("- Untyped", subtype) ~ str_remove(subtype," - Untyped")),
    subtype =replace_when(subtype, 
                          grepl("Nx - Hx", subtype) & str_count(subtype, "-") < 2 ~ str_remove(subtype, "Nx - Hx")),
    subtype =replace_when(subtype, 
                           grepl("H5N5 - H5Nx - HxN5", subtype)  ~ "H5N5",
                           grepl("H5N1 - H5Nx - HxN1", subtype)  ~ "H5N1"),
    n_tests_viro=n(),
    viro_positive_samples=ifelse(virology_result=="Negative","All negative",paste(sort(unique(sample_type[result_value=="Positive"])), collapse = " - ")) 
  ) |>
  select(-negative_h5, -negative_h7) |>
  ungroup()

table(wild_data_agg_virology$virology_result, wild_data_agg_virology$pathogenicity, useNA="ifany")
table(wild_data_agg_virology$h_type, useNA="ifany")
table(wild_data_agg_virology$h_type, wild_data_agg_virology$pathogenicity, useNA="ifany")
table(wild_data_agg_virology$n_type, useNA="ifany")
table(wild_data_agg_virology$virology_result, wild_data_agg_virology$h_type, useNA="ifany")
table(wild_data_agg_virology$virology_result, wild_data_agg_virology$negative_viro, useNA="ifany")
table(wild_data_agg_virology$virology_result, wild_data_agg_virology$viro_positive_samples, useNA="ifany")


table(wild_data_agg_virology$subtype, useNA="ifany")
table(wild_data_agg_virology$subtype, wild_data_agg_virology$pathogenicity, useNA="ifany")

## generic information
wild_data_agg_generic <- wild_data |>
  summarize(
    .by = c(species_type,
            country_name,
            country_code,
            country_type,
            nuts_code,
            longitude,
            latitude,
            date_sampling,
            sampling_event_id,
            scientific_name,
            common_name,
            order, 
            species_group,
            #animal_id,
            efsa_sampling_event_id),
    sampling_method=unique(sampling_method),
    #sampling_method=paste(unique(sort(sampling_method)), collapse = " - "),
    n_animals_sampled= ifelse(unique (sampling_method) =="Individual",1,max(n_animals_sampled)) ,
    prog_info=paste(unique(sort(prog_info)), collapse = " - "),
    prog_type=paste(unique(sort(prog_type)), collapse = " - "),
    target_group=paste(unique(sort(target_group)), collapse = " - "),
    surveillance_type=paste(unique(sort(surveillance_type)), collapse = " - "),
    analysis_type=paste(unique(sort(analysis_type)), collapse = " - "),
    n_samples = n_distinct(sample_id)
  )

table(wild_data_agg_generic$prog_info, useNA="ifany")
table(wild_data_agg_generic$prog_type, useNA="ifany")
table(wild_data_agg_generic$target_group, useNA="ifany")
table(wild_data_agg_generic$surveillance_type, useNA="ifany")

wild_data_agg <- wild_data_agg_generic |>
  left_join(wild_data_agg_serology,
            by=c("species_type","country_name","country_code","country_type","nuts_code","longitude","latitude","date_sampling", "sampling_event_id","scientific_name", "common_name", "order", "species_group", "efsa_sampling_event_id")) |>
  left_join(wild_data_agg_virology,
            by=c("species_type","country_name","country_code","country_type", "nuts_code","longitude","latitude","date_sampling", "sampling_event_id","scientific_name", "common_name", "order", "species_group", "efsa_sampling_event_id"))

rm(wild_data_agg_generic,wild_data_agg_serology,wild_data_agg_virology)

wild_data_agg <- wild_data_agg |>
  mutate(serology_result=ifelse(is.na(serology_result),"Not tested",serology_result),
         virology_result=ifelse(is.na(virology_result),"Not tested",virology_result),
         n_tests_sero=ifelse(is.na(n_tests_sero),0,n_tests_sero),
         n_tests_viro=ifelse(is.na(n_tests_viro),0,n_tests_viro)
  ) |>
  rename(animal_id=efsa_sampling_event_id)

table(wild_data_agg$serology_result,useNA = 'ifany')
table(wild_data_agg$virology_result,useNA = 'ifany')
table(wild_data_agg$serology_result,wild_data_agg$virology_result,useNA = 'ifany')
summary(wild_data_agg$n_tests_sero)
summary(wild_data_agg$n_tests_viro)
summary(wild_data_agg$n_animals_sampled)
table(wild_data_agg$sampling_method,useNA = 'ifany')
table(wild_data_agg$sampling_method,wild_data_agg$n_animals_sampled,useNA = 'ifany')
table(wild_data_agg$species_type,useNA = 'ifany')
table(wild_data_agg$prog_info,useNA = 'ifany')
table(wild_data_agg$target_group,useNA = 'ifany')
table(wild_data_agg$surveillance_type,useNA = 'ifany')
table(wild_data_agg$prog_type,useNA = 'ifany')
table(wild_data_agg$viro_positive_samples[wild_data_agg$virology_result=="Positive"],useNA = 'ifany')

## Add aggregate, event-level variables for serology and virology results
wild_data_agg <- wild_data_agg |>
  group_by(species_type,
           country_name, 
           country_code,
           country_type,
           nuts_code,
           longitude,
           latitude,
           date_sampling, 
           sampling_event_id
           ) |>
  mutate(
    # Viral detection
    virology_result_event=paste(unique(sort(virology_result)), collapse = " - "),
    virology_result_event=replace_when(virology_result_event, 
                                       grepl("Positive", virology_result_event) ~ "Positive",
                                       virology_result_event=="Negative - Not tested" ~ "Negative"),
    pathogenicity_event=paste(unique(sort(pathogenicity)), collapse = " - "),
    pathogenicity_event=replace_when(pathogenicity_event, 
                                     virology_result_event %in% c("Negative", "Not tested") ~ NA,
                                     grepl("HPAI", pathogenicity_event) ~ "HPAI",
                                     pathogenicity_event=="LPAI - Not defined" ~ "Not defined"
    ),
    h_type_event=paste(unique(sort(unlist(strsplit(h_type, " - ")))), collapse = " - "),
    h_type_event=replace_when(h_type_event, 
                              virology_result_event %in% c("Negative", "Not tested") ~ NA,
                              grepl("- Not typed", h_type_event) ~ str_remove(h_type_event," - Not typed")
                              ),
    n_type_event=paste(unique(sort(unlist(strsplit(n_type, " - ")))), collapse = " - "),
    n_type_event=replace_when(n_type_event, 
                              virology_result_event %in% c("Negative", "Not tested") ~ NA,
                              grepl("- Not typed", n_type_event) ~ str_remove(n_type_event," - Not typed")
                              ),
    negative_viro_event=paste(unique(sort(unlist(strsplit(negative_viro, " - ")))), collapse = " - "),
    negative_viro_event=replace_when(negative_viro_event, 
                                     virology_result_event %in% c("Negative", "Not tested") ~ NA,
                                     grepl("- Not typed", negative_viro_event) ~ str_remove(negative_viro_event," - Not typed")
                                     ),
    subtype_event=paste(unique(sort(unlist(strsplit(subtype, " - ")))), collapse = " - "),
    subtype_event=replace_when(subtype_event, 
                               virology_result_event %in% c("Negative", "Not tested") ~ NA,
                               grepl("- Not typed", subtype_event) ~ str_remove(subtype_event," - Not typed")
    ),
    
    n_tests_viro_event=sum(n_tests_viro),
    # Serology
    serology_result_event=paste(unique(sort(serology_result)), collapse = " - "),
    serology_result_event=replace_when(serology_result_event, 
                                       grepl("Positive", serology_result_event) ~ "Positive",
                                       serology_result_event=="Negative - Not tested" ~ "Negative"),
    positive_serotype_event=paste(unique(sort(unlist(strsplit(positive_serotype, " - ")))), collapse = " - "),
    positive_serotype_event=str_trim(replace_when(positive_serotype_event, 
                                                  serology_result_event %in% c("Negative", "Not tested") ~ NA)),
    negative_serotype_event=paste(unique(sort(unlist(strsplit(negative_serotype, "-")))), collapse = " - "),
    negative_serotype_event=str_trim(replace_when(negative_serotype_event, 
                                                  serology_result_event %in% c("Negative", "Not tested") ~ NA
    )),
    n_tests_sero_event=sum(n_tests_sero),
    # General info
    prog_info_event=paste(unique(sort(unlist(strsplit(prog_info, " - ")))), collapse = " - "),
    surveillance_activity_event=replace_when(prog_info_event,
                                            grepl(" - ",prog_info_event) ~ "Mixed",
                                            prog_info_event=="Planned surveillance" ~ "Planned",
                                            prog_info_event=="Reactive surveillance / outbreak-related" ~ "Outbreak-related",
                                            prog_info_event=="Reactive surveillance / suspicion" ~ "Suspicion"),
    prog_type_event=paste(unique(sort(unlist(strsplit(prog_type, " - ")))), collapse = " - "),
    target_group_event=paste(unique(sort(unlist(strsplit(target_group, " - ")))), collapse = " - "),
    surveillance_type_event=paste(unique(sort(unlist(strsplit(surveillance_type, " - ")))), collapse = " - "),
    species_event=paste(unique(sort(unlist(strsplit(common_name, " - ")))), collapse = " - "),
    analysis_type_event=paste(unique(sort(unlist(strsplit(analysis_type, " - ")))), collapse = " - "),
    n_animals_sampled_event=sum(n_animals_sampled),
    n_samples_event = sum(n_samples)
  ) |>
  ungroup() |>
  mutate(n_tests=n_tests_sero+n_tests_viro,
         n_tests_event=n_tests_sero_event+n_tests_viro_event)


table(wild_data_agg$virology_result_event, useNA="ifany")
table(wild_data_agg$pathogenicity_event, useNA="ifany")
table(wild_data_agg$h_type_event, useNA="ifany")
table(wild_data_agg$n_type_event, useNA="ifany")
table(wild_data_agg$negative_viro_event, useNA="ifany")
table(wild_data_agg$subtype_event,wild_data_agg$pathogenicity_event, useNA="ifany")

table(wild_data_agg$serology_result_event, useNA="ifany")
table(wild_data_agg$positive_serotype_event, useNA="ifany")
table(wild_data_agg$negative_serotype_event, useNA="ifany")

table(wild_data_agg$prog_info_event, useNA="ifany")
table(wild_data_agg$surveillance_activity_event, useNA="ifany")
table(wild_data_agg$prog_type_event, useNA="ifany")
table(wild_data_agg$target_group_event, useNA="ifany")
table(wild_data_agg$surveillance_type_event, useNA="ifany")
table(wild_data_agg$species_event, useNA="ifany")
table(wild_data_agg$analysis_type_event, useNA="ifany")

#checking data issue
# a <- wild_data_agg |> filter (subtype_event %in% c ("H13N6", "H1N2", "H7N3", "H9N2", "H9Nx") & pathogenicity_event == "HPAI")
# a <- raw_data |>  filter (sampeventid_id %in% a$animal_id)
# write.csv(a , "error/issue_data_path_oh_DE.csv")


# Save clean dataset
saveRDS(wild_data_agg, file = paste0("clean_data/", "ohs_wild_aggregated_events.rds"))

# Clean up
rm(domestic_data,
   domestic_data_agg,
   wild_data,
   wild_data_agg,
   clean_data,
   raw_data)
