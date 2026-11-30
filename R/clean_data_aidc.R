################################################################################
# CLEAN DATA - AIDC
#
# PURPOSE: cleaning the AIDC (lab) dataset

# Created by: Camille Delavenne
# Last modified by: Anne Meyer
# Last modified on: 2026-04-21

################################################################################

raw_data <- readRDS("rds/aidc.rds")
#table(raw_data$sampy)

###################################
# GENERIC CLEANING AND MATCHING
###################################

table(raw_data$progid[raw_data$sampy==analysis_year],useNA="ifany")
# Lots of abnormal values. Cannot be used to separate domestic from wild birds (previous reports used EU_Poultry and EU_WildBird only)
# Use sampmatcode_prod instead

table(raw_data$proginfo_com[raw_data$sampy==analysis_year],useNA="ifany")
# Variable became mandatory as of 2025 data 

clean_data <- raw_data |>
  select(-country_code) |>
  # keep analysis year only
  filter(sampy==analysis_year) |>
  # dates
  mutate(date_sampling = as.Date(paste0(sampy, "_", sampm, "_", sampd),"%Y_%m_%d"),
         date_submission = as.Date(paste0(analysisy, "_", analysism, "_",analysisd),"%Y_%m_%d")) |>
  # results
  mutate(result_value=recode(resqualvalue_code, "POS"="Positive", "NEG"="Negative", "INC"="Inconclusive"),
         result_value=factor(result_value, levels=c("Positive", "Negative", "Inconclusive"))
         ) |>
  # pathogen type
  left_join(pathogen_reference_table, by=c("paramcode_base"="paramcode_base_desc")) |>
  # H/N types  
  mutate (typing_result = case_when(paramcode_anth == "Not Available" & paramcode_antn == "Not Available" ~  "Untyped",
                                    paramcode_anth == "Not Available" & paramcode_antn != "Not Available" ~  paste0("Hx", paramcode_antn),
                                    paramcode_anth != "Not Available" & paramcode_antn == "Not Available" ~  paste0(paramcode_anth, "Nx"),
                                    paramcode_anth != "Not Available" & paramcode_antn != "Not Available" ~  paste0(paramcode_anth, paramcode_antn)
                                )) |>
  # countries
  left_join(country_reference_table, by=c("country"="country_efsa")) |>
  # species 
  mutate(sampmatcode_source=str_replace(sampmatcode_source,"’","'")) |>
  mutate(sampmatcode_source=str_replace(sampmatcode_source,"  "," ")) |>
  left_join(ssd2_species_reference_table |> select(sampmatcode_source_desc, common_name, scientific_name, order, species_group), by = c("sampmatcode_source"="sampmatcode_source_desc")) |>
  # poultry category
  left_join(poultry_category_reference_table, by = c("sampmatcode_source","sampmatcode_fpurpose")) |>
  mutate(poultry_category=ifelse(sampmatcode_prod=="Wild or gathered or hunted","Not applicable (wild birds)",poultry_category)) |>
  mutate(poultry_category=ifelse(species_group=="Mammals","Not applicable (mammals)",poultry_category)) |>
  # establishments: creating unique identifiers by adding the country code
  mutate(
    sampunitids_subunitid=ifelse(sampunitids_subunitid=="N_A",NA,paste0(country_code,"/",sampunitids_subunitid)),
    establishment_id=ifelse(sampmatcode_prod=="Wild or gathered or hunted","Not applicable (wild)",sampunitids_subunitid)) |>
  # number of animals sampled
  mutate(n_animals_sampled=ifelse(sampmethod=="Individual",1,sampsize)) |>
  # type of analysis method
  left_join(method_reference_table, by = c("anmethcode"="anmethcode_desc")) |>
  # matrix types
  left_join(matrix_reference_table, by = c("sampmattype"="sampmattype_desc","sampmatcode_base"="sampmatcode_base_desc","sampmatcode_prod"="sampmatcode_prod_desc")) |>
  mutate(species_type=ifelse(species_group=="Mammals" & species_type=="Domestic animals","Domestic mammals",
                             ifelse(species_group=="Mammals" & species_type=="Wild animals","Wild mammals",       
                             species_type))) |>
  mutate(species_type=recode(species_type, "Domestic animals"="Domestic birds","Wild animals"="Wild birds")) |>
  # surveillance goal
  left_join(prog_info_reference_table, by="proginfo_com") |>
  left_join(target_group_reference_table, by="target_group") |>
  # type of sample
  mutate(sample_type =  str_replace(sampmatcode_part,fixed(" (as part-nature)"),"")) |>
  # fields to keep for analysis
  select(
    # sample identification
    establishment_id,
    sampeventid, 
    sampid,
    sampinfo_origsampid,
    sampunitids_animalid,
    resid, 
    sampmethod,
    n_animals_sampled,
    sample_type,
    # location and date
    country_name,
    country_code,
    country_type,
    sampinfo_latitude, 
    sampinfo_longitude, 
    samparea_code,
    sampmattype,
    date_sampling,
    date_submission,
    # program
    target_group, 
    surveillance_type,
    progtype,
    prog_info,
    acttaken,
    # analyses
    anmethcode,
    analysis_type,
    pathogen, 
    paramcode_anth, 
    paramcode_antn, 
    result_value,
    typing_result,
    # host
    common_name,
    sampmatcode_source,
    scientific_name,
    order,
    species_group,
    species_type,
    sampmatcode_fpurpose,
    poultry_category
    ) |>
  rename(
    sampling_event_id=sampeventid, 
    sample_id=sampid, 
    animal_id=sampunitids_animalid,
    original_sample_id=sampinfo_origsampid,
    sampling_method=sampmethod,
    latitude=sampinfo_latitude, 
    longitude=sampinfo_longitude, 
    nuts_code=samparea_code,
    antigen_h=paramcode_anth, 
    antigen_n=paramcode_antn,
    result_id=resid,
    test_type=anmethcode,
    prog_type=progtype,
    action_taken=acttaken
       )

# Data checks
# nrow(clean_data)
# summary(clean_data$date_sampling)
# summary(clean_data$date_submission)
# 
# nrow(clean_data |> filter(is.na(typing_result)))
# table(clean_data$typing_result, useNA='ifany')
# 
# nrow(clean_data |> filter(is.na(analysis_type)))
# table(clean_data$analysis_type, useNA='ifany')
# table(clean_data$test_type, clean_data$analysis_type, useNA='ifany')
# note the (rare) use of AGID tests, which were not used in some of the earlier datasets (cf comment in 2023 script)

# table(clean_data$country_name, useNA='ifany')
# table(clean_data$country_code, useNA='ifany')
# table(clean_data$country_type, useNA='ifany')
# 
# nrow(clean_data |> filter(is.na(nuts_code)))
# table(clean_data$nuts_code, useNA='ifany')
# unique(nchar(clean_data$nuts_code))
# 
# nrow(clean_data |> filter(is.na(pathogen)))
# table(clean_data$pathogen, useNA='ifany')
# 
# nrow(clean_data |> filter(is.na(species_type)))
# table(clean_data$species_type, useNA='ifany')
# 
# nrow(clean_data |> filter(is.na(species_group)))
# table(clean_data$species_group, useNA='ifany')
# #write.csv(clean_data |> filter(is.na(species_group)) |> select(sampmatcode_source) |> unique(), "error/aidc_missing_species_mappings.csv")
# 
# nrow(clean_data |> filter(is.na(poultry_category)))
# table(clean_data$poultry_category, useNA='ifany')
# #write.csv(clean_data |> filter(is.na(poultry_category)) |> select(sampmatcode_source,sampmatcode_fpurpose) |> unique(), "error/aidc_missing_poultry_mappings.csv")
# 
# nrow(clean_data |> filter(is.na(result_value)))
# table(clean_data$result_value,useNA="ifany")
# 
# table(clean_data$sampmattype,useNA="ifany")
# 
# table(clean_data$sampling_method,useNA="ifany")
# table(clean_data$n_animals_sampled,useNA="ifany")
clean_data$n_animals_sampled <- as.numeric(clean_data$n_animals_sampled)

table(clean_data$sample_type, useNA='ifany')

#clean_data$latitude <- as.numeric(clean_data$latitude) #Removed beacuse not used and annonymised
#clean_data$longitude <- as.numeric(clean_data$longitude) #Removed beacuse not used and annonymised

nrow(clean_data |> filter(is.na(establishment_id)))
nrow(clean_data |> filter(establishment_id=="N_A"))

# table(clean_data$surveillance_type, useNA='ifany')
# table(clean_data$target_group, useNA='ifany')
# table(clean_data$prog_info, useNA='ifany')
# table(clean_data$prog_type, useNA='ifany')
# 
# table (clean_data$subtype_lpai, useNA='ifany')

###################################
# DOMESTIC ANIMALS 
###################################

# Investigate poultry establishment visits: number of species
#poultry_visits <- clean_data |>
#  filter(species_type=="Domestic birds") |>
#  group_by(establishment_id, date_sampling) |>
#  summarize(n_species=n_distinct(common_name))
#table(poultry_visits$n_species)
#poultry_visits |> filter(n_species > 1)
# => some establishment/date combinations have more than one species => consider as a single establishment

# Investigate poultry establishment visits: number of poultry categories
#poultry_visits <- clean_data |>
#  filter(species_type=="Domestic animals") |>
#  group_by(establishment_id, date_sampling) |>
#  summarize(n_cats=n_distinct(poultry_category))
#table(poultry_visits$n_cats)
#poultry_visits |> filter(n_cats > 1)
# => some establishment/date combinations have more than one poultry category 
# => decision to consider multiple poultry categories in a given establishment/date combination as a single establishment visit
# => to match ADIS reporting level

# Number of visits per establishment (ranked by sampling dates)
domestic_data <- clean_data |>
  filter(species_type %in% c("Domestic birds","Domestic mammals")) |>

  group_by(country_name, nuts_code, establishment_id, species_type) |>
  mutate(
    n_events=n_distinct(date_sampling),
    establishment_event_id=dense_rank(date_sampling),
    establishment_event_id_m=dense_rank(common_name ),
    # if birds AND mammals sampled in same event => consider as two events and also consider mammal sampling events per species and date
    unique_identifier=paste0(establishment_id, "/", ifelse(species_type=="Domestic birds", paste0("b/", str_pad(establishment_event_id, 2, pad = "0")), 
                                                           paste0("m/", str_pad((establishment_event_id_m+establishment_event_id), 2, pad = "0") ))) 
    )|>
  ungroup() 

length(unique(domestic_data$unique_identifier)) 
length(unique(domestic_data$sampling_event_id)) 


# checks
# a <- domestic_data |>
#  filter (species_type == "Domestic mammals") |>   
#  group_by(unique_identifier, country_name, latitude, longitude, scientific_name, date_sampling) 
# b <- unique (a$unique_identifier)
# nrow (a) == length (b)

# => use the newly create unique identifier for sampling events instead
domestic_data <- domestic_data |>
  rename(efsa_sampling_event_id=sampling_event_id,
         sampling_event_id=unique_identifier)

length(unique(domestic_data$sampling_event_id)) 

# When a positive virology event is followed by more sampling/testing during the next 14 days => consider as a single event
## Isolate these cases:
positive_follow_ups <- domestic_data |> 
  filter(analysis_type=="Virology"&result_value=="Positive") |>
  select(species_type,establishment_id,date_sampling,sampling_event_id) |> 
  unique() |>
   left_join(
      domestic_data |> 
        select(species_type,establishment_id,date_sampling,sampling_event_id) |>
        rename(follow_up_date_sampling=date_sampling,
               follow_up_sampling_event_id=sampling_event_id) |> 
        unique(),
      by=c("establishment_id","species_type"),
      relationship = "many-to-many"
    ) |>
  filter(follow_up_date_sampling-date_sampling > 0 & follow_up_date_sampling-date_sampling <= 14) |>
  unique() |>
  # if 3 dates within 14 days => group all under the first sampling_event_id
  arrange(species_type,establishment_id,date_sampling) |>
  group_by(species_type,establishment_id) |>
  filter(!date_sampling %in% unique(follow_up_date_sampling)) |>
  rename(initial_date_sampling=date_sampling,
         date_sampling=follow_up_date_sampling,
         initial_sampling_event_id=sampling_event_id,
         sampling_event_id=follow_up_sampling_event_id)

# Modify the sampling_event_id in the dataset. Add a column with the initial sampling date for the follow-up events.
domestic_data <- domestic_data |>
  left_join(
    positive_follow_ups, 
    by=c("species_type","establishment_id","date_sampling","sampling_event_id")
  ) |>
  mutate(sampling_event_id=ifelse(!is.na(initial_sampling_event_id),initial_sampling_event_id,sampling_event_id)) |>
  select(-initial_sampling_event_id)

length(unique(domestic_data$sampling_event_id)) 



# Analysis of follow-up sampling and investigation
# When a sample is marked as a follow-up sample (it has a reference in sampinfo_origsampid), can we find the original sample in the dataset?
#matched_data <- domestic_data |> 
#  filter(original_sample_id!="N_A") |>
#  select(country_name,establishment_id,date_sampling,original_sample_id) |> 
#  left_join(
#    domestic_data |> 
#      select(country_name,establishment_id,date_sampling,sample_id) |>
#      rename(original_establishment_id=establishment_id,
#             original_date_sampling=date_sampling),
#    by=c("original_sample_id"="sample_id")
#  ) 
#nrow(matched_data) 
#nrow(matched_data[!is.na(matched_data$original_establishment_id),]) 

# When a sample is marked as needed a follow-up sample (via field acttaken), can we find the next sample in the dataset?
#matched_data <- domestic_data |> 
#  filter(action_taken=="Follow-up investigation") |>
#  select(country_name,establishment_id,date_sampling,sample_id) |> 
#  left_join(
#    domestic_data |> 
#      select(country_name,establishment_id,date_sampling,original_sample_id) |>
#      rename(follow_up_establishment_id=establishment_id,
#             follow_up_date_sampling=date_sampling),
#    by=c("sample_id"="original_sample_id")
#  ) 
#nrow(matched_data)
#nrow(matched_data[!is.na(matched_data$follow_up_establishment_id),]) 

# If no link via "origsampid", can we find follow-up visits by date only?
#matched_data <- domestic_data |> 
#  filter(action_taken=="Follow-up investigation") |>
#  group_by(country_name,establishment_id,date_sampling) |>
#  summarize(init_poultry_category=paste(sort(unique(poultry_category)),collapse=" - ")) |>
#  rename(init_date=date_sampling) |>
#  left_join(
#    domestic_data |> 
#      group_by(establishment_id,date_sampling) |>
#      summarize(poultry_category=paste(sort(unique(poultry_category)),collapse=" - ")),
#    by="establishment_id",
#    relationship = "many-to-many"
#  ) |>
#  filter(init_date!=date_sampling) |>
#  ungroup()

#nrow(matched_data |> select(establishment_id,init_date) |> unique()) 
#length(unique(matched_data$establishment_id)) 
#nrow(matched_data)
#nrow(matched_data |> filter(init_date<date_sampling))
#nrow(matched_data |> filter(init_date<date_sampling) |> select(establishment_id) |> unique()) 



# Investigate programme type and information
sampling_events <- domestic_data |>
  summarize(.by = c(species_type, 
                    country_name, 
                    nuts_code, 
                    longitude, 
                    latitude, 
                    establishment_id, 
                    date_sampling, 
                    establishment_event_id,
                    sampling_event_id
                    ),
            n_prog_type=n_distinct(prog_type),
            prog_type=paste(unique(sort(prog_type)), collapse = " - "),
            n_prog_info=n_distinct(prog_info),
            prog_info=paste(unique(sort(prog_info)), collapse = " - ")
  ) 

# table(sampling_events$n_prog_type)
# table(sampling_events$prog_type[sampling_events$n_prog_type==1],useNA = 'ifany')
# table(sampling_events$prog_type[sampling_events$n_prog_type>1],useNA = 'ifany')
# table(sampling_events$n_prog_info)
# table(sampling_events$prog_info[sampling_events$n_prog_info>1],useNA = 'ifany')
# Same for surveillance goal

# create aggregated data frame: one record per establishment, date and poultry cat.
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
            initial_date_sampling,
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

# table(domestic_data_agg_serology$serology_result, domestic_data_agg_serology$positive_serotype, useNA="ifany")
# table(domestic_data_agg_serology$serology_result, domestic_data_agg_serology$negative_serotype, useNA="ifany")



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
            initial_date_sampling,
            establishment_event_id, 
            sampling_event_id,
            poultry_category),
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
    negative_viro=ifelse(virology_result=="Negative",NA,
                         ifelse(negative_h5 & negative_h7, "Non H5 - Non H7",
                         ifelse(negative_h5, "Non H5",
                                ifelse(negative_h7, "Non H7", "Not typed")))),
    
    n_tests_viro=n()
  ) |>
  select(-negative_h5, -negative_h7)


table(domestic_data_agg_virology$virology_result, domestic_data_agg_virology$pathogenicity, useNA="ifany")
table(domestic_data_agg_virology$h_type, useNA="ifany")
table(domestic_data_agg_virology$h_type, domestic_data_agg_virology$pathogenicity, useNA="ifany")
table(domestic_data_agg_virology$n_type, useNA="ifany")
table(domestic_data_agg_virology$negative_viro, useNA="ifany")
table(domestic_data_agg_virology$virology_result, domestic_data_agg_virology$h_type, useNA="ifany")
table(domestic_data_agg_virology$virology_result, domestic_data_agg_virology$negative_viro, useNA="ifany")



# Investigate H5 classified as "Undefined" pathogenicity
#undefined_h5 <-
#  domestic_data_agg_virology |> 
#  filter(h_type=="H5", pathogenicity=="Not defined") |> 
#  select(establishment_id, poultry_category, date_sampling) |> 
#  unique() |> 
#  data.frame()

#domestic_data |> 
#  inner_join(undefined_h5, by=c("establishment_id","date_sampling","poultry_category")) |>
#  filter(analysis_type=="Virology") |>
#  select(pathogen) |>
#  unique() |>
#  data.frame()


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
            initial_date_sampling,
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
    )

table(domestic_data_agg_generic$prog_info, useNA="ifany")
table(domestic_data_agg_generic$prog_type, useNA="ifany")
table(domestic_data_agg_generic$target_group, useNA="ifany")
table(domestic_data_agg_generic$surveillance_type, useNA="ifany")
table(domestic_data_agg_generic$species, useNA="ifany")
table(domestic_data_agg_generic$production, useNA="ifany")
table(domestic_data_agg_generic$analysis_type, useNA="ifany")
table(domestic_data_agg_generic$poultry_category, useNA="ifany")

## number of animals tested
domestic_data_agg_animals <- domestic_data |>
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
            initial_date_sampling,
            establishment_event_id, 
            sampling_event_id,
            poultry_category,
            efsa_sampling_event_id),
    n_animals_sampled=ifelse(unique (sampling_method) =="Individual",1,max(n_animals_sampled)) 
  ) |>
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
            initial_date_sampling,
            establishment_event_id, 
            sampling_event_id,
            poultry_category),
    n_animals_sampled=sum(n_animals_sampled)) 

domestic_data_agg <- domestic_data_agg_generic |>
  left_join(domestic_data_agg_animals,
            by=c("species_type","country_name","country_code","country_type","nuts_code","longitude","latitude","establishment_id","date_sampling","initial_date_sampling","establishment_event_id","sampling_event_id",            
"poultry_category")) |>
  left_join(domestic_data_agg_serology,
            by=c("species_type","country_name","country_code","country_type","nuts_code","longitude","latitude","establishment_id","date_sampling","initial_date_sampling","establishment_event_id","sampling_event_id",            
                 "poultry_category")) |>
  left_join(domestic_data_agg_virology,
            by=c("species_type","country_name","country_code","country_type","nuts_code","longitude","latitude","establishment_id","date_sampling","initial_date_sampling","establishment_event_id","sampling_event_id",            
                 "poultry_category"))

rm(domestic_data_agg_generic,domestic_data_agg_serology,domestic_data_agg_virology,domestic_data_agg_animals
   )

domestic_data_agg <- domestic_data_agg |>
  mutate(serology_result=ifelse(is.na(serology_result),"Not tested",serology_result),
         virology_result=ifelse(is.na(virology_result),"Not tested",virology_result),
         n_tests_sero=ifelse(is.na(n_tests_sero),0,n_tests_sero),
         n_tests_viro=ifelse(is.na(n_tests_viro),0,n_tests_viro)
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
table(domestic_data_agg$analysis_type,useNA = 'ifany')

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
                                             grepl(" - ",prog_info_event) &  pathogenicity_event !="HPAI" ~ "Mixed", #if additonal test in an hpai outbreak estabishement - will be programmed as outbreak-related so will be cleaned 
                                             grepl(" - ",prog_info_event) &  is.na (pathogenicity_event) ~ "Mixed",
                                             pathogenicity_event =="HPAI" & prog_info_event== "Planned surveillance - Reactive surveillance / outbreak-related" ~ "Planned",
                                             pathogenicity_event =="HPAI" & prog_info_event== "Planned surveillance - Reactive surveillance / outbreak-related - Reactive surveillance / suspicion" ~ "Mixed",
                                             pathogenicity_event =="HPAI" & prog_info_event== "Planned surveillance - Reactive surveillance / suspicion" ~ "Mixed",
                                             pathogenicity_event =="HPAI" & prog_info_event== "Reactive surveillance / outbreak-related - Reactive surveillance / suspicion" ~ "Suspicion",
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

# table(domestic_data_agg$virology_result_event, useNA="ifany")
# table(domestic_data_agg$pathogenicity_event, useNA="ifany")
# table(domestic_data_agg$h_type_event, useNA="ifany")
# table(domestic_data_agg$n_type_event, useNA="ifany")
# table(domestic_data_agg$negative_viro_event, useNA="ifany")
# table(domestic_data_agg$subtype_event, useNA="ifany")
# table(domestic_data_agg$subtype_group_event,domestic_data_agg$virology_result_event, useNA="ifany")
# 
# table(domestic_data_agg$serology_result_event, useNA="ifany")
# table(domestic_data_agg$positive_serotype_event, useNA="ifany")
# table(domestic_data_agg$negative_serotype_event, useNA="ifany")
# 
# table(domestic_data_agg$prog_info_event, useNA="ifany")
# table(domestic_data_agg$surveillance_activity_event, domestic_data_agg$pathogenicity_event, useNA="ifany")
# table(domestic_data_agg$prog_type_event, useNA="ifany")
# table(domestic_data_agg$target_group_event, useNA="ifany")
# table(domestic_data_agg$surveillance_type_event, useNA="ifany")
# table(domestic_data_agg$species_event, useNA="ifany")
# table(domestic_data_agg$production_event, useNA="ifany")
# table(domestic_data_agg$analysis_type_event, useNA="ifany")
# table(domestic_data_agg$poultry_category_event, useNA="ifany")
# 

# Save clean dataset
saveRDS(domestic_data_agg, file = paste0("clean_data/", "aidc_domestic_aggregated_events.rds"))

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

# Investigate target group
sampling_events <- wild_data |>
  summarize(
    .by = c(species_type,
                     country_name, 
                     nuts_code,
                     longitude,
                     latitude,
                     date_sampling, 
                     scientific_name, 
                     common_name, 
                     order, 
                     species_group,
                     sampling_event_id),
    n_target_groups=n_distinct(target_group),
    target_group=paste(unique(sort(target_group)), collapse = " - ")
  ) 

table(sampling_events$n_target_groups)
table(sampling_events$target_group[sampling_events$n_target_groups==1],useNA = 'ifany')
table(sampling_events$target_group[sampling_events$n_target_groups>1],useNA = 'ifany')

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
  ) 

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
                          grepl("H5N1 - H5Nx", subtype)  ~ "H5N1",
                          grepl("H5Nx - HxN1", subtype)  ~ "H5N1",
                          grepl("H5Nx - HxN2", subtype)  ~ "H5N2",
                          grepl("H11N2 - HxN2", subtype)  ~ "H11N2",
                          grepl("H5N1 - H5Nx - HxN1", subtype)  ~ "H5N1",
                          grepl("H5N5 - H5Nx - HxN5", subtype)  ~ "H5N5"),
    
    n_tests_viro=n(),
    viro_positive_samples=ifelse(virology_result=="Negative","All negative",paste(sort(unique(sample_type[result_value=="Positive"])), collapse = " - ")) 
    ) |>
  select(-negative_h5, -negative_h7) 

# table(wild_data_agg_virology$virology_result, wild_data_agg_virology$pathogenicity, useNA="ifany")
# table(wild_data_agg_virology$h_type, useNA="ifany")
# table(wild_data_agg_virology$h_type, wild_data_agg_virology$pathogenicity, useNA="ifany")
# table(wild_data_agg_virology$n_type, useNA="ifany")
# table(wild_data_agg_virology$virology_result, wild_data_agg_virology$h_type, useNA="ifany")
# table(wild_data_agg_virology$n_type, wild_data_agg_virology$h_type, useNA="ifany")
# table(wild_data_agg_virology$virology_result, wild_data_agg_virology$negative_viro, useNA="ifany")
# table(wild_data_agg_virology$virology_result, wild_data_agg_virology$viro_positive_samples, useNA="ifany")
# 
# table(wild_data_agg_virology$subtype, useNA="ifany")
# table(wild_data_agg_virology$subtype, wild_data_agg_virology$pathogenicity, useNA="ifany")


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
            efsa_sampling_event_id),
    sampling_method=unique(sampling_method),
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
            by=c("species_type","country_name","country_code","country_type", "nuts_code","longitude","latitude","date_sampling", "sampling_event_id","scientific_name", "common_name","order", "species_group", "efsa_sampling_event_id")) |>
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

# table(wild_data_agg$serology_result,useNA = 'ifany')
# table(wild_data_agg$virology_result,useNA = 'ifany')
# table(wild_data_agg$serology_result,wild_data_agg$virology_result,useNA = 'ifany')
# summary(wild_data_agg$n_tests_sero)
# summary(wild_data_agg$n_tests_viro)
# summary(wild_data_agg$n_animals_sampled)
# table(wild_data_agg$sampling_method,useNA = 'ifany')
# table(wild_data_agg$sampling_method,wild_data_agg$n_animals_sampled,useNA = 'ifany')
# table(wild_data_agg$species_type,useNA = 'ifany')
# table(wild_data_agg$prog_info,useNA = 'ifany')
# table(wild_data_agg$target_group,useNA = 'ifany')
# table(wild_data_agg$surveillance_type,useNA = 'ifany')
# table(wild_data_agg$prog_type,useNA = 'ifany')
# table(wild_data_agg$viro_positive_samples[wild_data_agg$virology_result=="Positive"],useNA = 'ifany')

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
    
    subtype_event=paste(unique(sort(unlist(strsplit(subtype, " - ")))), collapse = " - "),
    subtype_event=replace_when(subtype_event, 
                                 virology_result_event %in% c("Negative", "Not tested") ~ NA,
                                 grepl("- Untyped", subtype_event) ~ str_remove(subtype_event," - Untyped")
    ),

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
    species_event=paste(unique(sort(unlist(strsplit(common_name, " - ")))), collapse = " - "),
    analysis_type_event=paste(unique(sort(unlist(strsplit(analysis_type, " - ")))), collapse = " - "),
    n_animals_sampled_event=sum(n_animals_sampled),
    n_samples_event = sum(n_samples)
  ) |>
  ungroup() |>
  mutate(n_tests=n_tests_sero+n_tests_viro,
         n_tests_event=n_tests_sero_event+n_tests_viro_event)

# table(wild_data_agg$virology_result_event, useNA="ifany")
# table(wild_data_agg$pathogenicity_event, useNA="ifany")
# table(wild_data_agg$h_type_event, useNA="ifany")
# table(wild_data_agg$n_type_event, useNA="ifany")
# table(wild_data_agg$h_type_event,wild_data_agg$n_type_event, useNA="ifany")
# table(wild_data_agg$negative_viro_event, useNA="ifany")
# table(wild_data_agg$subtype_event,wild_data_agg$pathogenicity_event, useNA="ifany")
# 
# table(wild_data_agg$serology_result_event, useNA="ifany")
# table(wild_data_agg$positive_serotype_event, useNA="ifany")
# table(wild_data_agg$negative_serotype_event, useNA="ifany")
# 
# table(wild_data_agg$prog_info_event, useNA="ifany")
# table(wild_data_agg$surveillance_activity_event, useNA="ifany")
# table(wild_data_agg$prog_type_event, useNA="ifany")
# table(wild_data_agg$target_group_event, useNA="ifany")
# table(wild_data_agg$surveillance_type_event, useNA="ifany")
# table(wild_data_agg$species_event, useNA="ifany")
# table(wild_data_agg$analysis_type_event, useNA="ifany")




# Save clean dataset
saveRDS(wild_data_agg, file = paste0("clean_data/", "aidc_wild_aggregated_events.rds"))

# Clean up
rm(domestic_data,
   domestic_data_agg,
   wild_data,
   wild_data_agg,
   clean_data,
   raw_data,
   sampling_events,
   positive_follow_ups)

