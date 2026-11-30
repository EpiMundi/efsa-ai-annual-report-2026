################################################################################
# CLEAN DATA - SENTINEL SURVEILLANCE
#
# PURPOSE: cleaning the sentinel surveillance dataset

# Created by: Camille Delavenne
# Last modified by: Anne Meyer
# Last modified on: 2026-04-19

################################################################################

raw_data <- readRDS("rds/sentinel.rds")
#names(raw_data)
#nrow(raw_data)
#head(raw_data)
#table(raw_data$year_of_sampling)
#table(raw_data$target_group, useNA="ifany")

###################################
# GENERIC CLEANING AND MATCHING
###################################

clean_data <- raw_data |>
  filter(year_of_sampling==analysis_year) |>
  # exclude samples in mussels
  filter(target_group!="[NEW] Mussel") |>
  # dates
  mutate(date_sampling = as.Date(paste0(year_of_sampling, "_", month_of_sampling, "_",day_of_sampling),"%Y_%m_%d"),
         date_submission = as.Date(paste0(year_of_submission, "_", month_of_submission, "_",day_of_submission),"%Y_%m_%d")) |>
  # results
  mutate(result_value=recode(result_qualitative_value, "POS"="Positive", "NEG"="Negative", "INC"="Inconclusive"),
         result_value=factor(result_value, levels=c("Positive", "Negative", "Inconclusive"))
         ) |>
  # pathogen type
  mutate(`lpai-hpai`=ifelse(is.na(`lpai-hpai`),"",`lpai-hpai`)) |>
  left_join(pathogen_reference_table, by=c("lpai-hpai"="paramcode_base_desc")) |>
  # H/N types
  mutate(antigen_h =  sub(".*\\[(.+)\\].*", "\\1", antigen_h),
         antigen_n =  sub(".*\\[(.+)\\].*", "\\1", antigen_n),
         typing_result = case_when(is.na(antigen_h) & is.na(antigen_n) ~  "Untyped",
                                    is.na(antigen_h) & !is.na(antigen_n) & result_value == "Positive" ~  paste0("Hx", antigen_n), #to get info subtype
                                    !is.na(antigen_h) & is.na(antigen_n) & result_value == "Positive" ~  paste0(antigen_h, "Nx"), #to get info subtype
                                    !is.na(antigen_h) & !is.na(antigen_n) & result_value == "Positive" ~  paste0(antigen_h, antigen_n)), #to get info subtype
         isolate = case_when (is.na(repository_for_isolate_id) ~ TRUE,
                              .default = FALSE))|>
  # countries
  # Retaining Georgia data
  mutate(country_desc =  sub(".*\\[(.+)\\].*", "\\1", country_of_sampling)) |>
  left_join(country_reference_table, by=c("country_desc"="country_efsa")) |>
  # species 
  left_join(sentinel_species_reference_table |> select(animal_species, scientific_name, common_name, order, species_group), by = "animal_species") |>
  # number of animals sampled
  mutate(sampmethod_desc =  sub(".*\\[(.+)\\].*", "\\1", sampling_method),
         n_animals_sampled=ifelse(sampmethod_desc=="Individual",1,1)) |> # sample size not available for pools => using 1 (used for fecal samples only)
  # type of analysis method
  mutate(anmethcode_desc =  sub(".*\\[(.+)\\].*", "\\1", analytical_method)) |>
  left_join(method_reference_table, by = "anmethcode_desc") |>
  # matrix type: Sentinel data is varied (mammals, mollusc...)
  mutate(species_type = case_when ( species_group == "Mammals" ~ "Wild mammals",
                                    species_group == "Environment" ~ "Environment",
    .default = "Wild birds")) |>
    # target surveillance group
  mutate(target_group_desc = ifelse(substr(target_group,1,5)=="[NEW]",
                                    substr(target_group,7,nchar(target_group)),
                                    sub(".*\\[(.+)\\].*", "\\1", target_group)
         )) |>
  left_join(target_group_reference_table, by=c("target_group_desc"="target_group")) |>
  # surveillance goal
  mutate(prog_info="Sentinel",
         prog_type="Sentinel"
         ) |>
  # type of sample
  mutate(sample_type =  sub(".*\\[(.+)\\].*", "\\1", sampled_part_of_animal)) |>
  # fields to keep for analysis
  select(
    # sample identification
    sample_taken_id_code,
    animal_identifier,
    sampmethod_desc,
    n_animals_sampled,
    sample_type,
    # location and date
    country_name,
    country_type,
    country_code,
    latitude_of_sampling, 
    longitude_of_sampling, 
    area_of_sampling,
    date_sampling,
    date_submission,
    # program
    target_group_desc, 
    prog_type,
    surveillance_type,
    prog_info,
    # analyses
    anmethcode_desc,
    analysis_type,
    pathogen, 
    antigen_h, 
    antigen_n, 
    result_value,
    typing_result,
    isolate,
    #subtype_hpai,
    #subtype_lpai,
    #subtype_undefined,
    # host
    common_name,
    scientific_name,
    order,
    species_group,
    species_type
    ) |>
   rename(animal_id=animal_identifier, 
          sample_id=sample_taken_id_code, 
          target_group=target_group_desc,
          latitude=latitude_of_sampling, 
          longitude=longitude_of_sampling, 
          nuts_code=area_of_sampling,
          sampling_method=sampmethod_desc,
          test_type=anmethcode_desc
   )

# Data checks
nrow(clean_data)
summary(clean_data$date_sampling)
summary(clean_data$date_submission)

nrow(clean_data |> filter(is.na(typing_result)))
table(clean_data$typing_result, useNA='ifany')
clean_data$antigen_h <- ifelse(is.na(clean_data$antigen_h),"Not Available",clean_data$antigen_h)
table(clean_data$antigen_h, useNA='ifany')
clean_data$antigen_n <- ifelse(is.na(clean_data$antigen_n),"Not Available",clean_data$antigen_n)
table(clean_data$antigen_n, useNA='ifany')

nrow(clean_data |> filter(is.na(analysis_type)))
table(clean_data$analysis_type, useNA='ifany')

# NUTS are not always coded, but not needed for analysis => drop
nrow(clean_data |> filter(is.na(nuts_code)))
table(clean_data$nuts_code, useNA='ifany')
unique(nchar(clean_data$nuts_code))
clean_data$nuts_code <- NA 


# Coordinate format issue for some records - moved to annoymise script
# clean_data <- clean_data |>
#   mutate(latitude = replace_when(latitude,
#                                  latitude=="3.723.844.374"~"37.23844374",
#                                  latitude=="3723844374"~"37.23844374",
#                                  latitude=="36975872"~"36.975872",
#                                  latitude=="36983614"~"36.983614"
#   )) |>
#   mutate(longitude = replace_when(longitude,
#                                   longitude=="-6.129.258.911"~"-6.129258911",
#                                   longitude=="-6129258911"~"-6.129258911",
#                                   longitude=="-6258754"~"-6.258754",
#                                   longitude=="-6265006"~"-6.265006"
#   )) 
  
# final data: check that casting as numeric below works for all data points
# clean_data$latitude_num <- as.numeric(clean_data$latitude) #Removed beacuse not used and annonymised
# clean_data$longitude_num <- as.numeric(clean_data$longitude) #Removed beacuse not used and annonymised
# coordinate_issues <- clean_data |>
#   filter(is.na(latitude_num)|is.na(longitude_num)) |>
#   select(country_name, nuts_code, latitude, longitude, date_sampling)
#write.csv(coordinate_issues,"error/coordinate_issues.csv")

# clean_data$latitude <- as.numeric(clean_data$latitude) #Removed beacuse not used and annonymised
# summary(clean_data$latitude)
# clean_data$longitude <- as.numeric(clean_data$longitude) #Removed beacuse not used and annonymised
# summary(clean_data$longitude)
# 
# coordinate_issues_bis <- clean_data |>
#   filter(latitude_num>100|longitude_num>100) |>
#   select(country_name, latitude, longitude, date_sampling)
#write.csv(coordinate_issues_bis,"error/coordinate_issues_bis.csv") #Missing decimal point in a few cases, issue not corrected as it doesn't have an impact on the analysis. 

clean_data <- clean_data |> 
  
  #cleaning up issues of single animal sampled on the same day in two different cordinate
  group_by(animal_id, date_sampling, country_name) |> 
  mutate (n = length(unique(latitude))) 

#duplicate_coordinate_sampledanimal <- clean_data |> filter (n > 1)  
#duplicate_coordinate_sampledanimal2 <- duplicate_coordinate_sampledanimal |> select (animal_id, date_sampling,latitude ,longitude) |> distinct()
#duplicate_coordinate_sampledanimal1 <- duplicate_coordinate_sampledanimal |> select (animal_id, date_sampling ) |> distinct()
#write.csv(duplicate_coordinate_sampledanimal,"error/duplicate_coordinate_sampledanimal.csv")

# Move to the anonymised script
# clean_data <- clean_data |>
#   ungroup () |> 
#   mutate(
#     latitude2  = first(na.omit(round(as.numeric(latitude), 2))), #rounding up coordinates and omitting NAs
#     longitude2 = first(na.omit(round(as.numeric(longitude), 2))), #rounding up coordinates and omitting NAs
#     .by = c(animal_id, date_sampling)
#   )  |> 
#   ungroup () |> 
#   mutate (latitude  = case_when(n > 1 ~ latitude2,
#                                 .default = latitude),
#           longitude = case_when (n > 1 ~ longitude2,
#                                  .default = longitude2 )) |> 
#   select (-n, -longitude2, -latitude2)

nrow(clean_data |> filter(is.na(pathogen)))
table(clean_data$pathogen, useNA='ifany')

nrow(clean_data |> filter(is.na(species_type)))
table(clean_data$species_type, useNA='ifany')

nrow(clean_data |> filter(is.na(species_group)))
table(clean_data$species_group, useNA='ifany')
#write.csv(clean_data |> filter(is.na(species_group)) |> select(scientific_name) |> unique(), "error/sentinel_missing_species_mappings.csv")

table(clean_data$sample_type, useNA='ifany')
clean_data$sample_type <- replace_when(clean_data$sample_type,
                                       clean_data$sample_type=="NEW"~"Not available",
                                       is.na(clean_data$sample_type)~"Not available")
table(clean_data$sample_type, useNA='ifany')

table(clean_data$sampling_method,useNA="ifany")
table(clean_data$n_animals_sampled,useNA="ifany")
clean_data$n_animals_sampled <- as.numeric(clean_data$n_animals_sampled)

# Dropping two water samples (environment)
table(clean_data$target_group, useNA='ifany')
clean_data <- clean_data |> filter(target_group!="Water sample")

table(clean_data$surveillance_type, useNA='ifany')
table(clean_data$target_group, useNA='ifany')
table(clean_data$prog_info, useNA='ifany')

###################################
# WILD ANIMALS 
###################################

wild_data <- clean_data |>
  filter(species_type %in% c("Wild birds","Wild mammals")) |> #dropped other moluus
  group_by(country_name, nuts_code, longitude, latitude, scientific_name, common_name, order, species_group, date_sampling) |>
  mutate(
    sampling_event_id=cur_group_id()
  )|>
  ungroup()

length(unique(wild_data$sampling_event_id)) 

wild_data_genomic_isolate <- wild_data |> 
  filter (isolate = TRUE) #removing genomic isolate - different method analysis


# create aggregated data frame: one record per animal or pool (based on animalid)
## serology
wild_data_agg_serology <- wild_data |>
  filter(analysis_type=="Serology") |>
  summarize(
    .by=c(species_type,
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
           animal_id),
    serology_result=ifelse(sum(result_value=="Positive")>0,"Positive","Negative"),
    positive_serotype=as.character(ifelse(serology_result=="Negative",NA,
                             ifelse(sum(antigen_h=='H5'&result_value=="Positive")>0 & 
                                      sum(antigen_h=='H7'&result_value=="Positive")>0,"H5-H7",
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
    .by=c(species_type,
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
           animal_id),
    virology_result=ifelse(sum(result_value=="Positive")>0,"Positive","Negative"),
    pathogenicity= ifelse(virology_result=="Negative",NA,
                         ifelse(sum(pathogen=='HPAI'&result_value=="Positive" )>0,"HPAI", #& test_type!= "Whole genome sequencing" => To compare dataset WGS results are analysed differently
                                ifelse(sum(pathogen=='LPAI'&result_value=="Positive"  )>0,"LPAI", #& test_type!= "Whole genome sequencing" =>To compare dataset WGS results are analysed differently
                                       ifelse(sum(pathogen=='HPAI'&result_value=="Negative"  )>0,"LPAI", #& test_type!= "Whole genome sequencing" =>To compare dataset WGS results are analysed differently
                                              "Not defined")))),
   h_type=ifelse(virology_result=="Negative",NA,
                      paste(sort(unique(antigen_h[result_value=="Positive"])), collapse=" - ")),
   h_type=replace_when(h_type, h_type=="Not Available"~"Not typed"),
   h_type=str_remove(h_type," - Not Available"),
   n_type=ifelse(virology_result=="Negative",NA,paste(sort(unique(antigen_n[result_value=="Positive"])), collapse=" - ")),
   n_type=replace_when(n_type, n_type=="Not Available"~"Not typed"),
   n_type=str_remove(n_type," - Not Available"),
   negative_h5=ifelse( sum(antigen_h=='H5'&result_value=="Negative")>0,TRUE,FALSE),
   negative_h7=ifelse( sum(antigen_h=='H7'&result_value=="Negative")>0,TRUE,FALSE),
   negative_viro=ifelse(negative_h5 & negative_h7, "Non H5 - Non H7",
                         ifelse(negative_h5, "Non H5",
                                ifelse(negative_h7, "Non H7", "Not typed"))),
   
   subtype = ifelse(virology_result=="Negative",NA,
                         paste(sort(unique(typing_result[result_value=="Positive" ])), collapse=" - ")), #& test_type!= "Whole genome sequencing" # To compare dataset WGS results are analysed differently
   subtype =replace_when(subtype, 
                              grepl("- Untyped", subtype) ~ str_remove(subtype," - Untyped")
                              ),
   subtype =replace_when(subtype, 
                         grepl("Nx - Hx", subtype) & str_count(subtype, "-") < 2 ~ str_remove(subtype, "Nx - Hx")),
   subtype =replace_when(subtype, # For a unique animal simplying the combination of results - this is manually adapted to the data
                         grepl("H12N2 - H12Nx - H5Nx", subtype) ~ "H12N2 - H5Nx", 
                         grepl("H5N1 - H5Nx - HxN1", subtype) ~ "H5N1", 
                         grepl("H7N7 - H7Nx", subtype) ~ "H7N7", 
                         grepl("H6N9 - H6Nx - HxN9", subtype) ~ "H6N9",
                         grepl("H11N9 - H11Nx - H3Nx - H5Nx - H6Nx - H9Nx - HxN2 - HxN3 - HxN4 - HxN8", subtype) ~ "H11N9 - H3Nx - H5Nx - H6Nx - H9Nx - HxN2 - HxN3 - HxN4 - HxN8",
                         grepl("H10Nx - H11Nx - H4N6 - H5N1 - H5Nx - HxN3 - HxN4 - HxN6 - HxN9 ", subtype) ~ "H10Nx - H11Nx - H4N6 - H5N1 - HxN3 - HxN4 - HxN9 ",
                         grepl("H11N9 - H5N3 - H5Nx", subtype) ~ "H11N9 - H5N3",
                         grepl("H2N3 - H2Nx - HxN3", subtype) ~ "H2N3",
                         grepl("H3N8 - H5N3 - H5Nx", subtype) ~ "H3N8 - H5N3",
                         grepl("H3N8 - HxN8", subtype) ~ "H3N8",
                         grepl("H4N6 - H5N3 - H5Nx", subtype) ~ "H4N6 - H5N3",
                         grepl("H5N1 - H5Nx", subtype) ~ "H5N1",
                         grepl("H5N3 - H5Nx", subtype) ~ "H5N3",
                         grepl("H5N4 - H5Nx", subtype) ~ "H5N4",
                         grepl("H5N4 - H5Nx - H6N1", subtype) ~ "H5N4 - H6N1",
                         grepl("H5N9 - H5Nx", subtype) ~ "H5N9",
                         grepl("H3N8 - H5N2 - HxN8 ", subtype) ~ "H3N8 - H5N2",
                         grepl("H5N2 - H5Nx - HxN2", subtype) ~ "H5N2",
                         grepl("H7N6 - H7Nx - HxN7", subtype) ~ "H7N6 - HxN7"),
   negative_h5=ifelse(grepl("H5", subtype), FALSE, negative_h5),
   negative_h7=ifelse(grepl("H7", subtype), FALSE, negative_h7),

   n_tests_viro=n(),
   viro_positive_samples=ifelse(virology_result=="Negative","All negative",paste(sort(unique(sample_type[result_value=="Positive"])), collapse = " - ")) 
  ) |>
  select(-negative_h5, -negative_h7) |>
  ungroup()


# wild_data_agg_virology |> 
#   dplyr::select (country_name, longitude, latitude, date_sampling, sampling_event_id, scientific_name, animal_id, virology_result, 
#                  pathogenicity, h_type, n_type, negative_viro, subtype, n_tests_viro, viro_positive_samples) |> 
#   write.csv ("error/sentinel_animals_clean.csv")


table(wild_data_agg_virology$virology_result, wild_data_agg_virology$pathogenicity, useNA="ifany")
table(wild_data_agg_virology$h_type, useNA="ifany")
table(wild_data_agg_virology$h_type, wild_data_agg_virology$pathogenicity, useNA="ifany")
table(wild_data_agg_virology$n_type, useNA="ifany")
table(wild_data_agg_virology$subtype, useNA="ifany")
table(wild_data_agg_virology$virology_result, wild_data_agg_virology$h_type, useNA="ifany")
table(wild_data_agg_virology$virology_result, wild_data_agg_virology$negative_viro, useNA="ifany")
table(wild_data_agg_virology$virology_result, wild_data_agg_virology$viro_positive_samples, useNA="ifany")

## generic information
wild_data_agg_generic <- wild_data |>
  summarize(
    .by=c(species_type,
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
           animal_id),
    sampling_method=unique(sampling_method),
    n_animals_sampled=max(n_animals_sampled),
    prog_info=paste(unique(sort(prog_info)), collapse = " - "),
    prog_type=paste(unique(sort(prog_type)), collapse = " - "),
    target_group=paste(unique(sort(target_group)), collapse = " - "),
    surveillance_type=paste(unique(sort(surveillance_type)), collapse = " - "),
    analysis_type=paste(unique(sort(analysis_type)), collapse = " - "),
    n_samples = n_distinct(sample_id)
  ) |>
  ungroup() 

table(wild_data_agg_generic$prog_info, useNA="ifany")
table(wild_data_agg_generic$prog_type, useNA="ifany")
table(wild_data_agg_generic$target_group, useNA="ifany")
table(wild_data_agg_generic$surveillance_type, useNA="ifany")

wild_data_agg <- wild_data_agg_generic |>
  left_join(wild_data_agg_serology,
            by=c("species_type","country_name","country_code","country_type", "nuts_code","longitude","latitude","date_sampling", "sampling_event_id","scientific_name", "common_name", "order", "species_group","animal_id")) |>
  left_join(wild_data_agg_virology,
            by=c("species_type","country_name","country_code","country_type", "nuts_code","longitude","latitude","date_sampling", "sampling_event_id","scientific_name", "common_name", "order", "species_group","animal_id"))

rm(wild_data_agg_generic,wild_data_agg_serology,wild_data_agg_virology)

wild_data_agg <- wild_data_agg |>
  mutate(serology_result=ifelse(is.na(serology_result),"Not tested",serology_result),
         virology_result=ifelse(is.na(virology_result),"Not tested",virology_result),
         n_tests_sero=ifelse(is.na(n_tests_sero),0,n_tests_sero),
         n_tests_viro=ifelse(is.na(n_tests_viro),0,n_tests_viro)
  )

table(wild_data_agg$serology_result,useNA = 'ifany')
table(wild_data_agg$virology_result,useNA = 'ifany')
table(wild_data_agg$serology_result,wild_data_agg$virology_result,useNA = 'ifany')
summary(wild_data_agg$n_tests_sero)
summary(wild_data_agg$n_tests_viro)
summary(wild_data_agg$n_animals_sampled)
table(wild_data_agg$sampling_method,useNA = 'ifany')
table(wild_data_agg$sampling_method,wild_data_agg$n_animals_sampled,useNA = 'ifany')
table(wild_data_agg$species_type,useNA = 'ifany')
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
    
    subtype_event=paste(unique(sort(unlist(strsplit(subtype, " - ")))), collapse = " - "),
    subtype_event=replace_when(subtype_event, 
                              virology_result_event %in% c("Negative", "Not tested") ~ NA,
                              grepl("- Untyped", subtype_event) ~ str_remove(subtype_event," - Untyped")
    ),
    #undefined_type_event =replace_when(undefined_type_event, 
    #                                !grepl("-", undefined_type_event)   ~ undefined_type_event,
    #                                grepl("-", undefined_type_event) & grepl("H5", undefined_type_event)  & grepl("H7", undefined_type_event)  ~ "Mixed including H5 and H7 subtypes",
    #                                grepl("-", undefined_type_event) & grepl("H5", undefined_type_event)  & !grepl("H7", undefined_type_event)  ~ "Mixed including H5 subtypes",
    #                                grepl("-", undefined_type_event) & !grepl("H5", undefined_type_event)  & grepl("H7", undefined_type_event)  ~ "Mixed including H7 subtypes",
    #                               grepl("-", undefined_type_event) & !grepl("H5", undefined_type_event)  & !grepl("H7", undefined_type_event)  ~ "Mixed non-H5 and non-H7 subtypes"),
    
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

table(wild_data_agg$virology_result_event, useNA="ifany")
table(wild_data_agg$pathogenicity_event, useNA="ifany")
table(wild_data_agg$h_type_event, useNA="ifany")
table(wild_data_agg$n_type_event, useNA="ifany")
table(wild_data_agg$negative_viro_event, useNA="ifany")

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


table(wild_data_agg$subtype_event,wild_data_agg$surveillance_activity_event, useNA="ifany")
table(wild_data_agg$subtype_event,wild_data_agg$negative_viro_event, useNA="ifany")

# Save clean dataset
saveRDS(wild_data_agg, file = paste0("clean_data/", "sentinel_wild_aggregated_events.rds"))
saveRDS(wild_data_genomic_isolate, file = paste0("clean_data/", "sentinel_wild_genomics.rds"))

# Clean up
rm(wild_data,
   wild_data_agg,
   clean_data,
   raw_data
)
