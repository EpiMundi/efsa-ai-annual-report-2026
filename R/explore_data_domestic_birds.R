
#################################################
## Load datasets
domestic_data <-readRDS("clean_data/all_domestic_data.rds")
adis_data <- readRDS("clean_data/adis_combined_data.rds")

#################################################
## Compare cases in domestic birds - by country - virology positive
n_outbreaks_tests <- domestic_data |>
  filter(species_type=="Domestic birds",
         virology_result=="Positive") |>
  group_by(country_name) |>
  summarize(n_reports_all=n_distinct(sampling_event_id),
            n_reports_hpai=n_distinct(sampling_event_id[pathogenicity=="HPAI"]),
            n_reports_h5=n_distinct(sampling_event_id[h_type=="H5"]
                                      ))
  
sum(n_outbreaks_tests$n_reports_all)

n_outbreaks_adis <- adis_data |>
  filter(species_type=="Domestic birds") |>
  group_by(country_name) |>
  summarize(n_adis=n_distinct(outbreak_id))

sum(n_outbreaks_adis$n_adis)

results <- n_outbreaks_adis|>
  full_join(n_outbreaks_tests, 
            by="country_name") |>
  data.frame() 

write.csv(results,"Output/compare_positive_virology_events_domestic_birds.csv")

## Compare cases in domestic birds - by NUTS - virology positive
look_up_countries <- c("") # to be defined depeding on tests

n_outbreaks_tests <- domestic_data |>
  filter(country_name %in% look_up_countries,
         species_type=="Domestic birds",
         virology_result=="Positive") |>
  group_by(country_name, nuts_code) |>
  summarize(n_reports_hpai=n_distinct(sampling_event_id[pathogenicity=="HPAI"])
            )

n_outbreaks_adis <- adis_data |>
  filter(country_name %in% look_up_countries,
         species_type=="Domestic birds") |>
  group_by(country_name,nuts_code) |>
  summarize(n_adis=n_distinct(outbreak_id))

results <- n_outbreaks_adis|>
  full_join(n_outbreaks_tests, 
            by=c("country_name","nuts_code")) |>
  data.frame()

write.csv(results,"Output/compare_positive_virology_events_domestic_birds_nuts.csv")



#################################################
## Look for follow up events of serology events with PCR results
pos_serology <- domestic_data |> 
  filter (species_type == "Domestic birds",
          analysis_type_event == "Serology",
          serology_result_event == "Positive") |> 
  select (establishment_id, date_sampling, sampling_event_id, positive_serotype_event) |> 
  distinct ()  


virology <- domestic_data |> 
  filter (species_type == "Domestic birds",
          analysis_type_event != "Serology") |> 
  select (establishment_id, date_sampling, sampling_event_id, virology_result_event, pathogenicity_event, h_type_event, n_type_event, subtype_event) |> 
  distinct () 

length(unique (pos_serology$establishment_id))

pos_serology_followup <- pos_serology |>  
  left_join (virology, by = "establishment_id") |> 
  mutate ( date_analyse = case_when( date_sampling.x == date_sampling.y & sampling_event_id.x == sampling_event_id.y ~ "error", # shouldn't happen 
                                     date_sampling.x == date_sampling.y & sampling_event_id.x != sampling_event_id.y ~ "error1", # shouldn't happen 
                                     date_sampling.x > date_sampling.y & sampling_event_id.x != sampling_event_id.y ~ "previous", 
                                     date_sampling.x < date_sampling.y & sampling_event_id.x != sampling_event_id.y ~ as.character(date_sampling.y-date_sampling.x),
                                     .default = "No virology tests"))
  
table (pos_serology_followup$date_analyse, useNA = "ifany")
length(unique (pos_serology_followup$establishment_id))

pos_serology_folllowup_inthemonth<- pos_serology_followup |> 
  filter (! date_analyse %in% c("No virology tests", "previous") ) |> 
  mutate (date_analyse = as.numeric (date_analyse)) |> 
  filter (date_analyse < 14)
length(unique (pos_serology_folllowup_inthemonth$establishment_id))


#################################################
## Look for follow up events of LPAIV clusters

pos_serologyL <- domestic_data |> 
  filter (species_type == "Domestic birds",
          analysis_type_event == "Serology",
          serology_result_event == "Positive") |> 
  select (establishment_id, date_sampling, sampling_event_id, positive_serotype_event, country_name) |> 
  distinct ()  |> 
  arrange(date_sampling) |> 
  group_by (establishment_id) |> 
  mutate (order = dense_rank (date_sampling),
          n = n(), 
          extreme = as.numeric (max (date_sampling) - min (date_sampling), units = "days"),
          days_since_previous = as.numeric(difftime(date_sampling, lag(date_sampling), units = "days"))) |> 
  filter (n > 1)

serology_lpai_clusters <- domestic_data |> 
  filter (establishment_id %in% unique (pos_serologyL$establishment_id)) |> 
  select (establishment_id, date_sampling, sampling_event_id, positive_serotype_event, serology_result_event , virology_result_event, subtype_group_event, pathogenicity_event, poultry_category_event ) |> 
  distinct ()  |> 
  mutate (pos_clustervent = NA,
         neg_clusterevent = NA) |> 
  arrange(date_sampling) |> 
  group_by (establishment_id) |> 

  mutate (order = dense_rank (date_sampling),
          n = n(),
          extreme = as.numeric (max (date_sampling) - min (date_sampling), units = "days"),
          days_since_previous = as.numeric(difftime(date_sampling, lag(date_sampling), units = "days"))) |> 
  group_by (establishment_id, serology_result_event  ) |> 
  mutate ( pos_clustervent = case_when ( serology_result_event == "Positive" ~ dense_rank (date_sampling) ,
                                        .default = 0),
          neg_clusterevent = case_when (serology_result_event != "Positive" ~ dense_rank (date_sampling) ,
                                        .default = 0)) |> 
  group_by (establishment_id ) |> 
  mutate ( days_since_previous = case_when ( order == 1 ~ days_since_previous ,
                                             order != 1 & lag (pos_clustervent) > 0 ~ days_since_previous ,
                                             order != 1 & lag (pos_clustervent) == 0 ~ NA ,
                                         .default = 0))  |> 
  mutate ( lpai_cluster_event = case_when ( order == 1 ~ 0,
                                            order != 1 & order != n & is.na(lag(days_since_previous)) ~ 0,
                                            order != 1 & order != n & !is.na(lag(days_since_previous))  ~ 1,
                                            order == n & is.na(lag(days_since_previous)) & serology_result_event == "Positive"  ~ 1,
                                            order == n & is.na(lag(days_since_previous)) & serology_result_event != "Positive"  ~ 0,
                                            order == n & !is.na(lag(days_since_previous))   ~ 1
           )) |> 
  mutate ( lpai_cluster_event = case_when ( order == 1 ~ 0,
                                            (lag(lpai_cluster_event)) == 1 & order != n & lpai_cluster_event == 1 ~ 0,
                                            (lag(lpai_cluster_event)) == 0 & order != n & lpai_cluster_event == 1 ~ 1,
                                             order == n & !is.na(lag(days_since_previous)) & is.na(days_since_previous) & (lag(lpai_cluster_event)) == 1 ~ 0,
                                            order == n & !is.na(lag(days_since_previous)) & is.na(days_since_previous) & (lag(lpai_cluster_event)) != 1 ~ 1,
                                             order == n & !is.na(lag(days_since_previous)) & !is.na(days_since_previous) & (lag(lpai_cluster_event)) == 1  ~ 0,
                                             order == n & !is.na(lag(days_since_previous)) & !is.na(days_since_previous) & (lag(lpai_cluster_event)) != 1  ~ 1,
                                            order == n & is.na(lag(days_since_previous)) & !is.na(days_since_previous) ~ 1,
                                             order == n & is.na(lag(days_since_previous)) & is.na(days_since_previous) ~ 0,
                                            .default = lpai_cluster_event
  )) |> 
  mutate (n_lpai_cluster_event = sum (lpai_cluster_event, na.rm = T))

# Calculation in the manuscript            
length (unique (pos_serologyL$establishment_id))
length (unique (pos_serologyL$country_name))

length (unique (serology_lpai_clusters[serology_lpai_clusters$virology_result_event!= 'Not tested' & ! is.na(serology_lpai_clusters$days_since_previous), ]$sampling_event_id) )
length (unique (serology_lpai_clusters[serology_lpai_clusters$virology_result_event!= 'Not tested' , ]$establishment_id) )

sum (serology_lpai_clusters$lpai_cluster_event, na.rm = T)
mean(serology_lpai_clusters[!is.na(serology_lpai_clusters$days_since_previous) & serology_lpai_clusters$lpai_cluster_event == 1, ]$days_since_previous, na.rm = T)
median(serology_lpai_clusters[!is.na(serology_lpai_clusters$days_since_previous) & serology_lpai_clusters$lpai_cluster_event == 1, ]$days_since_previous, na.rm = T)
min(serology_lpai_clusters[!is.na(serology_lpai_clusters$days_since_previous) & serology_lpai_clusters$lpai_cluster_event == 1, ]$days_since_previous, na.rm = T)
max(serology_lpai_clusters[!is.na(serology_lpai_clusters$days_since_previous) & serology_lpai_clusters$lpai_cluster_event == 1, ]$days_since_previous, na.rm = T)

unique(serology_lpai_clusters[serology_lpai_clusters$lpai_cluster_event == 1, ]$poultry_category_event)
length(unique(serology_lpai_clusters[serology_lpai_clusters$n_lpai_cluster_event > 1, ]$establishment_id))
length(unique(serology_lpai_clusters[serology_lpai_clusters$n_lpai_cluster_event > 1, ]$establishment_id))


#################################################
## Look for sampling events with tests in both serology and virology

sero_viro <- domestic_data |> 
  filter (species_type == "Domestic birds",
          analysis_type_event == "Serology - Virology") |> 
  select (establishment_id, date_sampling, sampling_event_id,  country_name, poultry_category_event , positive_serotype_event, serology_result_event , virology_result_event, subtype_group_event, pathogenicity_event) |> 
  distinct ()  

seroP_viroP <- sero_viro[ sero_viro$serology_result_event == "Positive" & sero_viro$virology_result_event == "Positive", ]
seroN_viroP <- sero_viro[ sero_viro$serology_result_event == "Negative" & sero_viro$virology_result_event == "Positive", ]
seroP_viroN <- sero_viro[ sero_viro$serology_result_event == "Positive" & sero_viro$virology_result_event == "Negative", ]


length (unique (sero_viro$sampling_event_id))
length (unique (sero_viro$country_name))

length (unique (sero_viro[ sero_viro$serology_result_event == "Negative" & sero_viro$virology_result_event == "Negative", ]$sampling_event_id))
length (unique (sero_viro[ sero_viro$serology_result_event == "Positive" & sero_viro$virology_result_event == "Positive", ]$sampling_event_id))

length (unique (sero_viro[ sero_viro$serology_result_event == "Negative" & sero_viro$virology_result_event == "Negative", ]$sampling_event_id))/length (unique (sero_viro$sampling_event_id))*100

length (unique (seroP_viroP$sampling_event_id)) #careful there are follow-up of HPAI outbreak here
length (unique (seroP_viroP$country_name))

seroP_viroP_dis <- seroP_viroP |> 
  select (-date_sampling) |> 
  distinct()

table (seroP_viroP_dis$country_name, seroP_viroP_dis$positive_serotype_event)
table (seroP_viroP_dis$country_name, seroP_viroP_dis$subtype_group_event)
table (seroP_viroP_dis$positive_serotype_event, seroP_viroP_dis$subtype_group_event, seroP_viroP_dis$country_name)
table (seroP_viroP_dis$positive_serotype_event, seroP_viroP_dis$subtype_group_event)
table (seroP_viroP_dis$positive_serotype_event, seroP_viroP_dis$poultry_category_event)
table (seroP_viroP_dis$subtype_group_event, seroP_viroP_dis$poultry_category_event, seroP_viroP_dis$country_name)
table (seroP_viroP_dis$positive_serotype_event, seroP_viroP_dis$poultry_category_event, seroP_viroP_dis$country_name)

length (unique (seroN_viroP$sampling_event_id)) #careful there are follow-up of HPAI outbreak here
length (unique (seroN_viroP$country_name))

seroN_viroP_dis <- seroN_viroP |> 
  select (-date_sampling) |> 
  distinct()


table (seroN_viroP_dis$country_name, seroN_viroP_dis$subtype_group_event)
table (seroN_viroP_dis$subtype_group_event, seroN_viroP_dis$poultry_category_event)

table (seroN_viroP_dis$positive_serotype_event, seroN_viroP_dis$pathogenicity_event)

length (unique (seroP_viroN$sampling_event_id))
length (unique (seroP_viroN$country_name))
table (seroP_viroN$positive_serotype_event, seroP_viroN$country_name)
table (seroP_viroN$positive_serotype_event, seroP_viroN$poultry_category_event)

#################################################
## Defining the groupings for the poultry category based on the data
poultry_cat_toredefine <- domestic_data |> 
  filter (species_type == "Domestic birds") |> 
  summarise( .by = c(species_event, production_event, poultry_category_event) ,
             n_sampling_event= n_distinct (sampling_event_id)) 

write.csv(poultry_cat_toredefine,"Output/poultry_category_grouping.csv")
