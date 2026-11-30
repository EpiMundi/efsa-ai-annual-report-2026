
#################################################
## Load datasets
wild_data <- readRDS("clean_data/all_wild_data.rds")
adis_data <- readRDS("clean_data/adis_combined_data.rds")

#################################################
## Compare cases in wild birds - by country - virology positive: high-level location/date
summary_surveillance_data <- wild_data |>
  filter(species_type=="Wild birds"
         , virology_result=="Positive"
         , pathogenicity=="HPAI"
         #, grepl("H5",h_type,fixed=TRUE)
         ) |>
  select(country_name,nuts_code,longitude,latitude,date_sampling) |>
  unique() |>
  group_by(country_name) |>
  summarize(n_loc_dates_surv=n()) |>
  ungroup()

summary_adis_data <- adis_data |>
  filter(species_type=="Wild birds") |>
  select(country_name,nuts_code,longitude,latitude,date_event) |>
  unique() |>
  group_by(country_name) |>
  summarize(n_loc_dates_adis=n()) |>
  ungroup()

results <- summary_adis_data|>
  full_join(summary_surveillance_data, 
            by="country_name") |>
  data.frame() 

write.csv(results,"Output/compare_high_level_events_wild_birds.csv")

# check differences per country, NUTS and month level
# even at that aggregation level, we still have differences
my_country <- "" # to be defined depeding on the test
summary_surveillance_data <- wild_data |>
  filter(species_type=="Wild birds"
         , virology_result=="Positive"
         , pathogenicity=="HPAI"
         , country_name==my_country
  ) |>
  select(nuts_code,date_sampling) |>
  unique() |>
  mutate(month_event=format(date_sampling,"%Y-%m"),
         surveillance="Surveillance") |>
  select(-date_sampling) |>
  unique()

summary_adis_data <- adis_data |>
  filter(species_type=="Wild birds"
         , country_name==my_country) |>
  select(nuts_code,date_event) |>
  unique() |>
  mutate(month_event=format(date_event,"%Y-%m"),
         ADIS="ADIS") |>
  select(-date_event) |>
  unique()

summary_adis_data|>
  full_join(summary_surveillance_data, 
            by=c("nuts_code","month_event")) |>
  data.frame()  |>
  arrange(nuts_code, month_event)

#################################################
## Compare cases in wild birds - by country - virology positive: adding species (sampling event level)
n_events_surveillance <- wild_data |>
  filter(species_type=="Wild birds",
         virology_result=="Positive") |>
  group_by(country_name) |>
  summarize(n_reports_all=n_distinct(sampling_event_id),
            n_reports_hpai=n_distinct(sampling_event_id[pathogenicity=="HPAI"]),
            n_reports_h5=n_distinct(sampling_event_id[grepl("H5",h_type,fixed=TRUE)]
            ))

n_events_adis <- adis_data |>
  filter(species_type=="Wild birds") |>
  group_by(country_name) |>
  summarize(n_events_adis=n_distinct(event_id),
            n_outbreak_id_adis=n_distinct(outbreak_id),
            n_animals_adis=sum(n_animals))

# explore multiple sub-types in same event in ADIS
#adis_data |>
#  filter(species_type=="Wild birds") |>
#  group_by(country_name,nuts_code,longitude,latitude,date_event,scientific_name,species_nett,species_outbreak,species_group, event_id) |>
#  summarize(n_types=n_distinct(typing_result)) |>
#  filter(n_types>1)

results <- n_events_adis|>
  full_join(n_events_surveillance, 
            by="country_name") |>
  data.frame() 

write.csv(results,"Output/compare_positive_virology_events_wild_birds.csv")

#################################################
## Export subtype variability and proposed grouping method in wild animals

Subtypegroupings <- wild_data |> # here one row = one poultry category in a given sampling event
  filter(virology_result=="Positive"
  ) |> 
  left_join (subtype_wb_event_grouping, by = c("subtype_event" = "Subtype_wb_samp_event")) |> 
  rename (Simplified_subptype_event = Recode) |> 
  summarise (.by = c(data_source,
                     subtype_event,
                     pathogenicity_event,
                     Simplified_subptype_event, 
                     ),
             n_sampling_events = n_distinct (sampling_event_id))

write.csv(Subtypegroupings,"Output/wild_subtype_groupings.csv")
