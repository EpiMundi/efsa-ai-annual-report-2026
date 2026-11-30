
#################################################
## Load datasets
wild_data <- readRDS("clean_data/all_wild_data.rds")
domestic_data <- readRDS("clean_data/all_domestic_data.rds")
adis_data <- readRDS("clean_data/adis_combined_data.rds")

#################################################
## Compare cases in mammals - by country - virology positive: high-level location/date only
summary_surveillance_data <- wild_data |>
  filter(species_type=="Wild mammals"
         , virology_result=="Positive"
         , pathogenicity=="HPAI"
         #, grepl("H5",h_type,fixed=TRUE)
         ) |>
  select(species_type,country_name,nuts_code,longitude,latitude,date_sampling) |>
  unique() |>
  bind_rows(
    domestic_data |>
      filter(species_type=="Domestic mammals"
             , virology_result=="Positive"
             , pathogenicity=="HPAI"
             #, grepl("H5",h_type,fixed=TRUE)
      ) |>
      select(species_type, country_name,nuts_code,longitude,latitude,date_sampling) |>
      unique() 
  ) |>
  group_by(country_name,species_type) |>
  summarize(n_loc_dates_surv=n()) |>
  ungroup()

summary_adis_data <- adis_data |>
  filter(species_type %in% c("Wild mammals","Domestic mammals")) |>
  select(species_type, country_name,nuts_code,longitude,latitude,date_event) |>
  unique() |>
  group_by(species_type, country_name) |>
  summarize(n_loc_dates_adis=n()) |>
  ungroup()

results <- summary_adis_data|>
  full_join(summary_surveillance_data, 
            by=c("country_name", "species_type")) |>
  data.frame() 

write.csv(results,"Output/compare_high_level_events_mammals.csv")

#################################################
## Compare cases in mammals - by country - virology positive: considering species (event-level)
n_events_surveillance <- wild_data |>
  filter(species_type=="Wild mammals",
         virology_result=="Positive",
         pathogenicity=="HPAI") |>
  group_by(country_name) |>
  summarize(n_surv_wild=n_distinct(sampling_event_id)
            ) |>
  full_join(
    domestic_data |>
    filter(species_type=="Domestic mammals",
           virology_result=="Positive",
           pathogenicity=="HPAI") |>
    group_by(country_name) |>
    summarize(n_surv_dom=n_distinct(sampling_event_id)),
    by="country_name"
    ) |>
  mutate(n_surv_wild=coalesce(n_surv_wild,0),
         n_surv_dom=coalesce(n_surv_dom,0)
  )

n_events_adis <- adis_data |>
  filter(species_type %in% c("Wild mammals","Domestic mammals")) |>
  group_by(country_name, species_type) |>
  summarize(n_events_adis=n_distinct(event_id)) |>
  ungroup() |>
  mutate(species_type=recode(species_type,"Domestic mammals"="n_adis_dom","Wild mammals"="n_adis_wild")) |>
  pivot_wider(names_from="species_type", values_from="n_events_adis") |>
  mutate(n_adis_wild=coalesce(n_adis_wild,0),
         n_adis_dom=coalesce(n_adis_dom,0)
  )

results <- n_events_adis|>
  full_join(n_events_surveillance, 
            by="country_name") |>
  data.frame() 

write.csv(results,"Output/compare_positive_virology_events_mammals.csv")

