################################################################################
# CLEAN DATA - Wild bird population
#
# PURPOSE: preparing the wild bird population data shared by EBP

# Created by: Camille Delavenne

################################################################################

raw_data_1 <- readRDS("rds/pop_wb_events.rds") #observation in general (effort)
raw_data_2 <- readRDS("rds/pop_wb_records.rds") #records of observation of target species

###################################
# GENERIC CLEANING AND MATCHING
###################################

effortNuts3Summary <- raw_data_1 %>%
  group_by(nuts_id) |> 
  summarize(totObsEffort=sum(records_total))

clean_data <- raw_data_2 %>%
  group_by(nuts_id) |> 
  summarize(totObsTarget=sum(records_of_species)) |> 
  left_join(effortNuts3Summary, by = "nuts_id")

# Save clean dataset
saveRDS(clean_data, file = paste0("clean_data/", "wb_pop_data.rds"))

# Clean up
rm(clean_data,
   raw_data_1,
   raw_data_2,
   effortNuts3Summary
)

