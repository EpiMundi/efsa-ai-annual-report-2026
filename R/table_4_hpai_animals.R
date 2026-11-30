##########################################
#  Table 4 - HPAI - positive mammalian  sampling events
##########################################

#	Content: 
#   - Total number of HPAIV positive sampling events (independent of analytical test results associated) per country_name (with rows categorized by country_type (EU, EFTA, etc.))
#   - split by species category (wild vs domestic) and analytical test method used (viral detection, serology or both).
#	Organisation: 
#   - Countries are grouped by type (EU, EFTA, etc.) and ordered alphabetically. A "Total" row and column are included.
#	Labelling:
#   - For all cells, total number of animals sampled is provided in parentheses after the sampling event count.
# Combine domestic and wild mammal data

table_4_hpai_animals_data <- bind_rows( 
  domestic_data |>
    filter(grepl("mammals", species_type, ignore.case = TRUE) & pathogenicity_event == "HPAI") |>
    mutate(species_type = "Domestic"),
  wild_data |>
    filter(grepl("mammals", species_type, ignore.case = TRUE) & pathogenicity_event == "HPAI") |>
    mutate(species_type = "Wild")
) |>
  select(species_type,
         country_type,
         country_name,
         #data_source,
         analysis_type_event,
         sampling_event_id,
         pathogenicity,
         n_animals_sampled) |>
  mutate(analysis_type_event = recode(analysis_type_event,  "Serology - Virology" = "Serology and virology"))



# just a quick check
# repeated_wild_events <- table_4_hpai_animals_data |>
#    count(sampling_event_id, country_name, species_type, analysis_type_event) |>
#    filter(n > 1)


# Summarize
table_4_hpai_animals_data <- table_4_hpai_animals_data |>
  summarise(
    .by = c(country_type, country_name, species_type, analysis_type_event),
    n_events = n_distinct(sampling_event_id, na.rm = TRUE),
    n_positive_mammals = sum(n_animals_sampled[pathogenicity == "HPAI"], na.rm = TRUE)
  )



# Add missing categories as "-"
table_4_hpai_animals_data_plus <- expand.grid(
  country_name=unique(table_4_hpai_animals_data$country_name),
  species_type=unique(table_4_hpai_animals_data$species_type),
  analysis_type_event=unique(table_4_hpai_animals_data$analysis_type_event)
) |>
  left_join(table_4_hpai_animals_data |> 
              select(country_name, country_type) |>
              unique(),
            by="country_name"
  ) |>
  left_join(table_4_hpai_animals_data  |> 
              select(-country_type),
            by=c("country_name","species_type", "analysis_type_event")
  )

# add totals - columns and rows
table_4_hpai_animals_data_plus <- table_4_hpai_animals_data_plus |>
  bind_rows(
    table_4_hpai_animals_data_plus |>
      summarise(
        .by = c(country_type, country_name), # Replaced group_by with .by
        n_events = sum(n_events, na.rm = TRUE),
        n_positive_mammals = sum(n_positive_mammals, na.rm = TRUE)
      ) |>
      mutate(species_type = "Total", analysis_type_event = "Total")
  ) |>
  add_row(
    table_4_hpai_animals_data_plus |>
      summarise(
        .by = c(species_type, analysis_type_event), # Replaced group_by with .by
        n_events = sum(n_events, na.rm = TRUE),
        n_positive_mammals = sum(n_positive_mammals, na.rm = TRUE)
      ) |>
      mutate(country_type = "All", country_name = "Total")
  ) |>
  add_row(
    table_4_hpai_animals_data_plus |>
      summarise(
        n_events = sum(n_events, na.rm = TRUE),
        n_positive_mammals = sum(n_positive_mammals, na.rm = TRUE)
      ) |>
      mutate(country_type = "All", country_name = "Total", species_type = "Total", analysis_type_event = "Total")
  )

# Label and variable for grey scale
table_4_hpai_animals_data_plus <- table_4_hpai_animals_data_plus |>
  mutate(
    n_combined = paste0(format_big_efsa(n_events), " (", format_big_efsa(n_positive_mammals), ")"),
    n_combined = replace(n_combined, is.na(n_events), "-") 
  )

table_4_hpai_animals_data_plus <- table_4_hpai_animals_data_plus |>
  mutate(
    species_type = factor(
      species_type, levels = c("Domestic", "Wild", "Total")
    ),
    analysis_type_event = factor(
      analysis_type_event, levels = c("Serology", "Virology", "Serology and virology", "Total")
    ),
    country_type = factor(
      country_type, levels = c("EU", "Non-EU", "All")
    )
  )




# summary(table_4_hpai_animals_data_plus$n_events)

table_4_hpai_animals <- table_4_hpai_animals_data_plus |>
  ggplot(aes(x = analysis_type_event, y = forcats::fct_rev(country_name))) +
  labs(
    x = NULL, y = NULL, fill = NULL
  ) +
  scale_x_discrete(labels = c("Serology" = "Serology",
                              "Virology" = "Virology",
                              "Serology and virology" = "Serology and virology",
                              "Total" = ""),
                   position = "top") +
  geom_text(aes(label = n_combined), size = 9*0.3257)+
  facet_grid(
    rows = vars(country_type),
    cols = vars(species_type),
    scales = "free",
    space = "free",
    switch = "y",
    labeller = labeller(country_type = label_wrap_gen(width = 14))
  ) +
  theme_classic() +
  theme(axis.ticks = element_blank(),
        axis.line = element_blank(),
        axis.text.x = element_text(size = 9),
        axis.text.y = element_text(size = 9),
        axis.title = element_text(size = 9),
        legend.position = "none",
        plot.subtitle = element_text(size = 9),
        strip.placement = "outside",
        strip.text.y.left = element_text(angle = 0, size = 9, vjust = 0.5),
        strip.text.x = element_text(size = 9)
  )

png("figures/table_4_hpai_animals.png", height = 3000, width = 4800,  res = 300)
print(table_4_hpai_animals)
dev.off()

figure_list[["table_4_hpai_animals"]] <- table_4_hpai_animals


