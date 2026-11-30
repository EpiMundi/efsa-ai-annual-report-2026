#  Figure 13 - Wild birds monthly temporal trends by wild bird categories
############################################################

# content: grid of grouped bar charts faceted by wild bird categories
#	  - X-axis: Months of the reporting year (aligned for all columns).
#	  - Y-axis: Number of sampling events (aligned per row for cross-country comparison).
#	  - Colours: Bars are coloured by the analytical method used in the sampling event (virological, serological, mixed). 
#	  - Markers: A coloured star is placed on top of any bar where at least one positive result (AIV or antibody) was detected.

figure_13_data <- wild_data |>
  filter(species_type == "Wild birds") |>
  mutate (surveillance_type_event = case_when (data_source == "Sentinel" ~ "SENTINEL",
                                               # analysis_type_event == "Serology" ~ "Serology-only", # serperate saampllig events with only serology
                                               surveillance_type_event == "Active - Passive" ~ "Active",
                                               surveillance_type_event == "Active" ~ "Active",
                                               surveillance_type_event == "Passive" ~ "Passive",# redefined as active
                                               .default = surveillance_type_event)) |> 
  mutate(month_sampling=format(date_sampling,'%b')) |>
  summarize(
    .by=c(species_group,
          month_sampling,
          surveillance_type_event
    ),
    n_events=n_distinct(sampling_event_id)
  ) |>
  ungroup() |>
  mutate(month_sampling=factor(month_sampling,levels=levels_factor_month),
         surveillance_type_event =factor(surveillance_type_event , levels=levels_factor_surveillance_type),
         species_group = case_when (species_group == "Other" ~ "Others<sup>a</sup>",
                                    species_group ==  "Waterfowl" ~ "Waterfowl",
                                    .default = species_group ),
         species_group_event=factor(species_group, levels=levels_factor_species_group)
         )

table(figure_13_data$surveillance_type_event , useNA = "ifany")
table(figure_13_data$species_group, useNA = "ifany")

sum(figure_13_data$n_events) == as.numeric(
  wild_data |> 
    filter(species_type=="Wild birds") |>
    summarize(n_events=n_distinct(sampling_event_id))
)

# Flag events with at least one positive 
figure_13_stars <- wild_data |> 
  filter(species_type=="Wild birds") |>
  mutate(month_sampling=format(date_sampling,'%b')) |>
  summarize(
    .by=c(species_group,
          month_sampling),
    n_events=n_distinct(sampling_event_id),
    serology_result=paste0(unique(serology_result), collapse = "-"),
    virology_result=paste0(unique(virology_result), collapse = "-")
  ) |>
  ungroup() |>
  filter(grepl("Positive",serology_result)|grepl("Positive",virology_result)) |>
  mutate(positive_type=case_when(grepl("Positive",serology_result)&grepl("Positive",virology_result) ~ "Serology and virology",
                                 grepl("Positive",serology_result)&!grepl("Positive",virology_result) ~ "Serology",
                                 !grepl("Positive",serology_result)&grepl("Positive",virology_result) ~ "Virology"
  ),
  positive_type=factor(positive_type, levels=levels_factor_analysis_type),
  species_group = case_when (species_group == "Other" ~ "Others<sup>a</sup>",
                             species_group ==  "Waterfowl" ~ "Waterfowl",
                             .default = species_group ),
  species_group_event=factor(species_group, levels=levels_factor_species_group)
  )

# Time series bar chart
figure_13 <- figure_13_data |>
  ggplot(aes(x = month_sampling ,y = n_events,  fill = surveillance_type_event )) +
  geom_col() +
  scale_y_continuous(expand = expansion(mult = c(0,0.15))) +
  scale_fill_manual(values=surveillance_type_palette) +
  facet_wrap(~species_group) +
  labs(y = "Number of sampling events",
       x = "Month of the year",
       fill = "Surveillance\nstream",
       colour = "Type of\npositive") +
  theme_classic() +
  theme(axis.text.x = element_text(size = 9, angle = 90, vjust=0.2),
        strip.text = element_markdown(size = 9),
        axis.title = element_text(size = 9)) 
  # geom_text(
  #   data = figure_13_stars,
  #   aes(x = month_sampling, y = n_events, label = "★", color = positive_type),
  #   inherit.aes = FALSE,
  #   vjust = -0.5,
  #   size = 5
  # ) +
  # scale_color_manual(values=analysis_type_palette) +
  # guides(color = guide_legend(override.aes = list(label = "★", size=6)))


png("figures/figure_13.png", height = 2500, width = 3500,  res = 300)
print(figure_13)
dev.off()

figure_list[["figure_13"]] <- figure_13
