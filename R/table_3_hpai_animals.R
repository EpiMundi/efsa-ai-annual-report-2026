##########################################
#  Table 3 - HPAI - positive wild bird sampling events
##########################################

#	Content: 
#   - Total number of HPAIV positive sampling events (independent of analytical test results associated) per country_name (with rows categorized by country_type (EU, EFTA, etc.))
#   - split by surveillance types (active, passive, sentinel based on target group information and data source. If active surveillance + sampling on animal found dead => redefine as active) and analytical test method used (viral detection, serology or both).
#	Organisation: 
#   - Countries are grouped by type (EU, EFTA, etc.) and ordered alphabetically. A "Total" row and column are included.
#	Labelling:
#   - For all cells, total number of animals sampled is provided in parentheses after the sampling event count.

normalize <- function(x){
  return((x- min(x, na.rm = T)) /(max(x, na.rm = T)-min(x, na.rm = T)))
}

table_3_hpai_animals_data <- wild_data |> 
  filter(species_type=="Wild birds" & pathogenicity_event == "HPAI")  |> 
  mutate (surveillance_type_event = case_when (data_source == "Sentinel" ~ "SENTINEL",
                                               analysis_type_event == "Serology" ~ "Serology-only", # serperate sampling events with only serology
                                               surveillance_type_event == "Active - Passive" ~ "Active",
                                               surveillance_type_event == "Active" ~ "Active",
                                               surveillance_type_event == "Passive" ~ "Passive",# redefined as active
                                               .default = surveillance_type_event),
  ) |>
  summarize(
    .by=c(country_name,
          country_type,
          surveillance_type_event
    ),
    n_events=n_distinct(sampling_event_id),
    n_positive_birds = sum(n_animals_sampled[pathogenicity == "HPAI"], na.rm = TRUE)
  ) 

sum(table_3_hpai_animals_data$n_events) == as.numeric(
  wild_data |> 
    filter(species_type=="Wild birds") |>
    summarize(n_events=n_distinct(sampling_event_id))
)

# Adding the missing categories for the table
table_3_hpai_animals_data_plus <- expand.grid(
  country_name=unique(wild_data$country_name),
  surveillance_type_event = unique (table_3_hpai_animals_data$surveillance_type_event)) |> 
  left_join(table_3_hpai_animals_data |> 
              select(country_name) |>
              unique(),
            by="country_name"
  ) |>
  left_join(country_reference_table |> 
              select(country_name, country_type) |>
              unique(),
            by="country_name"
  ) |>
  left_join(table_3_hpai_animals_data  |> 
              select(-country_type),
            by=c("country_name", "surveillance_type_event")
  )

# Adding the totals
table_3_hpai_animals_data_plus <- table_3_hpai_animals_data_plus |>
  bind_rows(
    table_3_hpai_animals_data_plus |>
      summarize(
        .by=c(country_name,
              country_type
        ),
        n_events=sum(n_events, na.rm = T),
        n_positive_birds=sum(n_positive_birds, na.rm = T)) |>
      mutate(surveillance_type_event="Total")
  ) |>
  add_row(
    table_3_hpai_animals_data_plus |>
      summarize(.by=c(surveillance_type_event
      ),
      n_events=sum(n_events, na.rm = T),
      n_positive_birds=sum(n_positive_birds, na.rm = T)) |>
      mutate(country_type="All", country_name="Total")
  ) |>
  add_row(
    table_3_hpai_animals_data_plus |>
      summarize(n_events=sum(n_events, na.rm = T),
                n_positive_birds=sum(n_positive_birds, na.rm = T)) |>
      mutate(country_type="All", country_name="Total", surveillance_type_event="Total")
  )  |>
  mutate(country_type=factor(country_type, levels=c("EU","Non-EU","All"))
  )

# Label and variable for grey scale
table_3_hpai_animals_data_plus <- table_3_hpai_animals_data_plus |>
  mutate(
    n_combined = paste0(format_big_efsa(n_events), " (", format_big_efsa(n_positive_birds), ")"),
    n_combined=replace_when(n_combined, is.na(n_events) ~ "-"),
    n_events_scaled = normalize(n_events) 
  )

summary(table_3_hpai_animals_data_plus$n_events_scaled) # number of events is very skewed by countries where all events are under Other => normalising does not work well 

summary(table_3_hpai_animals_data_plus$n_events)
quantile(table_3_hpai_animals_data_plus$n_events, na.rm = T)

table_3_hpai_animals_data_plus <- table_3_hpai_animals_data_plus |>
  mutate(
    analysis_group = case_when(
      surveillance_type_event %in% c(
        "Active",
        "Passive",
        "SENTINEL"
      ) ~ "Virology",
      surveillance_type_event == "Serology-only" ~ "Serology-only",
      surveillance_type_event == "Total" ~ "Total",
      TRUE ~ as.character(surveillance_type_event)
    ),
    # left-to-right order 
    analysis_group = factor(
      analysis_group, 
      levels = c("Virology", "Serology-only", "Total")
    ),
    surveillance_type_event = factor(
      surveillance_type_event, 
      levels = c(
        "Active",
        "Passive",
        "SENTINEL",
        "Serology-only",
        "Total"
      )
    )
  )


table(table_3_hpai_animals_data_plus$n_events_cat, useNA="ifany")

# Tile chart
table_3_hpai_animals <- table_3_hpai_animals_data_plus |>
  ggplot(aes(x =  surveillance_type_event, y = forcats::fct_rev(country_name))) +
  labs(x = NULL,
       y = NULL,
       fill = NULL) +
  scale_x_discrete(labels = c("Active" = "Active",
                              "Passive" = "Passive",
                              "Serology-only" = "",
                              "Total" = ""),
                   position = "top") +
  geom_text(aes(label = n_combined), size = 9*0.3257)+
  facet_grid(
    rows = vars(country_type),
    cols = vars(analysis_group),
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

png("figures/table_3_hpai_animals.png", height = 3000, width = 4800,  res = 300)
print(table_3_hpai_animals)
dev.off()

figure_list[["table_3_hpai_animals"]] <- table_3_hpai_animals
