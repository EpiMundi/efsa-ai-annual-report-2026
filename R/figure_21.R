############################################################
#  Figure 21 - Mammalian monthly temporal trends by country
############################################################

# content: grid of grouped bar charts faceted by reporting country.
#	  - X-axis: Months of the reporting year (aligned for all columns).
#	  - Y-axis: Number of sampling events (aligned per row for cross-country comparison).
#	  - Colours: Bars are coloured by the analytical method used in the sampling event (virological, serological, mixed). 
#	  - Markers: A coloured star is placed on top of any bar where at least one positive result (AIV or antibody) was detected.

figure_21_data <- bind_rows( 
  domestic_data |>
    filter(grepl("mammals", species_type, ignore.case = TRUE)) |>
    mutate(species_type = "Domestic"),
  wild_data |>
    filter(grepl("mammals", species_type, ignore.case = TRUE)) |>
    mutate(species_type = "Wild")
) |>
  mutate(month_sampling=format(date_sampling,'%b'),
         month_sampling=factor(month_sampling,levels=levels_factor_month),
         analysis_type_event = recode(analysis_type_event,  "Serology - Virology" = "Serology and virology"),
         analysis_type_event=factor(analysis_type_event, levels=levels_factor_analysis_type))|>
  summarize(
    .by=c(country_name,
          country_type,
          month_sampling,
          analysis_type_event
    ),
    n_events=n_distinct(sampling_event_id)
  )

table(figure_21_data$analysis_type_event, useNA = "ifany")


# Flag events with at least one positive 
# figure_21_annex_stars <- bind_rows( 
#   domestic_data |>
#     filter(grepl("mammals", species_type, ignore.case = TRUE)) |>
#     mutate(species_type = "Domestic"),
#   wild_data |>
#     filter(grepl("mammals", species_type, ignore.case = TRUE)) |>
#     mutate(species_type = "Wild")
# ) |>
#   mutate(month_sampling=format(date_sampling,'%b')) |>
#   summarise(
#     .by=c(country_name,
#           country_type,
#           month_sampling
#     ),
#     n_events=n_distinct(sampling_event_id),
#     serology_result_event=paste0(unique(serology_result_event), collapse = "-"),
#     virology_result_event=paste0(unique(virology_result_event), collapse = "-")
#   ) |>
#   filter(grepl("Positive",serology_result_event)|grepl("Positive",virology_result_event)) |>
#   mutate(positive_type=case_when(
#     grepl("Positive",serology_result_event)&grepl("Positive",virology_result_event) ~ "Serology and virology",
#     grepl("Positive",serology_result_event)&!grepl("Positive",virology_result_event) ~ "Serology",
#     !grepl("Positive",serology_result_event)&grepl("Positive",virology_result_event) ~ "Virology"
#   ),
#   positive_type=factor(positive_type, levels=levels_factor_analysis_type),
#   month_sampling=factor(month_sampling, levels_factor_month)
#   )

figure_21 <- figure_21_data |>
  ggplot(aes(x = month_sampling, y= n_events, fill = analysis_type_event)) +
  geom_col() +
  scale_fill_manual(values=analysis_type_palette) +
  facet_wrap(~country_name, ncol = 4, scales = "free_y",  axis.labels = "all_y") +  
  labs(y = "Number of sampling events",
       x = "Month of the year",
       fill = "Analytical testing method"
       # ,colour = "Type of positive"
       ) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.3)), # add extra 2% empty space top of bars
                     breaks = function(x) {
                       max_x <- max(x, na.rm = T) 
                       
                       if (max_x <=5) {
                         return(0:ceiling(max_x)) #values from 0 to the max for each scale
                       }
                       
                       brks <- pretty(c(0, max_x))             # Get default "pretty" breaks
                       brks[brks == floor(brks)]     # Drop any break that has a decimal remnant
                       unique(brks)
                     }) +
  # geom_text(
  #   data = figure_21_annex_stars,
  #   aes(x = month_sampling, y = n_events, label = "★", color = positive_type),
  #   inherit.aes = FALSE,
  #   vjust = -0.5,
  #   size = 4
  # ) +
  scale_color_manual(values=analysis_type_palette) +
  # guides(fill = guide_legend(byrow = TRUE, title.position = "top"),
  #        color = guide_legend(override.aes = list(label = "★", size = 5), title.position = "top" )) +
  theme_classic() +
  theme(text = element_text(size = 9, family = "sans"),
        strip.placement = "outside",
        strip.text.x = element_text(face = "bold", size = 9),
        strip.text.y = element_text(angle = 0, size = 9),
        
        axis.text.x = element_text(size = 8, angle = 90, vjust = 0.2, hjust = 1),
        axis.text.y = element_text(size = 8, vjust = 0.2),
        axis.title.x = element_text(size = 9, face = "bold"),         
        axis.title.y = element_text(size = 9, face = "bold"),
        
        legend.position = 'bottom',
        legend.box = "vertical",
        legend.box.just = "left",
        legend.justification = "left",
        legend.spacing.y = unit(2, "pt"),
        legend.margin = margin(t = 2, b = 2, r = 0, l = 0, unit = "pt"),
        legend.text = element_text(size = 9),
        legend.title = element_text(size = 9, hjust = 0),
        legend.key.size = unit(10, "pt"),      
        legend.spacing.x = unit(4, "pt"),
        plot.margin = margin(t = 5, r = 5, b = 5, l = 5, unit = "pt")
  ) 

png("figures/figure_21.png", height = 2500, width = 3500,  res = 300)
print(figure_21)
dev.off()

figure_list[["figure_21"]] <- figure_21
