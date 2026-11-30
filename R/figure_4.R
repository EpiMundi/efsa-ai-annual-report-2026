
figure_4_data <- domestic_data |> # here one row = one poultry category in a given sampling event
  filter(species_type=="Domestic birds") |>
  group_by (sampling_event_id) |> 
  mutate (date_sampling_outbreak = min (date_sampling)) |> 
  ungroup() |> 
  mutate(month_sampling=format(date_sampling,'%b'),
poultry_category_event = recode(poultry_category_event, 
                                    "Mixed"               = "Others<sup>a</sup>", 
                                    "Other"               = "Others<sup>a</sup>"),
                                poultry_category_event = factor(poultry_category_event, 
                                                                levels = levels_factor_poultry_group, 
                                                                labels = levels_factor_poultry_group_markdown)) |>
  summarize(
    .by=c(poultry_category_event,
           month_sampling,
           analysis_type_event
    ),
n_events=n_distinct(sampling_event_id)
) |>
  ungroup() |>
  mutate(
    month_sampling = factor(month_sampling, levels = levels_factor_month),
    analysis_type_event = recode(analysis_type_event, "Serology - Virology" = "Serology and virology"),
    analysis_type_event = factor(analysis_type_event, levels = levels_factor_analysis_type))

table(figure_4_data$analysis_type_event, useNA = "ifany")
table(figure_4_data$poultry_category_event, useNA = "ifany")

sum(figure_4_data$n_events) == as.numeric(
  domestic_data |> 
    filter(species_type=="Domestic birds") |>
    summarize(n_events=n_distinct(sampling_event_id))
)

# Flag events with at least one sampling event (calculated from the stacked bar height)
figure_4_stars <- figure_4_data |> 
  summarize(
    .by = c(poultry_category_event, month_sampling),
    n_events = sum(n_events) # This finds the true top of the stacked bar
  ) |>
  filter(n_events > 0) # Only keep months that have an event

# Time series bar chart
figure_4 <- figure_4_data |>
  ggplot(aes(x = month_sampling ,y = n_events,  fill = analysis_type_event)) +
  geom_col() +
  scale_fill_manual(values=analysis_type_palette) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.3)),
                     breaks = function(x) {
                       brks <- pretty(x)             # Get default "pretty" breaks
                       brks[brks == floor(brks)]     # Drop any break that has a decimal remnant
                     }) +
  facet_wrap(~poultry_category_event, ncol= 5) +
  labs(y = "Number of sampling events",
       x = "Month of the year",
       fill = "Analytical testing method",
       color = NULL) +
  
  geom_text(
    data = figure_4_stars,
    aes(x = month_sampling, y = n_events, label = "★", color = "Month with at least 1 sampling event"),
    inherit.aes = FALSE,
    vjust = -0.5,
    size = 4
  ) +
  scale_color_manual(values = "grey") +
  guides(fill = guide_legend(byrow = TRUE, title.position = "top", order = 1),
         color = guide_legend(override.aes = list(label = "★", size = 5), order = 2) ) +
  theme_classic() +
  theme(text = element_text(size = 9, family = "sans"),
        strip.placement = "outside",
        strip.text.x = element_markdown(face = "bold", size = 9),
        strip.text.y = element_markdown(angle = 0, size = 9),
        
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


png("figures/figure_4.png", height = 3500, width = 4500,  res = 300)
print(figure_4)
dev.off()

figure_list[["figure_4"]] <- figure_4

