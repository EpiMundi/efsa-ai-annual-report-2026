figure_3_data <- domestic_data |> # here one row = one poultry category in a given sampling event
  filter(species_type=="Domestic birds") |>
  group_by (sampling_event_id) |> 
  mutate (date_sampling_outbreak = min (date_sampling)) |> 
  ungroup() |> 
  mutate(month_sampling=format(date_sampling_outbreak,'%b'),
         month_sampling=factor(month_sampling,levels=levels_factor_month),
         surveillance_activity_event=factor(surveillance_activity_event, levels=levels_factor_surveillance_activity),
#         surveillance_activity_event = recode(surveillance_activity_event, 
#                                              "Suspicion" = "Suspicion",
#                                              "Outbreak-related" = "Outbreak-related")
  )|>
  summarize(
    .by=c(country_name,
          country_type,
          month_sampling,
          surveillance_activity_event
    ),
    n_events=n_distinct(sampling_event_id)
  )

table(figure_3_data$surveillance_activity_event, useNA = "ifany")

sum(figure_3_data$n_events) == as.numeric(
domestic_data |> 
  filter(species_type=="Domestic birds") |>
  summarize(n_events=n_distinct(sampling_event_id))
)

surveillance_activity_palette_fig3 <- surveillance_activity_palette
#names(surveillance_activity_palette_fig3)[names(surveillance_activity_palette_fig3) == "Suspicion"] <- "Suspicion"
#names(surveillance_activity_palette_fig3)[names(surveillance_activity_palette_fig3) == "Outbreak-related"] <- "Outbreak-related"

# Flag events with at least one positive 
# figure_3_stars <- domestic_data |> 
#   filter(species_type=="Domestic birds") |>
#   mutate(month_sampling=format(date_sampling,'%b')) |>
#   summarize(
#     .by=c(country_name,
#            country_type,
#            month_sampling
#     ),
#     n_events=n_distinct(sampling_event_id),
#     serology_result=paste0(unique(serology_result), collapse = "-"),
#     virology_result=paste0(unique(virology_result), collapse = "-")
#   ) |>
#   filter(grepl("Positive",serology_result)|grepl("Positive",virology_result)) |>
#   mutate(positive_type=case_when(grepl("Positive",serology_result)&grepl("Positive",virology_result) ~ "Serology and virology",
#                                  grepl("Positive",serology_result)&!grepl("Positive",virology_result) ~ "Serology",
#                                  !grepl("Positive",serology_result)&grepl("Positive",virology_result) ~ "Virology"
#                                  ),
#          positive_type=factor(positive_type, levels=levels_factor_analysis_type)
#   )

# Time series bar chart
figure_3 <- figure_3_data |>
  ggplot(aes(x = month_sampling ,y = n_events,  fill = surveillance_activity_event)) +
  geom_col() +
  scale_fill_manual(values=surveillance_activity_palette_fig3) +
  facet_wrap(~country_name,  ncol = 4, scales = "free_y",  axis.labels = "all_y") +
  labs(y = "Number of sampling events",
       x = "Month of the year",
       fill = "Surveillance stream",
       colour = "Type of positive") +
  scale_y_continuous(expand = expansion(mult = c(0, 0.3)),
                     breaks = function(x) {
                       brks <- pretty(x)             # Get default "pretty" breaks
                       brks[brks == floor(brks)]     # Drop any break that has a decimal remnant
                     }) +
  # geom_text(
  #   data = figure_3_stars,
  #   aes(x = month_sampling, y = n_events, label = "★", color = positive_type),
  #   inherit.aes = FALSE,
  #   vjust = -0.4,
  #   size = 4
  # ) +
  scale_color_manual(values=analysis_type_palette) +
  guides(fill = guide_legend(byrow = TRUE, title.position = "top"),
         color = guide_legend(override.aes = list(label = "★", size = 5), title.position = "top" )) +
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


png("figures/figure_3.png", height = 4200, width = 4200,  res = 300)
print(figure_3)
dev.off()

figure_list[["figure_3"]] <- figure_3

