
# Figure 27: Description of sampling events with positive AIV detections. 
############################################################################

#  A three-way matrix Species - Country -AIV-positive results of reported sampling events.
# -	Y-axis: Reporting Countries (ordered by group and alphabetically).
#	- X-axis: Mammalian species (Common Name in bold / Scientific Name in italics). This should be modified according to the data – some species might need to be regrouped by order, depending on the of AIV-positive detection results of reported sampling events (as done, for example, for avian species which were defined in specific categories). 
# 	Cells: The intersection points (cells) represent the presence of AIV-positive detection results of reported of sampling events.
#	Colours: The cells are coloured based on the identified Subtype and Pathogenicity (where applicable/detected). The right mix will depend on the data and the visualisation that provides the most information:

#	H5 (with colour variants for HPAI/LPAI/unknown if determined).
#	H7 (with colour variants for HPAI/LPAI/unknown if determined).
#	Non-H5/H7 (Other subtypes).
#	Unknown/Undetermined.

#	Markers: If multiple subtypes were found for the same species in the same country, the cell may be split or marked with a specific symbol.
#	Notes:
#	Data Threshold: This figure is optional and will only be included in the final report if there are sufficient AIV-positive detections across a variety of species and countries to create a meaningful visualisation. In contrast, if there is too much information, the figure will be modified to an alluvial graph to properly represent the results. 
#	Consistency: The colour palette for subtypes must align with the hazard colour palette used in the domestic and wild bird sections.


figure_27_data <- bind_rows( 
  domestic_data |>
    filter(grepl("mammals", species_type, ignore.case = TRUE)) |>
    mutate(species_type = "Domestic") |>
    left_join(ssd2_species_reference_table, by = c("species_event" = "sampmatcode_source_desc")), 
  wild_data |>
    filter(grepl("mammals", species_type, ignore.case = TRUE)) |>
    mutate(species_type = "Wild")) |>
  
  mutate(AIV_test_result = case_when( serology_result_event == "Positive" &  virology_result_event == "Positive" ~ "AIV-seropositive\n + AIV detected",
                                      serology_result_event != "Positive" &  virology_result_event == "Positive" ~ "AIV detected",
                                      serology_result_event == "Positive" &  virology_result_event != "Positive" ~ "AIV-seropositive",
                                      .default = "Negative"),
         surveillance_type_event = case_when(surveillance_type_event == "Active - Passive" ~ "Active",
                                             .default = surveillance_type_event),
         analysis_type_event = case_when(analysis_type_event == "Serology" ~ "Serology-only",
                                         .default = analysis_type_event),
         identified_serotype =case_when( positive_serotype_event!="other" ~ positive_serotype_event,
                                         .default = negative_serotype_event),
         identified_serotype=replace_values(identified_serotype,
                                            "H5 - H7" ~ "H5 and H7",
                                            "No serotype" ~ "Non-H5 or non-H7 or unknown",
                                            "Non H7" ~ "Non-H5 or non-H7 or unknown",
                                            "H5 - other" ~ "H5"),
         subtype_event = as.character(subtype_event),
         
         label_plot = case_when(
           !is.na(scientific_name) & scientific_name != "" ~ 
             paste0("<b>", common_name, "</b><br><i>", scientific_name, "</i>"),
           TRUE ~ paste0("<b>", common_name, "</b>"))
         ) |>
  left_join(subtype_wb_event_grouping, by = c("subtype_event" = "Subtype_wb_samp_event")) |> 
  rename(
    Simplified_subptype_event = Recode,
    subtype_colour = Color
  )

#checks
table(figure_27_data$pathogenicity_event, useNA = "ifany")
table(figure_27_data$serology_result_event, figure_27_data$virology_result_event, useNA="ifany")
table (figure_27_data$subtype_event, useNA = "ifany")
table (figure_27_data$Simplified_subptype_event, figure_27_data$subtype_colour, useNA = "ifany")
table (figure_27_data$label_plot, useNA = "ifany")


# Aggregation
figure_27_data <- figure_27_data |> 
  filter(virology_result_event == "Positive") |>
  mutate(
    subtype_event_plot = case_when(
      subtype_event == "H5N1" ~ "HPAIV (H5N1)",
      subtype_event == "H5N5" ~ "HPAIV (H5N5)",
      
      subtype_event == "H5Nx" & pathogenicity_event == "HPAI" ~ "HPAIV (H5Nx or Hx)",
      subtype_event == "Untyped" & pathogenicity_event == "HPAI" ~ "HPAIV (H5Nx or Hx)",
      subtype_event == "H5Nx" & (pathogenicity_event == "Not defined" | is.na(pathogenicity_event)) ~ "A(H5Nx), pathogenicity unknown",
      subtype_event == "Untyped" ~ "A(Hx)"),
    
    subtype_colour = case_when(
      subtype_event_plot == "HPAIV (H5N1)" ~ "#EE0011",
      subtype_event_plot == "HPAIV (H5N5)" ~ "#149BED",
      subtype_event_plot == "HPAIV (H5Nx or Hx)" ~ "#FA6B09",
      subtype_event_plot == "A(H5Nx), pathogenicity unknown" ~ "#e9e9e9",
      subtype_event_plot == "A(Hx)" ~ "#cae5ff",
      T ~ subtype_colour)
    ) |>
  summarise(
    n_positive = n_distinct(sampling_event_id),
    .by = c(country_type, country_name, label_plot, subtype_event_plot, subtype_colour)
  ) |>
  filter(n_positive > 0)

sum(figure_27_data$n_positive)

figure_27_data <- figure_27_data |>
  mutate(subtype_event_plot = factor(subtype_event_plot, 
         levels = c("HPAIV (H5N1)", "HPAIV (H5N5)", "HPAIV (H5Nx or Hx)", "A(Hx)", "A(H5Nx), pathogenicity unknown" ))
         )|>
  arrange(desc(subtype_event_plot))


# Prepare for OFFSET of variables with similar values
species_levels <- sort(unique(figure_27_data$label_plot))

figure_27_data <- figure_27_data |> 
  mutate(label_numeric = match(label_plot, species_levels)) |> 
  group_by(country_name, label_plot, n_positive) |> 
  mutate(
    n_same_value = n(),
    
    x_offset = if_else(n_same_value > 1, # only offset if they have similar value , otherwise keeps 0
                       (row_number() - (n_same_value + 1) / 2) * 0.3,  # we can change the multiplier if we want less space
                       0)) |> 
  ungroup() |> 
  mutate(x_final = label_numeric + x_offset)


figure_27 <- ggplot(figure_27_data,
                    aes(x = x_final, y = forcats::fct_rev(factor(country_name)), 
                        size = n_positive, 
           colour = subtype_event_plot)) +
  geom_point(alpha = 0.85,
             position = "identity") +
  
  scale_colour_manual(values = figure_27_data |>
                        distinct(subtype_event_plot, subtype_colour) |>
                        tibble::deframe()) +
  
  scale_size_continuous(
    range = c(5,12),
    breaks = c(1,6,12,15),
    limits = c(1,15),
    name = "Number of positive virus sampling events") +
  labs(x = NULL,
       y = NULL,
       colour = "Subtype") +
  theme_cowplot() +
  scale_x_continuous(breaks = seq_along(species_levels),
                     labels = species_levels,
                     position = "top") +
  guides(colour = guide_legend(title.position = "top", title.hjust = 0, ncol = 3, byrow = F, order = 1,
                                   override.aes = list(size = 5)),
         size = "none") +
  facet_grid(country_type ~ ., 
             scales = "free_y", 
             space = "free_y", 
             switch = "y") +
  geom_text(data = figure_27_data |>
              arrange(x_final) |>
              summarise(
                label_text = paste(n_positive, collapse = ";"),
                .by = c(country_type, label_plot, country_name)) |> 
              mutate(label_numeric = match(label_plot, species_levels)),
            aes(x = label_numeric, y = forcats::fct_rev(factor(country_name)), label = label_text), 
            inherit.aes = FALSE,
            size = 9*0.8*0.3527, colour = "black", vjust = -2.2) +
  
  theme(axis.text.x.top = element_markdown(angle = 30, hjust = 0, vjust = 0, size = 9),
        axis.text.y = element_text(size = 9),
        axis.title = element_text(size = 9),
        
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
        
        panel.grid.major.y = element_line(colour = "grey95", linewidth = 0.4),
        panel.grid.major.x = element_blank(),
        plot.subtitle = element_markdown(size = 9, hjust = 0.5, margin = margin(b = 10)),
        plot.margin = margin(t = 5, r = 40, b = 5, l = 5, unit = "pt"),
        strip.placement = "outside",
        strip.text.y = element_text(angle = 90, size = 9, face = "plain"), # Rotated 90° 
        strip.background = element_rect(color = "black", fill = "white", linewidth = 0.8)) # Adds the bounding box


png("figures/figure_27.png", height = 5000, width = 7000,  res = 300)
print(figure_27)
dev.off()

figure_list[["figure_27"]] <- figure_27

