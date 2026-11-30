
# Figure 25: Description of sampling events (SEROLOGY) with positive AIV detections. 
############################################################################

# table(domestic_data$positive_serotype_event)
# table(domestic_data$negative_serotype_event)

figure_25_data <- bind_rows( 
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
         
         analysis_type_event = case_when(analysis_type_event == "Serology" ~ "Serology-only",
                                         .default = analysis_type_event),
         identified_serotype =case_when( positive_serotype_event!="other" ~ positive_serotype_event,
                                         .default = negative_serotype_event),
         identified_serotype=replace_values(identified_serotype,
                                            "H5 - H7" ~ "H5 and H7",
                                            "No serotype" ~ "Non-H5 or non-H7 or unknown",
                                            "No serotype - Non H5" ~ "Non-H5 or non-H7 or unknown",
                                            "Non-H5 or non-H7 or unknown" ~ "Non-H5 or non-H7 or unknown",
                                            "Non H7" ~ "Non-H5 or non-H7 or unknown",
                                            "Non H5" ~ "Non-H5 or non-H7 or unknown",
                                            "Non H7 - Non H5" ~ "Non-H5 and non-H7",
                                            "H5 - other" ~ "H5"),
         
         label_plot = case_when(
           !is.na(scientific_name) & scientific_name != "" ~ 
             paste0("<b>", common_name, "</b><br><i>", scientific_name, "</i>"),
           TRUE ~ paste0("<b>", common_name, "</b>") 
         )
  ) |>
  
  filter(serology_result_event == "Positive") |>
  distinct(country_type, country_name, label_plot, identified_serotype, sampling_event_id) |>
  count(country_type, country_name, label_plot, identified_serotype, name = "n_positive") 

# sum(figure_25_data$n_positive)
# table(figure_25_data$identified_serotype)
# summary(figure_25_data$n_positive)

# Prepare for OFFSET of variables with similar values
species_levels <- sort(unique(figure_25_data$label_plot))

figure_25_data <- figure_25_data |> 
  mutate(identified_serotype = factor(identified_serotype, levels = c("Non-H5 or non-H7 or unknown", "Non-H5 and non-H7", "H7", "H5", "H5 and H7")),
         label_numeric = match(label_plot, species_levels)
         ) |>
  group_by(country_type, country_name, label_plot, n_positive) |> 
  mutate(
    n_same_value = n(),
    x_offset = if_else(n_same_value > 1, 
                       (row_number() - (n_same_value + 1) / 2) * 0.09,
                       0)) |> 
  ungroup() |> 
  mutate(x_final = label_numeric + x_offset) |>
  arrange(identified_serotype) # only way i made the order of the colours work so H5 and H7 are not seen overlapped


my_colour_palette_bis <- 
  c("Non-H5 or non-H7 or unknown" = "#cae5ff", sero_results_palette)


figure_25 <- ggplot(figure_25_data,
                    aes(x = x_final, y = forcats::fct_rev(factor(country_name)), 
                        size = n_positive, 
                        colour = identified_serotype)) +
  geom_point(alpha = 0.85, position = "identity") +
  scale_colour_manual(values = my_colour_palette_bis) +

  scale_size_continuous(
    range = c(8,20),
    breaks = c(1,10,50,115),
    limits = c(1,115),
    name = "Number of positive serology sampling events") +
  
  scale_x_continuous(
    breaks = seq_along(species_levels),
    labels = species_levels,
    position = "top") +
  
  labs(x = NULL,
       y = NULL,
       colour = "Serotype") +
  theme_cowplot() +
  guides(
    colour = guide_legend(title.position = "top", title.hjust = 0, ncol = 2, order = 1,
                          override.aes = list(size = 4)), size =  "none") +
  facet_grid(country_type ~ ., 
             scales = "free_y", 
             space = "free_y", 
             switch = "y") +
  geom_text(data = figure_25_data |>
              arrange(x_final) |>
              summarise(
                label_text = paste(n_positive, collapse = ";"),
                .by = c(country_type, label_plot, country_name)) |> 
              mutate(label_numeric = match(label_plot, species_levels)),
            aes(x = label_numeric, y = forcats::fct_rev(factor(country_name)), label = label_text), inherit.aes = FALSE,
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


png("figures/figure_25.png", height = 4000, width = 5000,  res = 300)
print(figure_25)
dev.off()

figure_list[["figure_25"]] <- figure_25

