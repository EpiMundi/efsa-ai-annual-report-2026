#  Figure 24 - Serological positives per mammalian species
############################################################

# content: composite graph showing the temporal trend of HPAIV-positive sampling events per wild bird categroies and then the detailed results over the year by species. 
#	Top panel: Weekly stacked bar plot of sampling events tested using serological analytical method by mammal type (wild/domestic)
    # Markers: A star is added above weeks in Panel 1 that contained at least one positive result.
    # Colours: Bars in Panel 1 are coloured by mammal type (Wild/Domestic). 

#	Panel 2 (Two columns): Horizontal bar plots showing seropositive species for Domestic vs. Wild
    # Colours: Bars in Panel 2 are coloured by main mammalian orders.
    # Axes: the Y-axes (species names) are aligned between the two columns where possible. 

  # Labels
    #	Common Name (in bold) / Scientific Name (in italics).
    #	Label at the end of bars shows: Number of seropositive test results of reported sampling events per species and the total number of sampling events with serological test results per species in parentheses. 

######################################## Panel 1 (weekly mammal viral detection sampling events - Wild/Domestic Active/Passive)

theme_set(theme_cowplot())

figure_24_data <- bind_rows(
  domestic_data |> 
  filter(grepl("mammals", species_type, ignore.case = TRUE)) |> 
  mutate(species_type = "Domestic") |>
  left_join(ssd2_species_reference_table, by = c("species_event" = "sampmatcode_source_desc")), 
wild_data |> 
  filter(grepl("mammals", species_type, ignore.case = TRUE)) |> 
  mutate(species_type = "Wild")) |> 
  filter(analysis_type_event != "Virology")



figure_24_panel1_data <- figure_24_data |>
  mutate(surveillance_type_event = case_when(
    surveillance_type_event == "Active - Passive" ~ "Active",
    .default = surveillance_type_event),
    
    surveillance_species_combo = factor(paste(species_type, surveillance_type_event, sep = " - "),
                                       levels = c(
                                         "Domestic - Active", 
                                         "Domestic - Passive",
                                         "Wild - Active",
                                         "Wild - Passive")),
    
    week_sampling = floor_date(date_sampling, unit = "week", week_start = 1)) |>
  
  # Pos. Serology Counts (by date, sampling event and species/surveillance group)
  summarise(
    n_events = n_distinct(sampling_event_id),
    n_positive_events = n_distinct(sampling_event_id[serology_result_event == "Positive"]),
    .by = c(surveillance_species_combo, species_type, week_sampling)
  )

# Create the stars for the top of the bars when postiives 
figure_24_panel1_data_star <- figure_24_panel1_data |>
  mutate(star_y = sum(n_events), .by = week_sampling) |>
  
  filter(n_positive_events > 0) |> # Keep only the rows with positive events to figure out the source
  summarise(
    star_y = first(star_y), 
    has_domestic = any(grepl("Domestic", species_type, ignore.case = TRUE)),
    has_wild = any(grepl("Wild", species_type, ignore.case = TRUE)),
    .by = week_sampling
  ) |>
  mutate(
    species_type = case_when(
      has_domestic            ~ "Domestic",
      has_wild                ~ "Wild",
      TRUE                    ~ NA_character_
    ),
    symbol_label = "★" 
  )

# Plot panel 1
figure_24_panel1 <- ggplot(figure_24_panel1_data, 
                                               aes(x = week_sampling, 
                                                   y = n_events)) +
  geom_col(aes(fill = surveillance_species_combo), position = "stack") +
  geom_point(data = figure_24_panel1_data |> filter(n_positive_events > 0), 
             aes(colour = species_type), 
             alpha = 0) +  geom_hline(yintercept = 0, colour = "black", linewidth = 0.4) +
  scale_x_date(date_breaks =  "2 weeks",
               date_labels = "%e-%b",
               limits = c (as.Date("2024-12-20"), as.Date("2026-01-09")), expand= c(0,1)) +
  
  labs(x = "Sampling date", y = "Number of serological\nsampling events", 
       fill = "Surveillance stream", 
       color = "Positive events",
       subtitle = "A. Serological sampling events") +
  
  scale_y_continuous(expand = expansion(mult = c(0,0.2))) +

  geom_text(data = figure_24_panel1_data_star,
            aes(x = week_sampling, y = star_y, label = symbol_label, color = species_type),
            vjust = -0.5,   # Pushes star cleanly above the bar top
            size = 4,             
            inherit.aes = FALSE,
            show.legend = FALSE) +
  scale_fill_manual(values = c("Domestic - Active" = "#EC579A","Domestic - Passive" = "#f6b9f5",
                               "Wild - Active" = "#149BED", "Wild - Passive" = "#0C5BB0")) +
  
  scale_color_manual(values = c("Domestic" = "#f6b9f5", "Wild" = "#149BED")) +
  
  guides(
    fill = guide_legend(ncol = 2, title.position = "left", title.hjust = 0.5, order = 1),
    colour = guide_legend(ncol = 2, title.position = "left", title.hjust = 0.5, order = 2,
                          override.aes = list(shape = "★", size = 4, alpha = 1))
  )    +
  
  theme_classic() +
  theme( 
         axis.text.y = element_markdown(size = 9),
         axis.title.y = element_text(size = 9),
         axis.title.x = element_markdown(size = 9),
         axis.text.x = element_markdown(size = 9, angle = 90, vjust = 0.5),
         legend.text =  element_text(size = 9),
         legend.title =  element_text(size = 9),
         
         legend.position = 'bottom',
         legend.box = "vertical",
         legend.box.just = "left",
         legend.justification = "left",
         legend.spacing.y = unit(2, "pt"),
         legend.margin = margin(t = 2, b = 2, r = 0, l = 0, unit = "pt"),
         legend.key.size = unit(10, "pt"),      
         legend.spacing.x = unit(4, "pt"),
         plot.margin = margin(t = 5, r = 5, b = 5, l = 5, unit = "pt"),
         plot.caption = element_markdown(size = 9, hjust = 0.3)) 



####################################### PANEL 2  Domestic - HPAI pos by domestic category & production context
#                                                Wild     - HPAI pos by common name and scientific name )

figure_24_panel2_data <- figure_24_data |>
  mutate(
    surveillance_type_event = case_when(
      surveillance_type_event == "Active - Passive" ~ "Active",
      .default = surveillance_type_event),
    
    surveillance_species_combo = factor(paste(species_type, surveillance_type_event, sep = " - "),
                                        levels = c(
                                          "Domestic - Active", 
                                          "Domestic - Passive",
                                          "Wild - Active",
                                          "Wild - Passive")),
    
    common_name = iconv(as.character(common_name),
                        from = "", 
                        to = "UTF-8",
                        sub = ""),
    
    scientific_name = iconv(as.character(scientific_name),
                        from = "", 
                        to = "UTF-8",
                        sub = ""),
    
    pos_viral_row = virology_result_event == "Positive",
    
    pathogenicity_event = case_when(
      pos_viral_row & pathogenicity_event == "HPAI" ~ "HPAI",
      pos_viral_row & is.na(pathogenicity_event) ~ "Unknown",
      .default = "Unknown"),
    
    label_plot = case_when(
      !is.na(scientific_name) & scientific_name != "" ~ paste0("<b>", common_name, "</b><br><i>", scientific_name, "</i>"),
      TRUE ~ paste0("<b>", common_name, "</b><br><i>", "Undefined", "</i>"))
  )


table(figure_24_panel2_data$common_name,  figure_24_panel2_data$pos_viral_row, useNA = "ifany")


figure_24_panel2_data <- figure_24_panel2_data |>
  summarise(n_positive_events = n_distinct(sampling_event_id[serology_result_event == "Positive"]),
            n_tested = n_distinct(sampling_event_id),
            .by = c(species_type, label_plot, surveillance_species_combo)
  ) |>
  filter(n_positive_events>0) |>
  group_by(species_type, label_plot, surveillance_species_combo)|>
  mutate(
    n_positive_total = sum(n_positive_events),
    n_tested_total = sum(n_tested),
    end_label = paste0(n_positive_total, " (", n_tested, ")"
    ))|>
  ungroup() |>
  arrange(n_positive_total) |>
  mutate(label_plot = factor(label_plot, levels = unique(label_plot))) |> 
  group_by(label_plot) |> 
  mutate (tot_pos_species = sum (n_positive_total)) |> 
  ungroup()


table(figure_24_data$serology_result_event, useNA = "ifany")

figure_24_panel2 <- ggplot(figure_24_panel2_data,
                           aes(x = n_positive_events,
                               y = forcats::fct_reorder(label_plot, desc(tot_pos_species)),
                               fill = factor(surveillance_species_combo, levels = c("Domestic - Active", "Domestic - Passive",
                                                                                    "Wild - Active", "Wild - Passive")))) +
  geom_col(width = 0.7, position =  position_dodge2(preserve = "single")) +
  geom_text(
    aes(x = n_positive_events ,
        label = end_label),
    position = position_dodge2(width = 0.8, preserve = "single"), hjust = -0.2, size = 9*0.8*0.3527) +
  scale_x_continuous( limits=c(0, 100))+
  scale_fill_manual(values = c("Domestic - Active" = "#EC579A","Domestic - Passive" = "#f6b9f5",
                               "Wild - Active" = "#149BED", "Wild - Passive" = "#0C5BB0")) +
  

  labs(x = "Number of AI-seropositive\nsampling events", 
       y = NULL, 
       fill = "Surveillance stream", 
       subtitle = "B. AI-seropositive sampling events") +
  theme_classic() +
  theme(
        axis.text.y = ggtext::element_markdown(size = 9),
        axis.text.x = ggtext::element_markdown(size = 9),
        axis.title.y = element_markdown(size = 9),
        axis.title.x = element_markdown(size = 9),
        legend.position = "none")


figure_24 <- plot_grid(figure_24_panel1, figure_24_panel2, nrow = 2,  rel_heights =  c(0.95, 1)) 

png("figures/figure_24.png", height = 6500, width = 5500,  res =300)
print(figure_24)
dev.off()

figure_list[["figure_24"]] <- figure_24 

