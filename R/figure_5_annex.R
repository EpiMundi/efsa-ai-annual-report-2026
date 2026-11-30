# figure 5 annex (new figure, 2 histograms separated by domestic bird category and colored by surveillance stream)

figure_A5_annex_data <- wild_data |> 
  # 1. Summarize wild bird data
  summarize(
    .by = c(species_type, species_group, country_type, data_source, 
            surveillance_activity_event, surveillance_type_event, sampling_event_id),
    n_tests = sum(n_tests),
    n_samples = sum(n_samples),
    n_animals = sum(n_animals_sampled)
  ) |> 
  # 2. combine with doestic
  bind_rows(
    domestic_data |> 
      summarize(
        .by = c(species_type, poultry_category_event, country_type, data_source, 
                surveillance_activity_event, surveillance_type_event, sampling_event_id),
        n_tests = sum(n_tests),
        n_samples = sum(n_samples),
        n_animals = sum(n_animals_sampled)
      )
  ) |>   
  
  # 3. combine variables so they match

  mutate(
    poultry_category_event = case_when(
      poultry_category_event %in% c("Other", "Mixed") ~ "Others<sup>a</sup>",
      .default = poultry_category_event),
      
    species_category = case_when(species_type == "Domestic birds" ~ 
                                   as.character(factor(poultry_category_event, 
                                                       levels = levels_factor_poultry_group, 
                                                       labels = levels_factor_poultry_group_markdown)),
      species_type == "Wild birds" ~ species_group,
      grepl("mammals", species_type, ignore.case = TRUE) ~ species_type,
      TRUE ~ species_type
    ),
    
    species_category = case_when(
      species_category == "Waterfowl" ~ "Waterfowl",
      species_category == "Unspecified avian" ~ "Unspecified",
      .default = species_category
    ),
    
    main_surveillance_stream = case_when(
      data_source == "Sentinel" ~ "SENTINEL",
      species_type == "Domestic birds" ~ surveillance_activity_event,
      surveillance_type_event == "Active - Passive" ~ "Active",
      TRUE ~ surveillance_type_event
    ),
    
    species_group = case_when(
      species_type == "Domestic birds" ~ "Domestic birds",
      species_type == "Wild birds" ~ "Wild birds",
      grepl("mammals", species_type, ignore.case = TRUE) ~ "Mammals"
    )) |> 

    group_by(species_group, species_category, main_surveillance_stream) |> 
  summarize(
    n_tests = sum(n_tests),
    n_samples = sum(n_samples, na.rm = TRUE),
    n_animals = sum(n_animals),
    n_events = n_distinct(sampling_event_id),
    .groups = "drop"
  )



#######################################################
#     Figure A5 - Domestic birds
#######################################################

figure_A5_domestic_data <- figure_A5_annex_data |>
  filter(species_group == "Domestic birds") |>
  pivot_longer(c(n_tests, n_events), names_to = "item", values_to = "value") |>
  
  mutate(total = sum(value), .by = c(species_category, item)) |>
  
  mutate(item = factor(item, levels = c("n_events", "n_tests"), 
                       labels = c("Number of sampling events", "Number of analytical tests")),
         
         species_category = factor(species_category, levels = levels_factor_poultry_group_markdown))

figure_A5_domestic <- figure_A5_domestic_data |>
  ggplot(aes(x = value,
             y = forcats::fct_rev(species_category),
             fill = main_surveillance_stream)) +
  
  geom_bar(stat = "identity", position = position_stack(reverse = TRUE), width = 0.55) +
  
  scale_x_continuous(position = "top", labels = label_comma(big.mark = ","), expand = expansion(mult = c(0, 0.25))) +
  
  geom_text(aes(x = total,  label = format_big_efsa(total), fill = NULL), 
            hjust = -0.15, size =(9*0.8*0.3527)) +
  
  scale_fill_manual(values = surveillance_activity_palette) +
  guides(fill = guide_legend(
    ncol = 2, 
    byrow = TRUE , 
    title.position = "left" 
  )) +
  
  facet_grid(species_group ~ item, scales = "free_x", switch = "y") +
  
  labs(y = NULL, x = NULL, fill = "Surveillance stream",  tag = "A") +
  theme_classic() +
  theme(text = element_text(size = 9, family = "sans"),
        strip.background.x = element_rect(color = "black", fill = "white", linewidth = 0.6),
        strip.background.y = element_rect(color = "black", fill = "white", linewidth = 0.6),
        strip.placement = "outside",
        strip.text.x = element_text(face = "bold", size = 9),
        strip.text.y = element_markdown(angle = 0, size = 9),
        axis.text.x = element_text(size = 9),
        axis.text.y = element_markdown(size = 9),
        axis.title = element_text(size = 9),
        legend.position = 'bottom',
        legend.box = "vertical",
        legend.box.just = "center",
        legend.spacing.y = unit(2, "pt"),
        legend.margin = margin(t = 1, b = 1, r = 0, l = 0, unit = "pt"),
        legend.text = element_text(size = 9),
        legend.title = element_text(size = 9),
        legend.justification = "left",
        legend.key.size = unit(10, "pt"),      
        legend.spacing.x = unit(4, "pt"),
        plot.margin = margin(t = 1, r = 5, b = 0, l = 5, unit = "pt")
  ) 

table(figure_A5_domestic_data$species_category)

#######################################################
#     Figure A5 - Wild birds
#######################################################

figure_A5_wild_data <- figure_A5_annex_data |>
  filter(species_group == "Wild birds") |>
  pivot_longer(c(n_events, n_tests), names_to = "item", values_to = "value") |>
  
  # Calculate overall end-of-bar totals per item pane
  mutate(total = sum(value), .by = c(species_category, item)) |>
  
  mutate(item = factor(item, levels = c("n_events", "n_tests"), 
                       labels = c("Number of sampling events", "Number of analytical tests")))

figure_A5_wild <- figure_A5_wild_data |>
  ggplot(aes(x = value,
             y = forcats::fct_rev(species_category),  
             fill = main_surveillance_stream)) +
  
  geom_bar(stat = "identity", position = position_stack(reverse = TRUE), width = 0.55) +
  
  scale_x_continuous(position = "top", labels = label_comma(big.mark = ","), expand = expansion(mult = c(0, 0.25))) +
  
  geom_text(aes(x = total,  label = format_big_efsa(total), fill = NULL),
            hjust = -0.15, size =(9*0.8*0.3527)) +
  
  scale_fill_manual(values = surveillance_type_palette) +
  
  facet_grid(species_group ~ item, scales = "free_x", switch = "y") +
  
  labs(y = NULL, x = NULL, fill = "Surveillance stream", tag = "B") +
  theme_classic() +
  theme(text = element_text(size = 9, family = "sans"),
        strip.placement = "outside",
        strip.background.x = element_rect(color = "black", fill = "white", linewidth = 0.6),
        strip.background.y = element_rect(color = "black", fill = "white", linewidth = 0.6),
        strip.text.x = element_text(face = "bold", size = 9),
        strip.text.y = element_markdown(angle = 0, size = 9),
        axis.text.x = element_text(size = 9),
        axis.text.y = element_markdown(size = 9),
        axis.title = element_text(size = 9),
        legend.position = 'bottom',
        legend.box = "vertical",
        legend.box.just = "center",
        legend.spacing.y = unit(2, "pt"),
        legend.margin = margin(t = 1, b = 1, r = 0, l = 0, unit = "pt"),
        legend.text = element_text(size = 9),
        legend.title = element_text(size = 9),
        legend.justification = "left",
        legend.key.size = unit(10, "pt"),      
        legend.spacing.x = unit(4, "pt"),
        plot.margin = margin(t = 1, r = 5, b = 0, l = 5, unit = "pt")
  ) 


#######################################################
#     Figure A5 - Mammals
#######################################################

figure_A5_mammals_data <- figure_A5_annex_data |>
  filter(species_group == "Mammals") |>
  pivot_longer(c(n_tests, n_events), names_to = "item", values_to = "value") |>
  
  mutate(total = sum(value), .by = c(species_category, item)) |>
  
  mutate(item = factor(item, levels = c("n_events", "n_tests"), 
                       labels = c("Number of sampling events", "Number of analytical tests")))

figure_A5_mammals <- figure_A5_mammals_data |>
  ggplot(aes(x = value,
             y = forcats::fct_rev(species_category),  
             fill = main_surveillance_stream)) +
  
  geom_bar(stat = "identity", position = position_stack(reverse = TRUE), width = 0.55) +
  
  scale_x_continuous(position = "top", labels = label_comma(big.mark = ","), expand = expansion(mult = c(0, 0.25))) +
  
  geom_text(aes(x = total,  label = format_big_efsa(total),fill = NULL),
            hjust = -0.15, size = (9*0.8*0.3527)) +
  
  scale_fill_manual(values = surveillance_type_palette) +
  
  # Facet side-by-side horizontally only
  facet_grid(species_group ~ item, scales = "free_x", switch = "y") +
  
  labs(y = NULL, x = NULL, fill = "Surveillance stream", tag = "C") +
  
  theme_classic() +
  theme(text = element_text(size = 9, family = "sans"),
        strip.placement = "outside",
        strip.background.x = element_rect(color = "black", fill = "white", linewidth = 0.6),
        strip.background.y = element_rect(color = "black", fill = "white", linewidth = 0.6),
        strip.text.x = element_text(face = "bold", size = 9),
        strip.text.y = element_text(angle = 0, size = 9),
        axis.text.x = element_text(size = 9),
        axis.text.y = element_text(size = 9),
        axis.title = element_text(size = 9),
        legend.position = 'bottom',
        legend.box = "vertical",
        legend.box.just = "center",
        legend.spacing.y = unit(2, "pt"),
        legend.margin = margin(t = 1, b = 1, r = 0, l = 0, unit = "pt"),
        legend.text = element_text(size = 9),
        legend.title = element_text(size = 9),
        legend.justification = "left",
        legend.key.size = unit(10, "pt"),      
        legend.spacing.x = unit(4, "pt"),
        plot.margin = margin(t = 1, r = 5, b = 0, l = 5, unit = "pt")
  ) 



height_domestic <- length(unique(figure_A5_domestic_data$species_category))
height_wild     <- length(unique(figure_A5_wild_data$species_category))
#height_mammal     <- length(unique(figure_A5_mammals_data$species_category))

figure_5_annex <- figure_A5_domestic + figure_A5_wild + figure_A5_mammals +
  plot_layout(ncol = 1, 
              heights = c(height_domestic, height_wild, 3)) & 
  theme(legend.position = "bottom",
        strip.text.y.left = element_text(angle = 90, face = "bold", size = 9, hjust = 0.5, vjust = 0.5))

png("figures/figure_5_annex.png", height = 3200, width = 2600, res = 300)
print(figure_5_annex)
dev.off()

figure_list[["figure_5_annex"]] <- figure_5_annex



