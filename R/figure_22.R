#  Figure 22 - Taxonomic distribution of mammalian sampling
############################################################

# Content: A treemap representing the total volume of mammalian sampling events.
#	Primary grouping: Mammalian Order (e.g., Carnivora, Cetartiodactyla).
#	Secondary grouping: Common species name.
#	Colours: Primary order defines the colour of the volumes.
#	Labels: Common names are displayed if space permits; low-volume species are grouped into "Other" and the name of the order (e.g. Other Carnivora).
#	Markers: For each species, a marker will be added if the sampling event occurred only in wild mammals, domestic mammals or mixed. Marker to be defined

figure_22_data <- bind_rows( 
  
  # Process domestic data AND join the reference table to add common_name, scientific_name and order.
  domestic_data |> 
    filter(grepl("mammals", species_type, ignore.case = TRUE)) |> 
    mutate(species_type = "Domestic") |>
    left_join(ssd2_species_reference_table, by = c("species_event" = "sampmatcode_source_desc")), 
  
  # Add wild data to complete "mammals"
  wild_data |> 
    filter(grepl("mammals", species_type, ignore.case = TRUE)) |> 
    mutate(species_type = "Wild")) |>
  
  mutate(common_name = case_when(common_name == "Carnivora" & scientific_name == "Carnivora" ~ "Unspecified\ncarnivora",
                                 common_name == "European badger" ~ "European\nbadger",
                                 T ~ common_name),
  scientific_name = case_when(common_name == "Unspecified\ncarnivora" & scientific_name == "Carnivora" ~ "",
                              T ~ scientific_name)) |>
  summarize(
    .by= c(species_type, 
           order,
           common_name,
           scientific_name),
    n_sampling_events= n_distinct(sampling_event_id)) |>

  mutate(common_name_plot = case_when(species_type == "Domestic" & n_sampling_events <=5 ~ paste0 ("Other ", str_to_lower(order)),
                                      species_type == "Wild" & n_sampling_events <=100 ~ paste0 ("Other ", str_to_lower(order)),
                                      T ~ common_name),
         
         scientific_name_plot = case_when(species_type == "Domestic" & n_sampling_events <=5 ~ "",
                                      species_type == "Wild" & n_sampling_events <=100 ~ "",
                                      T ~ scientific_name)) |>
  summarise(
    n_sampling_events = sum(n_sampling_events),
    .by = c(species_type, order, common_name_plot, scientific_name_plot)
  ) |>
  
  mutate(# 1. Top line (Common Name)
         label_common = common_name_plot,
         
         # 2. Second line (Scientific Name) - pushed down by one newline
         label_scientific = case_when(
           !is.na(scientific_name_plot) & scientific_name_plot != "" ~ scientific_name_plot,
           TRUE ~ ""),
         
         # 3. Third line (n = X) 
         label_n = case_when(
           !is.na(scientific_name_plot) & scientific_name_plot != "" ~ paste0("\n\n(n = ", n_sampling_events, ")"),
           TRUE ~ paste0(" \n(n = ", n_sampling_events, ")"))
         ) |> 
  group_by (species_type, order) |> 
  mutate (n_order = sum( n_sampling_events, na.rm = T)) |> 
  ungroup ()


# Pallette 
mammal_order_palette <- c(
  "Carnivora" = "#FA6B09",
  "Artiodactyla" = "#3db9a4",
  "Rodentia" = "#6a3520",
  "Other orders (Cingulata, Diprotodontia, Rodentia)"= "#734ab2",
  "Other orders (Cetacea, Diprotodontia, Lagomorpha, Perissodactyla, Primates)" = "#734ab2"
)


############ Domestic Treemap
figure_22_domestic_data <- figure_22_data |>
  filter(species_type == "Domestic") |>
  mutate(
    order = case_when(n_order < 5 ~ paste0("Other orders (", paste(str_to_title(sort(unique(order[n_order < 5]))), collapse = ", "), ")"),
      TRUE ~ order),
    label_common = case_when( n_order < 5  ~ "Other orders",
                              T ~ label_common),
    label_scientific = case_when( n_order < 5 ~ "",
                                  T ~ label_scientific)) |>
  summarize(
    n_sampling_events = sum(n_sampling_events),
    .by = c(species_type, order, label_common, label_scientific)) |>
  mutate(
      label_scientific = case_when(
        label_common %in% c("American Mink", "Cattle") & label_scientific != "" ~ paste0(strrep("\n", 3), label_scientific),
        label_common == "Dog" & label_scientific != "" ~ paste0(strrep("\n", 6), label_scientific),
        label_common == "Cat" & label_scientific != "" ~ paste0(strrep("\n", 6), label_scientific),
        label_common == "Pig" & label_scientific != "" ~ paste0(strrep("\n", 5), label_scientific),
        
        label_common == "Arctic fox" & label_scientific != "" ~ paste0(strrep("\n", 3), label_scientific, " (n = ", n_sampling_events, ")"),
        
        label_scientific != "" ~ paste0("\n\n", label_scientific),
        TRUE ~ ""),
      
        label_n = case_when(
          label_common %in% c("American Mink", "Cattle", "Boar") ~ paste0("(n = ", n_sampling_events, ")"), #strrep("\n", 6),
          label_common == "Dog" ~ paste0("(n = ", n_sampling_events, ")"), #strrep("\n", 9),
          label_common == "Cat" ~ paste0("(n = ", n_sampling_events, ")"), # strrep("\n", 9),
          label_common == "Pig" ~ paste0("(n = ", n_sampling_events, ")"), # strrep("\n", 9),
          
          label_common == "Arctic fox" ~ paste0("(n = ", n_sampling_events, ")"), #strrep("\n", 5),
          
      TRUE ~ paste0("(n = ", n_sampling_events, ")") # other with no scientific names  #strrep("\n", 3), 
    )
    ) |> 
  group_by (order) |> 
  mutate (tot = sum (n_sampling_events)) |> 
  ungroup()

table (figure_22_domestic_data$order, useNA = "ifany")

legend_map <- figure_22_domestic_data |> 
  distinct(order, tot) |> 
  mutate(new_label = paste0(order, " (n = ", tot, ")")) |> 
  (\(df) setNames(df$new_label, df$order))()

figure_22_domestic <- ggplot(figure_22_domestic_data, 
       aes(area = n_sampling_events, 
           fill = factor(order, levels = c("Carnivora", "Artiodactyla", "Other orders (Cingulata, Diprotodontia, Rodentia)")), #color by order
           subgroup = order)) +
  
  # Base boxes and borders
  geom_treemap(aes(alpha = n_sampling_events)) + # transparency by n_sampling_events
  geom_treemap_subgroup_border(colour = "white", size = 3.5) +
  
  #  1. Top line (Common Name)
  geom_treemap_text(aes(label = label_common),
                    place = "topleft", fontface = "bold", colour = "white", grow = F, size = 60) +
  
  # 2. Second line (Scientific Name) - pushed down by one newline
  geom_treemap_text(aes(label = label_scientific), 
                    place = "topleft", fontface = "italic", colour = "black", grow = FALSE, size = 9) +
  # 3. Third line (n = X) 
  geom_treemap_text(aes(label = label_n), 
                    place = "bottomleft", fontface = "plain", colour = "black", grow = FALSE, size = 8) +
  
  scale_fill_manual(values = mammal_order_palette, labels = legend_map) +
  guides(fill = guide_legend(
    byrow = TRUE , 
    title.position = "top", 
    ncol = 2
  )) +
  scale_alpha_continuous(range = c(0.5, 3), guide = "none") + # smallest won't become invisible - no legend
  
  theme(legend.position = "none") +
  labs(title = "Domestic mammals") +
  theme_cowplot() +
  theme(legend.position = "bottom",
        legend.justification = "center",
        plot.title  = element_text( size =9),
        plot.subtitle = element_text( size =9),
        legend.text = element_text(size = 9),
        legend.title = element_text(size = 9)) +
  labs(title = "Domestic mammals", 
       fill = "Domestic mammal order")



############ Wild Tree-map
figure_22_wild_data <- figure_22_data |>
  filter(species_type == "Wild") |>
  mutate(
    order = case_when(n_order < 100 ~ paste0("Other orders (", paste(sort(str_to_title(unique(order[n_order < 100]))), collapse = ", "), ")"),
                      T ~ order),
    label_common = case_when( n_order  < 100  ~ "",
                                  T ~ label_common),
    label_scientific = case_when( n_order  < 100 ~ "",
                                      T ~ label_scientific)) |>
  summarize(
    n_sampling_events = sum(n_sampling_events),
    .by = c(species_type, order, label_common, label_scientific)) |>
  mutate(
    label_scientific = case_when(
      label_common %in% c("Vulpes spp.", "Raccoon") & label_scientific != "" ~ paste0(strrep("\n", 4), label_scientific),
      label_common == "Red fox" & label_scientific != "" ~ paste0(strrep("\n", 6), label_scientific),
      label_common == "Wild boar" & label_scientific != "" ~ paste0(strrep("\n", 2), label_scientific),
      label_common == "European\nbadger" & label_scientific != "" ~ paste0(strrep("\n", 3), label_scientific),
      label_common == "Lynx" & label_scientific != "" ~ paste0(strrep("\n", 4), label_scientific, " (n = ", n_sampling_events, ")"),
      label_scientific != "" ~ paste0("\n", label_scientific),
      TRUE ~ ""),
      
  label_n = case_when(
    label_common %in% c("Vulpes spp.", "Raccoon") ~ paste0("(n = ", n_sampling_events, ")"), #strrep("\n", 6),
    label_common == "Red fox" ~ paste0("(n = ", n_sampling_events, ")"), #strrep("\n", 8),
    label_common == "Wild boar"  ~ paste0("(n = ", n_sampling_events, ")"), #strrep("\n", 5),
    label_common == "Lynx" ~ paste0("(n = ", n_sampling_events, ")"), #strrep("\n", 6),
    label_common %in% c("Mustelidae","Unspecified\ncarnivora") ~ paste0("(n = ", n_sampling_events, ")"), #strrep("\n", 4),
    label_common == "European\nbadger" ~ paste0("(n = ", n_sampling_events, ")"), #strrep("\n", 6),
    
    TRUE ~ paste0("(n = ", n_sampling_events, ")") # other with no scientific names  #strrep("\n", 2), 
  ))|> 
  group_by (order) |> 
  mutate (tot = sum (n_sampling_events)) |> 
  ungroup()

table (figure_22_wild_data$order, useNA = "ifany")

legend_map <- figure_22_wild_data |> 
  distinct(order, tot) |> 
  mutate(new_label = paste0(order, " (n = ", tot, ")")) |> 
  (\(df) setNames(df$new_label, df$order))()

figure_22_wild <- ggplot(figure_22_wild_data, 
       
       aes(area = n_sampling_events, 
           fill = factor(order, levels = c("Carnivora", "Artiodactyla", "Rodentia", "Other orders (Cetacea, Diprotodontia, Lagomorpha, Perissodactyla, Primates)")),
           subgroup = order)) +
  
  # Base boxes and borders
  geom_treemap(aes(alpha = n_sampling_events)) + # transparency by n_sampling_events
  geom_treemap_subgroup_border(colour = "white", size = 3.5) +
  
  
  # geom_treemap_text(aes(label = label_common), 
  #                   place = "topleft", fontface = "bold", colour = "white", grow = TRUE) +
  
  geom_treemap_text(aes(label = label_common), 
                    place = "topleft", fontface = "bold", colour = "white", grow = F, size = 60) +

    geom_treemap_text(aes(label = label_scientific), 
                    place = "topleft", fontface = "italic", colour = "black", grow = FALSE, size = 9) +

    geom_treemap_text(aes(label = label_n), 
                    place = "bottomleft", fontface = "plain", colour = "black", grow = FALSE, size = 8) +
  
  scale_fill_manual(values = mammal_order_palette, labels = legend_map) +
  guides(fill = guide_legend(
    byrow = TRUE , 
    title.position = "top", 
    ncol = 2
  )) +
  scale_alpha_continuous(range = c(0.5, 3), guide = "none") + # smallest won't become invisible - no legend
  
  theme(legend.position = "none") +
  labs(title = "Wild mammals") +
  theme_cowplot() +
  theme(legend.position = "bottom",
        legend.justification = "center",
        plot.title  = element_text( size =9),
        plot.subtitle = element_text( size =9),
        legend.text = element_text(size = 9),
        legend.title = element_text(size = 9 )) +
  labs(title = "Wild mammals", 
       fill = "Wild mammal order")


figure_22 <- figure_22_domestic + figure_22_wild + patchwork::plot_layout(nrow = 2) &

  theme(legend.position = 'bottom',
        legend.box = "vertical",
        legend.box.just = "left",
        legend.justification = "left",
        legend.spacing.y = unit(2, "pt"),
        legend.margin = margin(t = -10, b = 2, r = 0, l = 0, unit = "pt"),
        legend.text = element_text(size = 9),
        legend.title = element_text(size = 9, hjust = 0),
        legend.key.size = unit(10, "pt"),      
        legend.spacing.x = unit(4, "pt"),
        plot.margin = margin(t = 5, r = 5, b = 5, l = 5, unit = "pt")
  ) 


png("figures/figure_22.png", width = 4000, height = 6000, res=300)
print(figure_22)
dev.off()

figure_list[["figure_22"]] <- figure_22

