#  Figure 12 - Taxonomic distribution of wild bird sampling
############################################################

# Content: A treemap representing the total volume of mammalian sampling events.
#	Primary grouping: Wild bird grouping.
#	Secondary grouping: Common species name.
#	Colours: Primary order defines the colour of the volumes.
#	Labels: Common names are displayed if space permits; low-volume species are grouped into "Other" and the name of the species group.
#	Markers: For each species, a marker will be added if species part of SOVON/EFSA traget group number 1



figure_12_data <- wild_data|>
  filter(species_type=="Wild birds") |>
  mutate ( 
    species_identified = case_when(
      str_detect( scientific_name, " ") ~ "identified",
      str_detect( scientific_name, " ", negate = TRUE) ~ "not_identified"), 
    common_name = str_to_title(common_name),
    scientific_name = str_to_title(scientific_name),
    scientific_name= case_when( scientific_name == "Chroicocephalus Ridibundus" ~ "Chroicocephalus\nRidibundus", 
                                .default = scientific_name),
    common_name= case_when(
      str_detect( common_name, "pell's Vulture") ~ paste0 ( "Rüppell's Vulture"),
      species_identified!= "identified" ~ paste0 ( "Unidentified ", order ),
      is.na (species_identified) ~ paste0 ( "Unidentified ", order),
      .default = common_name),
      
    species_group = recode (species_group, "Other" = "Others<sup>a</sup>",
                            "Raptor" = "Raptors",
                            "Waterfowl" = "Waterfowl")) |>
  summarize(
    .by= c(species_group, 
           common_name,
           scientific_name,
           target_list_group),
    n_sampling_events= n_distinct(sampling_event_id)) |>
  
  mutate(common_name = case_when(target_list_group ==1 ~ paste0 (common_name , "*"),
                                 .default= common_name),
         common_name_plot = case_when(n_sampling_events <=450 & species_group!= "Others<sup>a</sup>" ~ paste0 ("Other ", species_group) ,
                                      n_sampling_events <=450 & species_group== "Others<sup>a</sup>" ~ paste0 ("Other species") ,
                                      .default= common_name),
         scientific_name_plot = case_when(n_sampling_events <=450 ~ "",
                                          .default =  paste0("\n",scientific_name))) |>
  
  summarise(
    n_sampling_events = sum(n_sampling_events),
    .by = c(species_group, common_name_plot, scientific_name_plot)
  ) |>
  
  mutate(
    # 1. Top line (Common Name)
    label_common = common_name_plot,
    
    # 2. Second line (Scientific Name) - pushed down by x newline
    label_scientific = case_when(
      !is.na(scientific_name_plot) & scientific_name_plot != "" & common_name_plot != "Mallard*"  ~ paste0(" ", scientific_name_plot),
      !is.na(scientific_name_plot) & scientific_name_plot != "" & common_name_plot == "Mallard*" ~ paste0(" \n\n\n\n\n", scientific_name_plot),
      common_name_plot %in% c("\nChroicocephalus\nRidibundus", "Mallard*") & scientific_name_plot != "" ~ paste0(" \n = ", scientific_name_plot, ")"),
    TRUE ~ "\n"),
    
    # 3. Third line (n = X) 
    label_n = case_when(
      !is.na(scientific_name_plot) & scientific_name_plot != "" & common_name_plot != "Mallard*" &  scientific_name_plot != "\nChroicocephalus\nRidibundus" ~ paste0(" \n\n\n(n = ", n_sampling_events, ")"),
      common_name_plot == "Mallard*" ~  paste0(" \n\n\n\n\n\n\n\n(n = ", n_sampling_events, ")"),
      common_name_plot == "Other species" ~  paste0(" \n\n\n\n\n(n = ", n_sampling_events, ")"),
      common_name_plot == "Other Raptors" ~  paste0(" \n\n\n\n(n = ", n_sampling_events, ")"),
      scientific_name_plot == "\nChroicocephalus\nRidibundus" ~  paste0(" \n\n\n\n(n = ", n_sampling_events, ")"),
      TRUE ~ paste0(" \n\n\n(n = ", n_sampling_events, ")"))
  )


############ Wild Treemap

figure_12 <- ggplot(figure_12_data, 
                         
                         aes(area = n_sampling_events, 
                             fill = factor(species_group, levels = levels_factor_species_group),
                             subgroup = species_group)) +
  
  # Base boxes and borders
  geom_treemap(aes(alpha = n_sampling_events)) + # transparency by n_sampling_events
  geom_treemap_subgroup_border(colour = "white", size = 3.5) +
  
  
  # LAYER 1: Common Name (Bold)
  geom_treemap_text(aes(label = label_common), 
                    place = "topleft", fontface = "bold", colour = "white", grow = TRUE) +
  # LAYER 2: Scientific Name (Italic)
  geom_treemap_text(aes(label = label_scientific), 
                    place = "topleft", fontface = "italic", colour = "black", grow = FALSE, size = 10) +
  # LAYER 3: n = x
  geom_treemap_text(aes(label = label_n), 
                    place = "topleft", fontface = "plain", colour = "black", grow = FALSE, size = 9) +
  scale_fill_manual(values=wb_categories_palette) +
  
  scale_alpha_continuous(range = c(0.5, 3), guide = "none") + # smallest won't become invisible - no legend
  theme(legend.position = "none") +
  theme_cowplot() +
  theme(legend.position = "bottom",
        legend.justification = "center",
        legend.text = element_markdown(size = 9),
        legend.title = element_markdown(size = 9),
        title = element_blank()) +
  labs(fill = "Wild bird category")


png("figures/figure_12.png", width = 3500, height = 3000, res=300)
print(figure_12)
dev.off()

figure_list[["figure_12"]] <- figure_12

