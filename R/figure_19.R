#  Figure 19 - positive results from sampling events in wild birds by the sentinel project
############################################################

# content: composite graph showing the temporal trend of sampling events per sampling stream and associated HPAI-positive test reusults by wild bird categories.
#	  - pannel 1: rigeline histogram of weekly sampling events by surveillance node
#	  - pannel 2: rigeline histogram of weekly sampling events by surveillance node
#   - pannel 3: rigeline histogram of weekly sampling events by surveillance node
#	  - Colours: to identify each ridgleine, byb node names
#	  - Markers: A coloured star is placed on top of any bar where at least one positive result (AIV or antibody) was detected.

figure_19_data_all <- wild_data |> # here one row = one poultry category in a given sampling event
  filter(species_type=="Wild birds",
         analysis_type_event!="Serology",
         data_source == "Sentinel" # sentinel data analysed separately
  ) |> 
  left_join(sentinel_node_reference_table, by = c("country_name" = "country" )) |> 
  summarize(
    .by=c(date_sampling,
          node_name,
          virology_result_event,
          pathogenicity_event),
    n_events=n_distinct(sampling_event_id)
  ) |>
  ungroup () |> 
  mutate (week = floor_date(date_sampling, unit = "week", week_start = 1))


figure_19_data_pos <- figure_19_data_all |> 
  group_by(week, 
           node_name, virology_result_event) |>
  summarise(n_pos= sum (n_events)) |>
  ungroup () |> 
  filter (virology_result_event == "Positive") |> 
  select (node_name, week,  n_pos)|> 
  distinct () 

figure_19_data_pos_hpai <- figure_19_data_all |> 
  group_by(week, 
           node_name, pathogenicity_event) |>
  summarise(n_pos_hpai= sum (n_events)) |>
  ungroup () |> 
  filter (pathogenicity_event == "HPAI") |> 
  select (node_name, week, n_pos_hpai)|> 
  distinct () 


figure_19_data_all <- figure_19_data_all |>  
  group_by(week, 
           node_name) |>
  mutate(total= sum(n_events)) |>
  select (node_name, week, total) |> 
  distinct () |> 
  ungroup () |> 
  left_join(figure_19_data_pos, by = c ("node_name","week")) |> 
  left_join(figure_19_data_pos_hpai, by = c ("node_name","week")) |> 
  distinct () |> 
  mutate (n_pos = replace_na(n_pos, 0),
          n_pos_hpai = replace_na(n_pos_hpai, 0)) 
  


figure_19_data_all_tot <- figure_19_data_all |> 
  summarize(
    .by=c(week),
    total=sum(total),
    n_pos=sum(n_pos),
    n_pos_hpai=sum(n_pos_hpai),
    node_name ="All nodes"
  ) |> 
  bind_rows(figure_19_data_all) |> 
  pivot_longer(cols = c("total", "n_pos", "n_pos_hpai"), names_to = "result", values_to = "n_sampling_events")
  
# Make sure the pallette colors work with the numbered version!
numbered_palette <- sentinel_nodes_palette

names(numbered_palette) <- paste0(match(names(sentinel_nodes_palette), levels_factor_sentinel_nodes), ". ", 
                                  gsub("(\\b\\w+ern)\\s", "\\1\n", names(sentinel_nodes_palette), ignore.case = TRUE)) # added for colors to match the name with the gsub

names(numbered_palette)[names(sentinel_nodes_palette) == "All nodes"] <- "All nodes"

figure_19 <- figure_19_data_all_tot |>  
  mutate(node_name = factor(node_name, levels = c(levels_factor_sentinel_nodes, "All nodes"),
                            labels = c(paste0(
                              seq_along(levels_factor_sentinel_nodes), ". ", 
                              gsub("(\\b\\w+ern)\\s", "\\1\n", levels_factor_sentinel_nodes, ignore.case = TRUE)
                            ), "All nodes")),
         
         result = factor(
           result, 
           levels = c("total", "n_pos", "n_pos_hpai"),
           labels = c("Sampling events",  "AIV detected",  "HPAIV detected")  
         )) |>  
  
  ggplot(aes(x = week, y = n_sampling_events, fill = node_name)) +
  geom_col(width = 5, alpha = 0.7) + 
  scale_fill_manual(values = numbered_palette) +
  facet_grid2(
    node_name ~ result, 
    scales = "free_y", 
    independent = "y",
    switch = "y"
  ) +  
  scale_x_date(date_breaks = "4 weeks",
                               date_labels = "%e-%b",
                               limits = c (as.Date("2024-12-20"), as.Date("2026-01-09")),
                               expand= c(0,1)) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.2)),
                     breaks = function(x) {
                       brks <- pretty(x)             # Get default "pretty" breaks
                       brks[brks == floor(brks)]     # Drop any break that has a decimal remnant
                     }) +
  theme_classic() +
  theme(
    legend.position = "none",
    panel.spacing.x = unit(0.35, "lines"),   
    panel.spacing.y = unit(0.50, "lines"),           
    strip.placement = "outside",                  
    strip.text.y.left = element_text(angle = 0, hjust = 1, size = 9, lineheight = 0.9, margin = margin(r=5)), 
    strip.text.x = element_text(size = 9, margin = margin(b=5, t = 5)),
    
    axis.text.y = element_text(size = 8),         
    axis.title.y = element_blank(),
    panel.grid.minor = element_blank(),
    panel.grid.major.y = element_blank(),
             axis.title.x = element_markdown(size = 9),
             axis.text.x = element_markdown(size = 9, angle = 90, vjust = 0.5, hjust = 1)
  ) +
  labs(x = "Date of the sampling events")


png("figures/figure_19.png", height = 4200, width = 3600,  res =300)
print(figure_19 )
dev.off()


figure_list[["figure_19"]] <- figure_19

