#  Figure 15 - HPAIV-positive results from sampling events in wild birds by 
############################################################

# content: composite graph showing the temporal trend of sampling events per sampling stream and associated HPAI-positive test reusults by wild bird categories.
#	  - pannel 1: bar graph of weekly sampling events by surveillance stream
#	  - pannel 1: bar graph of weekly HPAIV sampling results per test by wild bird categories
#   - pannel 3: linegraph of weekly HPAIV positivity rate per surveillance stream
#	  - Colours: Bars are coloured by surveillance stream (active, passive) or by wild bird categories
#	  - Markers: A coloured star is placed on top of any bar where at least one positive result (AIV or antibody) was detected.


figure_15_data_all <- wild_data |> # here one row = one poultry category in a given sampling event
  filter(species_type=="Wild birds",
         analysis_type_event!="Serology",
         data_source != "Sentinel" # sentinel data analysed separately
  ) |>
  mutate(surveillance_type_event = case_when(surveillance_type_event == "Active - Passive" ~ "Active",
                                             .default = surveillance_type_event),
         surveillance_type_event=factor(surveillance_type_event, levels=levels_factor_surveillance_type),
         week_sampling = floor_date(date_sampling, unit = "week", week_start = 1)
  ) |>
  summarize(
    .by=c(week_sampling ,
          surveillance_type_event),
    n_events=n_distinct(sampling_event_id)
  ) |>
  ungroup () |> 
  group_by(week_sampling) |>
  mutate(total=sum(n_events)) |>
  ungroup()



sum(figure_15_data_all$n_events)

figure_15_data_pos <- wild_data |> # here one row = one poultry category in a given sampling event
  filter(species_type=="Wild birds",
         analysis_type_event!="Serology",
         data_source != "Sentinel", # sentinel data analysed separately
         virology_result_event=="Positive",
         pathogenicity_event == "HPAI"
  ) |>
  mutate(species_group = case_when (species_group == "Other" ~ "Others<sup>a</sup>",
                                    species_group ==  "Waterfowl" ~ "Waterfowl",
                                    .default = species_group ), 
         species_group_event=factor(species_group, levels=levels_factor_species_group),
         week_sampling = floor_date(date_sampling, unit = "week", week_start = 1)
  ) |>
  summarize(
    .by=c(week_sampling ,
          species_group_event),
    n_HPAIpos_events=n_distinct(sampling_event_id)
  ) |> 
  ungroup () |> 
  group_by(week_sampling ) |>
  mutate(total=sum(n_HPAIpos_events)) |>
  ungroup()

sum(figure_15_data_pos$n_HPAIpos_events)

figure_15_data_prop <- figure_15_data_all |>
  left_join(wild_data |>
              filter( species_type=="Wild birds",
                      analysis_type_event!="Serology",
                      virology_result_event=="Positive",
                      data_source != "Sentinel",
                      pathogenicity_event == "HPAI"
              ) |>
              mutate(surveillance_type_event = case_when(surveillance_type_event == "Active - Passive" ~ "Active",
                                                         .default = surveillance_type_event)) |> 
              mutate (week_sampling = floor_date(date_sampling, unit = "week", week_start = 1)) |> 
              summarize(
                .by=c(week_sampling,
                      surveillance_type_event),
                n_pos_events=n_distinct(sampling_event_id)),
            by=c("week_sampling","surveillance_type_event")) |>
  mutate(n_pos_events=coalesce(n_pos_events,0),
         prop_pos=n_pos_events/n_events,
         surveillance_type_event=factor(surveillance_type_event, levels=levels_factor_surveillance_type)
  )

# Time series bar chart with several aligned panels
figure_15_b <- figure_15_data_all |>
  ggplot(aes(x = week_sampling , y = n_events,  fill = surveillance_type_event)) +
  geom_col(position = "stack", width = 6.5, linewidth = 0.2) +
  scale_fill_manual(values=surveillance_type_palette) +
  scale_y_continuous(expand = expansion(mult = c(0,0.3))) +
  labs(y = "Number of sampling events",
       x = "",
       fill = "Surveillance stream") +
  geom_text(aes(x = week_sampling, y = total,  label = format_big_efsa(total), fill = NULL), 

            angle = 90,
            vjust = 0.5, 
            hjust = -0.15, 
            size = 9*0.8*0.3527) +
  scale_x_date(date_breaks = "2 weeks",
               date_labels = "",
               limits = c (as.Date("2024-12-20"), as.Date("2026-01-09")),
               expand= c(0,1)) +
  theme_classic() +
  theme(
    axis.text.x = element_blank(),
    axis.title.x  = element_blank())


figure_15_a <- figure_15_data_pos |>
  ggplot(aes(x = week_sampling , y = n_HPAIpos_events,  fill = species_group_event)) +
  geom_col(position = "stack", width = 6.5, linewidth = 0.2) +
  scale_fill_manual(values=wb_categories_palette) +
  scale_y_continuous(expand = expansion(mult = c(0,0.2))) +
  labs(y = "Number of HPAIV detected\nsampling events",
       x = "",
       fill = "Wild bird category") +
  geom_text(aes(x = week_sampling, 
                y = total, 
                label = format_big_efsa(total),fill = NULL), 
            angle = 90,
            vjust = 0.5, 
            hjust = -0.15, 
            size = 9*0.8*0.3527) +
  scale_x_date(date_breaks = "2 weeks",
               date_labels = "",
               limits = c (as.Date("2024-12-20"), as.Date("2026-01-09")),
               expand= c(0,1)) +
  theme_classic() +
  theme(
    axis.text.x = element_blank(),
    axis.title.x  = element_blank())

figure_15_c <- figure_15_data_prop |>
  ggplot(aes(x = week_sampling , y = prop_pos, group=surveillance_type_event, colour=surveillance_type_event)) +
  geom_line() +
  geom_point() +
  scale_colour_manual(values=surveillance_type_palette) + #guide = "none" if removing legend is needed
  labs(y = "Percentage of HPAIV detected\nsampling events",
       x = "",
       colour = "Surveillance stream") +
  scale_y_continuous(labels = scales::percent) +
  scale_x_date(date_breaks = "2 weeks",
               date_labels = "%e-%b-%y",
               limits = c (as.Date("2024-12-20"), as.Date("2026-01-09")),
               expand= c(0,1)) +
  theme_classic() +
  theme(
    axis.text.x = element_markdown(size = 9, angle = 90),
    axis.title.x = element_text(size = 9))
  

figure_15 <- figure_15_a + figure_15_b + figure_15_c +
  plot_layout(ncol = 1, guides = "collect") +  # Stack vertically
  plot_annotation(tag_levels = 'A') & 
  theme(
    text = element_text(size = 9, family = "sans"),
    
    legend.position = 'bottom',
    legend.box = "vertical",
    legend.box.just = "left",
    legend.justification = "left",
    legend.spacing.y = unit(2, "pt"),
    legend.margin = margin(t = 2, b = 2, r = 0, l = 0, unit = "pt"),
    legend.text = element_markdown(size = 9),
    legend.title = element_text(size = 9), #, face = "bold"
    legend.key.size = unit(10, "pt"),      
    legend.spacing.x = unit(4, "pt"),
    
    plot.margin = margin(t = 5, r = 5, b = 5, l = 0, unit = "pt"),
    plot.tag = element_text(size = 10, margin = margin(l = 15, b = 2, unit = "pt"))
  )

png("figures/figure_15.png", height = 4500, width = 5000,  res = 300)
print(figure_15)
dev.off()

figure_list[["figure_15"]] <- figure_15

