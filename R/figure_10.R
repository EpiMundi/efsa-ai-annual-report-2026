figure_10_data_all <- domestic_data |> # here one row = one poultry category in a given sampling event
  filter(species_type=="Domestic birds",
         analysis_type_event!="Serology"
  ) 

levels_factor_surveillance_activity1 <- unique (figure_10_data_all$surveillance_activity_event)


figure_10_data_all <- figure_10_data_all |> 
  mutate(surveillance_activity_event=factor(surveillance_activity_event, levels=levels_factor_surveillance_activity1),
         country_type=factor(country_type, levels=levels_factor_country_type_all)
  ) |>
  summarize(
    .by=c(country_type,
          country_name,
          country_code,
          surveillance_activity_event),
    n_events=n_distinct(sampling_event_id)
  ) |>
  group_by(country_type,
           country_name, 
           country_code) |>
  mutate(total=sum(n_events)) |>
  ungroup()

sum(figure_10_data_all$n_events)

figure_10_data_all_label <- figure_10_data_all |> select( country_name, country_type, country_code, total) |> distinct ()


figure_10_data_pos <- figure_10_data_all |>
  select(country_type, country_name, country_code ) |>
  unique() |>
  left_join(
  domestic_data |> # here one row = one poultry category in a given sampling event
  filter(species_type=="Domestic birds",
         analysis_type_event!="Serology",
         virology_result_event=="Positive"
  ) |> 
  summarize(
    .by=c(country_type,
           country_name,
          country_code,
          subtype_group_event),
    n_events=n_distinct(sampling_event_id)
  ),
  by=c("country_type", "country_name", "country_code")
  ) |>
  mutate(
    n_events=coalesce(n_events,0),
    subtype_group_event=factor(subtype_group_event,levels=levels_factor_viro_subtype),
    country_type=factor(country_type, levels=levels_factor_country_type_all)
  ) |>
  group_by(country_type, 
           country_name,
           country_code) |>
  mutate(total=sum(n_events)) |>
  ungroup()

figure_10_data_pos <- figure_10_data_pos %>%
  mutate(subtype_group_event = case_when(subtype_group_event == "A(non-H5, non-H7)" ~ "LPAIV (all subtypes)",
                                         .default = subtype_group_event
  ))

figure_10_data_pos_label <- figure_10_data_pos |> select( country_name, country_type, country_code, total) |> distinct ()
code_labels <- figure_10_data_all_label$country_code
names(code_labels) <- figure_10_data_all_label$country_name


figure_10_data_prop <- figure_10_data_all |>
  left_join(
    domestic_data |> # here one row = one poultry category in a given sampling event
      filter(species_type=="Domestic birds",
             analysis_type_event!="Serology",
             virology_result_event=="Positive"
      ) |> 
      
      summarize(
        .by=c(country_type,
               country_name, 
               country_code,
               surveillance_activity_event),
        n_events_pos=n_distinct(sampling_event_id)
      ) |>
      ungroup(),
    by=c("country_type", "country_name", "country_code", "surveillance_activity_event")
    ) |>
  mutate(n_events_pos=coalesce(n_events_pos,0),
         prop_pos=n_events_pos/n_events,
         surveillance_activity_event=factor(surveillance_activity_event, levels=levels_factor_surveillance_activity1),
         country_type=factor(country_type, levels=levels_factor_country_type_all)
         )


# create ticks between country data
axis_ticks_data <- figure_10_data_prop |>
  select(country_type, country_name) |>
  distinct() |>
  count(country_type) |> # Counts countries per group
  reframe(y_pos = seq(0.5, n + 0.5, by = 1), .by = country_type)


# Vertical bar chart with several aligned panels
figure_10_a <- figure_10_data_pos |>
  ggplot(aes(y = forcats::fct_rev(country_name) , x = n_events,  fill = subtype_group_event)) +
  geom_bar(stat="identity", position=position_stack(reverse = TRUE)) +
  scale_fill_manual(values=viro_results_palette, na.translate = FALSE) +
  scale_x_continuous(
    position = "top", 
    breaks = c(0, 50, 100),
    labels = c("0", "50","100"),
    expand = expansion(mult = c(0, 0.25))
  ) +  geom_text(data = figure_10_data_pos_label, aes(y = forcats::fct_rev(country_name), x = total, label = format_big_efsa(total), fill = NULL), 
            hjust=  -0.25, size = (9*0.8*0.3527), family = "sans") +
  facet_grid(country_type ~ .,
             scales="free_y",
             space= "free_y",
             switch = "y") +
  labs(x = "Number of AIV detected\nsampling events",
       y = "",
       fill = "Virus subtype (A)") +
  
  guides(fill = guide_legend(
    byrow = TRUE , 
    title.position = "top" 
  )) +
  theme_classic() +
  theme(strip.placement = "outside",
        strip.text.y.left = element_text(angle = 0, size = 9, vjust = 0.5),
        axis.text.y = element_text(size = 9, color = "black"),
        axis.ticks.y = element_blank()) +
  geom_segment(
    data = axis_ticks_data,
    aes(x = 0, xend = 10, y = y_pos, yend = y_pos), 
    inherit.aes = FALSE, color = "black", linewidth = 0.5
  ) +
  coord_cartesian(clip = "off") 

figure_10_b <- figure_10_data_all |>
  tidyr::complete(nesting(country_type, country_name, country_code), surveillance_activity_event, fill = list(n_events = 0)) |>
  ggplot(aes(y = forcats::fct_rev(country_name) , x = n_events,  fill = surveillance_activity_event)) +
  geom_bar(stat="identity", position =position_dodge(width = 0.9)) +
  scale_fill_manual(values=surveillance_activity_palette,
                    limits = levels_factor_surveillance_activity1) +
  scale_y_discrete(labels = code_labels) +
  scale_x_continuous(
    position = "top", 
    breaks = c(0, 4000, 8000),
    labels = c("0", "4000", "8000"),
    expand = expansion(mult = c(0, 0.05))
  ) +
  geom_text(aes(y = forcats::fct_rev(country_name), 
                x = n_events,                              
                label = ifelse(n_events > 0, format_big_efsa(n_events), ""),
                group = surveillance_activity_event), 
            position = position_dodge(width = 0.9),
            hjust = -0.25, vjust = 0.5, size = (9*0.6*0.3527), family = "sans") +
  facet_grid(country_type ~ .,
             scales="free_y",
             space= "free_y") +
  labs(x = "Number of virological\nsampling events",
       y = "",
       fill = "Surveillance stream (B,C)") +
  guides(fill = guide_legend(
    byrow = TRUE , 
    title.position = "top" 
  )) +
  theme_classic() +
  theme(strip.placement = "outside",
        strip.background = element_blank(),
        axis.text.y = element_text(size = 9),
        strip.text = element_blank(),
        axis.ticks.y = element_blank())+
  geom_segment(
    data = axis_ticks_data,
    aes(x = 0, xend = 300, y = y_pos, yend = y_pos), 
    inherit.aes = FALSE,
    color = "black", linewidth = 0.5
  ) +
  coord_cartesian(clip = "off") 



figure_10_c <- figure_10_data_prop |>
  summarize(.by = c(country_type, country_name, country_code, surveillance_activity_event),
            prop_pos = max(prop_pos, na.rm = TRUE)) |> # collapse when thres duplicated values (when they all are 100% for e.g. will only show once)
  tidyr::complete(nesting(country_type, country_name, country_code), surveillance_activity_event, fill = list(prop_pos = 0)) |>
  ggplot(aes(y = forcats::fct_rev(country_name) , x = prop_pos,  fill = surveillance_activity_event)) +

  geom_bar(stat="identity", position = position_dodge(width = 0.9)) + 
  scale_fill_manual(values=surveillance_activity_palette, na.translate = FALSE, limits = levels_factor_surveillance_activity1) +
  scale_y_discrete(labels = code_labels) +
  scale_x_continuous(
    position = "top", 
    breaks = c(0, 0.50, 1.00),
    labels = c("0%", "50%", "100%"),
    expand = expansion(mult = c(0, 0.25))
  ) +
  geom_text(aes(y = forcats::fct_rev(country_name), 
                x = prop_pos, 
                label = ifelse(prop_pos > 0, scales::percent(prop_pos, accuracy = 0.1), ""),
                group = surveillance_activity_event # Forces text to dodge exactly like the bars
  ),
  position = position_dodge (width = 0.9),
  hjust = -0.25, vjust = 0.5, size = (9*0.6*0.3527), family = "sans") +
  facet_grid(country_type ~ .,
             scales="free_y",
             space= "free_y") +
  
  labs(x = "Percentage of AIV \ndetected sampling events",
       y = "",
       fill = "")  +
  guides(fill = "none") +
  theme_classic() +
  theme(strip.placement = "outside",
        strip.background = element_blank(),
        axis.text.y = element_text(size = 9),
        strip.text = element_blank(),
        axis.ticks.y = element_blank())+
  geom_segment(
    data = axis_ticks_data,
    aes(x = 0, xend = 0.02, y = y_pos, yend = y_pos), 
    inherit.aes = FALSE,
    color = "black", linewidth = 0.5
  ) +
  coord_cartesian(clip = "off") 


figure_10 <- figure_10_a +  plot_spacer() + figure_10_b +  plot_spacer() + figure_10_c +
  plot_layout(ncol = 5, widths = c(0.9, -0.08, 1.1, -0.1, 1), guides = 'collect') + 
  plot_annotation(tag_levels = 'A') & 
  theme(
    text = element_text(size = 9, family = "sans"),
    
    axis.text.x = element_text(size = 9),
    axis.title.x = element_text(size = 9),
    
    legend.position = 'bottom',
    legend.box = "vertical",
    legend.box.just = "left",
    legend.justification = "left",
    legend.spacing.y = unit(1, "pt"),
    legend.margin = margin(t = 0, b = 0, r = 0, l = 0, unit = "pt"),
    legend.text = element_text(size = 9),
    legend.title = element_text(size = 9), #, face = "bold"
    legend.key.size = unit(5, "pt"),      
    legend.spacing.x = unit(2 , "pt"),
    plot.margin = margin(t = 5, r = 0, b = 2, l = 0, unit = "pt"),
    plot.tag = element_text(face = "plain", size = 10), 
    plot.tag.position = c(0.20, 1.0010)
  )



png("figures/figure_10.png", height = 5000, width = 5000,  res = 300)
print(figure_10)
dev.off()

figure_list[["figure_10"]] <- figure_10

