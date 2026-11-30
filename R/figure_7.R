
figure_7_data_all <- domestic_data |> # here one row = one poultry category in a given sampling event
  filter(species_type=="Domestic birds",
         analysis_type_event!="Virology"
         ) 

levels_factor_surveillance_activity1 <- unique (figure_7_data_all$surveillance_activity_event)
  
figure_7_data_all <- figure_7_data_all |> 
  mutate(surveillance_activity_event=factor(surveillance_activity_event, levels=levels_factor_surveillance_activity1),
         country_type=factor(country_type, , levels=levels_factor_country_type_all)
  ) |>
  summarize(
    .by=c(country_type,
          country_name,
          country_code,
          surveillance_activity_event),
    n_events=n_distinct(sampling_event_id)
  ) |>
  group_by(country_type, 
           country_name, country_code) |>
  mutate(total=sum(n_events)) |>
  ungroup()

figure_7_data_all_label <- figure_7_data_all |> select( country_name, country_type, country_code, total) |> distinct ()
code_labels <- figure_7_data_all_label$country_code
names(code_labels) <- figure_7_data_all_label$country_name

sum(figure_7_data_all$n_events)

figure_7_data_pos <- figure_7_data_all |>
  select(country_type, country_name, country_code) |>
  unique() |>
  left_join(
  domestic_data |> # here one row = one poultry category in a given sampling event
  filter(species_type=="Domestic birds",
         analysis_type_event!="Virology",
         serology_result_event=="Positive"
  ) |>
  mutate(identified_subtype=case_when(
           positive_serotype_event!="other" ~ positive_serotype_event,
           .default = negative_serotype_event),
         identified_subtype=replace_values(identified_subtype,
                                           "H5 - H7" ~ "H5 and H7",
                                           "No serotype" ~ "Non-H5 or non-H7\nor unknown",
                                          "Non H7" ~ "Non-H5 or non-H7\nor unknown",
                                          "Non H7 - Non H5" ~ "Non-H5 and non-H7")
           ) |>
  summarize(
    .by=c(country_type,
           country_name,
           country_code,
           identified_subtype),
    n_events=n_distinct(sampling_event_id)
  ),
  by=c("country_type", "country_name", "country_code")
  ) |>
  mutate(
    n_events=coalesce(n_events,0),
    identified_subtype=factor(identified_subtype, levels=levels_factor_sero_subtype),
    country_type=factor(country_type, levels=levels_factor_country_type_all)
  ) |>
  group_by(country_type, 
           country_name, country_code) |>
  mutate(total=sum(n_events)) |>
  ungroup()

figure_7_data_pos_label <- figure_7_data_pos |> select( country_name, country_type, country_code, total) |> distinct ()

figure_7_data_prop <- figure_7_data_all |>
  left_join(
    domestic_data |> # here one row = one poultry category in a given sampling event
      filter(species_type=="Domestic birds",
             analysis_type_event!="Virology",
             serology_result_event=="Positive"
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
axis_ticks_data <- figure_7_data_prop |>
  select(country_type, country_name) |>
  distinct() |>
  count(country_type) |> # Counts countries per group
  reframe(y_pos = seq(0.5, n + 0.5, by = 1), .by = country_type)


# Vertical bar chart with several aligned panels

figure_7_a <- figure_7_data_pos |>
  ggplot(aes(y = forcats::fct_rev(country_name) , x = n_events,  fill = identified_subtype)) +
  geom_bar(stat="identity", position=position_stack(reverse = TRUE)) +
  scale_fill_manual(values=sero_results_palette, na.translate = FALSE) +
  scale_x_continuous(position = "top", labels = label_comma(big.mark = ","), expand = expansion(mult = c(0, 0.18))) +
  geom_text(data = figure_7_data_pos_label, aes(y = forcats::fct_rev(country_name), x = total, label = format_big_efsa(total), fill = NULL), 
            hjust=  -0.25, size = (9*0.8*0.3527), family = "sans") +
  facet_grid(country_type ~ .,
             scales="free_y",
             space= "free_y",
             switch = "y") +
  
  labs(x = "Number of AI-seropositive\nsampling events",
       y = "",
       fill = "Serology result (A)") +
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


figure_7_b <- figure_7_data_all |>
  tidyr::complete(nesting(country_type, country_name, country_code), surveillance_activity_event, fill = list(n_events = 0)) |>
  ggplot(aes(y = forcats::fct_rev(country_name) , x = n_events,  fill = surveillance_activity_event)) +
  geom_bar(stat="identity", position =position_dodge(width = 0.9)) +
  scale_fill_manual(values=surveillance_activity_palette,
                    limits = levels_factor_surveillance_activity1) +
  scale_y_discrete(labels = code_labels) +
  scale_x_continuous(
    position = "top", 
    breaks = c(0, 5000, 15000),
    labels = c("0", "5000", "15,000"),
    expand = expansion(mult = c(0, 0.18))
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
  labs(x = "Number of serological\nsampling events",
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


figure_7_c <- figure_7_data_prop |>
  summarize(.by = c(country_type, country_name, country_code, surveillance_activity_event),
            prop_pos = max(prop_pos, na.rm = TRUE)) |> # collapse when thres duplicated values (when they all are 100% for e.g. will only show once)
  tidyr::complete(nesting(country_type, country_name, country_code), surveillance_activity_event, fill = list(prop_pos = 0)) |>
  ggplot(aes(y = forcats::fct_rev(country_name) , x = prop_pos,  fill = surveillance_activity_event)) +
  geom_bar(stat="identity", position = position_dodge(width = 0.9)) + 
  scale_fill_manual(values=surveillance_activity_palette, na.translate = FALSE, limits = levels_factor_surveillance_activity1) +
  scale_y_discrete(labels = code_labels) +
  scale_x_continuous(
    position = "top", 
    breaks = c(0, 0.30, 0.60, 1.00),
    labels = c("0%", "30%", "60%", "100%"),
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
  labs(x = "Percentage of AI-seropositive\nsampling events",
       y = "",
       fill = "") +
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



figure_7 <- figure_7_a + plot_spacer()  + figure_7_b + plot_spacer() + figure_7_c +
  plot_layout(ncol = 5, widths = c(0.7, -0.08, 1.1, -0.1, 1.2), guides = 'collect') + 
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
    plot.tag.position = c(0.15, 1.005)
  )

    
png("figures/figure_7.png", height = 5000, width = 5000,  res = 300)
print(figure_7)
dev.off()

figure_list[["figure_7"]] <- figure_7

