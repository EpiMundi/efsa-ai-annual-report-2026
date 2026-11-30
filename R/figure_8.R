figure_8_data_all <- domestic_data |> # here one row = one poultry category in a given sampling event
  filter(species_type=="Domestic birds",
         analysis_type_event!="Virology"
         ) |>
  mutate(surveillance_activity_event=factor(surveillance_activity_event, levels=levels_factor_surveillance_activity),
         poultry_category_event = recode (poultry_category_event,  "Mixed" = "Others<sup>a</sup>", "Other"= "Others<sup>a</sup>"),
         poultry_category_event = factor(poultry_category_event, 
                                         levels = levels_factor_poultry_group, 
                                         labels = levels_factor_poultry_group_markdown)) |>
  

  summarize(
    .by=c(poultry_category_event,
          surveillance_activity_event),
    n_events=n_distinct(sampling_event_id)
  ) |>
  group_by(poultry_category_event) |>
  mutate(total=sum(n_events)) |>
  ungroup()

sum(figure_8_data_all$n_events)

figure_8_data_pos <- domestic_data |> # here one row = one poultry category in a given sampling event
  filter(species_type=="Domestic birds",
         analysis_type_event!="Virology",
         serology_result_event=="Positive"
  ) |>
  mutate(
    poultry_category_event = recode (poultry_category_event,  "Mixed" = "Others<sup>a</sup>", "Other"= "Others<sup>a</sup>"),
    poultry_category_event = factor(poultry_category_event, 
                                    levels = levels_factor_poultry_group, 
                                    labels = levels_factor_poultry_group_markdown)  ,      
    identified_subtype=case_when(
           positive_serotype_event!="other" ~ positive_serotype_event,
           .default = negative_serotype_event),
    identified_subtype=replace_values(identified_subtype,
                                           "H5 - H7" ~ "H5 and H7",
                                           "No serotype" ~ "Non-H5 or non-H7\nor unknown",
                                          "Non H7" ~ "Non-H5 or non-H7\nor unknown",
                                          "Non H7 - Non H5" ~ "Non-H5 and non-H7")
           ) |>
  summarize(
    .by=c(poultry_category_event,
           identified_subtype),
    n_events=n_distinct(sampling_event_id)
  ) |>
  mutate(identified_subtype=factor(identified_subtype, levels=levels_factor_sero_subtype)) |>
  group_by(poultry_category_event) |>
  mutate(total=sum(n_events)) |>
  ungroup()

figure_8_data_prop <- figure_8_data_all |>
  left_join(
    domestic_data |> # here one row = one poultry category in a given sampling event
      filter(species_type=="Domestic birds",
             analysis_type_event!="Virology",
             serology_result_event=="Positive"
      ) |>
      mutate(poultry_category_event = recode (poultry_category_event,  "Mixed" = "Others<sup>a</sup>", "Other"= "Others<sup>a</sup>"),
             poultry_category_event = factor(poultry_category_event, 
                                             levels = levels_factor_poultry_group, 
                                             labels = levels_factor_poultry_group_markdown)) |>
      summarize(
        .by=c(poultry_category_event,
               surveillance_activity_event),
        n_events_pos=n_distinct(sampling_event_id)
      ),
    by=c("poultry_category_event","surveillance_activity_event")
  ) |>
  mutate(n_events_pos=coalesce(n_events_pos,0),
         prop_pos=n_events_pos/n_events,
         surveillance_activity_event=factor(surveillance_activity_event, levels=levels_factor_surveillance_activity)
  )

table(figure_8_data_prop$surveillance_activity_event, useNA="ifany")


# tick marks for categories
n_categories <- length(unique(figure_8_data_prop$poultry_category_event))
axis_ticks_x_data <- data.frame(x_pos = seq(0.5, n_categories + 0.5, by = 1)) # boundary marks


# Horizontal bar charts with several aligned panels

figure_8_a <- figure_8_data_pos |>
  ggplot(aes(x = poultry_category_event , y = n_events,  fill = identified_subtype)) +
  geom_col() +
  scale_y_continuous(expand = expansion(mult = c(0, 0.5)), labels = scales::comma) +
  scale_fill_manual(values=sero_results_palette) +
  labs(y = "Number of AI-seropositive\nsampling events",
       x = "",
       fill = "Serology result (A)") +
  geom_text(aes(y = total, label = format_big_efsa(total),  fill = NULL), 
            vjust= -0.5, size = (9*0.8*0.3527), family = "sans") +
  geom_segment(
    data = axis_ticks_x_data,
    aes(x = x_pos, xend = x_pos, y = 0, yend = -max(figure_8_data_pos$total, na.rm = TRUE) * 0.015), 
    inherit.aes = FALSE, color = "black", linewidth = 0.5
  ) +
  coord_cartesian(ylim = c(0, NA), clip = "off")+
  theme_classic() +
  theme (text = element_text(size = 9, family = "sans"))+
  theme(axis.text.x = element_blank(),
        axis.ticks.x = element_blank())


figure_8_b <- figure_8_data_all |>
  ggplot(aes(x = poultry_category_event , y = n_events,  fill = surveillance_activity_event)) +
  geom_col() +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15)), labels = scales::comma) +
  scale_fill_manual(values=surveillance_activity_palette) +
  labs(y = "Number of serological\nsampling events",
       x = "",
       fill = "Surveillance stream (B,C)")  +
  geom_text(aes(x = poultry_category_event, y = total, label = format_big_efsa(total), fill = NULL), 
            vjust= -1, size = (9*0.8*0.3527)) +
  geom_segment(
    data = axis_ticks_x_data,
    aes(x = x_pos, xend = x_pos, y = 0, yend = -max(figure_8_data_all$total, na.rm = TRUE) * 0.015), 
    inherit.aes = FALSE, color = "black", linewidth = 0.5) +
  coord_cartesian(ylim = c(0, NA), clip = "off") +
  theme_classic() +
  theme (text = element_text(size = 9, family = "sans"))+
  theme(axis.text.x = element_blank(),
        axis.ticks.x = element_blank())


figure_8_c <- figure_8_data_prop |>
  ggplot(aes(x = poultry_category_event, y = prop_pos,  fill = surveillance_activity_event)) +
  geom_bar(stat="identity", width= 1, position=position_dodge(width = 1, preserve = "single")) +
  scale_fill_manual(values=surveillance_activity_palette) +
  scale_y_continuous(breaks = c(0, 0.25, 0.50, 0.75),
                     labels = c("0%", "25%", "50%", "75%"),
                     expand = expansion(mult = c(0, 0.05))) +
  labs(x = "",
       y = "Percentage of AI-seropositive\nsampling events",
       fill = "Surveillance stream") +
  geom_text(aes(y = prop_pos, 
                label = ifelse(prop_pos > 0, scales::percent(prop_pos, accuracy = 0.1), ""),
                group = surveillance_activity_event),
            position = position_dodge(width = 1, preserve = "single"),
            angle = 90,
            vjust = 0.5, 
            hjust = -0.15, 
            size = (9*0.65*0.3527), family = "sans") +
  geom_segment(
    data = axis_ticks_x_data,
    aes(x = x_pos, xend = x_pos, y = 0, yend = -0.015), 
    inherit.aes = FALSE, color = "black", linewidth = 0.5) +
  coord_cartesian(ylim = c(0, 1), clip = "off") +
  scale_x_discrete() +
  theme_classic() +
  theme (text = element_text(size = 9, family = "sans"))+
  theme(axis.text.x = element_markdown(size = 9, 
                                       angle = 90, 
                                       hjust = 1, 
                                       vjust = 0.5, 
                                       lineheight = 0.7),
        strip.text = element_markdown(size = 9),
        axis.ticks.x = element_blank()) +
  guides(fill = "none")

figure_8 <- figure_8_a + figure_8_b + figure_8_c +
  plot_layout(ncol = 1, guides = 'collect')  +  # Stack vertically
  plot_annotation(tag_levels = 'A') &
  theme(
    # Uniform margins let patchwork snap the left/right plot borders into a perfect line
    plot.margin = margin(t = 5, r = 5, b = 5, l = 5, unit = "pt")
  )

png("figures/figure_8.png", height = 3500, width = 3000,  res = 300)
print(figure_8)
dev.off()

figure_list[["figure_8"]] <- figure_8

