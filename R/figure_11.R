figure_11_data_all <- domestic_data |> # here one row = one poultry category in a given sampling event
  filter(species_type=="Domestic birds",
         analysis_type_event!="Serology"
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

figure_11_data_all_species <- figure_11_data_all |> select (poultry_category_event) |> distinct ()

sum(figure_11_data_all$n_events)

figure_11_data_pos <- domestic_data |> # here one row = one poultry category in a given sampling event
  filter(species_type=="Domestic birds",
         analysis_type_event!="Serology",
         virology_result_event=="Positive"
  ) |>
  mutate(
    poultry_category_event = recode (poultry_category_event,  "Mixed" = "Others<sup>a</sup>", "Other"= "Others<sup>a</sup>"),
    poultry_category_event = factor(poultry_category_event, 
                                    levels = levels_factor_poultry_group, 
                                    labels = levels_factor_poultry_group_markdown)    
    ) |>
    summarize(
    .by=c(poultry_category_event,
           subtype_group_event),
    n_events=n_distinct(sampling_event_id)
  ) |>
  mutate(subtype_group_event=factor(subtype_group_event, levels=levels_factor_viro_subtype)) |>
  group_by(poultry_category_event) |>
  mutate(total=sum(n_events)) |>
  ungroup() |> 
  full_join (figure_11_data_all_species , by = "poultry_category_event") |> 
  mutate (total = replace_na(total, 0))

figure_11_data_pos <- figure_11_data_pos %>%
  mutate(subtype_group_event = case_when(subtype_group_event == "A(non-H5, non-H7)" ~ "LPAIV (all subtypes)",
                                         .default = subtype_group_event
  ))

figure_11_data_prop <- figure_11_data_all |>
  left_join(
    domestic_data |> # here one row = one poultry category in a given sampling event
      filter(species_type=="Domestic birds",
             analysis_type_event!="Serology",
             virology_result_event=="Positive"
      ) |>
      mutate(poultry_category_event = recode (poultry_category_event,  "Mixed" = "Others<sup>a</sup>", "Other"= "Others<sup>a</sup>"),
             poultry_category_event = factor(poultry_category_event, 
                                    levels = levels_factor_poultry_group, 
                                    labels = levels_factor_poultry_group_markdown)
    ) |>    
      summarize(
        .by=c(poultry_category_event,
               surveillance_activity_event),
        n_events_pos=n_distinct(sampling_event_id)),
    by=c("poultry_category_event","surveillance_activity_event")
  ) |>
  mutate(n_events_pos=coalesce(n_events_pos,0),
         prop_pos=n_events_pos/n_events,
         surveillance_activity_event=factor(surveillance_activity_event, levels=levels_factor_surveillance_activity))

table(figure_11_data_prop$surveillance_activity_event, useNA="ifany")


# tick marks for categories
n_categories <- length(unique(figure_11_data_prop$poultry_category_event))
axis_ticks_x_data <- data.frame(x_pos = seq(0.5, n_categories + 0.5, by = 1)) # boundary marks

# Horizontal bar charts with several aligned panels
figure_11_a <- figure_11_data_pos |>
  ggplot(aes(x = poultry_category_event , y = n_events,  fill = subtype_group_event)) +
  geom_col() +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15)), labels = scales::comma) +
  scale_fill_manual(values=viro_results_palette, na.translate = FALSE) +
  labs(y = "Number of AIV detected\nsampling events",
       x = "",
       fill = "Virus\nsubtype (A)") +
  geom_text(aes(y = total, label = format_big_efsa(total),
                fill = NULL), 
            vjust= -0.5, size = (9*0.8*0.3527)) +
  geom_segment(
    data = axis_ticks_x_data,
    aes(x = x_pos, xend = x_pos, y = 0, yend = -max(figure_11_data_pos$total, na.rm = TRUE) * 0.015), 
    inherit.aes = FALSE, color = "black", linewidth = 0.5
  ) +
  coord_cartesian(ylim = c(0, NA), clip = "off") +
  theme_classic() +
  theme (text = element_text(size = 9, family = "sans"))+
  theme(axis.text.x = element_blank(),
        axis.ticks.x = element_blank())


figure_11_b <- figure_11_data_all |>
  ggplot(aes(x =poultry_category_event, y = n_events,  fill = surveillance_activity_event)) +
  geom_col() +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15)), labels = scales::comma) +
  scale_fill_manual(values=surveillance_activity_palette) +
  labs(y = "Number of virological\nsampling events",
       x = "",
       fill = "Surveillance\nstream (B,C)") +
  geom_text(aes(y = total,  label = format_big_efsa(total), 
                fill = NULL), 
            vjust= -0.5, size = (9*0.8*0.3527)) +
  geom_segment(
    data = axis_ticks_x_data,
    aes(x = x_pos, xend = x_pos, y = 0, yend = -max(figure_11_data_all$total, na.rm = TRUE) * 0.015), 
    inherit.aes = FALSE, color = "black", linewidth = 0.5
  ) +
  coord_cartesian(ylim = c(0, NA), clip = "off") + # Force bottom window to 0, let top auto-scale, allow ticks to render otside
  theme_classic() +
  theme (text = element_text(size = 9, family = "sans"))+
  theme(axis.text.x = element_blank(),
        axis.ticks.x = element_blank())



figure_11_c <- figure_11_data_prop |>
  ggplot(aes(x = poultry_category_event , y = prop_pos,  fill = surveillance_activity_event)) +
  geom_bar(stat="identity", width=1, position=position_dodge(width = 1, preserve = "single")) +
  scale_fill_manual(values=surveillance_activity_palette) +
  scale_x_discrete(labels = scales::wrap_format(12)) +
  scale_y_continuous(breaks = c(0, 0.25, 0.50, 0.75, 1.00),
                     labels = c("0%", "25%", "50%", "75%", "100%"),
                     expand = expansion(mult = c(0, 0.25))) +
  labs(x = "",
       y = "Percentage of AIV detected\nsampling events",
       fill = "Surveillance\nstream") +
  geom_text(aes(y = prop_pos, 
                label = ifelse(prop_pos > 0, scales::percent(prop_pos, accuracy = 0.1), ""),
                group = surveillance_activity_event),
            position = position_dodge(width = 1, preserve = "single"),
            angle = 90,
            vjust = 0.5, 
            hjust = -0.15, 
            size = (9*0.65*0.3527)) +
  geom_segment(
    data = axis_ticks_x_data,
    aes(x = x_pos, xend = x_pos, y = 0, yend = -0.015), 
    inherit.aes = FALSE, color = "black", linewidth = 0.5) +
  coord_cartesian(ylim = c(0, 1), clip = "off") +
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


figure_11 <- figure_11_a + figure_11_b + figure_11_c +
  plot_layout(ncol = 1) +  # Stack vertically
  plot_annotation(tag_levels = 'A') 

png("figures/figure_11.png",  height = 3500, width = 3000,  res = 300)
print(figure_11)
dev.off()

figure_list[["figure_11"]] <- figure_11

