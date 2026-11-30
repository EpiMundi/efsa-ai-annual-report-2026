figure_6_data_all <- domestic_data |> # here one row = one poultry category in a given sampling event
  filter(species_type=="Domestic birds",
         analysis_type_event!="Virology"
         ) |>
  group_by (sampling_event_id) |> 
  mutate (date_sampling_outbreak = min (date_sampling)) |> 
  ungroup() |> 
  mutate(month_sampling=format(date_sampling_outbreak,'%b'),
         month_sampling=factor(month_sampling,levels=levels_factor_month),
         surveillance_activity_event=factor(surveillance_activity_event, levels=levels_factor_surveillance_activity)
  ) |>
  summarize(
    .by=c(month_sampling,
          surveillance_activity_event),
    n_events=n_distinct(sampling_event_id)
  ) |>
  group_by(month_sampling) |>
  mutate(total=sum(n_events)) |>
  ungroup()

figure_6_data_all_label <- figure_6_data_all |> select( month_sampling, total) |> distinct ()

sum(figure_6_data_all$n_events)

figure_6_data_pos <- domestic_data |> # here one row = one poultry category in a given sampling event
  filter(species_type=="Domestic birds",
         analysis_type_event!="Virology",
         serology_result_event=="Positive"
  ) |>
  group_by (sampling_event_id) |> 
  mutate (date_sampling_outbreak = min (date_sampling)) |> 
  ungroup() |> 
  mutate(month_sampling=format(date_sampling_outbreak,'%b'),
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
    .by=c(month_sampling,
           identified_subtype),
    n_events=n_distinct(sampling_event_id)
  ) |>
  ungroup() |>
  mutate(month_sampling=factor(month_sampling,levels=levels_factor_month),
         identified_subtype=factor(identified_subtype, levels=levels_factor_sero_subtype)) |>
  group_by(month_sampling) |>
  mutate(total=sum(n_events)) |>
  ungroup()

figure_6_data_pos_label <- figure_6_data_pos |> select( month_sampling, total) |> distinct ()

figure_6_data_prop <- figure_6_data_all |>
  left_join(domestic_data |>
              filter(species_type=="Domestic birds",
                     analysis_type_event!="Virology",
                     serology_result_event=="Positive"
              ) |>
              group_by (sampling_event_id) |> 
              mutate (date_sampling_outbreak = min (date_sampling)) |> 
              ungroup() |> 
              mutate(month_sampling=format(date_sampling_outbreak,'%b')
              ) |>
              summarize(
                .by=c(month_sampling,
                      surveillance_activity_event),
                n_pos_events=n_distinct(sampling_event_id)),
            by=c("month_sampling","surveillance_activity_event")) |>
  mutate(n_pos_events=coalesce(n_pos_events,0),
         prop_pos=n_pos_events/n_events,
         surveillance_activity_event=factor(surveillance_activity_event, levels=levels_factor_surveillance_activity),
         date=as.Date(paste0("2025-",month_sampling,"-01"),"%Y-%b-%d")
  )

# Time series bar chart with several aligned panels
figure_6_a <- figure_6_data_pos |>
  ggplot(aes(x = month_sampling , y = n_events,  fill = identified_subtype)) +
  geom_col() +
  scale_fill_manual(values=sero_results_palette) +
  scale_y_continuous(expand = expansion(mult = c(0,0.15))) +
  labs(y = "Number of AI-seropositive\nsampling events",
       x = "",
       fill = "Serology\nresult") +
  geom_text(data = figure_6_data_pos_label, aes(x = month_sampling, y = total, label = format_big_efsa(total), fill = NULL), 
            vjust= -1, size = (9*0.8*0.3527), family = "sans") +
  theme_classic() +
  theme (text = element_text(size = 9, family = "sans"))+
  theme(axis.text.x = element_text(angle = 0)) 


figure_6_b <- figure_6_data_all |>
  ggplot(aes(x = month_sampling , y = n_events,  fill = surveillance_activity_event)) +
  geom_col() +
  scale_fill_manual(values=surveillance_activity_palette) +
  labs(y = "Number of serological\nsampling events",
       x = "",
       fill = "Surveillance\nstream") +
  scale_y_continuous(expand = expansion(mult = c(0,0.15))) +

  geom_text(data = figure_6_data_all_label, aes(x = month_sampling, y = total, label = format_big_efsa(total), fill = NULL), 
            vjust= -1, size = (9*0.8*0.3527), family = "sans") +
  theme_classic() +
  theme (text = element_text(size = 9, family = "sans"))+
  theme(axis.text.x = element_text(angle = 0))

figure_6_c <- figure_6_data_prop |>
  ggplot(aes(x = date , y = prop_pos, group=surveillance_activity_event, colour=surveillance_activity_event)) +
  geom_line() +
  geom_point() +
  scale_colour_manual(values=surveillance_activity_palette) +
  labs(y = "Percentage of AI-seropositive\nsampling events",
       x = "",
       colour = "Surveillance\nstream") +
  scale_y_continuous(labels = scales::percent) +
  expand_limits(y = 0) +
  scale_x_date(date_labels = "%b", date_breaks = "1 month")+
  theme_classic() +
  theme (text = element_text(size = 9, family = "sans"))+
  theme(axis.text.x = element_text(angle = 0)) 

figure_6 <- figure_6_a + figure_6_b + figure_6_c +
  plot_layout(ncol = 1) +  # Stack vertically
  plot_annotation(tag_levels = 'A') 

png("figures/figure_6.png", height = 3000, width = 3000,  res = 300)
print(figure_6)
dev.off()

figure_list[["figure_6"]] <- figure_6
