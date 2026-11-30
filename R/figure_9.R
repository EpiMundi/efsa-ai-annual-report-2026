figure_9_data_all <- domestic_data |> # here one row = one poultry category in a given sampling event
  filter(species_type=="Domestic birds",
         analysis_type_event!="Serology"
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

figure_9_data_all_label <- figure_9_data_all |> select( month_sampling, total) |> distinct ()

sum(figure_9_data_all$n_events)

figure_9_data_pos <- domestic_data |> # here one row = one poultry category in a given sampling event
  filter(species_type=="Domestic birds",
         analysis_type_event!="Serology",
         virology_result_event=="Positive"
  ) |>
  group_by (sampling_event_id) |> 
  mutate (date_sampling_outbreak = min (date_sampling)) |> 
  ungroup() |> 
  mutate(month_sampling=format(date_sampling_outbreak,'%b')
           ) |>
  summarize(
    .by=c(month_sampling,
          subtype_group_event),
    n_events=n_distinct(sampling_event_id)
  ) |>
  ungroup() |>
  mutate(month_sampling=factor(month_sampling,levels=levels_factor_month),
         subtype_group_event=factor(subtype_group_event,levels=levels_factor_viro_subtype)
  ) |>
  group_by(month_sampling) |>
  mutate(total=sum(n_events)) |>
  ungroup()

figure_9_data_pos <- figure_9_data_pos %>%
  mutate(subtype_group_event = case_when(subtype_group_event == "A(non-H5, non-H7)" ~ "LPAIV (all subtypes)",
                                         .default = subtype_group_event
                                         ))

figure_9_data_pos_label <- figure_9_data_pos |> select( month_sampling, total) |> distinct ()


figure_9_data_prop <- figure_9_data_all |>
  left_join(domestic_data |>
              filter(species_type=="Domestic birds",
                     analysis_type_event!="Serology",
                     virology_result_event=="Positive"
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

figure_9_a <- figure_9_data_pos |>
  ggplot(aes(x = month_sampling , y = n_events,  fill = subtype_group_event)) +
  geom_col() +
  scale_fill_manual(values=viro_results_palette) +
  scale_y_continuous(expand = expansion(mult = c(0,0.15))) +
  labs(y = "Number of AIV detected\nsampling events",
       x = "",
       fill = "Virus\nsubtype") +
  geom_text( data = figure_9_data_pos_label ,aes(x = month_sampling, y = total, label = format_big_efsa(total), fill = NULL), 
            vjust= -1, size = (9*0.8*0.3527), family = "sans") +
  theme_classic() +
  theme (text = element_text(size = 9, family = "sans"))+
  theme(axis.text.x = element_text(angle = 0)) 

figure_9_b <- figure_9_data_all |>
  ggplot(aes(x = month_sampling , y = n_events,  fill = surveillance_activity_event)) +
  geom_col() +
  scale_fill_manual(values=surveillance_activity_palette) +
  scale_y_continuous(expand = expansion(mult = c(0,0.15))) +
  labs(y = "Number of virological\nsampling events",
       x = "",
       fill = "Surveillance\nstream") +
  geom_text(data = figure_9_data_all_label, aes(x = month_sampling, y = total, label = format_big_efsa(total), fill = NULL), 
            vjust= -1, size = (9*0.8*0.3527), family = "sans") +
  theme_classic() +
  theme (text = element_text(size = 9, family = "sans"))+
  theme(axis.text.x = element_text(angle = 0)) 

figure_9_c <- figure_9_data_prop |>
  ggplot(aes(x = date , y = prop_pos, group=surveillance_activity_event, colour=surveillance_activity_event)) +
  geom_line() +
  geom_point() +
  scale_colour_manual(values=surveillance_activity_palette) +
  labs(y = "Percentage of AIV detected\nsampling events",
       x = "",
       colour = "Surveillance\nstream")  +
  scale_y_continuous(labels = scales::percent) +
  expand_limits(y = 0) +
  scale_x_date(date_labels = "%b", date_breaks = "1 month") +
  theme_classic() +
  theme (text = element_text(size = 9, family = "sans")) +
  theme(axis.text.x = element_text(angle = 0))

figure_9 <- figure_9_a + figure_9_b + figure_9_c +
  plot_layout(ncol = 1) +  # Stack vertically
  plot_annotation(tag_levels = 'A') 

png("figures/figure_9.png", height = 3500, width = 3000,  res = 300)
print(figure_9)
dev.off()

figure_list[["figure_9"]] <- figure_9
