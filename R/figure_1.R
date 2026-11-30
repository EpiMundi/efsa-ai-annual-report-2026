figure_1_data <- wild_data |> # here one row = one animal/pool in a given sampling event
  summarize(
    .by= c(species_type,
           country_name,
         country_type,
         country_code,
         prog_type_event, # beware that there may be more than one prog type in a single event, use the event-level version, not prog_type
         data_source,
         sampling_event_id
         ),
         n_tests=sum(n_tests)) |>
  bind_rows(domestic_data |> # here one row = one poultry category in a given sampling event
              summarize(
                .by=c(species_type,
                       country_name,
                       country_type,
                       country_code,
                       prog_type_event, # beware that there may be more than one prog type in a single event, use the event-level version, not prog_type
                       data_source,
                       sampling_event_id
                       ),
                       n_tests=sum(n_tests))
  ) |>
  mutate(prog_type_event=replace_when(prog_type_event, data_source=="OHS"~"One Health"),
         prog_type_event=replace_values(prog_type_event, 
                                  "Sentinel" ~ "SENTINEL",
                                  "Cofunded"~"EU co-funded",
                                  "Not funded"~"EU not funded",                                 
                                  "Not Available - Not funded" ~ "EU not funded", 

                                  "Not Available"~"Missing information",
                                  "Official (EU) programme"~"EU fully funded",               
                                  "Industry/ private programme"~"Industry/Private",
                                  "Official (National) programme"~"National programme",

                                  "Cofunded - Not funded"~"Mixed EU and others",                 
                                  "Cofunded - Industry/ private programme"~"Mixed EU and others",
                                  "Cofunded - Official (National) programme"~"Mixed EU and others"
                                  ),
         prog_type_event=factor(prog_type_event,levels=c("EU co-funded","EU fully funded","EU not funded","National programme","Industry/Private","One Health","SENTINEL","Mixed EU and others","Missing information")),
         country_type=factor(country_type, levels=levels_factor_country_type)
         ) |>
  group_by(country_name,
           country_type,
           country_code,
           prog_type_event
           ) |>
  summarize(
    n_tests=sum(n_tests),
    n_events=n_distinct(sampling_event_id))

table(figure_1_data$prog_type_event, useNA = "ifany")
table(figure_1_data$country_type, useNA = "ifany")

figure_1_data_totals_combined <- figure_1_data |>
  group_by(country_name, country_code) |>
  summarize(n_tests=sum(n_tests),
            n_events=sum(n_events)) |> 
  pivot_longer(c(n_tests, n_events), names_to="item",values_to="total")

fig1_labels_df <- figure_1_data |> select(country_name, country_code) |> distinct()
fig1_labels <- fig1_labels_df$country_code
names(fig1_labels) <- fig1_labels_df$country_name

# Single figure with two panels
figure_1 <- figure_1_data |>
  pivot_longer(c(n_tests, n_events), names_to="item", values_to="value") |>
  left_join(figure_1_data_totals_combined,
            by = c("country_name", "country_code", "item")) |>
  mutate(item=factor(item, levels=c("n_events","n_tests"), labels=c("Number of sampling events","Number of analytical tests"))) |>
  ggplot(aes(x = value ,y = forcats::fct_rev(country_name),  fill = prog_type_event)) +
  geom_bar(stat="identity", position=position_stack(reverse = TRUE)) +
  scale_x_continuous(position = "top", labels = label_comma(big.mark = ","), expand = expansion(mult = c(0, 0.28))) +
  geom_text(aes(y = country_name, x = total, label = format_big_efsa(total), fill = NULL), 
            hjust= -0.15, size = 9*0.8*0.3527) +
  scale_fill_manual(values=surveillance_program_fund_palette) +
  facet_grid(country_type ~ item, 
             scales="free",
             switch = "y",
             space= "free_y") +
  labs(y = NULL,
       x = NULL,
       fill = "Funding programme") +
  guides(fill = guide_legend(
    ncol = 3, 
    byrow = TRUE , 
    title.position = "top" 
    )) +
  theme_classic() +
  theme(text = element_text(size = 9, family = "sans"),
        strip.placement = "outside",
        strip.text.x = element_text(face = "bold", size = 9),
        strip.text.y = element_text(angle = 0, size = 9),
        axis.text.x = element_text(size = 9),
        axis.text.y = element_text(size = 9),
        axis.title = element_text(size = 9),
        legend.position = 'bottom',
        legend.box = "vertical",
        legend.box.just = "center",
        legend.spacing.y = unit(2, "pt"),
        legend.margin = margin(t = 2, b = 2, r = 0, l = 0, unit = "pt"),
        legend.text = element_text(size = 9),
        legend.title = element_text(size = 9),
        legend.justification = "left",
        legend.key.size = unit(10, "pt"),      
        legend.spacing.x = unit(4, "pt"),
        plot.margin = margin(t = 5, r = 5, b = 5, l = 5, unit = "pt")
  ) 

png("figures/figure_1.png", height = 3000, width = 4000,  res = 300)
print(figure_1)
dev.off()

figure_list[["figure_1"]] <- figure_1

