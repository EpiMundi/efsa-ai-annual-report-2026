figure_2_data <- wild_data |> # here one row = one animal/pool in a given sampling event
  summarize(
    .by=c(species_type,
           country_name,
         country_type,
         data_source,
         sampling_event_id
         ),
    n_tests=sum(n_tests)) |>
  bind_rows(domestic_data |> # here one row = one poultry category in a given sampling event
              summarize(
                .by=c(species_type,
                       country_name,
                       country_type,
                       data_source,
                       sampling_event_id
                       ),
              n_tests=sum(n_tests)) 
  ) |>
  mutate(country_type=factor(country_type, levels=levels_factor_country_type),
         species_type=replace_values(species_type, "Domestic mammals"~"Mammals", "Wild mammals"~"Mammals"),
         species_type=factor(species_type,levels=c("Domestic birds","Wild birds","Mammals"))
         ) |>
 summarize(
   .by=c(country_name,
                  country_type,
                  species_type
   ),
    n_tests=sum(n_tests),
    n_events=n_distinct(sampling_event_id))

sum_data <- wild_data |> # here one row = one animal/pool in a given sampling event
  summarize(
    .by=c(country_name,
           country_type,
           data_source,
           sampling_event_id
    ),
    n_tests=sum(n_tests)) |>
  bind_rows(domestic_data |> # here one row = one poultry category in a given sampling event
              summarize(
                .by=c(country_name,
                       country_type,
                       data_source,
                       sampling_event_id
              ),
              n_tests=sum(n_tests)) 
  ) |>
  group_by(country_name) |>
  summarize(n_tests_bis=sum(n_tests),
            n_events_bis=n_distinct(sampling_event_id))

# check the sums are working out fine
sum(figure_1_data$n_events)==sum(figure_2_data$n_events)
sum(figure_1_data$n_tests)==sum(figure_2_data$n_tests)

table(figure_2_data$species_type, useNA = "ifany")
table(figure_2_data$country_type, useNA = "ifany")

figure_2_data_totals_combined <- figure_2_data |>
  group_by(country_name) |>
  summarize(n_tests=sum(n_tests),
            n_events=sum(n_events)) |> 
  pivot_longer(c(n_tests, n_events), names_to="item",values_to="total")

# Single figure with two panels
figure_2 <- figure_2_data |>
  pivot_longer(c(n_tests, n_events), names_to="item", values_to="value") |>
  left_join(figure_2_data_totals_combined,
            by = c("country_name","item")) |>
  mutate(item=factor(item, levels=c("n_events","n_tests"), labels=c("Number of sampling events","Number of analytical tests"))) |>
  ggplot(aes(x = value ,y = forcats::fct_rev(country_name),  fill = species_type)) +
  geom_bar(stat="identity", position=position_stack(reverse = TRUE)) +
  scale_x_continuous(position = "top", labels = label_comma(big.mark = ","), expand = expansion(mult = c(0,0.28))) +
  geom_text(aes(y = country_name, x = total, label = format_big_efsa(total), fill = NULL), 
            hjust= -0.15, size =  9*0.8*0.3527) +
  scale_fill_manual(values=species_type_palette) +
  facet_grid(country_type ~ item, 
             scales="free",
             switch = "y",
             space= "free_y") +
  labs(y = NULL,
       x = NULL,
       fill = "Animal population")  +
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

png("figures/figure_2.png", height = 3000, width = 4000,  res = 300)
print(figure_2)
dev.off()

figure_list[["figure_2"]] <- figure_2

