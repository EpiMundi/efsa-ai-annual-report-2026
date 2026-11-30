# figure 2 annex

## Figure A1. Same figure but information provided for samples and animals (not sampling events and test results)
## Figure A2. Like A1 but stacked by main surveillance stream!

## Base code for both Figure-2 annex figures.

figure_2_annex_data <- wild_data |> # here one row = one animal/pool in a given sampling event
  summarize(
    .by=c(species_type,
          country_name,
          country_type,
          data_source,
          surveillance_activity_event,
          surveillance_type_event,
          sampling_event_id
    ),
    n_tests=sum(n_tests),
    n_samples=sum(n_samples),
    n_animals=sum(n_animals_sampled)) |>
  
  bind_rows(domestic_data |> # here one row = one poultry category in a given sampling event
              summarize(
                .by=c(species_type,
                      country_name,
                      country_type,
                      data_source,
                      surveillance_activity_event,
                      surveillance_type_event,
                      sampling_event_id
                ),
                n_tests=sum(n_tests),
                n_samples=sum(n_samples),
                n_animals=sum(n_animals_sampled)) 
  ) |>
  mutate(country_type=factor(country_type, levels=levels_factor_country_type),
         
         species_type = replace_values(species_type, "Domestic mammals" ~ "Mammals", "Wild mammals" ~ "Mammals"),
         species_type = factor(species_type, levels = c("Domestic birds", "Wild birds", "Mammals")),
         
         main_surveillance_stream = case_when(
           data_source == "Sentinel" ~ "SENTINEL",
           species_type == "Domestic birds" ~ surveillance_activity_event,
           surveillance_type_event == "Active - Passive" ~ "Active",
           T ~ surveillance_type_event)
  ) |>
  summarize(
    .by=c(country_name,
          country_type,
          species_type,
          main_surveillance_stream),
    
    n_samples=sum(n_samples, na.rm = T),
    n_tests=sum(n_tests),
    n_animals=sum(n_animals),
    n_events=n_distinct(sampling_event_id))


# table(figure_2_annex_data$species_type, useNA = "ifany")
# table(figure_2_annex_data$country_type, useNA = "ifany")

main_surveillance_palette <- c(surveillance_activity_palette, surveillance_type_palette, surveillance_program_fund_palette)

#######################################################
#     Figure A2 - Same but by n. samples / n. animals
#######################################################

figure_A2 <- figure_2_annex_data |>
  pivot_longer(c(n_samples, n_animals), names_to="item", values_to="value") |>
  
  mutate(total = sum(value), .by = c(country_name, item) ) |>
  
  mutate(item = factor(item, levels=c("n_samples","n_animals"), 
                     labels=c("Number of samples","Number of animals sampled"))) |>
  
  ggplot(aes(x = value ,
             y = forcats::fct_rev(country_name),  
             fill = species_type)) +
  
  geom_bar(stat="identity", position=position_stack(reverse = TRUE)) +
  scale_x_continuous(position = "top", labels = label_comma(big.mark = ","), expand = expansion(mult = c(0,0.3))) +
  geom_text(aes(y = country_name, x = total, label = format_big_efsa(total), fill = NULL), 
            hjust= -0.15, size = 3) +
  scale_fill_manual(values=species_type_palette) +
  facet_grid(country_type ~ item, 
             scales="free",
             switch = "y",
             space= "free_y") +
  labs(y = NULL,
       x = NULL,
       fill = "Animal population") +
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


png("figures/figure_A2.png", height = 3500, width = 5000,  res = 300)
print(figure_A2)
dev.off()

figure_list[["figure_A2"]] <- figure_A2





##########################################################
#     Figure A4 - Same as A2 by main surveillance stream (3 figures side by side by animal species to match surveillance streams)
##########################################################

figure_A4_domestic_data <- figure_2_annex_data |>
  filter(species_type == "Domestic birds")

figure_A4_domestic <- figure_A4_domestic_data |>
  pivot_longer(c(n_samples, n_animals), names_to="item", values_to="value") |>
  
  mutate(total = sum(value), .by = c(country_name, item, species_type) ) |>
  
  mutate(item = factor(item, levels=c("n_samples","n_animals"), 
                       labels=c("Number of samples","Number of animals sampled"))) |>
  
  ggplot(aes(x = value ,
             y = forcats::fct_rev(country_name),  
             fill = main_surveillance_stream)) +
  
  geom_bar(stat="identity", position=position_stack(reverse = TRUE)) +
  scale_x_continuous(position = "top", labels = label_comma(big.mark = ","), expand = expansion(mult = c(0,0.3))) +
  
  geom_text(aes(y = country_name, x = total, label = format_big_efsa(total),fill = NULL), 
            hjust= -0.15 , size =  9*0.8*0.3527) +
  
  scale_fill_manual(values=main_surveillance_palette) +
  facet_grid(country_type ~ item, 
               scales = "free", 
               switch = "y", 
               space = "free_y") +
  labs(y = "Domestic Birds",
       x = NULL,
       fill = "Surveillance stream",
       tag = "A") +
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


figure_A4_wild_data <- figure_2_annex_data |>
  filter(species_type == "Wild birds")

figure_A4_wild <- figure_A4_wild_data |>
  pivot_longer(c(n_samples, n_animals), names_to="item", values_to="value") |>
  
  mutate(total = sum(value), .by = c(country_name, item, species_type) ) |>
  
  mutate(item = factor(item, levels=c("n_samples","n_animals"), 
                       labels=c("Number of samples","Number of animals sampled"))) |>
  
  ggplot(aes(x = value ,
             y = forcats::fct_rev(country_name),  
             fill = main_surveillance_stream)) +
  
  geom_bar(stat="identity", position=position_stack(reverse = TRUE)) +
  scale_x_continuous(position = "top", labels = label_comma(big.mark = ","), expand = expansion(mult = c(0,0.36))) +
  geom_text(aes(y = country_name, x = total, label = format_big_efsa(total),fill = NULL), 
            hjust= -0.15 , size =  9*0.8*0.3527) +
  scale_fill_manual(values=main_surveillance_palette) +
  facet_grid(country_type ~ item, 
             scales = "free", 
             switch = "y", 
             space = "free_y") +
  labs(y = "Wild birds",
       x = NULL,
       fill = "Surveillance stream",
       tag = "B") +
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


figure_A4_mammals_data <- figure_2_annex_data |>
  filter(species_type == "Mammals")

figure_A4_mammals <- figure_A4_mammals_data |>
  pivot_longer(c(n_samples, n_animals), names_to="item", values_to="value") |>
  
  mutate(total = sum(value), .by = c(country_name, item, species_type) ) |>
  
  mutate(item = factor(item, levels=c("n_samples","n_animals"), 
                       labels=c("Number of samples","Number of animals sampled"))) |>
  
  ggplot(aes(x = value ,
             y = forcats::fct_rev(country_name),  
             fill = main_surveillance_stream)) +
  
  geom_bar(stat="identity", position=position_stack(reverse = TRUE), width = 0.55) +
  scale_x_continuous(position = "top", labels = label_comma(big.mark = ","), expand = expansion(mult = c(0,0.36))) +
  geom_text(aes(y = country_name, x = total, label = format_big_efsa(total),fill = NULL), 
            hjust= -0.15 , size =  9*0.8*0.3527) +
  scale_fill_manual(values=main_surveillance_palette) +
  facet_grid(country_type ~ item, 
             scales = "free", 
             switch = "y", 
             space = "free_y") +
  ggh4x::force_panelsizes(rows = unit(c(17,2.5), "null")) +
  labs(y = "Mammals", 
       x = NULL,
       fill = "Surveillance stream",
       tag = "C") +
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



png("figures/figure_A4_domestic.png", height = 2500, width = 4000,  res = 300)
print(figure_A4_domestic)
dev.off()

figure_list[["figure_A4_domestic"]] <- figure_A4_domestic



png("figures/figure_A4_wild.png",  height = 2500, width = 4300,  res = 300)
print(figure_A4_wild)
dev.off()

figure_list[["figure_A4_wild"]] <- figure_A4_wild



png("figures/figure_A4_mammals.png",  height = 2500, width = 4000,  res = 300)
print(figure_A4_mammals)
dev.off()

figure_list[["figure_A4_mammals"]] <- figure_A4_mammals
