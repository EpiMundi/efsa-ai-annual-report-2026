# figure 1 annex

## Figure A1. Same figure but stacked by main surveillance stream (planned, suspicion, outbreak related for domestic/ active-passive for the others, sentinel different)
## Figure A2. Same figure but information provided for samples and animals (not sampling events and test results)
## Figure A3. Mix of A1 and A2

## Base code for all 3 Figure-1 annex figures.

figure_1_annex_data <- wild_data |> # here one row = one animal/pool in a given sampling event
  summarize(
    .by= c(species_type,
           country_name,
           country_type,
           prog_type_event, 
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
                      prog_type_event, # beware that there may be more than one prog type in a single event, use the event-level version, not prog_type
                      data_source,
                      surveillance_activity_event,
                      surveillance_type_event,
                      sampling_event_id
                ),
                n_tests=sum(n_tests),
                n_samples=sum(n_samples),
                n_animals=sum(n_animals_sampled))
  ) |>
  mutate(prog_type_event=replace_when(prog_type_event, data_source=="OHS"~"One Health"),
         prog_type_event=replace_values(prog_type_event, 
                                        "Cofunded"~"EU co-funded",
                                        "Not funded"~"EU not funded",
                                        "Not Available - Not funded" ~ "EU not funded",
                                        "Sentinel" ~ "SENTINEL",
                                        
                                        "Not Available"~"Missing information",
                                        "Official (EU) programme"~"EU fully funded",               
                                        "Industry/ private programme"~"Industry/Private",
                                        "Official (National) programme"~"National programme",
                                         "Cofunded - Not funded"~"Mixed EU and others",                 
                                        "Cofunded - Industry/ private programme"~"Mixed EU and others",
                                        "Cofunded - Official (National) programme"~"Mixed EU and others"
         ),
         prog_type_event=factor(prog_type_event,levels=c("EU co-funded","EU fully funded","EU not funded","National programme","Industry/Private","One Health","SENTINEL","Mixed EU and others","Missing information")),
         country_type=factor(country_type, levels=levels_factor_country_type),
         
         species_type = replace_values(species_type, "Domestic mammals" ~ "Mammals", "Wild mammals" ~ "Mammals"),
         species_type = factor(species_type, levels = c("Domestic birds", "Wild birds", "Mammals")),
         
         main_surveillance_stream = case_when(
           data_source == "Sentinel" ~ "SENTINEL",
           species_type == "Domestic birds" ~ surveillance_activity_event,
           surveillance_type_event == "Active - Passive" ~ "Active",
           T ~ surveillance_type_event)
  ) |>
  group_by(country_name,
           country_type,
           species_type,
           prog_type_event,
           main_surveillance_stream
           )|>
  summarize(
    n_tests=sum(n_tests),
    n_samples=sum(n_samples, na.rm = T),
    n_animals=sum(n_animals),
    n_events=n_distinct(sampling_event_id),
    .groups = "drop")

# table(figure_1_annex_data$prog_type_event, useNA = "ifany")
# table(figure_1_annex_data$main_surveillance_stream, useNA = "ifany")
# table(figure_1_annex_data$country_type, useNA = "ifany")

main_surveillance_palette <- c(surveillance_activity_palette, surveillance_type_palette, surveillance_program_fund_palette)



#######################################################
#     Figure A1 - Same but by n. samples / n. animals
#######################################################


figure_A1 <- figure_1_annex_data |>
  pivot_longer(c(n_samples, n_animals), names_to="item", values_to="value") |>
  
  mutate(total = sum(value), .by = c(country_name, item)) |>
  
  mutate(item=factor(item, levels=c("n_samples","n_animals"), labels=c("Number of samples","Number of animals sampled"))) |>
  
  ggplot(aes(x = value ,
             y = forcats::fct_rev(country_name),  
             fill = prog_type_event)) +
  
  geom_bar(stat="identity", position=position_stack(reverse = TRUE)) +
  
  scale_x_continuous(position = "top", labels = label_comma(big.mark = ","), expand = expansion(mult = c(0,0.28))) +
  geom_text(aes(y = country_name, x = total, label = format_big_efsa(total), fill = NULL), 
            hjust= -0.15, size = 9*0.8*0.3527) +
  
  scale_fill_manual(values=surveillance_program_fund_palette) +
  guides(fill = guide_legend(
    ncol = 3, 
    byrow = TRUE , 
    title.position = "top" 
  )) +
  facet_grid(country_type ~ item, 
             scales="free",
             switch = "y",
             space= "free_y") +
  labs(y = NULL,
       x = NULL,
       fill = "Funding programme") +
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

png("figures/figure_A1.png",height = 3000, width = 4000,  res = 300)
print(figure_A1)
dev.off()

figure_list[["figure_A1"]] <- figure_A1








#####################################################
#     Figure A3 - Only change by surveillance stream
#####################################################

figure_A3_domestic_data <- figure_1_annex_data |>
  filter(species_type == "Domestic birds")

figure_A3_domestic <- figure_A3_domestic_data |>
  pivot_longer(c(n_tests, n_events), names_to="item", values_to="value") |>
  
  mutate(total = sum(value), .by = c(country_name, item, species_type)) |>
  
  mutate(item=factor(item, levels=c("n_events","n_tests"), labels=c("Number of sampling events","Number of analytical tests"))) |>
  
  ggplot(aes(x = value ,
             y = forcats::fct_rev(country_name),
             fill = main_surveillance_stream)) +
  
  geom_bar(stat="identity", position=position_stack(reverse = TRUE), width = 0.60) +
  
  scale_x_continuous(position = "top", labels = label_comma(big.mark = ","), expand = expansion(mult = c(0,0.2))) +
  
  geom_text(aes(y = country_name, x = total, label = format_big_efsa(total),fill = NULL), 
            hjust= -0.15 , size =  9*0.8*0.3527) +
  
  scale_fill_manual(values=main_surveillance_palette) +
  facet_grid(country_type ~ item,
             scales = "free",
             switch = "y",
             space = "free_y") +
  
  labs(y = "Domestic birds",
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

figure_A3_wild_data <- figure_1_annex_data |>
  filter(species_type == "Wild birds")

figure_A3_wild <- figure_A3_wild_data |>
  pivot_longer(c(n_tests, n_events), names_to="item", values_to="value") |>
  
  mutate(total = sum(value), .by = c(country_name, item, species_type)) |>
  
  mutate(item=factor(item, levels=c("n_events","n_tests"), labels=c("Number of sampling events","Number of analytical tests"))) |>
  
  ggplot(aes(x = value ,
             y = forcats::fct_rev(country_name),
             fill = main_surveillance_stream)) +
  
  geom_bar(stat="identity", position=position_stack(reverse = TRUE), width = 0.60) +
  
  scale_x_continuous(position = "top", labels = label_comma(big.mark = ","), expand = expansion(mult = c(0,0.2))) +
  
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





figure_A3_mammals_data <- figure_1_annex_data |>
  filter(species_type == "Mammals")

figure_A3_mammals <- figure_A3_mammals_data |>
  pivot_longer(c(n_tests, n_events), names_to="item", values_to="value") |>
  
  mutate(total = sum(value), .by = c(country_name, item, species_type)) |>
  
  mutate(item=factor(item, levels=c("n_events","n_tests"), labels=c("Number of sampling events","Number of analytical tests"))) |>
  
  ggplot(aes(x = value ,
             y = forcats::fct_rev(country_name),
             fill = main_surveillance_stream)) +
  
  geom_bar(stat="identity", position=position_stack(reverse = TRUE), width = 0.60) +
  
  scale_x_continuous(position = "top", labels = label_comma(big.mark = ","), expand = expansion(mult = c(0,0.2))) +
  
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



png("figures/figure_A3_domestic.png", height = 2500, width = 4000,  res = 300)
print(figure_A3_domestic)
dev.off()

figure_list[["figure_A3_domestic"]] <- figure_A3_domestic



png("figures/figure_A3_wild.png",  height = 2500, width = 4000,  res = 300)
print(figure_A3_wild)
dev.off()

figure_list[["figure_A3_wild"]] <- figure_A3_wild



png("figures/figure_A3_mammals.png",  height = 2500, width = 4000,  res = 300)
print(figure_A3_mammals)
dev.off()

figure_list[["figure_A3_mammals"]] <- figure_A3_mammals

