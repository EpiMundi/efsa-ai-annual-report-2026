############### Figure map_14

##########################
# MAMMALS
##########################

n_outbreaks_m <- bind_rows(
  
  wild_data |>
    filter(grepl("mammals", species_type, ignore.case = TRUE),
           virology_result=="Positive"),
  
  domestic_data |>
    filter(grepl("mammals", species_type, ignore.case = TRUE),
           virology_result=="Positive")) |>
  
  group_by(country_type, country_name, species_type) |>
  summarize(n_reports_hpai=n_distinct(sampling_event_id[pathogenicity_event=="HPAI"]))

n_outbreaks_adis_m <- adis_data |>
  filter(grepl("mammals", species_type, ignore.case = TRUE)) |>
  mutate (species_type = replace_na (species_type, "Domestic")) |> 
  group_by(country_type, country_name, species_type) |> 
  summarize(n_adis=n_distinct(outbreak_id))

data_figure_mammals <- n_outbreaks_adis_m |>
  full_join(n_outbreaks_m, 
            by = c("country_type", "country_name", "species_type")) |>
  data.frame()

# Adding totals
data_figure_mammals_totals_combined <- data_figure_mammals |>
  pivot_longer(c(n_adis, n_reports_hpai), names_to="item", values_to="value") |>
  mutate(value = replace_na(value, 0)) |>
  group_by(country_type, country_name, item) |>
  summarize(total = sum(value, na.rm = TRUE), .groups = 'drop')

# Faceted bar chart

figure_map14 <- data_figure_mammals |>
  pivot_longer(c(n_adis, n_reports_hpai), names_to="item", values_to="value") |>
  left_join(data_figure_mammals_totals_combined,
            by = c("country_type", "country_name", "item")) |>
  mutate(item=factor(item, levels=c("n_adis","n_reports_hpai"), labels=c("HPAI outbreaks reported\nto EFSA/WAHIS-WOAH","HPAIV detections in the\nsurveillance data reported to EFSA"))) |>
  ggplot(aes(x = value , y = forcats::fct_rev(country_name),  fill = species_type)) +
  geom_bar(stat="identity", position=position_stack(reverse = TRUE), width = 0.5) +
  scale_x_continuous(position = "top", labels = label_comma(big.mark = ","), expand = expansion(mult = c(0, 0.25))) +
  geom_text(aes(y = country_name, x = total,  label = format_big_efsa(total), fill = NULL),
            hjust= -0.15, size = 3.5) +
  scale_fill_manual(values = c("Domestic mammals" = "#f6b9f5",
                               "Wild mammals" = "#149BED")) +
  facet_grid(country_type ~ item, 
             scales="free",
             switch = "y",
             space= "free_y") +
  labs(y = NULL,
       x = NULL,
       fill = "Mammal category") +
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
        
        legend.spacing.y = unit(2, "pt"),
        legend.margin = margin(t = 2, b = 2, r = 0, l = 0, unit = "pt"),
        legend.box.margin = margin(t = 0 , b = 0, r = 0, l = -25, unit = "pt"),
        legend.text = element_markdown(size = 9),
        legend.title = element_text(size = 9),
        legend.justification = "left",
        legend.key.size = unit(10, "pt"),      
        legend.spacing.x = unit(4, "pt"),
        plot.margin = margin(t = 5, r = 5, b = 5, l = 5, unit = "pt")
  ) 

# Save the figure
png("figures/figure_map14.png", height = 2800, width = 3200, res = 300)
print(figure_map14)
dev.off()

figure_list[["figure_map14"]] <- figure_map14

