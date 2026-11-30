############### Figure map_5

# New figures (after outbreak maps, 1 for domestic birds, 1 for wild birds, 1 for mammals)
# Based on the tables in the annex that compare the ADIS/EFSA-reported outbreak results with the surveillance-reported data. All are faceted graph per country with one histogram for the number of outbreaks reported to ADIS/EFSA  (column 1 in the appendix table) and the second is the number of HPAI detections reported through the surveillance data. The bar will be coloured according to the relevant information depending on the species population: 

##########################
# DOMESTIC BIRDS
##########################

n_outbreaks_d <- domestic_data |>
  filter(species_type=="Domestic birds",
         virology_result=="Positive") |>
  group_by(country_type, country_name,  surveillance_activity_event) |>
  mutate(surveillance_activity_event=factor(surveillance_activity_event, levels=levels_factor_surveillance_activity),
           ) |>
  summarize(
    n_reports_hpai=n_distinct(sampling_event_id[pathogenicity_event=="HPAI"]))

table(n_outbreaks_d$surveillance_activity_event ,  useNA = "ifany")


n_outbreaks_adis_d <- adis_data |>
  filter(species_type == "Domestic birds")  |> 
  mutate(surveillance_activity_event = replace_na(sampling_prog_type, "Undefined"),
    surveillance_activity_event = case_when(
      surveillance_activity_event == "Surveillance active" ~ "Planned",
      surveillance_activity_event == "Surveillance passive" ~ "Suspicion",
      surveillance_activity_event == "Outbreak related surveillance" ~ "Outbreak-related",
    .default = as.character(surveillance_activity_event)
  )) |>
  group_by(country_type, country_name, surveillance_activity_event) |> 
  summarize(
    n_adis = n_distinct(outbreak_id),
    .groups = "drop"
  )


# Join and set factor levels
data_figure_domesticbirds <- n_outbreaks_adis_d |>
  full_join(n_outbreaks_d, 
            by = c("country_type", "country_name", "surveillance_activity_event")) |>
  data.frame() |>
  mutate(
    surveillance_activity_event = factor(surveillance_activity_event, levels = levels_factor_surveillance_activity)
  )

# Adding totals
figure_domesticbirds_totals_combined <- data_figure_domesticbirds |>
  pivot_longer(c(n_adis, n_reports_hpai), names_to = "item", values_to = "value") |> 
  group_by(country_type, country_name, item) |>
  summarize(total = sum(value, na.rm = TRUE), .groups = 'drop')

# Faceted bar chart
figure_map5 <- data_figure_domesticbirds |>
  pivot_longer(c(n_adis, n_reports_hpai), names_to = "item", values_to = "value") |>
  mutate(value = replace_na(value, 0)) |># if the country does not have matched reports for ADIS or vice-versa count as 0
  left_join(figure_domesticbirds_totals_combined,
            by = c("country_type", "country_name", "item")) |>
  mutate(item = factor(item, levels = c("n_adis", "n_reports_hpai"), labels = c("HPAI outbreaks reported\nto ADIS/EFSA", "HPAIV detections in the\nsurveillance data reported to EFSA"))) |>
  ggplot(aes(x = value, y = forcats::fct_rev(country_name), fill = surveillance_activity_event)) +
  geom_bar(stat = "identity", position = position_stack(reverse = TRUE)) +
  scale_x_continuous(position = "top", labels = label_comma(big.mark = ","), expand = expansion(mult = c(0, 0.25))) +
  geom_text(aes(y = country_name, x = total,  label = format_big_efsa(total), fill = NULL), 
            hjust = -0.15, size = 9*0.8*0.3527 ) +
  scale_fill_manual(values = surveillance_activity_palette) +
  facet_grid(country_type ~ item, 
             scales = "free",
             switch = "y",
             space = "free_y") +
  labs(y = NULL,
       x = NULL,
       fill = "Surveillance stream") +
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
        legend.text = element_text(size = 9),
        legend.title = element_text(size = 9),
        legend.justification = "left",
        legend.key.size = unit(10, "pt"),      
        legend.spacing.x = unit(4, "pt"),
        plot.margin = margin(t = 5, r = 5, b = 5, l = 5, unit = "pt")
  ) 

# Save the figure
png("figures/figure_map5.png", height = 2800, width = 3200, res = 300)
print(figure_map5)
dev.off()

figure_list[["figure_map5"]] <- figure_map5



# 
# data_figure_domesticbirds <- n_outbreaks_adis_d |>
#   full_join(n_outbreaks_adis_d, 
#             by = c("country_type", "country_name", "poultry_category_event")) |>
#   data.frame() |>
#   mutate(poultry_category_event = factor(stringr::str_replace(poultry_category_event, " \\(", "\n("), levels = stringr::str_replace(recode(levels_factor_poultry_group,"Mixed" = "Other"),  " \\(", "\n("))
# )
# 
# # Adding totals
# figure_domesticbirds_totals_combined <- data_figure_domesticbirds |>
#   pivot_longer(c(n_adis, n_reports_hpai), names_to="item", values_to="value") |>
#   mutate(value = replace_na(value, 0)) |>
#   group_by(country_type, country_name, item) |>
#   summarize(total = sum(value, na.rm = TRUE), .groups = 'drop')
# 
# # Faceted bar chart
# 
# figure_map5 <- data_figure_domesticbirds |>
#   pivot_longer(c(n_adis, n_reports_hpai), names_to="item", values_to="value") |>
#   left_join(figure_domesticbirds_totals_combined,
#             by = c("country_type", "country_name", "item")) |>
#   mutate(item=factor(item, levels=c("n_adis","n_reports_hpai"), labels=c("Outbreaks reported\nto ADIS","HPAI detections submitted\nto the annual report"))) |>
#   ggplot(aes(x = value , y = forcats::fct_rev(country_name),  fill = surveillance_activity_palette)) +
#   geom_bar(stat="identity", position=position_stack(reverse = TRUE)) +
#   scale_x_continuous(position = "top", labels = label_comma(big.mark = ","), expand = expansion(mult = c(0, 0.25))) +
#   geom_text(aes(y = country_name, x = total, label = format(total, big.mark = ","), fill = NULL), 
#             hjust= 0, size = 3.5) +
#   scale_fill_manual(values=surveillance_activity_palette) + 
#   facet_grid(country_type ~ item, 
#              scales="free",
#              switch = "y",
#              space= "free_y") +
#   labs(y = NULL,
#        x = NULL,
#        fill = "Domestic bird category") +
#   theme_classic(base_size = 12) +
#   theme(strip.background.x = element_blank(),
#         strip.placement = "outside",
#         strip.text.x = element_text(face = "bold", size = 12),
#         strip.text.y = element_text(angle = 0, size = 12),
#         axis.text.x = element_text(size = 12),
#         axis.text.y = element_text(size = 12),
#         axis.title = element_text(size = 12),
#         legend.text = element_markdown(size = 12),
#         legend.title = element_text(size = 14),
#         legend.position="bottom"
#   ) 
# 
# # Save the figure
# png("figures/figure_map5.png", height = 2800, width = 3200, res = 300)
# print(figure_map5)
# dev.off()
# 
# figure_list[["figure_map5"]] <- figure_map5
# 
