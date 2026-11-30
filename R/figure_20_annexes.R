#  Figure 20. Annexes - non-HPAIV-positive wild bird species profile from SENTINEL project data
############################################################

# content: composite graph showing non-HPAIV-positive sampling events detailed results by species reported through the SENTINEL programme. 
#	  - X-axis: Sampling events
#	  - Y-axis: Species name
#	  - Colours: Coloured by wild bird category


theme_set(theme_cowplot())

figure_20_a_data<- wild_data |>  
  filter(species_type == "Wild birds") |>
  filter(species_type=="Wild birds",
         analysis_type_event!="Serology",
         data_source == "Sentinel" # sentinel data analysed sepratly
         
  ) |> mutate ( 
    species_identified = case_when(
      str_detect( scientific_name, " ") ~ "identified",
      str_detect( scientific_name, " ", negate = TRUE) ~ "not_identified"), 
    common_name = str_to_title(common_name),
    guide_name= case_when(
      str_detect( common_name, "pell's Vulture") ~ paste0 ( "<b>", "Rüppell's Vulture", "</b><br><i>",str_to_sentence (scientific_name), "</i>"),
      species_identified== "identified" ~ paste0 ( "<b>", common_name,"</b><br><i>",str_to_sentence (scientific_name), "</i>"),
      species_identified!= "identified" ~paste0 ( "<b>Species not identified</b>"),
      is.na (species_identified) ~paste0 ( "<b>Species not identified</b>")),
    species_group = recode (species_group, "Other" = "Others<sup>a</sup>",
                            "Raptor" = "Raptors",
                            "Waterfowl" = "Waterfowl")) |>
  summarize(
    .by= c(species_group, 
           guide_name, 
           target_list_group),
    n_events= n_distinct(sampling_event_id),
    n_nonhpai_pos_events=n_distinct(sampling_event_id[virology_result_event=="Positive" & pathogenicity != "HPAI"])
  ) |> 
  group_by(guide_name) |>
  mutate (n_nonhpai_pos_events1 = sum (n_nonhpai_pos_events)) |>
  mutate (n_nonhpai_pos_events2 = n_nonhpai_pos_events1,
          n_sample = (sum (n_events))) |>
  ungroup () |> 
  filter (n_nonhpai_pos_events > 0) |>
  
  group_by (guide_name) |>
  arrange (desc(n_nonhpai_pos_events1)) |>
  mutate (n = row_number()) |> 
  ungroup()


figure_20_a_data[ figure_20_a_data$guide_name == "<b>Species not identified</b>", ]$n_nonhpai_pos_events2 <- NA

figure_20_a_data<- figure_20_a_data|> mutate (n_nonhpai_pos_events2 = as.character(n_nonhpai_pos_events2),
                                          
                                          n_nonhpai_pos_events2 = case_when( is.na(n_nonhpai_pos_events2) & n!= max(n) ~ " ",
                                                                          is.na(n_nonhpai_pos_events2) & n == max(n) ~ paste0 (as.character(n_nonhpai_pos_events1), " (", n_sample ,")"),
                                                                          TRUE ~ paste0 (as.character(n_nonhpai_pos_events2), " (", n_sample ,")") ),
                                          n= as.character(n))

# Divide lpannel into species group

figure_20_a_data_other <- figure_20_a_data %>%  filter ( is.na(target_list_group) | guide_name == "<b>Species not identified</b>") 


figure_20_a_data_main <- figure_20_a_data %>%  filter ( target_list_group == 1  & guide_name!= "<b>Species not identified</b>" )


# plot left

fig20_a_wb_species <- ggplot(figure_20_a_data_main, aes(y = n_nonhpai_pos_events, x = reorder(guide_name, desc(n_nonhpai_pos_events1)),
                                                        fill = species_group, label = format (n_nonhpai_pos_events2, nsmall=0, big.mark=","))) +
  geom_bar(stat = 'identity') +
  scale_fill_manual (values= wb_categories_palette, name = "Wild bird category")+
  geom_text(hjust = -0.2 , size = 9*0.8*0.3527 ) +
  labs(x = NULL, y = "Number of non-HPAIV detected sampling events in wild bird species\n(Total number of sampling events)",  subtitle = "A. EFSA group 1 species") +
  scale_y_continuous(label=scales::label_number (), limits=c(0, 275))+
  #scale_y_continuous(limits=c(0, 8))+
  coord_flip() 


# plot right =
fig20_a_wb_species_other <- ggplot(figure_20_a_data_other, aes(y = n_nonhpai_pos_events, x = reorder(guide_name, desc(n_nonhpai_pos_events1)),
                                                               fill = species_group, label = format (n_nonhpai_pos_events2, nsmall=0, big.mark=","))) +
  geom_bar(stat = 'identity') +
  scale_fill_manual (values= wb_categories_palette, name = "Wild bird category")+
  geom_text(hjust = -0.2 , size = 9*0.8*0.3527) +
  labs(x = NULL, y = "Number of non-HPAIV detected sampling events in wild bird species\n(Total number of sampling events)",  subtitle = "B. Non-group 1 species") +
  scale_y_continuous(label=scales::label_number (big.mark = ','), limits=c(0, 175))+
  #scale_y_continuous(limits=c(0, 8))+
  coord_flip() 


# Combine plot

fig20_a_combined <- (fig20_a_wb_species +  fig20_a_wb_species_other) + 
  plot_layout(
    axis_titles = "collect",
    guides = "collect", 
    widths = c(0.55, 0.45)
  ) & 
  theme(
    axis.text.y = ggtext::element_markdown(size = 9),
    axis.text.x = ggtext::element_markdown(size = 9),
    axis.title.x = element_text(size = 9),
    plot.subtitle = element_text(size = 9),
    legend.title = element_text(size = 9),
    legend.text = ggtext::element_markdown(size = 9),
    legend.position = "bottom",
    legend.box = "vertical",
    legend.box.just = "left",
    legend.justification = "left",
    legend.spacing.y = unit(2, "pt"),
    legend.key.size = unit(10, "pt"),
    legend.spacing.x = unit(4, "pt"),
    legend.margin = margin(t = 0, b = 0, r = 0, l = 0, unit = "pt"),      
    legend.box.margin = margin(t = -10 , b = 0, r = 0, l = -75, unit = "pt"),
    plot.margin = margin(t = 2, r = 2, b = 2, l = 2, unit = "pt")
  ) 


png("figures/figure_20_annex.png", height = 5000, width = 3000,  res =300)
print(fig20_a_combined)
dev.off()



figure_list[["figure_20_a"]] <- fig20_a_combined
