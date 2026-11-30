#  Figure 16 - HPAIV-positive wild bird species profile
############################################################

# content: composite graph showing the temporal trend of HPAIV-positive sampling events per wild bird categroies and then the detailed results over the year by species. 
#	  - X-axis: Sampling events
#	  - Y-axis: Species name
#	  - Colours: Coloured by wild bird category

theme_set(theme_cowplot())

# Genera in the EFSA target list
EFSA_target_genera <- EFSA_target_list_group1 |>
  mutate(genus = stringr::str_extract(Scientific.name, "^[A-Za-z]+"))
  

# # table(EFSA_target_genera$genus, useNA = "ifany")

figure_16_data <- wild_data |>  
  filter(species_type == "Wild birds") |>
  filter(species_type=="Wild birds",
         analysis_type_event!="Serology",
         data_source != "Sentinel" # sentinel data analysed sepratly
         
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
    
    genus = stringr::str_extract(scientific_name, "^[A-Za-z]+"),
    
    efsa_target_genus = stringr::str_detect(scientific_name, regex("\\bspp\\.?\\b", ignore_case = T)) & genus %in% EFSA_target_genera$genus,
    
    
    species_group = recode (species_group, "Other" = "Others<sup>a</sup>",
                            "Raptor" = "Raptors",
                            "Waterfowl" = "Waterfowl")) |>
  summarize(
    .by= c(species_group, 
           guide_name, 
           target_list_group),
    n_events= n_distinct(sampling_event_id),
    n_hpai_pos_events=n_distinct(sampling_event_id[virology_result_event=="Positive" & pathogenicity == "HPAI"]),
    efsa_target_genus = any(efsa_target_genus)
  ) |> 
  group_by(guide_name) |>
  mutate (n_hpai_pos_events1 = sum (n_hpai_pos_events)) |>
  mutate (n_hpai_pos_events2 = n_hpai_pos_events1,
          n_sample = (sum (n_events))) |>
  ungroup () |> 
  filter (n_hpai_pos_events > 0) |>
  
  group_by (guide_name) |>
  arrange (desc(n_hpai_pos_events1)) |>
  mutate (n = row_number()) |> 
  ungroup()


# intersect(unique(figure_16_data$genus),
#           unique(EFSA_target_genera$genus))
# table(figure_16_data$genus, useNA = "ifany")

figure_16_data[ figure_16_data$guide_name == "<b>Species not identified</b>", ]$n_hpai_pos_events2 <- NA

figure_16_data<- figure_16_data|> mutate (n_hpai_pos_events2 = as.character(n_hpai_pos_events2),
                                        
                                          n_hpai_pos_events2 = case_when( is.na(n_hpai_pos_events2) & n!= max(n) ~ " ",
                                                                    is.na(n_hpai_pos_events2) & n == max(n) ~ paste0 (as.character(n_hpai_pos_events1), " (", n_sample ,")"),
                                                                    TRUE ~ paste0 (as.character(n_hpai_pos_events2), " (", n_sample ,")") ),
                                         n= as.character(n))

# Divide lower panel

figure_16_data_other <- figure_16_data %>%  
  filter ( is.na(target_list_group) | guide_name == "<b>Species not identified</b>") |>
  mutate(guide_name = if_else(efsa_target_genus,  stringr::str_replace(guide_name, "</b>", "*</b>"), guide_name)) # Places * inside the bold tags on the first line


figure_16_data_other_a <- figure_16_data_other %>%  filter ( n_hpai_pos_events < (median(figure_16_data_other$n_hpai_pos_events)+1) & guide_name != "<b>Species not identified</b>")
figure_16_data_other_b <- figure_16_data_other %>%  filter ( n_hpai_pos_events > (median(figure_16_data_other$n_hpai_pos_events)) | guide_name == "<b>Species not identified</b>")


figure_16_data_main <- figure_16_data %>%  filter ( target_list_group == 1  & guide_name!= "<b>Species not identified</b>" )
figure_16_data_main_a <- figure_16_data_main  %>%  filter ( n_hpai_pos_events < (median(figure_16_data_main$n_hpai_pos_events)+1))
figure_16_data_main_b <- figure_16_data_main  %>%  filter ( n_hpai_pos_events > (median(figure_16_data_main$n_hpai_pos_events)))


# plot right lower half

fig16_wb_species_a <- ggplot(figure_16_data_main_a, aes(y = n_hpai_pos_events, x = reorder(guide_name, -n_hpai_pos_events1),
                                                        fill = species_group, label = format (n_hpai_pos_events2, nsmall=0, big.mark=","))) +
  geom_bar(stat = 'identity') +
  scale_fill_manual ( values= wb_categories_palette, name = "Wild bird category")+
  geom_text(hjust = -0.2 , size = 9*0.8*0.3527 ) +
  labs(x = NULL, y = "Number of HPAIV-detected sampling events by group 1 wild bird species\n(Total number of sampling events)",  subtitle = "A. EFSA group 1 species") +
  scale_y_continuous(label=scales::label_number (), limits=c(0, 50))+
  coord_flip()

# plot left lower half

fig16_wb_species_b <- ggplot(figure_16_data_main_b, aes(y = n_hpai_pos_events, x = reorder(guide_name, -n_hpai_pos_events1),
                                                        fill = species_group, label = format (n_hpai_pos_events2, nsmall=0, big.mark=","))) +
  geom_bar(stat = 'identity') +
  scale_fill_manual ( values= wb_categories_palette, name = "Wild bird category")+
  geom_text(hjust = -0.2 , size = 9*0.8*0.3527  ) +
  labs(x = NULL, y = "Number of HPAIV-detected sampling events by group 1 wild bird species\n(Total number of sampling events)",  subtitle = "") +
  scale_y_continuous(label=scales::label_number (), limits=c(0, 2000))+
  coord_flip() 

# plot right lower half

fig16_wb_species_other_a <- ggplot(figure_16_data_other_a, aes(y = n_hpai_pos_events, x = reorder(guide_name, -n_hpai_pos_events1),fill = species_group, label = format (n_hpai_pos_events2, nsmall=0, big.mark=","))) +
  geom_bar(stat = 'identity') +
  scale_fill_manual ( values= wb_categories_palette, name = "Wild bird category")+
  geom_text(hjust = -0.2 , size = 9*0.8*0.3527) +
  labs(x = NULL, y = "Number of HPAIV-detected sampling events by non-group 1 wild bird species\n(Total number of sampling events)",  subtitle = "B. Non-group 1 species") +
  scale_y_continuous(label=scales::label_number (big.mark = ','), limits=c(0, 50))+
  coord_flip()

# plot left lower half

fig16_wb_species_other_b <- ggplot(figure_16_data_other_b, aes(y = n_hpai_pos_events, x = reorder(guide_name, -n_hpai_pos_events1),fill = species_group, label = format (n_hpai_pos_events2, nsmall=0, big.mark=","))) +
  geom_bar(stat = 'identity') +
  scale_fill_manual (values= wb_categories_palette, name = "Wild bird category")+
  geom_text(hjust = -0.2 , size = 9*0.8*0.3527) +
  labs(x = NULL, y = "Number of HPAIV-detected sampling events by non-group 1 wild bird species\n(Total number of sampling events)",  subtitle = "") +
  scale_y_continuous(label=scales::label_number (), limits=c(0, 850))+
  coord_flip() 

# # Combine plot
fig16_combined1  <- (fig16_wb_species_a +  fig16_wb_species_b) + 
  plot_layout(
    axis_titles = "collect",
    guides = "collect", 
    widths = c(0.38, 0.62)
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



fig16_combined2 <- fig16_wb_species_other_a + fig16_wb_species_other_b +
  plot_layout(
  axis_titles = "collect",
  guides = "collect", 
  widths = c(0.38, 0.62)
) & 
  theme(
    axis.text.y = ggtext::element_markdown(size = 6),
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


png("figures/figure_16_a.png", height = 5000, width = 3000,  res =300)
print(fig16_combined1  )
dev.off()

png("figures/figure_16_b.png", height = 5000, width = 3200,  res =300)
print(fig16_combined2  )
dev.off()


figure_list[["figure_16_a"]] <- fig16_combined1 
figure_list[["figure_16_b"]] <- fig16_combined2 

