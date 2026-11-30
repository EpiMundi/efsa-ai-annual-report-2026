# Alluvial / Sankey diagram through dif. stages of testing. 
# keep by species type: domestic animals vs wild
# surveillance stream: passive, active, + other
# analytical test methods: serological/viral det/both

figure_23_data <- bind_rows( 
  domestic_data |>
    filter(grepl("mammals", species_type, ignore.case = TRUE)) |>
    mutate(species_type = "Domestic"),
  wild_data |>
    filter(grepl("mammals", species_type, ignore.case = TRUE)) |>
    mutate(species_type = "Wild"))
table( figure_23_data$surveillance_activity_event, useNA = "ifany")

# # quick check
# figure_23_data |> 
#   distinct(sampling_event_id, species_type, target_group, surveillance_type_event) |>
#   group_by(sampling_event_id, species_type, surveillance_type_event) |>
#   summarise(
#     target_group_in_event = paste(sort(unique(target_group)), collapse = "; "),
#     n_target_groups = n_distinct(target_group),
#     .groups = "drop" ) |>
#   count(species_type, surveillance_type_event, target_group_in_event, sort = T) |>
#   print(n=Inf)

# # check if domestic need "Other" category
# figure_23_data |>
#   filter(species_type == "Domestic") |> 
#   count(surveillance_type_event,
#         prog_info_event,
#         target_group,
#         analysis_type_event,
#         sort = T)
# # no other categories

#table(figure_23_data$surveillance_type_event, figure_23_data$serology_result_event, useNA="ifany")
#table(figure_23_data$surveillance_type_event, figure_23_data$virology_result_event, useNA="ifany")

#table (figure_23_data$surveillance_type_event, figure_23_data$surveillance_activity_event, figure_23_data$species_type )

figure_23_data <- figure_23_data |> 
  mutate(AIV_test_result = case_when( serology_result_event == "Positive" &  virology_result_event == "Positive" ~ "AI-seropositive\nand AIV detected",
                                      serology_result_event != "Positive" &  virology_result_event == "Positive" ~ "AIV detected",
                                      serology_result_event == "Positive" &  virology_result_event != "Positive" ~ "AI-seropositive",
                                      .default = "Negative"),
         surveillance_type_event = case_when(surveillance_type_event == "Active - Passive" ~ "Active",
                                             .default = surveillance_type_event),
         analysis_type_event = case_when(analysis_type_event == "Serology" ~ "Serology-only",
                                         .default = analysis_type_event),
         identified_serotype =case_when( positive_serotype_event!="other" ~ positive_serotype_event,
                                         .default = negative_serotype_event),
         identified_serotype=replace_values(identified_serotype,
                                            "H5 - H7" ~ "H5 and H7",
                                            "No serotype" ~ "Non-H5 or non-H7\nor unknown",
                                            "No serotype - Non H5" ~ "Non-H5 or non-H7\nor unknown",
                                            "Non H5" ~ "Non-H5 or non-H7\nor unknown",
                                            "Non H7" ~ "Non-H5 or non-H7\nor unknown",
                                            "Non H7 - Non H5" ~ "Non-H5 and non-H7",
                                            "H5 - other" ~ "H5"),
         subtype_event = as.character(subtype_event)) |>
  left_join (subtype_wb_event_grouping, by = c("subtype_event" = "Subtype_wb_samp_event")) |> 
  rename (Simplified_subptype_event = Recode)

# table(figure_23_data$surveillance_type_event, figure_23_data$analysis_type_event, useNA="ifany")
# table(figure_23_data$serology_result_event, figure_23_data$virology_result_event, useNA="ifany")
# table (figure_23_data$Simplified_subptype_event, useNA = "ifany")
# table (figure_23_data$subtype_event, useNA = "ifany")
# table (figure_23_data$Simplified_subptype_event, useNA = "ifany")

# note that we have some odd events with "non-H7-non-H5" in serology but H5 in viro
# for this figure, for a given event, considering first viral detection results, and serology if no viro result


figure_23_data_bis <- figure_23_data |>
  filter (AIV_test_result != "Negative") |>
  mutate (Simplified_subptype_event = case_when(is.na(subtype_event) & analysis_type_event == "Serology-only" ~ "Not tested",
                                                is.na(subtype_event) & analysis_type_event == "Serology - Virology" ~ "AIV not detected",
                                                .default = Simplified_subptype_event), 
          identified_serotype =  case_when(is.na(identified_serotype) & analysis_type_event == "Virology" ~ "Not tested",
                                           is.na(identified_serotype) & analysis_type_event == "Serology - Virology" ~ "Negative",
                                           .default = identified_serotype), 
          pathogenicity_event = replace_na(pathogenicity_event, "Not applicable"),
          pathogenicity_event = case_when(pathogenicity_event == "Not defined" ~ "Not tested",
                                          pathogenicity_event == "HPAI"  ~ "HP",
                                          pathogenicity_event == "LPAI"  ~ "LP",
                                          .default =pathogenicity_event )) |>
  select( #species_type ? in panel B
    AIV_test_result,
    Simplified_subptype_event,
    subtype_event,
    identified_serotype,
    pathogenicity_event,
    sampling_event_id) |>
  unique()


figure_23_data <- figure_23_data |>
  select(species_type,
         surveillance_type_event,
         analysis_type_event,
         AIV_test_result,
         sampling_event_id) |>
  unique()


############
# Panel A : Species -> Surveillance -> Analysis ->Test Result
# Panel B: Positive test result -> Serotype -> Subtype -> Pathogenicity
############

#table(figure_23_data$AIV_test_result)

figure_23_data_long <- figure_23_data |> 
  mutate(analysis_type_event=replace_values(analysis_type_event,"Serology - Virology" ~ "Virology\nand serology")) |>
  make_long(species_type, surveillance_type_event,analysis_type_event,AIV_test_result) |> 
  filter(!is.na(node)) |>
  mutate(node=factor(node, levels=c(
    "Domestic",
    "Wild",
    
    "Active",
    #"Active - Passive",
    "Passive",
    
    "Serology-only",
    "Virology\nand serology",
    "Virology",
    
    "AI-seropositive",
    "AI-seropositive\nand AIV detected",
    "AIV detected",
    "Negative"
  ))
  ) #defines the order of the nodes with the element at the bottom being on top of the figure

# table (figure_23_data_bis$AIV_test_result, useNA = "ifany")
# table (figure_23_data_bis$identified_serotype, useNA = "ifany")
# table (figure_23_data_bis$Simplified_subptype_event, useNA = "ifany")
# table (figure_23_data_bis$pathogenicity_event, useNA = "ifany")

figure_23_data_bis_long <- figure_23_data_bis |> 
  make_long(AIV_test_result, identified_serotype,  Simplified_subptype_event, pathogenicity_event) |> 
  filter(!is.na(node)) |>
  mutate(node=factor(node, levels=c(
    
    "AI-seropositive",
    "AI-seropositive\nand AIV detected",
    "AIV detected",
    
    "H5",
    "H7",
    "Non-H5 or non-H7\nor unknown",
    "Non-H5 and non-H7",
    "H5 and H7",
    
    "Negative",
    "Not applicable",
    "Not tested",
    "AIV not detected",
    "multiple A(non-H5/H6/H7/H9)",
    "A(non-H5, non-H7)", 
    "A(Hx)",
    
    "A(H7N3)",
    "A(H7N1)",
    
    
    "A(H5) and A(H7) and others",
    
    "A(H5N8)" ,
    "A(H5N6)",
    "A(H5N5)" ,
    "A(H5N3)",
    "A(H5N2)",
    "A(H5) and others",
    "A(H5)",
    "A(H5N1) and others" ,
    "A(H5N1)" ,
    "LP",
    "Not defined",
    
    "HP"
  ))
  ) #defines the order of the nodes with the element at the bottom being on top of the figure

my_colour_palette <- c(surveillance_type_palette,
                       analysis_type_palette,
                       "Virology\nand serology" = "#149BED" ,
                       "Domestic"= "#f6b9f5",
                       "Wild" = "#149BED",
                       "Not defined" = "#cae5ff",
                       "Negative" = "#e9e9e9",
                       "AI-seropositive\nand AIV detected" = "#149BED",
                       "AIV detected"= "#002fa7" ,
                       "AI-seropositive" = "#849bd8" 
)

colour_subtype <- subtype_wb_event_grouping |>  select (Recode, Color) |>  distinct()
my_colour_palette_subtype <- setNames (colour_subtype$Color, colour_subtype$Recode )

my_colour_palette_bis <- c(
  "HP" = "#EE0011",
  "LP" = "#FEC10B",
  "Not defined" = "#cae5ff",
  "Negative" = "#e9e9e9",
  "Not tested" = "#e9e9e9",
  "Not applicable" = "#e9e9e9",
  "AIV not detected" = "#e9e9e9",
  "AI-seropositive\nand AIV detected" = "#149BED",
  "AIV detected"= "#002fa7" ,
  "AI-seropositive" = "#849bd8",
  "Non-H5 or non-H7\nor unknown" = "#cae5ff",
  sero_results_palette,
  "Unidentified" = "#cae5ff",
  my_colour_palette_subtype
)


# Sankey chart
figure_23_a <- ggplot(figure_23_data_long, aes(x = x, 
                                               next_x = next_x, 
                                               node = node, 
                                               next_node = next_node,
                                               fill = factor(node),
                                               label = node)) +
  geom_sankey(flow.alpha = 0.70, node.color = 1) +
  geom_sankey_label(
    aes(label = after_stat(paste0(node, " (", format_big_efsa(freq), ")")),
        color = after_stat(node %in% dark_nodes)),
    size = 9*0.8*0.3527) +
  scale_color_manual(values = c("TRUE" = "white", "FALSE" = "black")) +
  scale_fill_manual(values=my_colour_palette) +
  theme_sankey(base_size = 9*0.8*0.3527) +
  theme(legend.position = "none",
        axis.text.x = element_text(size=9)) +
  labs(x="") +
  scale_x_discrete(position = "top", labels=c("Species type","Surveillance stream","Analytical testing method","Results")) #"Virus subtype","Pathogenicity"

figure_23_a



figure_23_b <- ggplot(figure_23_data_bis_long, aes(x = x, 
                                                   next_x = next_x, 
                                                   node = node, 
                                                   next_node = next_node,
                                                   fill = factor(node),
                                                   label = node)) +
  geom_sankey(flow.alpha = 0.70, node.color = 1) +
  geom_sankey_label(
    aes(label = after_stat(paste0(node, " (", format_big_efsa(freq), ")")),
        color = after_stat(node %in% dark_nodes)),
    size = 9*0.8*0.3527) +
  scale_color_manual(values = c("TRUE" = "white", "FALSE" = "black")) +
  scale_fill_manual(values=my_colour_palette_bis) +
  theme_sankey(base_size = 9*0.8*0.3527) +
  theme(legend.position = "none",
        axis.text.x = element_text(size=9)) +
  labs(x="") +
  scale_x_discrete(position = "top", labels=c("Positive results", "Serology results", "Virus subytpe", "Virus pathotype"  )) 

figure_23_b


figure_23 <- figure_23_a + figure_23_b + 
  plot_layout(ncol = 1) 


png("figures/figure_23.png", height = 8000, width = 5500,  res = 1000)
print(figure_23)
dev.off()


figure_list[["figure_23"]] <- figure_23

