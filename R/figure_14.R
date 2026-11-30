
figure_14_data <- wild_data |> # here one row = one poultry category in a given sampling event
  filter(species_type == "Wild birds" #,data_source != "Sentinel"
         ) |>
  mutate(AIV_test_result = case_when( serology_result_event == "Positive" &  virology_result_event == "Positive" ~ "AI-seropositive\n + AIV detected",
                                      serology_result_event != "Positive" &  virology_result_event == "Positive" ~ "AIV detected",
                                      serology_result_event == "Positive" &  virology_result_event != "Positive" ~ "AI-seropositive",
                                      .default = "Negative"),
         surveillance_type_event = case_when(prog_info_event == "Sentinel" ~ "SENTINEL", # serparate from other surveillance type as includes separate research goals and testing (capture/ recapture). 
                                             surveillance_type_event == "Active - Passive" ~ "Active", # redefined as active
                                             #analysis_type_event == "Serology" ~ "Serology-only",
                                             .default = surveillance_type_event),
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

# table(figure_14_data$surveillance_type_event, figure_14_data$analysis_type_event, useNA="ifany")
# table(figure_14_data$serology_result_event, figure_14_data$virology_result_event, useNA="ifany")
# table (figure_14_data$Simplified_subptype_event, useNA = "ifany")
# table (figure_14_data$subtype_event, useNA = "ifany")
# table (figure_14_data$Simplified_subptype_event, useNA = "ifany")

# note that we have some odd events with "non-H7-non-H5" in serology but H5 in viro
# for this figure, for a given event, considering first viral detection results, and serology if no viro result

figure_14_data_bis <- figure_14_data |>
  filter (AIV_test_result != "Negative") |>
  mutate (Simplified_subptype_event = case_when(is.na(subtype_event) & analysis_type_event == "Serology" ~ "Not tested",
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
  select( AIV_test_result,
          Simplified_subptype_event,
          subtype_event,
          identified_serotype,
          pathogenicity_event,
          sampling_event_id) |>
  unique()


figure_14_data <- figure_14_data |>
  select(surveillance_type_event,
         analysis_type_event,
         AIV_test_result,
         sampling_event_id) |>
  unique()

#Checks
nrow(figure_14_data) == as.numeric(
  wild_data |> 
    filter(species_type=="Wild birds") |>
    summarize(n_events=n_distinct(sampling_event_id))
)

nrow(figure_14_data_bis) == nrow(figure_14_data |>  filter (AIV_test_result != "Negative"))


figure_14_data_long <- figure_14_data |> 
  mutate(analysis_type_event=replace_values(analysis_type_event,"Serology - Virology" ~ "Virology\nand serology")) |>
  make_long(surveillance_type_event,analysis_type_event,AIV_test_result) |> 
  filter(!is.na(node)) |>
  mutate(node=factor(node, levels=c(
    
    "SENTINEL",
    "Active",
    #"Active - Passive",
    "Passive",
     
    
    "Serology",
    "Virology\nand serology",
    "Virology",
    
    "AI-seropositive\n + AIV detected",
    "AI-seropositive",
    "AIV detected",
    "Negative"
  ))
  ) #defines the order of the nodes with the element at the bottom being on top of the figure


#table (figure_14_data_bis$subtype_event, figure_14_data$surveillance_type_event, useNA = "ifany")
#table (figure_14_data$surveillance_type_event, useNA = "ifany")
#table (figure_14_data_bis$identified_serotype, useNA = "ifany")
#table (figure_14_data_bis$Simplified_subptype_event, useNA = "ifany")

figure_14_data_bis_long <- figure_14_data_bis |> 
  make_long(AIV_test_result, identified_serotype,  Simplified_subptype_event, pathogenicity_event) |> 
  filter(!is.na(node)) |>
  mutate(node=factor(node, levels=c(
    
    "AI-seropositive",
    "AI-seropositive\n + AIV detected",
    "AIV detected",
    
    "Non-H5 and non-H7",
    "Non-H5 or non-H7\nor unknown",
    "H7",
    "H5 and H7",
    "H5",
    
    "Negative",
    "Not applicable",
    "Not tested",
    "AIV not detected",
    
    "A(Hx)",
    
    "multiple A(non-H5/H6/H7/H9)",
    "A(non-H5/H6/H7/H9)", 

     
    "A(H6) and others",
    "A(H6)",
    
    "A(H9)",
    "A(H9N2)",
    "A(H9N2) and others",
    
    "A(H7) and others",
    "A(H7)",
    "A(H7N7)",
    "A(H7N6)",
    "A(H7N3)",
    "A(H7N1)",
    
    
    "A(H5) and A(H7) and others",
    
    "A(H5N8)" ,
    "A(H5N6)",
    "A(H5N5)" ,
    "A(H5N4)" ,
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
                       "Not defined" = "#cae5ff",
                       "Negative" = "#e9e9e9",
                       "AI-seropositive\n + AIV detected" = "#149BED",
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
  "AI-seropositive\n + AIV detected" = "#149BED",
  "AIV detected"= "#002fa7" ,
  "AI-seropositive" = "#849bd8",
  "Non-H5 or non-H7\nor unknown" = "#cae5ff",
  sero_results_palette,
  "Unidentified" = "#cae5ff",
  my_colour_palette_subtype
)


# Sankey chart


figure_14_a <- ggplot(figure_14_data_long, aes(x = x, 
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
  scale_fill_manual(values = my_colour_palette) +
  theme_sankey(base_size = 9*0.8*0.3527) +
  theme(legend.position = "none",
        axis.text.x = element_text(size=9)) +
  labs(x="") +
  scale_x_discrete(position = "top", labels=c("Surveillance stream","Analytical testing method","Results")) #"Virus subtype","Pathogenicity"



figure_14_b <- ggplot(figure_14_data_bis_long, aes(x = x, 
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



figure_14 <- figure_14_a + figure_14_b+ 
  plot_layout(ncol = 1, heights = c(1, 1.8)) 


png("figures/figure_14.png", height = 8000, width = 5500,  res = 1000)
print(figure_14)
dev.off()


figure_list[["figure_14"]] <- figure_14

