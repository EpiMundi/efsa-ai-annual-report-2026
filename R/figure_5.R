figure_5_data <- domestic_data |> # here one row = one poultry category in a given sampling event
  filter(species_type=="Domestic birds") |>
  mutate(AIV_test_result = case_when( serology_result_event == "Positive" &  virology_result_event == "Positive" ~ "AI-seropositive\nand AIV detected",
                                 serology_result_event != "Positive" &  virology_result_event == "Positive" ~ "AIV detected",
                                 serology_result_event == "Positive" &  virology_result_event != "Positive" ~ "AI-seropositive",
                                 .default = "Negative"
                                 ),
         identified_serotype =case_when(
                  positive_serotype_event!="other" ~ positive_serotype_event,
                  .default = negative_serotype_event),
         identified_serotype=replace_values(identified_serotype,
                                                  "H5 - H7" ~ "H5 and H7",
                                                  "No serotype" ~ "Non-H5 or non-H7\nor unknown",
                                                  "Non H7 - Non H5" ~ "Non-H5 and non-H7",
                                                  "Non H7" ~ "Non-H5 or non-H7\nor unknown"
         ))

table(figure_5_data$subtype_event, figure_5_data$identified_serotype, useNA="ifany")

# for this figure, for a given event, considering first virus detection results, and serology if no viro result

figure_5_data_bis <- figure_5_data |>
  filter (AIV_test_result != "Negative") |>
  mutate (subtype_event = case_when(is.na(subtype_event) & analysis_type_event == "Serology" ~ "Not tested",
                                    is.na(subtype_event) & analysis_type_event == "Serology - Virology" ~ "AIV not detected",
                                    .default = subtype_event), 
          identified_serotype =  case_when(is.na(identified_serotype) & analysis_type_event == "Virology" ~ "Not tested",
                                           is.na(identified_serotype) & analysis_type_event == "Serology - Virology" ~ "Negative",
                                           .default = identified_serotype), 
          pathogenicity_event = replace_na(pathogenicity_event, "Not applicable"),
          pathogenicity_event = case_when(pathogenicity_event == "Not defined"  ~ "Not tested",
                                          pathogenicity_event == "HPAI"  ~ "HP",
                                          pathogenicity_event == "LPAI"  ~ "LP",
                                          .default =pathogenicity_event )) |>
  select( AIV_test_result,
          subtype_event,
          identified_serotype,
          pathogenicity_event,
         sampling_event_id) |>
  unique()


#table(figure_5_data$overall_result, useNA="ifany")

figure_5_data <- figure_5_data |>
  select(surveillance_activity_event,
          analysis_type_event,
          AIV_test_result,
          #pathogenicity_event,
          #overall_result,
         sampling_event_id) |>
  unique()

#Checks
nrow(figure_5_data) == as.numeric(
  domestic_data |> 
    filter(species_type=="Domestic birds") |>
    summarize(n_events=n_distinct(sampling_event_id))
)

nrow(figure_5_data_bis) == nrow(figure_5_data |>  filter (AIV_test_result != "Negative"))


figure_5_data_long <- figure_5_data |> 
  mutate(analysis_type_event=replace_values(analysis_type_event,"Serology - Virology" ~ "Virology\nand serology")) |>
  make_long(surveillance_activity_event,analysis_type_event,AIV_test_result) |> 
  filter(!is.na(node)) |>
  mutate(node=factor(node, levels=c(
    "Planned",
    "Mixed",
    "Outbreak-related",
    "Suspicion",

    "Serology",
    "Virology\nand serology",
    "Virology",
    "AI-seropositive",
    "AI-seropositive\nand AIV detected",
    "AIV detected",
    
    "Negative"
    ))
         ) #defines the order of the nodes with the element at the bottom being on top of the figure

#table (figure_5_data_bis$subtype_event, useNA = "ifany")
#table (figure_5_data_bis$identified_serotype, useNA = "ifany") ",

figure_5_data_bis_long <- figure_5_data_bis |> 
  mutate (subtype_event = case_when (subtype_event == "HxNx" ~ "Not defined",
                                     subtype_event %in% c( "Not tested", "AIV not detected") ~ subtype_event,
                                           .default = paste0("A(",subtype_event, ")"))) |> 
  make_long(AIV_test_result, identified_serotype,  subtype_event, pathogenicity_event) |> 
  filter(!is.na(node)) |>
  mutate(node=factor(node, levels=c(
    
    "AI-seropositive",
    "AI-seropositive\nand AIV detected",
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
    "A(H3N8)",
    "A(H4N6)",
    "A(H6N2)",
    "A(H12N8)",
    "A(H5N3)",
    "LP",
    "A(HxN1)",
    "Not defined",
    "A(H5Nx)",
    "A(H5N1)",
    "HP"
  ))
  ) #defines the order of the nodes with the element at the bottom being on top of the figure

my_colour_palette <- c(surveillance_activity_palette,
                       analysis_type_palette,
                       "Virology\nand serology" = "#149BED",
                       "Not defined" = "#cae5ff",
                       "Negative" = "#e9e9e9",
                       "AI-seropositive\nand AIV detected" = "#149BED",
                       "AIV detected"= "#002fa7" ,
                       "AI-seropositive" = "#849bd8" 
         )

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
                       "A(H5N1)" = "#EE0011",
                       "A(H12N8)"= "#FEC10B",
                       "A(H3N8)"= "#FEC10B",
                       "A(H4N6)"= "#FEC10B",
                       "A(H5N3)" = "#f6b9f5",
                       "A(H5Nx)" ="#FA6B09",
                       "A(H6N2)"= "#FEC10B",
                       "A(HxN1)" = "#734ab2"
)



# Sankey chart


figure_5_a <- ggplot(figure_5_data_long, aes(x = x, 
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
  scale_x_discrete(position = "top", labels=c("Surveillance stream","Analytical testing method","Results")) #"Virus subtype","Pathogenicity"



figure_5_b <- ggplot(figure_5_data_bis_long, aes(x = x, 
                                                   next_x = next_x, 
                                                   node = node, 
                                                   next_node = next_node,
                                                   fill = factor(node),
                                                   label = node)) +
  geom_sankey(flow.alpha = 0.70, node.color = 0.7) +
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
  scale_x_discrete(position = "top", labels=c("Positive results", "Serology results", "Virus subytpe", "Virus pathotype" )) 


figure_5 <- figure_5_a + figure_5_b+ 
  plot_layout(ncol = 1, heights = c(1, 1.15)) 


png("figures/figure_5.png", height = 8000, width = 5500,  res = 1000)
print(figure_5)
dev.off()


figure_list[["figure_5"]] <- figure_5

