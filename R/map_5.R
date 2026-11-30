#######################################################################
#  Map 5 - Geographical distribution of domestic bird outbreaks by subtype and poultry categories
#######################################################################

#	Content: A grid of two choropleth map panels:
#    Panel 1: Total number of domestic bird outbreaks by subtype
#    Panel 2: Total number of domestic bird outbreaks by poultry categories

table(ADIS_poultry_category$poultry_category)
n_outbreaks_adis <- adis_data |>
  filter(species_type=="Domestic birds") |>
  summarize(.by = c(latitude, longitude, production_system_outbreak, species_outbreak, typing_result),
            n_adis=n_distinct(outbreak_id)) |> 
  left_join (ADIS_poultry_category, by = c("production_system_outbreak", "species_outbreak")) |> 
  group_by(typing_result) |> 
  mutate (guide_subtype = paste0 ("A(", typing_result, ") (", format (sum(n_adis), nsmall=0, big.mark=","), ")")) |> 
  ungroup() |> 
  mutate (poultry_category = case_when (#production_system_outbreak == NULL ~ "Other",
                                        is.na(production_system_outbreak) & is.na (species_outbreak) ~ "Unknown",
                                        .default = poultry_category)) |> 
  mutate (poultry_category = replace_na (poultry_category, "Others<sup>a</sup>")) |> 
  mutate(poultry_category = case_when(
    poultry_category == "Breeding (ducks and geese)" ~ "Breeding ducks<br>- geese",
    poultry_category == "Fattening (ducks and geese)" ~ "Fattening ducks<br>- geese",
    poultry_category == "Foie gras (ducks and geese)" ~ "Foie gras ducks<br>- geese",
    poultry_category == "Other" ~"Others<sup>a</sup>",
    .default = poultry_category
  )) |>
  group_by(poultry_category) |> 
  mutate (guide_poultry_cat = case_when (poultry_category == "Fattening turkeys" ~ paste0 (poultry_category, "<br>(", format (sum(n_adis), nsmall=0, big.mark=","), ")"), 
                                         .default =paste0 (poultry_category, " (", format (sum(n_adis), nsmall=0, big.mark=","), ")"))) |>
  ungroup()

table (n_outbreaks_adis$production_system_outbreak, n_outbreaks_adis$species_outbreak, useNA = "ifany")
table (n_outbreaks_adis$guide_subtype, n_outbreaks_adis$typing_result, useNA = "ifany")
table (n_outbreaks_adis$poultry_category, useNA = "ifany")
# Coordinates
map_5_data<- st_as_sf (n_outbreaks_adis, coords = c("longitude","latitude"))
st_crs(map_5_data) <- 4326


color <- c ("H5N1"= "#E30613", 
             "H5Nx" = "black")


label_subtype <- c ("H5N1"= unique (map_5_data[map_5_data$typing_result=="H5N1",]$guide_subtype), 
             "H5Nx"= unique (map_5_data[map_5_data$typing_result=="H5Nx",]$guide_subtype))


# Plot the map
map_5_subtype <- ggplot() +
  geom_sf(data = countries0, fill="white", color = "black", linewidth = 0.2) +
  geom_sf(data = kosovo, fill="white", color = "darkgrey", linetype = "dashed", linewidth = 0.5) +
  geom_sf(data = nuts0, fill = "white", color = "black", linewidth = 0.2) +
  geom_sf(data = nuts0, fill = NA, color = "black" ,linewidth = 0.3 ) +

  geom_sf(data= map_5_data, aes( color=typing_result , fill = typing_result), shape= 21, size = 2.5 ) + 

  theme_void() +
  coord_sf(xlim = c(-25,32), ylim = c(35, 71)) +
  scale_color_manual(values= color , labels= label_subtype) +
  scale_fill_manual(values= alpha (color, 0.5) , labels= label_subtype)+
  labs(fill="HPAIV reported<br>outbreaks in<br>domestic birds<br>by AIV subtypes", color="HPAIV reported<br>outbreaks in<br>domestic birds<br>by AIV subtypes" ) +
  theme(
    legend.position = c(0.02,0.45),
    legend.justification = c(0,0.5),
    legend.text = element_markdown(size = 9),
    legend.title = element_markdown(size = 9),
    panel.background = element_rect(colour = "NA", fill = "#e6f3ff", linewidth = 1),
    legend.key.size = unit(0.6, "cm"),
    legend.box.background = element_rect(color="black", fill = "white", linewidth = 0.5),
    legend.box.margin = margin(4, 4, 4, 4)
  ) +
  annotate("text", x=26, y=34, label = "© EuroGeographics", colour = "#1D3786") +
  annotation_scale(location = "bl", bar_cols = c("white", "#1D3786"), text_col = "#1D3786", line_col = "#1D3786", width_hint = 0.15) + 
  annotation_north_arrow(style = north_arrow_orienteering(text_size = 8, text_col = "#1D3786" , line_col = "#1D3786", fill = c("white", "#1D3786")),  location = "tr" , width = unit (0.5, "cm"),  height= unit (0.5, "cm") )


color_poultry <- c ("Breeding ducks<br>- geese"= "#849bd8", 
            "Breeding chickens" = "#f6b9f5",
            "Breeding turkeys" =  "#3db9a4",
            "Broilers" = "#EC579A",
            "Fattening ducks<br>- geese" = "#149BED",
            "Fattening turkeys" = "#2A8B38",
            "Foie gras ducks<br>- geese" = "#0C5BB0",
            "Laying hens" = "#E30613" ,
            "Others<sup>a</sup>" = "grey",
            "Unknown" = "black")


label_poultry <- c ("Broilers"= unique (map_5_data[map_5_data$poultry_category=="Broilers",]$guide_poultry_cat),
                    
                    "Breeding chickens"= unique (map_5_data[map_5_data$poultry_category=="Breeding chickens",]$guide_poultry_cat),
                    "Fattening ducks<br>- geese"= unique (map_5_data[map_5_data$poultry_category=="Fattening ducks<br>- geese",]$guide_poultry_cat),
                    "Breeding ducks<br>- geese" = unique (map_5_data[map_5_data$poultry_category=="Breeding ducks<br>- geese",]$guide_poultry_cat), 
                    "Foie gras ducks<br>- geese"= unique (map_5_data[map_5_data$poultry_category=="Foie gras ducks<br>- geese",]$guide_poultry_cat),
                    "Laying hens"= unique (map_5_data[map_5_data$poultry_category=="Laying hens",]$guide_poultry_cat),
                    "Fattening turkeys"= unique (map_5_data[map_5_data$poultry_category=="Fattening turkeys",]$guide_poultry_cat),
                    "Breeding turkeys"= unique (map_5_data[map_5_data$poultry_category=="Breeding turkeys",]$guide_poultry_cat),
                    "Others<sup>a</sup>"= unique (map_5_data[map_5_data$poultry_category=="Others<sup>a</sup>",]$guide_poultry_cat),
                    "Unknown"= unique (map_5_data[map_5_data$poultry_category=="Unknown",]$guide_poultry_cat))


# Plot the map
map_5_poultry <- ggplot() +
  geom_sf(data = countries0, fill="white", color = "black", linewidth = 0.2) +
  geom_sf(data = kosovo, fill="white", color = "darkgrey", linetype = "dashed", linewidth = 0.5) +
  geom_sf(data = nuts0, fill = "white", color = "black", linewidth = 0.2) +
  geom_sf(data = nuts0, fill = NA, color = "black" ,linewidth = 0.3 ) +
  
  geom_sf(data= map_5_data, aes( color=poultry_category , fill = poultry_category), shape= 21, size = 2.5 ) + 
  
  theme_void() +
  coord_sf(xlim = c(-25,32), ylim = c(35, 71)) +
  scale_color_manual(values= color_poultry , labels= label_poultry) +
  scale_fill_manual(values= alpha (color_poultry, 0.5) , labels= label_poultry)+
  labs(fill="HPAIV reported<br>outbreaks in<br>domestic birds<br>by domestic bird category", color="HPAIV reported<br>outbreaks in<br>domestic birds<br>by domestic bird category" ) +  theme(
    legend.position = c(0.02,0.45),
    legend.justification = c(0,0.5),
    legend.text = element_markdown(size = 9),
    legend.title = element_markdown(size = 9),
    panel.background = element_rect(colour = NA, fill = "#e6f3ff", linewidth = 1),
    legend.key.size = unit(0.6, "cm"),
    legend.box.background = element_rect(color="black", fill = "white", linewidth = 0.5),
    legend.box.margin = margin(4, 4, 4, 4)
  ) +
  annotate("text", x=26, y=34, label = "© EuroGeographics", colour = "#1D3786") +
  annotation_scale(location = "bl", bar_cols = c("white", "#1D3786"), text_col = "#1D3786", line_col = "#1D3786", width_hint = 0.15) + 
  annotation_north_arrow(style = north_arrow_orienteering(text_size = 8, text_col = "#1D3786" , line_col = "#1D3786", fill = c("white", "#1D3786")),  location = "tr" , width = unit (0.5, "cm"),  height= unit (0.5, "cm") )


map_5 <- map_5_subtype + map_5_poultry + patchwork::plot_layout(ncol = 2)


png("figures/map_5.png",
    width = 6400, height = 3500, res=300)

print(map_5 |>
        ggdraw())


dev.off()

figure_list[["map_5"]] <- map_5

