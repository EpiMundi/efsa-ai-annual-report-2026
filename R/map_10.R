#######################################################################
#  Map 10 - Geographical distribution of wild bird outbreaks by subtype and wild bird categories
#######################################################################

#	Content: A grid of two choropleth map panels:
#    Panel 1: Total number of domestic bird outbreaks by subtype
#    Panel 2: Total number of domestic bird outbreaks by poutlry categories

n_outbreaks_adis <- adis_data |>
  filter(species_type =="Wild birds") |>
  summarize(.by = c(latitude, longitude,  species_outbreak, typing_result),
            n_adis=n_distinct(outbreak_id)) |> 
  group_by(typing_result) |> 
  mutate (guide_subtype = paste0 ("A(", typing_result, ") (", format (sum(n_adis), nsmall=0, big.mark=","), ")"),
          order_subtype = sum(n_adis)) |> 
  ungroup() |> 
  mutate(species_group = recode (species_outbreak, "Other" = "Others<sup>a</sup>",
                                   "Mixed" = "Others<sup>a</sup>",
                                   "Raptor" = "Raptors",
                                   "Waterfowl" = "Waterfowl",
                                   "Sea birds breeding on colonies" = "Colony-breeding<br>seabirds"),
         species_group = replace_na(species_group, "Unknown<sup>b</sup>")) |> 
  group_by(species_group) |> 
  mutate (guide_wb_cat = paste0 (species_group, " (", format (sum(n_adis), nsmall=0, big.mark=","), ")"),
          order_wb = sum(n_adis)) |> 
  arrange (n_adis)

table ( n_outbreaks_adis$species_outbreak, n_outbreaks_adis$guide_wb_cat, useNA = "ifany")
table (n_outbreaks_adis$guide_subtype, n_outbreaks_adis$typing_result, useNA = "ifany")

# Coordinates
map_10_data<- st_as_sf (n_outbreaks_adis, coords = c("longitude","latitude"))
st_crs(map_10_data) <- 4326


color <- c ("H5N1"= "#E30613",
            "H5N2"= "#2a8b38",
            "H5N5"= "#149BED",
            "H5N6"= "#849bd8",
            "H5Nx" = "black")


label_subtype <- c ("H5N1"= unique (map_10_data[map_10_data$typing_result=="H5N1",]$guide_subtype), 
                    "H5N2"= unique (map_10_data[map_10_data$typing_result=="H5N2",]$guide_subtype), 
                    "H5N5"= unique (map_10_data[map_10_data$typing_result=="H5N5",]$guide_subtype), 
                    "H5N6"= unique (map_10_data[map_10_data$typing_result=="H5N6",]$guide_subtype), 
                    "H5Nx"= unique (map_10_data[map_10_data$typing_result=="H5Nx",]$guide_subtype))


# Plot the map
map_10_subtype <- ggplot() +
  geom_sf(data = countries0, fill="white", color = "black", linewidth = 0.2) +
  geom_sf(data = kosovo, fill="white", color = "darkgrey", linetype = "dashed", linewidth = 0.5) +
  geom_sf(data = nuts0, fill = "white", color = "black", linewidth = 0.2) +
  geom_sf(data = nuts0, fill = NA, color = "black" ,linewidth = 0.3 ) +
  
  geom_sf(data= (map_10_data |> arrange (desc(order_subtype))), aes( color=typing_result , fill = typing_result), shape= 42, size = 8 ) + 
  
  theme_void() +
  coord_sf(xlim = c(-25, 32), ylim = c(35, 71)) +
  scale_color_manual(values= color , labels= label_subtype) +
  scale_fill_manual(values= alpha (color, 0.5) , labels= label_subtype) +
  labs(fill="HPAIV reported\noutbreaks in wild birds\nby AIV subtypes", color="HPAIV reported\noutbreaks in wild birds\nby AIV subtypes" ) +
  theme(
    legend.position = c(0.03,0.45),
    legend.justification = c(0,0.5),
    legend.text = element_text(size = 9),
    legend.title = element_text(size = 9),
    panel.background = element_rect(colour = "NA", fill = "#e6f3ff", linewidth = 1),
    legend.key.size = unit(0.6, "cm"),
    legend.box.background = element_rect(color="black", fill = "white", linewidth = 0.5),
    legend.box.margin = margin(4, 4, 4, 4)
  ) +
  annotate("text", x=26, y=34, label = "© EuroGeographics", colour = "#1D3786") +
  annotation_scale(location = "bl", bar_cols = c("white", "#1D3786"), text_col = "#1D3786", line_col = "#1D3786", width_hint = 0.15) + 
  annotation_north_arrow(style = north_arrow_orienteering(text_size = 8, text_col = "#1D3786" , line_col = "#1D3786", fill = c("white", "#1D3786")),  location = "tr" , width = unit (0.5, "cm"),  height= unit (0.5, "cm") )

color_wb <- wb_categories_palette
names(color_wb)[names(color_wb) %in% c("Colony-breeding seabirds", "Colony-breeding\nseabirds")] <- "Colony-breeding<br>seabirds"
color_wb <- c(color_wb, "Unknown<sup>b</sup>" = "grey")

label_wb <- c ("Others<sup>a</sup>" = unique (map_10_data[map_10_data$species_group=="Others<sup>a</sup>",]$guide_wb_cat), 
                    "Raptors"= unique (map_10_data[map_10_data$species_group=="Raptors",]$guide_wb_cat),
               "Colony-breeding<br>seabirds" = unique(map_10_data[map_10_data$species_group=="Colony-breeding<br>seabirds",]$guide_wb_cat),                    
                    "Waterfowl"= unique (map_10_data[map_10_data$species_group=="Waterfowl",]$guide_wb_cat),
                    "Unknown<sup>b</sup>"= unique (map_10_data[map_10_data$species_group=="Unknown<sup>b</sup>",]$guide_wb_cat))

# Plot the map
map_10_wb <- ggplot() +
  geom_sf(data = countries0, fill="white", color = "black", linewidth = 0.2) +
  geom_sf(data = kosovo, fill="white", color = "darkgrey", linetype = "dashed", linewidth = 0.5) +
  geom_sf(data = nuts0, fill = "white", color = "black", linewidth = 0.2) +
  geom_sf(data = nuts0, fill = NA, color = "black" ,linewidth = 0.3 ) +
  
  geom_sf(data= (map_10_data |> arrange (desc(order_wb))), aes( color=species_group , fill = species_group), shape= 42, size = 8 ) + 
  
  theme_void() +
  coord_sf(xlim = c(-25, 32), ylim = c(35, 71)) +
  scale_color_manual(values= color_wb , labels= label_wb) +
  scale_fill_manual(values= alpha (color_wb, 0.5) , labels= label_wb)+
  labs(fill="HPAIV reported<br>outbreaks in wild birds<br>by wild bird category", color="HPAIV reported<br>outbreaks in wild birds<br>by wild bird category") +
  theme(
    legend.position = c(0.03,0.45),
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


map_10 <- map_10_subtype + map_10_wb + patchwork::plot_layout(ncol = 2)


png("figures/map_10.png", width = 6400, height = 3500, res=300)
print(map_10)
dev.off()

figure_list[["map_10"]] <- map_10

