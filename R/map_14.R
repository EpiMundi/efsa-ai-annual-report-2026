#######################################################################
#  Map 10 - Geographical distribution of wild bird outbreaks by subtype and wild bird categories
#######################################################################

#	Content: A grid of two choropleth map panels:
#    Panel 1: Total number of domestic bird outbreaks by subtype
#    Panel 2: Total number of domestic bird outbreaks by poutlry categories


n_outbreaks_adis <- adis_data |>
  filter(species_group =="Mammals") |>
  mutate(typing_result = if_else(typing_result == "NANA", "Not typed", typing_result)) |>
  summarize(.by = c(latitude, longitude, species_type, typing_result),
            n_adis=n_distinct(outbreak_id)) |> 
  group_by(typing_result) |> 
  mutate (guide_subtype = paste0 ("A(", typing_result, ") (", format (sum(n_adis), nsmall=0, big.mark=","), ")"),
          order_subtype = sum(n_adis)) |> 
  ungroup() |> 
  mutate (species_type = replace_na (species_type, "Domestic<br>mammals"),
          species_type = recode_values( species_type, "Domestic mammals" ~  "Domestic<br>mammals",
                                        "Wild mammals" ~  "Wild<br>mammals")) |> 
  group_by(species_type) |> 
  mutate (guide_m_cat = paste0 (species_type, " (", format (sum(n_adis), nsmall=0, big.mark=","), ")"),
          order_m = sum(n_adis)) |> 
  arrange (n_adis)

table ( n_outbreaks_adis$species_type, useNA = "ifany")
table (n_outbreaks_adis$guide_subtype, n_outbreaks_adis$typing_result, useNA = "ifany")

# Coordinates
map_14_data<- st_as_sf (n_outbreaks_adis, coords = c("longitude","latitude"))
st_crs(map_14_data) <- 4326


color <- c ("H5N1"= "#E30613",
            "H5N5"= "#149BED",
            "H5Nx" = "black",
            "Not typed" = "grey")


label_subtype <- c ("H5N1"= unique (map_14_data[map_14_data$typing_result=="H5N1",]$guide_subtype), 
                    "H5N5"= unique (map_14_data[map_14_data$typing_result=="H5N5",]$guide_subtype), 
                    "H5Nx"= unique (map_14_data[map_14_data$typing_result=="H5Nx",]$guide_subtype),
                    "Not typed" = unique(map_14_data[map_14_data$typing_result=="Not typed",]$guide_subtype))


# Plot the map
map_14_subtype <- ggplot() +
  geom_sf(data = countries0, fill="white", color = "black", linewidth = 0.2) +
  geom_sf(data = kosovo, fill="white", color = "darkgrey", linetype = "dashed", linewidth = 0.5) +
  geom_sf(data = nuts0, fill = "white", color = "black", linewidth = 0.2) +
  geom_sf(data = nuts0, fill = NA, color = "black" ,linewidth = 0.3 ) +
  
  geom_sf(data= (map_14_data |> arrange (desc(order_subtype))), aes( color=typing_result , fill = typing_result), shape= 42, size = 8 ) + 
  
  theme_void() +
  coord_sf(xlim = c(-25, 32), ylim = c(35, 71)) +
  scale_color_manual(values= color , labels= label_subtype) +
  scale_fill_manual(values= alpha (color, 0.5) , labels= label_subtype)+
  labs(fill="HPAIV reported\noutbreaks in mammals\nby AIV subtypes", color="HPAIV reported\noutbreaks in mammals\nby AIV subtypes" ) +
  theme(
    legend.position = "inside",
    legend.position.inside = c(0.12,0.58),
    legend.text = element_text(size = 9),
    legend.title = element_text(size = 9),
    panel.background = element_rect(colour = "NA", fill = "#e6f3ff", linewidth = 1),
    legend.key.size = unit(0.8, "cm"),
    legend.box.background = element_rect(color="black", fill = "white", linewidth = 0.5),
    legend.box.margin = margin(4, 4, 4, 4)
  ) +
  annotate("text", x=26, y=34, label = "© EuroGeographics", colour = "#1D3786") +
  annotation_scale(location = "bl", bar_cols = c("white", "#1D3786"), text_col = "#1D3786", line_col = "#1D3786", width_hint = 0.15) + 
  annotation_north_arrow(style = north_arrow_orienteering(text_size = 8, text_col = "#1D3786" , line_col = "#1D3786", fill = c("white", "#1D3786")),  location = "tr" , width = unit (0.5, "cm"),  height= unit (0.5, "cm") )

map_14_subtype_extra <- ggplot(expand = FALSE) +
  geom_sf(data = countries0, fill="white", color = "black", linewidth = 0.2) +
  geom_sf(data= (map_14_data |> arrange (desc(order_subtype))), aes( color=typing_result , fill = typing_result), shape= 42, size = 8 ) + 
  theme_void() +
  scale_color_manual(values= color , labels= label_subtype) +
  scale_fill_manual(values= alpha (color, 0.5) , labels= label_subtype)+
  
  labs(  caption = "Svalbard Island") + #
  #ggspatial::annotation_scale(   location = "bl")+
  theme(legend.position = "none",
        plot.caption = element_text(size = 15,  colour = "#1D3786"),
        panel.background = element_rect(colour = "#1D3786", fill = "#e6f0ff", size=1))+ 
  coord_sf(xlim = c(8, 37), ylim = c(75.5, 81.5),expand = FALSE ) +
  geom_rect( xmin = -17.3, xmax = -16.2,  ymin = 32.5, ymax = 33.2,fill = "transparent",colour = "black", linewidth = 1.2)

map_14_subtype_tot <-  map_14_subtype + 
  inset_element(
    map_14_subtype_extra, 
    left = 0.05, bottom = 0.17, 
    right = 0.3, top = 0.42
  )

color_m <- c("Domestic<br>mammals" = "#FA6B09",
             "Wild<br>mammals" = "#3db9a4")


label_m <- c ("Domestic<br>mammals" = unique (map_14_data[map_14_data$species_type=="Domestic<br>mammals",]$guide_m_cat), 
               "Wild<br>mammals"= unique (map_14_data[map_14_data$species_type=="Wild<br>mammals",]$guide_m_cat))

# Plot the map
map_14_m <- ggplot() +
  geom_sf(data = countries0, fill="white", color = "black", linewidth = 0.2) +
  geom_sf(data = kosovo, fill="white", color = "darkgrey", linetype = "dashed", linewidth = 0.5) +
  geom_sf(data = nuts0, fill = "white", color = "black", linewidth = 0.2) +
  geom_sf(data = nuts0, fill = NA, color = "black" ,linewidth = 0.3 ) +
  
  geom_sf(data= (map_14_data |> arrange (desc(order_m))), aes( color=species_type , fill = species_type), shape= 42, size = 9) + 
  
  theme_void() +
  coord_sf(xlim = c(-25, 32), ylim = c(35, 71)) +
  scale_color_manual(values= color_m , labels= label_m) +
  scale_fill_manual(values= alpha (color_m, 0.5) , labels= label_m)+
  labs(fill="HPAIV reported\noutbreaks in mammals\nby species category", color="HPAIV reported\noutbreaks in mammals\nby species category" ) +
  theme(
    legend.position = "inside",
    legend.position.inside = c(0.12,0.58),
    legend.text = element_markdown(size = 9),
    legend.title = element_text(size = 9),
    panel.background = element_rect(colour = NA, fill = "#e6f3ff", linewidth = 1),
    legend.key.size = unit(0.8, "cm"),
    legend.box.background = element_rect(color="black", fill = "white", linewidth = 0.5),
    legend.box.margin = margin(4, 4, 4, 4)
  ) +
  annotate("text", x=26, y=34, label = "© EuroGeographics", colour = "#1D3786") +
  annotation_scale(location = "bl", bar_cols = c("white", "#1D3786"), text_col = "#1D3786", line_col = "#1D3786", width_hint = 0.15) + 
  annotation_north_arrow(style = north_arrow_orienteering(text_size = 8, text_col = "#1D3786" , line_col = "#1D3786", fill = c("white", "#1D3786")),  location = "tr" , width = unit (0.5, "cm"),  height= unit (0.5, "cm") )

map_14_m_extra <- ggplot(expand = FALSE) +
  geom_sf(data = countries0, fill="white", color = "black", linewidth = 0.2) +
  geom_sf(data= (map_14_data |> arrange (desc(order_m))), aes( color=species_type , fill = species_type), shape= 42, size = 9) + 
  
  theme_void() +
  scale_color_manual(values= color_m , labels= label_m) +
  scale_fill_manual(values= alpha (color_m, 0.5) , labels= label_m) +
  
  labs(  caption = "Svalbard Island") + #
  #ggspatial::annotation_scale(   location = "bl")+
  theme(legend.position = "none",
        plot.caption = element_text(size = 15,  colour = "#1D3786"),
        panel.background = element_rect(colour = "#1D3786", fill = "#e6f0ff", size=1))+ 
    coord_sf(xlim = c(8, 37), ylim = c(75.5, 81.5),expand = FALSE ) +
    geom_rect( xmin = -17.3, xmax = -16.2,  ymin = 32.5, ymax = 33.2,fill = "transparent",colour = "black", linewidth = 1.2)
  
map_14_m_tot <-  map_14_m + 
    inset_element(
      map_14_m_extra, 
      left = 0.05, bottom = 0.17, 
      right = 0.3, top = 0.42
    )


map_14 <- wrap_elements(map_14_subtype_tot) + 
  wrap_elements(map_14_m_tot) + 
  plot_layout(ncol = 2) & 
  theme(plot.margin = margin(0, 0, 0, 0, "pt"))


png("figures/map_14.png", width = 6500, height = 3200, res=300)
print(map_14)
dev.off()

figure_list[["map_14"]] <- map_14
