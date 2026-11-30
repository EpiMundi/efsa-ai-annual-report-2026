#######################################################################
#  Map 7 - Geographical distribution of wild birds sampling events tested for viral detection and associated results
#######################################################################

#	Content: A grid of two choropleth map panels:
#    Panel 1: Total number of sampling events in wild birds tested for viral detection per NUTS 3 regions.
#    Panel 2: Total number of sampling events in wild birds tested positive for viral detection per NUTS 3 region.
# Organisation: The two maps are presented vertically aligned for direct spatial comparison.
#	Colours: Sequential gradients to indicate the volume of sampling events. Grey for areas not sampled and white for countries not reporting information to EFSA. 
#	Sentinel data describe per nodes

# Lab reporting countries which did not submit wild data 
# I.e., UA and GE (not plotted)
nuts0_ns <- nuts0[nuts0$CNTR_CODE %in% setdiff(wild_reporting_countries,domestic_reporting_countries), ] 

map_7_data <- wild_data |> 
  filter(species_type=="Wild birds",
         analysis_type_event!="Serology",
         data_source != "Sentinel" # sentinl data analysed sepratly
  ) |>
  summarize(
    .by=nuts_code,
    n_events=n_distinct(sampling_event_id),
    n_pos_events=n_distinct(sampling_event_id[virology_result_event=="Positive"])
  ) |>
  ungroup()


map_7_sf <- nuts3 |>
  left_join(map_7_data, by = c("NUTS_ID" = "nuts_code")) |>
  mutate(n_events=coalesce(n_events,0),
         n_pos_events=case_when(
           n_events==0 ~-1, # no positives because no sampling
           is.na(n_pos_events) ~ 0, # no positives reported but there was some sampling
           .default = n_pos_events)) |> 
  mutate ( n_pos_prop_events = case_when( n_pos_events == -1 ~ -1,
                                          n_pos_events == 0 ~ 0,
                                          .default = (n_pos_events/n_events)*100 )
  )

map_7_data_senti <- wild_data |> 
  filter(species_type=="Wild birds",
         analysis_type_event!="Serology",
         data_source == "Sentinel" # sentinl data analysed sepratly
  ) |>
  left_join(sentinel_node_reference_table, by = c("country_name" = "country" )) |> 
  summarize(
    .by= c(node_n, node_name, nodetext_lat, nodetext_long),
    n_events=n_distinct(sampling_event_id),
    n_pos_events=n_distinct(sampling_event_id[virology_result_event=="Positive"])
  ) |>
  ungroup()|>
  mutate(n_events=coalesce(n_events,0),
         n_pos_events=case_when(
           n_events==0 ~-1, # no positives because no sampling
           is.na(n_pos_events) ~ 0, # no positives reported but there was some sampling
           .default = n_pos_events)) |> 
  mutate ( n_pos_prop_events = case_when( n_pos_events == -1 ~ -1,
                                          n_pos_events == 0 ~ 0,
                                          .default = (n_pos_events/n_events)*100 )) |> 
  mutate ( guide_events = paste0 (node_n,  "(", n_events, ")"),
           guide_pos = paste0 (node_n,  "(", n_pos_events, ")"),
           guide_pos_prop = paste0 (node_n,  "(", round (n_pos_prop_events, 0), "%)"))

# Coordinates
map_7_data_senti <- st_as_sf (map_7_data_senti, coords = c("nodetext_long","nodetext_lat"))
st_crs(map_7_data_senti) <- 4326

map_7_data_sentipoint <- st_as_sf (sentinel_node_reference_table, coords = c("node_long","node_lat"))
st_crs(map_7_data_sentipoint) <- 4326

# Total sampling events
summary(map_7_sf$n_events)
all_max <- max(map_7_sf$n_events, na.rm=T)
#breaks <- c(-1,0,1,5,20,50,100,all_max+1)
breaks <- c(-1,0,2,10,25,50,all_max+1)

#labls = c('No sampling','1','2 - 5','6- 20','21 - 50','51 - 100',paste0('100 - ',all_max))~
labls = c('No sampling','1 - 2','3 - 10','11 - 25','26 - 50',paste0('51 - ',all_max))

names(sampling_map_palette_viro) <- c(labls, "No data")

map_7_sf <- map_7_sf |>
  mutate(colorCat = cut(n_events,
                        breaks = breaks,
                        include.lowest = TRUE,
                        right = TRUE,
                        labels = labls), 
         colorCat = factor(colorCat, levels = c(labls, "No data"))
  )

table(map_7_sf$colorCat, useNA="ifany")

nuts0_ns$colorCat <- factor("No data" , levels = c(labls, "No data"))

# Plot the map
map_7_all <- ggplot() +
  geom_sf(data = countries0, fill="white", color = "black", linewidth = 0.2) +
  geom_sf(data = kosovo, fill="white", color = "darkgrey", linetype = "dashed", linewidth = 0.5) +
  geom_sf(data = nuts0, fill = "#e9e9e9", color = "black", linewidth = 0.2) +
  geom_sf(data = nuts0_ns, aes(fill = colorCat), color = "grey", linewidth = 0.2) +
  geom_sf(data = map_7_sf, aes(fill = colorCat), color = "grey" ,linewidth = 0.2) +
  geom_sf(data = nuts0, fill = NA, color = "black" ,linewidth = 0.3 ) +
  labs(fill="Number of\nvirological\nsampling events") +
  scale_fill_manual(values = sampling_map_palette_viro,
                    drop = TRUE) +
  geom_sf(data=map_7_data_sentipoint, shape= 42, color= "blue", size = 8 ) +
  stat_sf_coordinates(data=map_7_data_senti, aes(label = guide_events), geom = shadowtext::GeomShadowText, color = "blue", bg.color = "white", size = (9 * 0.3527))+
  theme_void() +
  coord_sf(xlim = c(-25,43), ylim = c(35, 71)) +

 
  theme(
    legend.position = c(0.12,0.45),
    legend.text = element_text(size = 9),
    legend.title = element_text(size = 9),
    panel.background = element_rect(colour = "black", fill = "#e6f3ff", linewidth = 1),
    legend.key.size = unit(0.8, "cm"),
    legend.box.background = element_rect(color="black", fill = "white", linewidth = 0.5),
    legend.box.margin = margin(4, 4, 4, 4)
  ) +
  annotate("text", x=26, y=34, label = "© EuroGeographics", colour = "#1D3786") +
  annotation_scale(location = "bl", bar_cols = c("white", "#1D3786"), text_col = "#1D3786", line_col = "#1D3786", width_hint = 0.15) + 
  annotation_north_arrow(style = north_arrow_orienteering(text_size = 8, text_col = "#1D3786" , line_col = "#1D3786", fill = c("white", "#1D3786")),  location = "tr" , width = unit (0.5, "cm"),  height= unit (0.5, "cm") )

#png("figures/map_7_all.png", width = 4000, height = 3534, res=300)
#print(map_7)
#dev.off()

#figure_list[["map_7_all"]] <- map_7

# Positive sampling events
summary(map_7_sf$n_pos_events)
all_max <- max(map_7_sf$n_pos_events, na.rm=T)
#breaks <- c(-2,-1,0,1,2,3,10,all_max+1)
breaks <- c(-2,-1,0,1,4,10,all_max+1)
#labls = c('No sampling','0','1','2','3','4 - 10', paste0('11 - ',all_max))
labls = c('No sampling','0','1','2 - 4','5 - 10', paste0('11 - ',all_max))

names(positive_map_palette) <- c(labls, "No data")

map_7_sf <- map_7_sf |>
  mutate(colorCat = cut(n_pos_events,
                        breaks = breaks,
                        include.lowest = TRUE,
                        right = TRUE,
                        labels = labls))  

table(map_7_sf$colorCat, useNA="ifany")

nuts0_ns$colorCat <- factor("No data" , levels = c(labls, "No data"))

# Plot the map
map_7_pos <- ggplot() +
  geom_sf(data = countries0, fill="white", color = "black", linewidth = 0.2) +
  geom_sf(data = kosovo, fill="white", color = "darkgrey", linetype = "dashed", linewidth = 0.5) +
  geom_sf(data = nuts0, fill = "#e9e9e9", color = "black", linewidth = 0.2) +
  geom_sf(data = nuts0_ns, aes(fill = colorCat), color = "grey", linewidth = 0.2) +
  geom_sf(data = map_7_sf, aes(fill = colorCat), color = "grey" ,linewidth = 0.2) +
  geom_sf(data = nuts0, fill = NA, color = "black" ,linewidth = 0.3 ) +
  labs(fill="Number of\nAIV detected\nsampling events") +
  geom_sf(data=map_7_data_sentipoint, shape= 42, color= "blue", size = 8) +
  stat_sf_coordinates(data=map_7_data_senti, aes (label= guide_pos ), geom = shadowtext::GeomShadowText, color = "blue", bg.color = "white", size = (9 * 0.3527))+
  theme_void() +
  coord_sf(xlim = c(-25,43), ylim = c(35, 71)) +
  scale_fill_manual(values = positive_map_palette,
                    drop = TRUE) +
  theme(
    legend.position = c(0.12,0.45),
    legend.text = element_text(size = 9),
    legend.title = element_text(size = 9),
    panel.background = element_rect(colour = "black", fill = "#e6f3ff", linewidth = 1),
    legend.key.size = unit(0.8, "cm"),
    legend.box.background = element_rect(color="black", fill = "white", linewidth = 0.5),
    legend.box.margin = margin(4, 4, 4, 4)
  ) +
  annotate("text", x=26, y=34, label = "© EuroGeographics", colour = "#1D3786") +
  annotation_scale(location = "bl", bar_cols = c("white", "#1D3786"), text_col = "#1D3786", line_col = "#1D3786", width_hint = 0.15) + 
  annotation_north_arrow(style = north_arrow_orienteering(text_size = 8, text_col = "#1D3786" , line_col = "#1D3786", fill = c("white", "#1D3786")),  location = "tr" , width = unit (0.5, "cm"),  height= unit (0.5, "cm") )

#png("figures/map_7_pos.png", width = 4000, height = 3534, res=300)
#print(map_7)
#dev.off()

#figure_list[["map_7_pos"]] <- map_7


# Proportion of positive sampling events
summary(map_7_sf$n_pos_prop_events)
all_max <- max(map_7_sf$n_pos_prop_events, na.rm=T)
#breaks <- c(-2,-1,0,1,2,3,10,all_max+1)
breaks <- c(-2,-1,0,10,30,50,all_max+1)
#labls = c('No sampling','0','1','2','3','4 - 10', paste0('11 - ',all_max))
labls = c('No sampling','0 %',']0 - 10] %',']10 - 30] %',']30 - 50] %', paste0(']50 - ',all_max, '] %'))

names(positive_map_palette) <- c(labls, "No data")

map_7_sf <- map_7_sf |>
  mutate(colorCat = cut(n_pos_prop_events,
                        breaks = breaks,
                        include.lowest = TRUE,
                        right = TRUE,
                        labels = labls))  

table(map_7_sf$colorCat, useNA="ifany")

nuts0_ns$colorCat <- factor("No data" , levels = c(labls, "No data"))

# Plot the map
map_7_pos_prop <- ggplot() +
  geom_sf(data = countries0, fill="white", color = "black", linewidth = 0.2) +
  geom_sf(data = kosovo, fill="white", color = "darkgrey", linetype = "dashed", linewidth = 0.5) +
  geom_sf(data = nuts0, fill = "#e9e9e9", color = "black", linewidth = 0.2) +
  geom_sf(data = nuts0_ns, aes(fill = colorCat), color = "grey", linewidth = 0.2) +
  geom_sf(data = map_7_sf, aes(fill = colorCat), color = "grey" ,linewidth = 0.2) +
  geom_sf(data = nuts0, fill = NA, color = "black" ,linewidth = 0.3 ) +
  labs(fill="Percentage of\nAIV detected\nsampling events") +
  theme_void() +
  geom_sf(data=map_7_data_sentipoint, shape= 42, color= "blue", size = 8 ) +
  stat_sf_coordinates(data=map_7_data_senti, aes (label= guide_pos_prop ), geom = shadowtext::GeomShadowText, color = "blue", bg.color = "white", size = (9 * 0.3527))+
  coord_sf(xlim = c(-25,43), ylim = c(35, 71)) +
  scale_fill_manual(values = positive_map_palette,
                    drop = TRUE) +
  theme(
    legend.position = c(0.12,0.45),
    legend.text = element_text(size = 9),
    legend.title = element_text(size = 9),
    panel.background = element_rect(colour = "black", fill = "#e6f3ff", linewidth = 1),
    legend.key.size = unit(0.8, "cm"),
    legend.box.background = element_rect(color="black", fill = "white", linewidth = 0.5),
    legend.box.margin = margin(4, 4, 4, 4)
  ) +
  annotate("text", x=26, y=34, label = "© EuroGeographics", colour = "#1D3786") +
  annotation_scale(location = "bl", bar_cols = c("white", "#1D3786"), text_col = "#1D3786", line_col = "#1D3786", width_hint = 0.15) + 
  annotation_north_arrow(style = north_arrow_orienteering(text_size = 8, text_col = "#1D3786" , line_col = "#1D3786", fill = c("white", "#1D3786")),  location = "tr" , width = unit (0.5, "cm"),  height= unit (0.5, "cm") )


map_7 <- map_7_all + map_7_pos+ map_7_pos_prop + patchwork::plot_layout(ncol = 1)


png("figures/map_7.png", width = 3000, height = 7000, res=300)
print(map_7)
dev.off()

figure_list[["map_7"]] <- map_7
