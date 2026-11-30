#######################################################################
#  Map 9 - Geographical distribution of wild birds sampling events tested for non-HPAIV viral detection and associated results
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

map_9_data <- wild_data |> 
  filter(species_type=="Wild birds",
         analysis_type_event!="Serology",
         data_source != "Sentinel" # sentinel data analysed sepratly
         
  ) |>
  summarize(
    .by=nuts_code,
    n_events=n_distinct(sampling_event_id),
    n_lpaiU_pos_events=n_distinct(sampling_event_id[virology_result_event=="Positive" & pathogenicity_event != "HPAI"])
  ) |>
  ungroup()


map_9_sf <- nuts3 |>
  left_join(map_9_data, by = c("NUTS_ID" = "nuts_code")) |>
  mutate(n_events=coalesce(n_events,0),
         n_lpaiU_pos_events=case_when(
           n_events==0 ~-1, # no positives because no sampling
           is.na(n_lpaiU_pos_events) ~ 0, # no positives reported but there was some sampling
           .default = n_lpaiU_pos_events)) |> 
  mutate ( n_lpaiU_pos_prop_events = case_when( n_lpaiU_pos_events == -1 ~ -1,
                                               n_lpaiU_pos_events == 0 ~ 0,
                                               .default = (n_lpaiU_pos_events/n_events)*100 )
  )

map_9_data_senti <- wild_data |> 
  filter(species_type=="Wild birds",
         analysis_type_event!="Serology",
         data_source == "Sentinel" # sentinl data analysed sepratly
  ) |>
  left_join(sentinel_node_reference_table, by = c("country_name" = "country" )) |> 
  summarize(
    .by= c(node_n, node_name, nodetext_lat, nodetext_long),
    n_events=n_distinct(sampling_event_id),
    n_lpaiU_pos_events=n_distinct(sampling_event_id[virology_result_event=="Positive" & pathogenicity_event != "HPAI"])
  ) |>
  ungroup()|>
  mutate(n_events=coalesce(n_events,0),
         n_lpaiU_pos_events=case_when(
           n_events==0 ~-1, # no positives because no sampling
           is.na(n_lpaiU_pos_events) ~ 0, # no positives reported but there was some sampling
           .default = n_lpaiU_pos_events)) |> 
  mutate ( n_lpaiU_pos_prop_events = case_when( n_lpaiU_pos_events == -1 ~ -1,
                                               n_lpaiU_pos_events == 0 ~ 0,
                                               .default = (n_lpaiU_pos_events/n_events)*100 )) |> 
  mutate ( guide_events = paste0 (node_n,  "(", n_events, ")"),
           guide_pos = paste0 (node_n,  "(", n_lpaiU_pos_events, ")"),
           guide_pos_prop = paste0 (node_n,  "(", round (n_lpaiU_pos_prop_events, 1), "%)"))

# Coordinates
map_9_data_senti <- st_as_sf (map_9_data_senti, coords = c("nodetext_long","nodetext_lat"))
st_crs(map_9_data_senti) <- 4326

map_9_data_sentipoint <- st_as_sf (sentinel_node_reference_table, coords = c("node_long","node_lat"))
st_crs(map_9_data_sentipoint) <- 4326


# Coordinates
map_9_data_senti <- st_as_sf (map_9_data_senti, coords = c("node_long","node_lat"))
st_crs(map_9_data_senti) <- 4326


# Positive sampling events
summary(map_9_sf$n_lpaiU_pos_events)
all_max <- max(map_9_sf$n_lpaiU_pos_events, na.rm=T)
#breaks <- c(-2,-1,0,1,2,3,10,all_max+1)
breaks <- c(-2,-1,0,1,4,10,all_max+1)
#labls = c('No sampling','0','1','2','3','4 - 10', paste0('11 - ',all_max))
labls = c('No sampling','0','1','2 - 4','5 - 10', paste0('11 - ',all_max))

names(positive_map_palette ) <- c(labls, "No data")

map_9_sf <- map_9_sf |>
  mutate(colorCat = cut(n_lpaiU_pos_events,
                        breaks = breaks,
                        include.lowest = TRUE,
                        right = TRUE,
                        labels = labls))  

table(map_9_sf$colorCat, useNA="ifany")

nuts0_ns$colorCat <- factor("No data" , levels = c(labls, "No data"))

# Plot the map
map_9_pos <- ggplot() +
  geom_sf(data = countries0, fill="white", color = "black", linewidth = 0.2) +
  geom_sf(data = kosovo, fill="white", color = "darkgrey", linetype = "dashed", linewidth = 0.5) +
  geom_sf(data = nuts0, fill = "#e9e9e9", color = "black", linewidth = 0.2) +
  geom_sf(data = nuts0_ns, aes(fill = colorCat), color = "grey", linewidth = 0.2) +
  geom_sf(data = map_9_sf, aes(fill = colorCat), color = "grey" ,linewidth = 0.2) +
  geom_sf(data = nuts0, fill = NA, color = "black" ,linewidth = 0.3 ) +
  labs(fill="Number of\nnon-HPAIV positive\nsampling events") +
  geom_sf(data=map_9_data_sentipoint, shape= 42, color= "blue", size = 8 ) +
  stat_sf_coordinates(data=map_9_data_senti, aes (label= guide_pos ), geom = shadowtext::GeomShadowText, color = "blue", bg.color = "white", size = (9 * 0.3527))+
  theme_void() +
  coord_sf(xlim = c(-25,43), ylim = c(35, 71)) +
  scale_fill_manual(values = positive_map_palette ,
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

#png("figures/map_9_pos.png", width = 4000, height = 3534, res=300)
#print(map_9)
#dev.off()

#figure_list[["map_9_pos"]] <- map_9


# Proportion of positive sampling events
summary(map_9_sf$n_lpaiU_pos_prop_events)
all_max <- max(map_9_sf$n_lpaiU_pos_prop_events, na.rm=T)
#breaks <- c(-2,-1,0,1,2,3,10,all_max+1)
breaks <- c(-2,-1,0,5,10,30,all_max+1)
#labls = c('No sampling','0','1','2','3','4 - 10', paste0('11 - ',all_max))
labls = c('No sampling','0 %', ']0 - 5] %' ,']5 - 10] %',']10 - 30] %', paste0(']30 - ',all_max, '] %'))

names(positive_map_palette ) <- c(labls, "No data")

map_9_sf <- map_9_sf |>
  mutate(colorCat = cut(n_lpaiU_pos_prop_events,
                        breaks = breaks,
                        include.lowest = TRUE,
                        right = TRUE,
                        labels = labls))  

table(map_9_sf$colorCat, useNA="ifany")

nuts0_ns$colorCat <- factor("No data" , levels = c(labls, "No data"))

# Plot the map
map_9_pos_prop <- ggplot() +
  geom_sf(data = countries0, fill="white", color = "black", linewidth = 0.2) +
  geom_sf(data = kosovo, fill="white", color = "darkgrey", linetype = "dashed", linewidth = 0.5) +
  geom_sf(data = nuts0, fill = "#e9e9e9", color = "black", linewidth = 0.2) +
  geom_sf(data = nuts0_ns, aes(fill = colorCat), color = "grey", linewidth = 0.2) +
  geom_sf(data = map_9_sf, aes(fill = colorCat), color = "grey" ,linewidth = 0.2) +
  geom_sf(data = nuts0, fill = NA, color = "black" ,linewidth = 0.3 ) +
  labs(fill="Percentage of\nnon-HPAIV positive\nsampling events") +
  theme_void() +
  geom_sf(data=map_9_data_sentipoint, shape= 42, color= "blue", size = 8 ) +
  stat_sf_coordinates(data=map_9_data_senti, aes (label= guide_pos_prop ), geom = shadowtext::GeomShadowText, color = "blue", bg.color = "white", size = (9 * 0.3527))+
  coord_sf(xlim = c(-25,43), ylim = c(35, 71)) +
  scale_fill_manual(values = positive_map_palette ,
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


map_9 <- map_9_pos+ map_9_pos_prop + patchwork::plot_layout(ncol = 2)


png("figures/map_9.png", width = 7500, height = 3500, res = 300)
print(map_9)
dev.off()

figure_list[["map_9"]] <- map_9
