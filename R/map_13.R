##################################################################
#  Maps 13 - Geographical distribution of mammalian samples (Viral)
##################################################################

# Content: Two choropleth maps side-by-side: comparison between where testing was conducted and where antibodies were found:
#   Panel 1 (Sampling effort): total number of sampling events tested using viral detection in non-human mammals per NUTS 3 region.
# 	Panel 2 (Positive Detections): total number of positive viral detection results of reported sampling events in non-human mammals per NUTS 3 region.

# Countries not reporting
nuts0_ns_mammals <- nuts0[nuts0$CNTR_CODE %in% setdiff(unique(nuts0$CNTR_CODE), mammal_reporting_countries), ] 

map_13_data <- bind_rows(
  
  domestic_data |>
    filter(grepl("mammals", species_type, ignore.case = TRUE)) |>
    mutate(species_type = "Domestic"),
  
  wild_data |>
    filter(grepl("mammals", species_type, ignore.case = TRUE)) |>
    mutate(species_type = "Wild")
) |>
  filter(analysis_type_event!="Serology") |>
  summarize(
    .by=c(nuts_code),
    n_events=n_distinct(sampling_event_id),
    n_pos_events=n_distinct(sampling_event_id[virology_result_event=="Positive"])
  ) |>
  ungroup()


map_13_sf <- nuts3 |>
  filter(CNTR_CODE %in% mammal_reporting_countries) |>
  left_join(map_13_data, by = c("NUTS_ID" = "nuts_code")) |>
  mutate(n_events=coalesce(n_events,0),
         n_pos_events=case_when(
           n_events==0 ~-1, # no positives because no sampling
           is.na(n_pos_events) ~ 0, # no positives reported but there was some sampling
           .default = n_pos_events)
  )

# 13a. Total sampling events
summary(map_13_sf$n_events)
all_max <- max(map_13_sf$n_events, na.rm=T)
breaks <- c(-1,0,1,5,10,100,all_max+1)
labls = c('No sampling','1','2 - 5','6- 10','11 - 100',paste0('100 - ',all_max))
names(sampling_map_palette_viro) <- c(labls, "No data")

map_13_sf_all <- map_13_sf |>
  mutate(colorCat = cut(n_events,
                        breaks = breaks,
                        include.lowest = TRUE,
                        right = TRUE,
                        labels = labls), 
         colorCat = factor(colorCat, levels = c(labls, "No data"))
  )

table(map_13_sf_all$colorCat, useNA="ifany")

nuts0_ns_mammals$colorCat <- factor("No data" , levels = c(labls, "No data"))

# Plot the map
map_13_all <- ggplot() +
  geom_sf(data = countries0, fill="white", color = "black", linewidth = 0.2) +
  geom_sf(data = kosovo, fill="white", color = "darkgrey", linetype = "dashed", linewidth = 0.5) +
  geom_sf(data = nuts0, fill = "grey", color = "black", linewidth = 0.2) +
  geom_sf(data = nuts0_ns_mammals, aes(fill = colorCat), color = "grey", linewidth = 0.2) +
  geom_sf(data = map_13_sf_all, aes(fill = colorCat), color = "grey" ,linewidth = 0.2) +
  geom_sf(data = nuts0, fill = NA, color = "black" ,linewidth = 0.3 ) +
  labs(fill="Number of AIV\nsampling events") +
  theme_void() +
  coord_sf(xlim = c(-25,32), ylim = c(35, 71)) +
  scale_fill_manual(values = sampling_map_palette_viro,
                    drop = TRUE) +
  theme(
    legend.position = c(0.15,0.45),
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




# 13b. Positive sampling events
summary(map_13_sf$n_pos_events)
all_max <- max(map_13_sf$n_pos_events, na.rm=T)
breaks <- c(-2,-1,0,1,2,3,all_max+1)
labls = c('No sampling','0','1','2','3', paste0(all_max))
names(positive_map_palette) <- c(labls, "No data")

map_13_sf_pos <- map_13_sf |>
  mutate(colorCat = cut(n_pos_events,
                        breaks = breaks,
                        include.lowest = TRUE,
                        right = TRUE,
                        labels = labls))  

table(map_13_sf_pos$colorCat, useNA="ifany")

nuts0_ns_mammals$colorCat <- factor("No data" , levels = c(labls, "No data"))

# Plot the map
map_13_pos <- ggplot() +
  geom_sf(data = countries0, fill="white", color = "black", linewidth = 0.2) +
  geom_sf(data = kosovo, fill="white", color = "darkgrey", linetype = "dashed", linewidth = 0.5) +
  geom_sf(data = nuts0, fill = "grey", color = "black", linewidth = 0.2) +
  geom_sf(data = nuts0_ns_mammals, aes(fill = colorCat), color = "grey", linewidth = 0.2) +
  geom_sf(data = map_13_sf_pos, aes(fill = colorCat), color = "grey" ,linewidth = 0.2) +
  geom_sf(data = nuts0, fill = NA, color = "black" ,linewidth = 0.3 ) +
  labs(fill="Number of\nAIV-positive\nsampling events") +
  theme_void() +
  coord_sf(xlim = c(-25,32), ylim = c(35, 71)) +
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


map_13 <- map_13_all + map_13_pos + patchwork::plot_layout(ncol = 2)

png("figures/map_13.png", width = 7000, height = 3534, res=300)
print(map_13)
dev.off()

figure_list[["map_13"]] <- map_13


