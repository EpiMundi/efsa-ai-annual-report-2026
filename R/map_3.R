# Lab reporting countries which did not submit domestic data 
# I.e., UA and GE (not plotted)
nuts0_ns <- nuts0[nuts0$CNTR_CODE %in% setdiff(wild_reporting_countries,domestic_reporting_countries), ] 

map_3_data <- domestic_data |> 
  filter(species_type=="Domestic birds",
         analysis_type_event!="Virology"
  ) |>
  summarize(
    .by=nuts_code,
    n_events=n_distinct(sampling_event_id),
    n_pos_events=n_distinct(sampling_event_id[serology_result_event=="Positive"])
   ) |>
  ungroup()

map_3_sf <- nuts3 |>
  left_join(map_3_data, by = c("NUTS_ID" = "nuts_code")) |>
  mutate(n_events=coalesce(n_events,0),
         n_pos_events=case_when(
           n_events==0 ~-1, # no positives because no sampling
           is.na(n_pos_events) ~ 0, # no positives reported but there was some sampling
           .default = n_pos_events)
  )

# Total sampling events
summary(map_3_sf$n_events)
all_max <- max(map_3_sf$n_events, na.rm=T)
#breaks <- c(-1,0,1,5,20,50,100,all_max+1)
breaks <- c(-1,0,1,5,20, 50,all_max+1)

#labls = c('No sampling','1','2 - 5','6- 20','21 - 50','51 - 100',paste0('100 - ',all_max))~
labls = c('No sampling','1','2-5','6 - 20','21 - 50',paste0('50 - ',all_max))

names(sampling_map_palette_sero) <- c(labls, "No data")

map_3_sf <- map_3_sf |>
  mutate(colorCat = cut(n_events,
                        breaks = breaks,
                        include.lowest = TRUE,
                        right = TRUE,
                        labels = labls), 
  colorCat = factor(colorCat, levels = c(labls, "No data"))
  )

table(map_3_sf$colorCat, useNA="ifany")

nuts0_ns$colorCat <- factor("No data" , levels = c(labls, "No data"))

# Plot the map
map_3_all <- ggplot() +
  geom_sf(data = countries0, fill="white", color = "black", linewidth = 0.2) +
  geom_sf(data = kosovo, fill="white", color = "darkgrey", linetype = "dashed", linewidth = 0.5) +
  geom_sf(data = nuts0, fill = "#e9e9e9", color = "black", linewidth = 0.2) +
  geom_sf(data = nuts0_ns, aes(fill = colorCat), color = "grey", linewidth = 0.2) +
  geom_sf(data = map_3_sf, aes(fill = colorCat), color = "grey" ,linewidth = 0.2) +
  geom_sf(data = nuts0, fill = NA, color = "black" ,linewidth = 0.3 ) +
  labs(fill="Number of\nserolological\nsampling events") +
  theme_void() +
  coord_sf(xlim = c(-25,32), ylim = c(35, 71)) +
  scale_fill_manual(values = sampling_map_palette_sero,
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

#png("figures/map_3_all.png", width = 4000, height = 3534, res=300)
#print(map_3)
#dev.off()

#figure_list[["map_3_all"]] <- map_3

# Positive sampling events
summary(map_3_sf$n_pos_events)
all_max <- max(map_3_sf$n_pos_events, na.rm=T)
#breaks <- c(-2,-1,0,1,2,3,10,all_max+1)
breaks <- c(-2,-1,0,1,4,10,all_max+1)
#labls = c('No sampling','0','1','2','3','4 - 10', paste0('11 - ',all_max))
labls = c('No sampling','0','1','2 - 4','5 - 10', paste0('11 - ',all_max))

names(positive_map_palette) <- c(labls, "No data")

map_3_sf <- map_3_sf |>
  mutate(colorCat = cut(n_pos_events,
                        breaks = breaks,
                        include.lowest = TRUE,
                        right = TRUE,
                        labels = labls))  

table(map_3_sf$colorCat, useNA="ifany")

nuts0_ns$colorCat <- factor("No data" , levels = c(labls, "No data"))

# Plot the map
map_3_pos <- ggplot() +
  geom_sf(data = countries0, fill="white", color = "black", linewidth = 0.2) +
  geom_sf(data = kosovo, fill="white", color = "darkgrey", linetype = "dashed", linewidth = 0.5) +
  geom_sf(data = nuts0, fill = "#e9e9e9", color = "black", linewidth = 0.2) +
  geom_sf(data = nuts0_ns, aes(fill = colorCat), color = "grey", linewidth = 0.2) +
  geom_sf(data = map_3_sf, aes(fill = colorCat), color = "grey" ,linewidth = 0.2) +
  geom_sf(data = nuts0, fill = NA, color = "black" ,linewidth = 0.3 ) +
  labs(fill="Number of\nAI-seropositive\nsampling events") +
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

#png("figures/map_3_pos.png", width = 4000, height = 3534, res=300)
#print(map_3)
#dev.off()

#figure_list[["map_3_pos"]] <- map_3




map_3 <- map_3_all + map_3_pos + patchwork::plot_layout(ncol = 2)


png("figures/map_3.png",  width = 7000, height = 3534, res=300)
print(map_3)
dev.off()

figure_list[["map_3"]] <- map_3

