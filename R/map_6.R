#######################################################################
#  Map 5 - Geographical distribution of wild bird target population
#######################################################################

#	Content: A grid of two choropleth map panels:
#    Panel 1: Effort of ild bird observation
#    Panel 2: Observtaion of wild birds per NUTS3

Nuts3$areaSqkm <- as.numeric(st_area(Nuts3)*1e-6)

map_6_data <- full_join( Nuts3, wild_bird_pop_data ,by=c ("NUTS_ID" = "nuts_id")) |> 
  mutate (totObsTarget = replace_na(totObsTarget, 0),
          totObsEffort = replace_na(totObsEffort, 0), 
          densityObsTarget = 100*totObsTarget/areaSqkm,
          densityObsEffort = 100*totObsEffort/areaSqkm,
          densityObsTargetCat = cut(densityObsTarget, 
                                    breaks = c(-1,0,100,500,1500, 5000,1000000),
                                    labels = c('No data','< 100', '100 - 500','500 - 1500', '1500 - 5000','> 5000'),
                                    right = TRUE),
          densityObsEffortCat = cut(densityObsEffort, 
                               breaks = c(-1,0,100, 500,1500, 5000,5000000),
                               labels = c('No data','< 100', '100 - 500','500 - 1500','1500 - 5000','> 5000'),
                               right = TRUE))

table (map_6_data$densityObsTargetCat, map_6_data$densityObsEffortCat, useNA = "ifany")

nuts0_ns <- nuts0[nuts0$CNTR_CODE %in% wild_reporting_countries, ] # Lab reporting countries 

labls = c('No data','< 100', '100 - 500','500 - 1500','1500 - 5000','> 5000')
density_map_palette_wb <- c('#e9e9e9', density_map_palette )
names(density_map_palette_wb) <- c(labls)

map_6_sf <- map_6_data |>
  mutate(densityObsTargetCat = factor(densityObsTargetCat, levels = c(labls)),
         densityObsEffortCat = factor(densityObsEffortCat, levels = c(labls)))

names(density_map_palette_wb) <- c(labls)
countries0wb <- countries0 |> filter (CNTR_ID %in% c('AL', 'MK', 'ME', 'RS', 'XK', 'TR'))

# Plot the effort map
map_6_efforts <- ggplot() +
  geom_sf(data = countries0, fill="white", color = "black", linewidth = 0.2) +
 
  geom_sf(data = nuts0, fill = "#e9e9e9", color = "black", linewidth = 0.2) +
  geom_sf(data = nuts0_ns, fill = "#e9e9e9", color = "black", linewidth = 0.3) +
  geom_sf(data = map_6_sf, aes(fill = densityObsEffortCat), color = "grey" ,linewidth = 0.2) +
  geom_sf(data = countries0wb, fill = NA, color = "black" ,linewidth = 0.3 ) +
  geom_sf(data = kosovo, fill=NA, color = "darkgrey", linetype = "dashed", linewidth = 0.5) +
  geom_sf(data = nuts0, fill = NA, color = "black" ,linewidth = 0.3 ) +
  labs(fill="Number of \nwild bird species\nobservations\nper 100 km²") +
  theme_void() +
  coord_sf(xlim = c(-25,32), ylim = c(35, 71)) +
  scale_fill_manual(values = density_map_palette_wb,
                    drop = TRUE) +
  theme(
    legend.position = c(0.12,0.45),
    legend.text = element_text(size = 9),
    legend.title = element_text(size = 9),
    panel.background = element_rect(colour = "black", fill = "#e6f3ff", linewidth = 1),
    legend.key.size = unit(0.5, "cm"),
    legend.box.background = element_rect(color="black", fill = "white", linewidth = 0.5),
    legend.box.margin = margin(4, 4, 4, 4)
  ) +
  annotate("text", x=26, y=34, label = "© EuroGeographics", colour = "#1D3786") +
  annotation_scale(location = "bl", bar_cols = c("white", "#1D3786"), text_col = "#1D3786", line_col = "#1D3786", width_hint = 0.15) + 
  annotation_north_arrow(style = north_arrow_orienteering(text_size = 8, text_col = "#1D3786" , line_col = "#1D3786", fill = c("white", "#1D3786")),  location = "tr" , width = unit (0.5, "cm"),  height= unit (0.5, "cm") )


# Plot the  target map
map_6_target <- ggplot() +
  geom_sf(data = countries0, fill="white", color = "black", linewidth = 0.2) +
 
  geom_sf(data = nuts0, fill = "#e9e9e9", color = "black", linewidth = 0.2) +
  geom_sf(data = nuts0_ns, fill = "#e9e9e9", color = "black", linewidth = 0.3) +
  geom_sf(data = map_6_sf, aes(fill = densityObsTargetCat), color = "grey" ,linewidth = 0.2) +
  geom_sf(data = countries0wb, fill = NA, color = "black" ,linewidth = 0.3 ) +
  geom_sf(data = kosovo, fill=NA, color = "darkgrey", linetype = "dashed", linewidth = 0.5) +
  geom_sf(data = nuts0, fill = NA, color = "black" ,linewidth = 0.3 ) +
  labs(fill="Number of group 1\nwild bird species\nobservations\nper 100 km²") +
  theme_void() +
  coord_sf(xlim = c(-25,32), ylim = c(35, 71)) +
  scale_fill_manual(values = density_map_palette_wb,
                    drop = TRUE) +
  theme(
    legend.position = c(0.12,0.45),
    legend.text = element_text(size = 9),
    legend.title = element_text(size = 9),
    panel.background = element_rect(colour = "black", fill = "#e6f3ff", linewidth = 1),
    legend.key.size = unit(0.5, "cm"),
    legend.box.background = element_rect(color="black", fill = "white", linewidth = 0.5),
    legend.box.margin = margin(4, 4, 4, 4)
  ) +
  annotate("text", x=26, y=34, label = "© EuroGeographics", colour = "#1D3786") +
  annotation_scale(location = "bl", bar_cols = c("white", "#1D3786"), text_col = "#1D3786", line_col = "#1D3786", width_hint = 0.15) + 
  annotation_north_arrow(style = north_arrow_orienteering(text_size = 8, text_col = "#1D3786" , line_col = "#1D3786", fill = c("white", "#1D3786")),  location = "tr" , width = unit (0.5, "cm"),  height= unit (0.5, "cm") )



map_6 <- map_6_efforts + map_6_target + patchwork::plot_layout(ncol = 2)


png("figures/map_6.png", width = 7000, height = 3534, res=300)
print(map_6)
dev.off()

figure_list[["map_6"]] <- map_6