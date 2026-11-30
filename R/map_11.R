#######################################################################
#  Map 11 - Geographical distribution of mammalian samples (by species)
#######################################################################

#	Content: A grid of two choropleth map panels:
#    Panel 1: Total number of sampling events for domestic non-human mammals per NUTS 3 region.
#    Panel 2: Total number of sampling events for wild non-human mammals per NUTS 3 region.
# Organisation: The two maps are presented side-by-side or vertically aligned for direct spatial comparison.
#	Colours: Sequential gradients to indicate the volume of sampling events. Grey for areas not sampled and white for countries not reporting information to EFSA. 
#	Notes: Unlike the avian maps, these are not normalised per 100 km2.

  # Countries not reporting
nuts0_ns_mammals <- nuts0[nuts0$CNTR_CODE %in% setdiff(unique(nuts0$CNTR_CODE), mammal_reporting_countries), ] 


###################
# Domestic mammals
###################
    
map_11_domestic_data <- domestic_data |>
  filter(grepl("mammals", species_type, ignore.case = TRUE)) |>
  summarize(
    .by=c(nuts_code),
    n_events=n_distinct(sampling_event_id)
  ) |>
  ungroup()

map_11_domestic_sf <- nuts3 |>
  filter(CNTR_CODE %in% mammal_reporting_countries) |>
  left_join(map_11_domestic_data, by = c("NUTS_ID" = "nuts_code")) |>
  mutate(
    n_events = coalesce(n_events, 0)
  )

summary(map_11_domestic_sf$n_events)


###################
# Wild mammals
###################

map_11_wild_data <- wild_data |>
  filter(grepl("mammals", species_type, ignore.case = TRUE)) |>
  summarize(
    .by=c(nuts_code),
    n_events=n_distinct(sampling_event_id)
  ) |>
  ungroup()

map_11_wild_sf <- nuts3 |>
  filter(CNTR_CODE %in% mammal_reporting_countries) |>
  left_join(map_11_wild_data, by = c("NUTS_ID" = "nuts_code")) |>
  mutate(
    n_events = coalesce(n_events, 0)
  )

summary(map_11_wild_sf$n_events)


# Define scales
all_max2 <- max( c(max(map_11_domestic_sf$n_events, map_11_wild_sf$n_events,
                  na.rm=T)))

breaks <- c(-1,0,1,5,20,50,all_max2+1)
labls = c('No sampling','1','2 - 5','6 - 20','21 - 50',paste0('50 - ',all_max2))

names(sampling_map_palette) <- c(labls, "No data")


map_11_domestic_sf <- map_11_domestic_sf |>
  mutate(colorCat = cut(n_events,
                        breaks = breaks,
                        include.lowest = TRUE,
                        right = TRUE,
                        labels = labls), 
         colorCat = factor(colorCat, levels = c(labls, "No data"))
  )


map_11_wild_sf <- map_11_wild_sf |>
  mutate(colorCat = cut(n_events,
                        breaks = breaks,
                        include.lowest = TRUE,
                        right = TRUE,
                        labels = labls), 
         colorCat = factor(colorCat, levels = c(labls, "No data"))
  )


table(map_11_domestic_sf$colorCat, useNA="ifany")
table(map_11_wild_sf$colorCat, useNA="ifany")



nuts0_ns_mammals$colorCat <- factor("No data" , levels = c(labls, "No data"))


# Plot the maps

plot_map_11_mammals <- function(map_sf, title_text) {
  ggplot() +
    geom_sf(data = countries0, fill="white", color = "black", linewidth = 0.2) +
    geom_sf(data = kosovo, fill="white", color = "darkgrey", linetype = "dashed", linewidth = 0.5) +
    geom_sf(data = nuts0, fill = "grey", color = "black", linewidth = 0.2) +
    geom_sf(data = nuts0_ns_mammals, aes(fill = colorCat), color = "grey", linewidth = 0.2) +
    geom_sf(data = map_sf, aes(fill = colorCat), color = "grey" ,linewidth = 0.2) +
    geom_sf(data = nuts0, fill = NA, color = "black" ,linewidth = 0.3 ) +
    theme_void() +
    labs(fill = paste0("Number of \nsampling events", "\nin ", tolower(title_text), " mammals")) +
    coord_sf(xlim = c(-25,32), ylim = c(35, 71)) +
    scale_fill_manual(values = sampling_map_palette,
                    drop = TRUE,
                    name =paste0("Number of \nsampling events", "\nin ", tolower(title_text), " mammals")
                    ) +
    theme(
      legend.position = c(0.12,0.45),
      legend.text = element_text(size = 9),
      legend.title = element_text(size = 9),
      panel.background = element_rect(colour = "black", fill = "#e6f3ff", linewidth = 1),
      legend.key.size = unit(0.8, "cm"),
      legend.box.background = element_rect(color="black", fill = "white", linewidth = 0.5),
      legend.box.margin = margin(8, 4, 4, 4)
      ) +
    annotate("text", x=26, y=34, label = "© EuroGeographics", colour = "#1D3786") +
    annotation_scale(location = "bl", bar_cols = c("white", "#1D3786"), text_col = "#1D3786", line_col = "#1D3786", width_hint = 0.15) + 
    annotation_north_arrow(style = north_arrow_orienteering(text_size = 8, text_col = "#1D3786" , line_col = "#1D3786", fill = c("white", "#1D3786")),  location = "tr" , width = unit (0.5, "cm"),  height= unit (0.5, "cm") )
  
}


# two panel maps

map_11_domestic_mammals <- plot_map_11_mammals(
  map_sf = map_11_domestic_sf,
  title_text = "Domestic")
map_11_wild_mammals <- plot_map_11_mammals(
  map_sf = map_11_wild_sf,
  title_text = "Wild")

map_11 <- map_11_domestic_mammals + map_11_wild_mammals + patchwork::plot_layout(ncol = 2)


png("figures/map_11.png", width = 7000, height = 3534, res=300)
print(map_11)
dev.off()

figure_list[["map_11"]] <- map_11

