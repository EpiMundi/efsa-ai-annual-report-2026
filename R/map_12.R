##################################################################
#  Maps 12 - Geographical distribution of mammalian samples (Sero)
##################################################################

# Content: Two choropleth maps side-by-side: comparison between where testing was conducted and where antibodies were found:
#   -	Panel 1 (Sampling effort): The total number of serological test results of reported sampling events in non-human mammals per NUTS 3 region.
#	  - Panel 2 (Sero-positive detections): The total number of seropositive test results of reported sampling events in non-human mammals per NUTS 3 region.
#           Colours: Grey for areas not sampled and white for countries not reporting information to EFSA. 
#
#  Data represents absolute counts per NUTS 3 region.
#  One sampling event represents one establishment or one unique animal (in the case of companion animals or wild animals).

# Countries not reporting
nuts0_ns_mammals <- nuts0[nuts0$CNTR_CODE %in% setdiff(unique(nuts0$CNTR_CODE), mammal_reporting_countries), ] 


map_12_data <- bind_rows(
  
  domestic_data |>
    filter(grepl("mammals", species_type, ignore.case = TRUE)) |>
    mutate(species_type = "Domestic"),
  
  wild_data |>
    filter(grepl("mammals", species_type, ignore.case = TRUE)) |>
    mutate(species_type = "Wild")
  ) |>
  filter(analysis_type_event!="Virology") |>
  summarize(
    .by=c(nuts_code),
    n_events=n_distinct(sampling_event_id),
    n_pos_events=n_distinct(sampling_event_id[serology_result_event=="Positive"])
  ) |>
  ungroup()

map_12_sf <- nuts3 |>
  filter(CNTR_CODE %in% mammal_reporting_countries) |>
  left_join(map_12_data, by = c("NUTS_ID" = "nuts_code")) |>
  mutate(
    n_events = coalesce(n_events, 0),
    n_pos_events = case_when(
      n_events == 0 ~ -1, # no positives because no sampling
      is.na(n_pos_events) ~ 0, # no positives reported but there was some sampling
      .default = n_pos_events
    )
  )

 
# Function for map 12 (two maps side by side)
plot_map_12 <- function(map_sf, fill_palette, legend_title) {
  ggplot() +
    geom_sf(data = countries0, fill="white", color = "black", linewidth = 0.2) +
    geom_sf(data = kosovo, fill="white", color = "darkgrey", linetype = "dashed", linewidth = 0.5) +
    geom_sf(data = nuts0, fill = "grey", color = "black", linewidth = 0.2) +
    geom_sf(data = nuts0_ns_mammals, aes(fill = colorCat), color = "grey", linewidth = 0.2) +
    geom_sf(data = map_sf, aes(fill = colorCat), color = "grey" ,linewidth = 0.2) +
    geom_sf(data = nuts0, fill = NA, color = "black" ,linewidth = 0.3 ) +
    labs(fill = legend_title) +
    theme_void() +
    coord_sf(xlim = c(-25,32), ylim = c(35, 71)) +
    scale_fill_manual(values = fill_palette, drop = TRUE) +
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
}

nuts0_ns_mammals <- nuts0_ns_mammals |> mutate(colorCat = factor("No data" , levels = c("No data")))

# Map 12A: Total sampling events
summary(map_12_sf$n_events)
all_max <- max(map_12_sf$n_events, na.rm=T)
breaks <- c(-1,0,1,5,20,100,all_max+1)
labls = c('No sampling','1','2 - 5','6- 20','21 - 100',paste0('100 - ',all_max))

names(sampling_map_palette_sero) <- c(labls, "No data")

map_12_sf_all <- map_12_sf |>
  mutate(colorCat = cut(n_events, breaks = breaks, include.lowest = TRUE, right = TRUE, labels = labls), 
         colorCat = factor(colorCat, levels = c(labls, "No data"))
  )

table(map_12_sf_all$colorCat, useNA="ifany")

map_12_all_plot <- plot_map_12(
  map_sf = map_12_sf_all,
  fill_palette = sampling_map_palette_sero,
  legend_title = "Number of serological\nsampling events"
)



# Map 12b: Positive events
summary(map_12_sf$n_pos_events)
all_max <- max(map_12_sf$n_pos_events, na.rm=T)
breaks <- c(-2,-1,0,1,2,10,all_max+1)
labls = c('No sampling','0','1','2','3 - 10', paste0('11 - ',all_max))
names(positive_map_palette) <- c(labls, "No data")


# Mutate categories for positive events
map_12_sf_pos <- map_12_sf |>
  mutate(colorCat = cut(n_pos_events, 
                        breaks = breaks, 
                        include.lowest = TRUE, 
                        right = TRUE, 
                        labels = labls),
         colorCat = factor(colorCat, levels = c(labls, "No data")))


table(map_12_sf_pos$colorCat, useNA="ifany")

map_12_pos_plot <- plot_map_12(
  map_sf = map_12_sf_pos,
  fill_palette = positive_map_palette,
  legend_title = "Number of AI-seropositive\nsampling events"
)


# Two panel: side by side maps
map_12 <- map_12_all_plot + map_12_pos_plot + patchwork::plot_layout(ncol = 2)


png("figures/map_12.png",  width = 7000, height = 3534, res=300)
print(map_12)
dev.off()

figure_list[["map_12"]] <- map_12
