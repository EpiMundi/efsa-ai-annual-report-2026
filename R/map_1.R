nuts0_ns <- nuts0[!nuts0$CNTR_CODE %in% pop_reporting_countries, ] # Lab reporting countries which did not submit population data 

map_1_data <- pop_data |>
  summarize(
    .by=c(country_name, country_type, nuts_code),
    n_establishments=n_distinct(establishment_id),
    n_birds=sum(n_animals_present))

map_1_sf <- nuts3 |>
  filter(CNTR_CODE %in% pop_reporting_countries) |>
  left_join(map_1_data, by = c("NUTS_ID" = "nuts_code")) |>
  mutate(d_establishments=n_establishments*100/areaSqkm,
         d_birds=n_birds*100/areaSqkm
  ) |>
  mutate(d_establishments=coalesce(d_establishments,0),
         d_birds=coalesce(d_birds,0)
  )

# Establishments
summary(map_1_sf$d_establishments)
#breaks <- c(0,1,2,5,10,50,100,max(map_1_sf$d_establishments, na.rm=T)+1)
breaks <- c(0,1,5,20,100,max(map_1_sf$d_establishments, na.rm=T)+1)
#labls = c('< 1','1 - 2','2 - 5','5 - 10','10 - 50','50 - 100','> 100')
labls = c('< 1','1 - 5','5 - 20','20 - 100','> 100')

map_1_sf <- map_1_sf |>
  mutate(colorCat = cut(d_establishments,
                        breaks = breaks,
                        include.lowest = TRUE,
                        right = FALSE,
                        labels = labls)) |>  
  mutate(colorCat = factor(colorCat, levels = c(labls, "No data")))

table(map_1_sf$colorCat, useNA="ifany")

nuts0_ns$colorCat <- factor("No data" , levels = c(labls, "No data"))

names(density_map_palette) <- c(labls, "No data")

# Plot the map
map_1_establishments <- ggplot() +
  geom_sf(data = countries0, fill="white", color = "black", linewidth = 0.2) +
  geom_sf(data = kosovo, fill="white", color = "darkgrey", linetype = "dashed", linewidth = 0.5) +
  geom_sf(data = nuts0, fill = "#e9e9e9", color = "black", linewidth = 0.2) +
  geom_sf(data = nuts0_ns, aes(fill = colorCat), color = "grey", linewidth = 0.2) +
  geom_sf(data = map_1_sf, aes(fill = colorCat), color = "grey" ,linewidth = 0.2) +
  geom_sf(data = nuts0, fill = NA, color = "black" ,linewidth = 0.3 ) +
  labs(fill="Number of\nestablishments\nper 100 km²") +
  theme_void() +
  coord_sf(xlim = c(-25,32), ylim = c(35, 71)) +
  scale_fill_manual(values = density_map_palette,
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
  annotation_north_arrow(style = north_arrow_orienteering(text_size = 8, text_col = "transparent" , line_col = "#1D3786", fill = c("white", "#1D3786")),  
                         location = "tr" , width = unit (0.5, "cm"),  height= unit (0.5, "cm") ) +
  annotate("text",  x = Inf,  y = Inf, label = "N", colour = "#1D3786", size = 5.5, hjust = 1.78, vjust = 2.8)

#png("figures/map_1_est.png", width = 4000, height = 3534, res=300)
#print(map_1)
#dev.off()

#figure_list[["map_1_est"]] <- map_1


# Poultry
summary(map_1_sf$d_birds)

#Check that min density is above 1
#a <- map_1_sf |>  filter (d_birds!= 0) |> summarise (min = min (d_birds))
#a$min

#breaks <- c(0,1,1000,2000,20000,100000,max(map_1_sf$d_birds, na.rm=T)+1)
breaks <- c(1,2000,20000,100000, 500000, max(map_1_sf$d_birds, na.rm=T)+1)

#labls = c('1 - 1,000','1,000 - 2,000','2,000 - 20,000','20,000 - 50,000','50,000 - 100,000','100,000 - 500,000', '> 500,000')
labls = c('1 - 2000', '2000 - 20,000', '20,000 - 100,000', '100,000 - 500,000', '> 500,000')

names(density_map_palette) <- c(labls, "No data")

map_1_sf <- map_1_sf |>
  mutate(colorCat = cut(d_birds,
                        breaks = breaks,
                        include.lowest = TRUE,
                        right = FALSE,
                        labels = labls)) |>  
  mutate(colorCat = as.character(colorCat)) |>
  mutate(colorCat = ifelse(is.na(colorCat), "No data", colorCat)) |> # if is NA, case of france, name 'No data'
  mutate(colorCat = factor(colorCat, levels = c(labls, "No data")))

table(map_1_sf$colorCat, useNA="ifany")

nuts0_ns$colorCat <- factor("No data" , levels = c(labls, "No data"))

names(density_map_palette) <- c(labls, "No data")


# Plot the map
map_1_birds <- ggplot() +
  geom_sf(data = countries0, fill="white", color = "black", linewidth = 0.2) +
  geom_sf(data = kosovo, fill="white", color = "darkgrey", linetype = "dashed", linewidth = 0.5) +
  geom_sf(data = nuts0, fill = "#e9e9e9", color = "black", linewidth = 0.2) +
  geom_sf(data = nuts0_ns, aes(fill = colorCat), color = "grey", linewidth = 0.2) +
  geom_sf(data = map_1_sf, aes(fill = colorCat), color = "grey" ,linewidth = 0.2) +
  geom_sf(data = nuts0, fill = NA, color = "black" ,linewidth = 0.3 ) +
  labs(fill="Number of domestic\nbirds per 100 km²") +
  theme_void() +
  coord_sf(xlim = c(-25,32), ylim = c(35, 71)) +
  scale_fill_manual(values = density_map_palette,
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
  annotation_north_arrow(style = north_arrow_orienteering(text_size = 8, text_col = "transparent" , line_col = "#1D3786", fill = c("white", "#1D3786")),  
                         location = "tr" , width = unit (0.5, "cm"),  height= unit (0.5, "cm") ) +
  annotate("text",  x = Inf,  y = Inf, label = "N", colour = "#1D3786", size = 5.5, hjust = 1.78, vjust = 2.8)

#png("figures/map_1_birds.png", width = 4000, height = 3534, res=300)
#print(map_1)
#dev.off()

#figure_list[["map_1_birds"]] <- map_1


map_1 <- map_1_establishments + map_1_birds + patchwork::plot_layout(ncol = 2)


png("figures/map_1.png", width = 7000, height = 3534, res=300)
print(map_1)
dev.off()

figure_list[["map_1"]] <- map_1
