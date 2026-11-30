# Lab reporting countries which did not submit domestic data 
# I.e., UA and GE (not plotted)
nuts0_ns <- nuts0[nuts0$CNTR_CODE %in% setdiff(wild_reporting_countries,domestic_reporting_countries), ] 

map_2_data <- pop_data |>
  group_by(country_name, 
           nuts_code) |>
  summarize(n_establishments=n_distinct(establishment_id)
            ) |>
  full_join(
  domestic_data |>
  filter(species_type=="Domestic birds") |>
  group_by(country_name, 
           nuts_code) |>
  summarize(n_establishments_sampled=n_distinct(establishment_id),
            n_establishments_sero=n_distinct(establishment_id[grepl("Serology", analysis_type_event)]),
            n_establishments_viro=n_distinct(establishment_id[grepl("Virology", analysis_type_event)])
            ),
  by=c("country_name","nuts_code")
  ) |>
  mutate(n_establishments_sampled=coalesce(n_establishments_sampled,0), # real zeroes = zero establishments were sampled
         n_establishments_sero=coalesce(n_establishments_sero,0),
         n_establishments_viro=coalesce(n_establishments_viro,0)
         )

summary(map_2_data$n_establishments_sampled)
summary(map_2_data$n_establishments_sero)
summary(map_2_data$n_establishments_viro)

map_2_sf <- nuts3 |>
  filter(CNTR_CODE %in% domestic_reporting_countries) |>
  left_join(map_2_data, by = c("NUTS_ID" = "nuts_code")) |>
  mutate(n_establishments=replace_when(n_establishments, 
                                       !(CNTR_CODE %in% pop_reporting_countries) ~ NA, # if country not reporting pop data, then leave NA
                                       is.na(n_establishments) ~ 0 # otherwise it's a NUTS with actually no establishments, in this case replace with 0
                                       ),
         n_establishments_sampled=case_when(
           #n_establishments==0 ~ -1, # no sampling because no establishments present
           n_establishments==0 ~ 0, # no sampling because no establishments present, but not differentiating these currently
           is.na(n_establishments_sampled) ~ 0, # no sampling reported but there are establishments
           .default = n_establishments_sampled
         ),
         n_establishments_sero=case_when(
           n_establishments==0 ~ 0, 
           is.na(n_establishments_sero) ~ 0, 
           .default = n_establishments_sero
         ),
         n_establishments_viro=case_when(
           n_establishments==0 ~ 0,
           is.na(n_establishments_viro) ~ 0, 
           .default = n_establishments_viro
         ),
         prop_establishments_sampled=case_when(
           is.na(n_establishments) ~ NA, # no population data available
           n_establishments==0 ~ -1, # no sampling because no establishments present
           #n_establishments==0 ~ 0, # no sampling because no establishments present, but not differentiating these currently
           .default = n_establishments_sampled/n_establishments
         ),
         prop_establishments_sero=case_when(
           is.na(n_establishments) ~ NA, # no population data available
           n_establishments==0 ~ 0, # no sampling because no establishments present
           .default = n_establishments_sero/n_establishments
         ),
         prop_establishments_viro=case_when(
           is.na(n_establishments) ~ NA, 
           n_establishments==0 ~ 0, 
           .default = n_establishments_viro/n_establishments
         ),
         n_establishments_sampled=n_establishments_sampled*100/areaSqkm, # calculate the sampling density
         n_establishments_sero=n_establishments_sero*100/areaSqkm,
         n_establishments_viro=n_establishments_viro*100/areaSqkm
  )

summary(map_2_sf$n_establishments_sampled) # density
summary(map_2_sf$n_establishments_sero) # density
summary(map_2_sf$n_establishments_viro) # density
summary(map_2_sf$n_establishments) # actual number

# Issue with a small number of NUTS where more sampling than establishments present. Fix manually
summary(map_2_sf$prop_establishments_sampled) 
summary(map_2_sf$prop_establishments_sero)
summary(map_2_sf$prop_establishments_viro) 

map_2_sf <- map_2_sf |>
  mutate(
    prop_establishments_sampled=replace_when(prop_establishments_sampled, prop_establishments_sampled>1 ~ 1),
    prop_establishments_sero=replace_when(prop_establishments_sero,prop_establishments_sero>1 ~ 1),
    prop_establishments_viro=replace_when(prop_establishments_viro,prop_establishments_viro>1 ~ 1)
         )

summary(map_2_sf$prop_establishments_sampled) 
summary(map_2_sf$prop_establishments_sero)
summary(map_2_sf$prop_establishments_viro) 

################################################
# Number of establishments sampled - common scale
all_max =ceiling(max(map_2_sf$n_establishments_sampled, na.rm=T))
summary(map_2_sf$n_establishments_sampled)
breaks <- c(-1,0,0.05,0.1,0.5,1,all_max)
labls = c('No sampling','< 0.05','0.05 - 0.1','0.1 - 0.5','0.5 - 1',paste0('1 - ',all_max))
names(sampling_map_palette) <- c(labls, "No data")
names(sampling_map_palette_sero) <- c(labls, "No data")
names(sampling_map_palette_viro) <- c(labls, "No data")

# Number of establishments sampled - all
map_2_sf <- map_2_sf |>
  mutate(colorCat = cut(n_establishments_sampled,
                        breaks = breaks,
                        include.lowest = TRUE,
                        right = TRUE,
                        labels = labls),
         colorCat = factor(colorCat, levels = c(labls, "No data")),
         col_label = "All sampling events",
         row_label = "Number of establishments sampled")

table(map_2_sf$colorCat, useNA="ifany")

nuts0_ns$colorCat <- factor("No data" , levels = c(labls, "No data"))
nuts0_ns$col_label <- "All sampling events"
nuts0_ns$row_label <- "Number of establishments sampled"

# Plot the map
map_2_n_all <- ggplot() +
  geom_sf(data = countries0, fill="white", color = "black", linewidth = 0.2) +
  geom_sf(data = kosovo, fill="white", color = "darkgrey", linetype = "dashed", linewidth = 0.5) +
  geom_sf(data = nuts0, fill = "#e9e9e9", color = "black", linewidth = 0.2) +
  geom_sf(data = nuts0_ns, aes(fill = colorCat), color = "grey", linewidth = 0.2) +
  geom_sf(data = map_2_sf, aes(fill = colorCat), color = "grey" ,linewidth = 0.2) +
  geom_sf(data = nuts0, fill = NA, color = "black" ,linewidth = 0.3 ) +
  labs(fill="Number of\nestablishments\nsampled per 100 km²") +
  theme_void() +
  facet_grid(row_label ~ col_label, switch = "y")+ 
  coord_sf(xlim = c(-25,32), ylim = c(35, 71)) +
  scale_fill_manual(values = sampling_map_palette) +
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

#png("figures/map_2_n_all.png", width = 4000, height = 3534, res=300)
#print(map_2)
#dev.off()

#figure_list[["map_2_n_all"]] <- map_2

# Number of establishments sampled - serology
map_2_sf <- map_2_sf |>
  mutate(colorCat = cut(n_establishments_sero,
                        breaks = breaks,
                        include.lowest = TRUE,
                        right = TRUE,
                        labels = labls),
         colorCat = factor(colorCat, levels = c(labls, "No data")),
         col_label = "Serology")
         

table(map_2_sf$colorCat, useNA="ifany")

nuts0_ns$colorCat <- factor("No data" , levels = c(labls, "No data"))
nuts0_ns$col_label <- "Serology"

# Plot the map
map_2_n_sero <- ggplot() +
  geom_sf(data = countries0, fill="white", color = "black", linewidth = 0.2) +
  geom_sf(data = kosovo, fill="white", color = "darkgrey", linetype = "dashed", linewidth = 0.5) +
  geom_sf(data = nuts0, fill = "#e9e9e9", color = "black", linewidth = 0.2) +
  geom_sf(data = nuts0_ns, aes(fill = colorCat), color = "grey", linewidth = 0.2) +
  geom_sf(data = map_2_sf, aes(fill = colorCat), color = "grey" ,linewidth = 0.2) +
  geom_sf(data = nuts0, fill = NA, color = "black" ,linewidth = 0.3 ) +
  labs(fill="Number of\nestablishments\nsampled per 100 km²") +
  theme_void() +
  facet_grid(. ~ col_label) +
  coord_sf(xlim = c(-25,32), ylim = c(35, 71)) +
  scale_fill_manual(values = sampling_map_palette_sero) +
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

#png("figures/map_2_n_sero.png", width = 4000, height = 3534, res=300)
#print(map_2)
#dev.off()

#figure_list[["map_2_n_sero"]] <- map_2

# Number of establishments sampled - virology
map_2_sf <- map_2_sf |>
  mutate(colorCat = cut(n_establishments_viro,
                        breaks = breaks,
                        include.lowest = TRUE,
                        right = TRUE,
                        labels = labls),
         colorCat = factor(colorCat, levels = c(labls, "No data")),
         col_label = "Virology")

table(map_2_sf$colorCat, useNA="ifany")

nuts0_ns$colorCat <- factor("No data" , levels = c(labls, "No data"))
nuts0_ns$col_label <- "Virology"

# Plot the map
map_2_n_viro <- ggplot() +
  geom_sf(data = countries0, fill="white", color = "black", linewidth = 0.2) +
  geom_sf(data = kosovo, fill="white", color = "darkgrey", linetype = "dashed", linewidth = 0.5) +
  geom_sf(data = nuts0, fill = "#e9e9e9", color = "black", linewidth = 0.2) +
  geom_sf(data = nuts0_ns, aes(fill = colorCat), color = "grey", linewidth = 0.2) +
  geom_sf(data = map_2_sf, aes(fill = colorCat), color = "grey" ,linewidth = 0.2) +
  geom_sf(data = nuts0, fill = NA, color = "black" ,linewidth = 0.3 ) +
  labs(fill="Number of\nestablishments\nsampled per 100 km²") +
  theme_void() +
  facet_grid(. ~ col_label) +
  coord_sf(xlim = c(-25,32), ylim = c(35, 71)) +
  scale_fill_manual(values = sampling_map_palette_viro) +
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

#png("figures/map_2_n_viro.png", width = 4000, height = 3534, res=300)
#print(map_2)
#dev.off()

#figure_list[["map_2_n_viro"]] <- map_2

################################################
# Proportion of establishments sampled - common scale
summary(map_2_sf$prop_establishments_sampled, useNA="ifany")
#breaks <- c(-1,0,0.01,0.02,0.05,0.1,1)
breaks <- c(-1,0,0.01,0.02,0.05,0.1,1)
#labls = c('No sampling','< 0.005','0.005 - 0.01','0.01 - 0.02','0.02 - 0.05','0.05 - 0.1','0.1 - 1')
labls = c('No sampling','< 0.01','0.01 - 0.02','0.02 - 0.05','0.05 - 0.1','0.1 - 1')

names(sampling_map_palette) <- c(labls, "No data")
names(sampling_map_palette_sero) <- c(labls, "No data")
names(sampling_map_palette_viro) <- c(labls, "No data")

# Proportion of establishments sampled - all
map_2_sf <- map_2_sf |>
  mutate(colorCat = cut(prop_establishments_sampled,
                        breaks = breaks,
                        include.lowest = TRUE,
                        right = TRUE,
                        labels = labls),
         # Here, "no data" = no population data to calculate the proportion for a given NUTS
         colorCat=coalesce(colorCat, "No data"),
         colorCat = factor(colorCat, levels = c(labls, "No data")),
         row_label = "Proportion of establishments sampled")  

table(map_2_sf$colorCat, useNA="ifany")

nuts0_ns$colorCat <- factor("No data" , levels = c(labls, "No data"))
nuts0_ns$row_label <- "Proportion of establishments sampled"

# Plot the map
map_2_prop_all <- ggplot() +
  geom_sf(data = countries0, fill="white", color = "black", linewidth = 0.2) +
  geom_sf(data = kosovo, fill="white", color = "darkgrey", linetype = "dashed", linewidth = 0.5) +
  geom_sf(data = nuts0, fill = "#e9e9e9", color = "black", linewidth = 0.2) +
  geom_sf(data = nuts0_ns, aes(fill = colorCat), color = "grey", linewidth = 0.2) +
  geom_sf(data = map_2_sf, aes(fill = colorCat), color = "grey" ,linewidth = 0.2) +
  geom_sf(data = nuts0, fill = NA, color = "black" ,linewidth = 0.3 ) +
  labs(fill="Proportion of\nestablishments\nsampled per 100 km²") +
  theme_void() +
  facet_grid(row_label ~ ., switch = "y") +
  coord_sf(xlim = c(-25,32), ylim = c(35, 71)) +
  scale_fill_manual(values = sampling_map_palette) +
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

#png("figures/map_2_prop_all.png", width = 4000, height = 3534, res=300)
#print(map_2)
#dev.off()

#figure_list[["map_2_prop_all"]] <- map_2


# Proportion of establishments sampled - serology
map_2_sf <- map_2_sf |>
  mutate(colorCat = cut(prop_establishments_sero,
                        breaks = breaks,
                        include.lowest = TRUE,
                        right = TRUE,
                        labels = labls),
         # Here, "no data" = no population data to calculate the proportion for a given NUTS
         colorCat=coalesce(colorCat, "No data"),
         colorCat = factor(colorCat, levels = c(labls, "No data")),
         row_label = "Proportion of establishment sampled")  

table(map_2_sf$colorCat, useNA="ifany")

nuts0_ns$colorCat <- factor("No data" , levels = c(labls, "No data"))
nuts0_ns$row_label <- "Proportion of establishment sampled"

# Plot the map
map_2_prop_sero <- ggplot() +
  geom_sf(data = countries0, fill="white", color = "black", linewidth = 0.2) +
  geom_sf(data = kosovo, fill="white", color = "darkgrey", linetype = "dashed", linewidth = 0.5) +
  geom_sf(data = nuts0, fill = "#e9e9e9", color = "black", linewidth = 0.2) +
  geom_sf(data = nuts0_ns, aes(fill = colorCat), color = "grey", linewidth = 0.2) +
  geom_sf(data = map_2_sf, aes(fill = colorCat), color = "grey" ,linewidth = 0.2) +
  geom_sf(data = nuts0, fill = NA, color = "black" ,linewidth = 0.3 ) +
  labs(fill="Proportion of\nestablishments\nsampled per 100 km²") +
  theme_void() +
  coord_sf(xlim = c(-25,32), ylim = c(35, 71)) +
  scale_fill_manual(values = sampling_map_palette_sero) +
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

#png("figures/map_2_prop_sero.png", width = 4000, height = 3534, res=300)
#print(map_2)
#dev.off()

#figure_list[["map_2_prop_sero"]] <- map_2

# Proportion of establishments sampled - all
map_2_sf <- map_2_sf |>
  mutate(colorCat = cut(prop_establishments_viro,
                        breaks = breaks,
                        include.lowest = TRUE,
                        right = TRUE,
                        labels = labls),
         # Here, "no data" = no population data to calculate the proportion for a given NUTS
         colorCat=coalesce(colorCat, "No data"),
         colorCat = factor(colorCat, levels = c(labls, "No data"))
  ) 

table(map_2_sf$colorCat, useNA="ifany")

nuts0_ns$colorCat <- factor("No data" , levels = c(labls, "No data"))

# Plot the map
map_2_prop_viro <- ggplot() +
  geom_sf(data = countries0, fill="white", color = "black", linewidth = 0.2) +
  geom_sf(data = kosovo, fill="white", color = "darkgrey", linetype = "dashed", linewidth = 0.5) +
  geom_sf(data = nuts0, fill = "#e9e9e9", color = "black", linewidth = 0.2) +
  geom_sf(data = nuts0_ns, aes(fill = colorCat), color = "grey", linewidth = 0.2) +
  geom_sf(data = map_2_sf, aes(fill = colorCat), color = "grey" ,linewidth = 0.2) +
  geom_sf(data = nuts0, fill = NA, color = "black" ,linewidth = 0.3 ) +
  labs(fill="Proportion of\nestablishments\nsampled per 100 km²") +
  theme_void() +
  coord_sf(xlim = c(-25,32), ylim = c(35, 71)) +
  scale_fill_manual(values = sampling_map_palette_viro) +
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

#png("figures/map_2_prop_viro.png", width = 4000, height = 3534, res=300)
#print(map_2)
#dev.off()

#figure_list[["map_2_prop_viro"]] <- map_2



map_2 <- map_2_n_all + map_2_n_sero + map_2_n_viro + 
  map_2_prop_all + map_2_prop_sero + map_2_prop_viro +  
  patchwork::plot_layout(ncol = 3) & 
  theme(
    legend.text = element_text(size = 9),       # Shrink legend font (was 12)
    legend.title = element_text(size = 9),      # Shrink title font (was 12)
    legend.key.size = unit(0.4, "cm"),          # Shrink the color boxes (was 0.8)
    legend.box.margin = margin(2, 2, 2, 2),      # Tighten the legend box padding
    strip.background = element_rect(fill = "white", color = "black", linewidth = 0.6),
    # For the top headers (t = top, b = bottom padding)
    strip.text.x = element_text(face = "bold", size = 11, family = "sans", color = "black",
                              margin = margin(t = 6, b = 6, r = 4, l = 4, unit = "pt")),
    
    # For the left vertical headers (l = left, r = right padding to make it wider)
    strip.text.y.left = element_text(angle = 90, face = "bold", size = 11, family = "sans", color = "black",
                                     margin = margin(t = 4, b = 4, r = 6, l = 6, unit = "pt"))
  )

png("figures/map_2.png", width = 7800, height = 5200, res = 300)
print(map_2)
dev.off()

figure_list[["map_2"]] <- map_2

