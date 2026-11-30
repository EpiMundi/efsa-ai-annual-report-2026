##########################################
#  Table 6 - Annex comparison between surveillance results and outbreaks in wild birds
##########################################

n_outbreaks_wb <- wild_data |>
  filter(species_type=="Wild birds",
         virology_result=="Positive") |>
  group_by(country_name) |>
  summarize(
            n_reports_hpai=n_distinct(sampling_event_id[pathogenicity_event=="HPAI"]),
            n_reports_h5=n_distinct(sampling_event_id[str_detect (subtype_event, "H5") ]),
            n_reports_pos_all=n_distinct(sampling_event_id))

sum(n_outbreaks_wb$n_reports_pos_all)

n_outbreaks_adis_wb <- adis_data |>
  filter(species_type=="Wild birds") |>
  group_by(country_name) |>
  summarize(n_adis=n_distinct(outbreak_id))

sum(n_outbreaks_adis_wb$n_adis)

data_table6 <- n_outbreaks_adis_wb|>
  full_join(n_outbreaks_wb, 
            by="country_name") |>
  data.frame() |>
  select(country_name, n_adis, n_reports_hpai) # delete line if we want all columns included in the table.




#Need to create table for reports the tot par are 1. Outbreaks reported to ADIS, All influenza detection reported, HPAI detections reported, A(H5) detection reported
data_table6 <- n_outbreaks_adis_wb |>
  full_join(n_outbreaks_wb, by = "country_name") |>
  left_join(
    wild_data |>
      filter(species_type == "Wild birds") |>
      select(country_name, country_type) |>
      distinct(),
    by = "country_name")

table_6_data <- data_table6 |>
  pivot_longer(
    cols = c(n_adis,
             #n_reports_pos_all,
             n_reports_hpai),
             #n_reports_h5),
    names_to = "report_type",
    values_to = "n_reports")

# Adding missing categories
table_6_data_plus <- expand.grid(
  country_name = unique(data_table6$country_name),
  report_type = unique(table_6_data$report_type)) |>
  left_join(
    data_table6 |>
      select(country_name, country_type) |>
      distinct(),
    by = "country_name") |>
  left_join(
    table_6_data |>
      select(-country_type),
    by = c("country_name", "report_type"))

# Adding totals
table_6_data_plus <- table_6_data_plus |>
  bind_rows(
    table_6_data_plus |>
      summarise(n_reports = sum(n_reports, na.rm = T),
                .by = c(country_name, country_type)) |>
      mutate(report_type = "Total")  
  )|>
  add_row(
    table_6_data_plus |>
      summarise(
        n_reports = sum(n_reports, na.rm = T),
        .by = report_type) |>
      mutate(
        country_type = "All",
        country_name = "Total")
  ) |>
  add_row(
    table_6_data_plus |>
      summarise(n_reports = sum(n_reports, na.rm = T)
      )|>
      mutate(country_type = "All",
             country_name = "Total",
             report_type = "Total")
  )|>
  mutate(country_type = factor(country_type, 
                               levels = c("EU", "Non-EU", "All")))

# Labels and grey-scale categories
table_6_data_plus <- table_6_data_plus |>
  mutate(
    n_combined = if_else(
      is.na(n_reports),
      "-",
      format_big_efsa(n_reports)),
    n_reports_cat = cut(
      n_reports,
      breaks = c(0, 1, 2, 10, 50, 100, 500, 1000, max(n_reports, na.rm = T) + 1),
      include.lowest = T, right = F),
    report_type = factor(
      report_type,
      levels = c(
        "n_adis",
      #  "n_reports_pos_all",
        "n_reports_hpai",
       # "n_reports_h5",
        "Total")
    )
  )

table_6 <- table_6_data_plus |>
  ggplot(
    aes(
      x = report_type,
      y = forcats::fct_rev(country_name),
      fill = n_reports_cat)) +
  geom_tile() +
  scale_fill_grey(
    na.value = "transparent",
    start = 0.95,
    end = 0.4) +
  labs(
    x = NULL,
    y = NULL,
    fill = NULL) +
  scale_x_discrete(
    labels = c(
      "n_adis" = "Outbreaks reported\nto ADIS/WAHIS-WOAH",
     # "n_reports_pos_all" = "All influenza\ndetections",
      "n_reports_hpai" = "HPAI\ndetections",
     # "n_reports_h5" = "A(H5)\ndetections",
      "Total" = "Total"),
    position = "top") +
  geom_text(
    aes(label = n_combined),
    size = 4.5) +
  facet_grid(
    rows = vars(country_type),
    scales = "free",
    space = "free",
    switch = "y",
    labeller = labeller(
      country_type = label_wrap_gen(width = 14))) +
  theme_classic() +
  theme(
    axis.ticks = element_blank(),
    axis.line = element_blank(),
    axis.text.x = element_text(size = 14),
    axis.text.y = element_text(size = 14),
    axis.title = element_text(size = 14),
    legend.position = "none",
    strip.placement = "outside",
    strip.text.y.left = element_text(
      angle = 0,
      size = 14,
      vjust = 0.5),
    strip.text.x = element_text(size = 14))

png("figures/table_6.png",height = 3000, width = 4500,  res = 300)

print(table_6)
dev.off()

figure_list[["table_6"]] <- table_6

