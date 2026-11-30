##########################################
#  Table 7- Annex comparison between surveillance results and outbreaks in mammals
##########################################

n_outbreaks_wm <- wild_data |>
  filter(species_type=="Wild mammals",
         virology_result=="Positive") |>
  group_by(country_name) |>
  summarize(
            n_reports_hpai=n_distinct(sampling_event_id[pathogenicity_event=="HPAI"]),
            n_reports_h5=n_distinct(sampling_event_id[str_detect (subtype_event, "H5") ]),
            n_reports_pos_all=n_distinct(sampling_event_id))

n_outbreaks_dm <- domestic_data |>
  filter(species_type=="Domestic mammals",
         virology_result=="Positive") |>
  group_by(country_name) |>
  summarize(n_reports_hpai=n_distinct(sampling_event_id[pathogenicity_event=="HPAI"]),
            n_reports_h5=n_distinct(sampling_event_id[str_detect (subtype_event, "H5") ]),
            n_reports_pos_all=n_distinct(sampling_event_id))

n_outbreaks_m <- bind_rows(n_outbreaks_dm, n_outbreaks_wm)

sum(n_outbreaks_m$n_reports_pos_all)

n_outbreaks_adis_m <- adis_data |>
  filter(species_group=="Mammals") |>
  group_by(country_name) |>
  summarize(n_adis=n_distinct(outbreak_id))

sum(n_outbreaks_adis_m$n_adis)

data_table7 <- n_outbreaks_adis_m|>
  full_join(n_outbreaks_m, 
            by="country_name") |>
  data.frame() |>
  select(country_name, n_adis, n_reports_hpai) # delete line if we want all columns included in the table.




#Need to create table for reports the tot par are 1. Outbreaks reported to ADIS, All influenza detection reported, HPAI detections reported, A(H5) detection reported

n_outbreaks_m <- bind_rows(
  n_outbreaks_dm,
  n_outbreaks_wm) |>
  summarise(
    n_reports_hpai = sum(n_reports_hpai, na.rm = TRUE),
   # n_reports_h5 = sum(n_reports_h5, na.rm = TRUE),
    # n_reports_pos_all = sum(n_reports_pos_all, na.rm = TRUE),
    .by = country_name)

data_table7 <- n_outbreaks_adis_m |>
  full_join(n_outbreaks_m, by = "country_name") |>
  left_join(
    bind_rows(
      domestic_data, wild_data) |>
      select(country_name, country_type) |>
      filter(
        !is.na(country_name),
        !is.na(country_type)
      ) |>
      distinct(country_name, .keep_all = T),
    by = "country_name"
  )

table_7_data <- data_table7 |>
  pivot_longer(
    cols = c(
      n_adis,
    #  n_reports_pos_all,
      n_reports_hpai,
    #  n_reports_h5
    ),
    names_to = "report_type",
    values_to = "n_reports"
  )

# Adding missing categories
table_7_data_plus <- expand.grid(
  country_name = unique(data_table7$country_name),
  report_type = unique(table_7_data$report_type)
) |>
  left_join(
    data_table7 |>
      select(country_name, country_type) |>
      distinct(),
    by = "country_name"
  ) |>
  left_join(
    table_7_data |>
      select(-country_type),
    by = c("country_name", "report_type")
  )

# Adding totals
table_7_data_plus <- table_7_data_plus |>
  bind_rows(
    table_7_data_plus |>
      summarise(n_reports = sum(n_reports, na.rm = T),
                .by = c(country_name, country_type)) |>
      mutate(report_type = "Total")  
  )|>
  add_row(
    table_7_data_plus |>
      summarise(
        n_reports = sum(n_reports, na.rm = T),
        .by = report_type) |>
      mutate(
        country_type = "All",
        country_name = "Total")
  ) |>
  add_row(
    table_7_data_plus |>
      summarise(n_reports = sum(n_reports, na.rm = T)
      )|>
      mutate(country_type = "All",
             country_name = "Total",
             report_type = "Total")
  )|>
  mutate(country_type = factor(country_type, 
                               levels = c("EU", "Non-EU", "All")))


# Labels and grey-scale categories
table_7_data_plus <- table_7_data_plus |>
  mutate(
    n_combined = if_else(
      is.na(n_reports),
      "-",
      format_big_efsa(n_reports)),
    
    n_reports_cat = cut(
      n_reports,
      breaks = c(
        0, 1, 2, 5, 10, 25, 50, 100,
        500, 1000,
        max(n_reports, na.rm = TRUE) + 1
      ),
      include.lowest = TRUE,
      right = FALSE
    ),
    report_type = factor(
      report_type,
      levels = c(
        "n_adis",
       # "n_reports_pos_all",
        "n_reports_hpai",
       # "n_reports_h5",
        "Total"
      )
    )
  )

table_7 <- table_7_data_plus |>
  ggplot(
    aes(
      x = report_type,
      y = forcats::fct_rev(country_name),
      fill = n_reports_cat
    )
  ) +
  geom_tile() +
  scale_fill_grey(
    na.value = "transparent",
    start = 0.9,
    end = 0.5) +
  labs(
    x = NULL,
    y = NULL,
    fill = NULL) +
  scale_x_discrete(
    labels = c(
      "n_adis" = "Outbreaks reported\nto EFSA/WAHIS-WOAH",
    #  "n_reports_pos_all" = "All influenza\ndetections",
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
  theme_classic(base_size = 14) +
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

png("figures/table_7.png", height = 2000, width = 3000, res = 300)

print(table_7)
dev.off()

figure_list[["table_7"]] <- table_7

