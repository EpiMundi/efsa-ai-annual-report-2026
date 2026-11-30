normalize <- function(x){
  return((x- min(x, na.rm = T)) /(max(x, na.rm = T)-min(x, na.rm = T)))
}

table_2_data <- domestic_data |> 
  filter(species_type=="Domestic birds") |>
  mutate(poultry_category_event = recode(poultry_category_event, 
                                         "Mixed"               = "Others<sup>a</sup>", 
                                         "Other"               = "Others<sup>a</sup>"),
         # Convert space/parenthesis dividers into clean HTML line breaks
         poultry_category_event = factor(poultry_category_event, 
                                         levels = levels_factor_poultry_group, 
                                         labels = levels_factor_poultry_group_markdown)
  ) |>
  summarize(
    .by=c(country_name,
           country_type,
           poultry_category_event
           ),
    n_birds=sum(n_animals_sampled),
    n_events=n_distinct(sampling_event_id)
  )

sum(table_2_data$n_events) == as.numeric(
  domestic_data |> 
  filter(species_type=="Domestic birds") |>
  summarize(n_events=n_distinct(sampling_event_id))
)

# this will have to be used due to the element markdown.
clean_poultry_levels <- unique(levels_factor_poultry_group_markdown)

# Adding the missing categories for the table
table_2_data_plus <- expand.grid(
  country_name=unique(table_2_data$country_name), 
  poultry_category_event=clean_poultry_levels) |> 
  left_join(table_2_data |> 
              select(country_name, country_type) |>
              unique(),
            by="country_name"
  ) |>
  left_join(table_2_data  |> 
              select(-country_type),
            by=c("country_name","poultry_category_event")
            )


table_2_data_plus <- table_2_data_plus |>
  bind_rows(
    table_2_data_plus |>
      summarize(
        .by=c(country_name, country_type),
        n_events=sum(n_events, na.rm = T),
        n_birds=sum(n_birds, na.rm = T)) |>
      mutate(poultry_category_event="Total")
  ) |>
  add_row(
    table_2_data_plus |>
      summarize(.by=poultry_category_event,
                n_events=sum(n_events, na.rm = T),
                n_birds=sum(n_birds, na.rm = T)) |>
      mutate(country_type="All", country_name="Total")
  ) |>
  add_row(
    table_2_data_plus |>
      summarize(n_events=sum(n_events, na.rm = T),
                n_birds=sum(n_birds, na.rm = T)) |>
      mutate(country_type="All", country_name="Total", poultry_category_event="Total")
  )  |>
  mutate(
    country_type = factor(country_type, levels=c("EU","Non-EU","All")), 
    poultry_category_event = factor(poultry_category_event, levels = c(clean_poultry_levels, "Total"))
  )


# Label and variable for formatting
table_2_data_plus <- table_2_data_plus |>
  mutate(
    n_combined = paste0(format_big_efsa(n_events), " (", format_big_efsa(n_birds), ")"),
    n_combined = replace_when(n_combined, is.na(n_events) ~ "-")
  )

# data to wide format
table_2_data_wide <- table_2_data_plus |> 
  select(country_type, country_name, poultry_category_event, n_combined) |>
  arrange(poultry_category_event) |>
  mutate(
    country_name = as.character(country_name), # Convert to character to allow "Total"
    poultry_category_event = as.character(poultry_category_event),
    n_combined = as.character(n_combined)
  ) |>
  pivot_wider(names_from = "poultry_category_event", values_from = "n_combined", values_fill = "-") |>
  mutate(country_type = factor(country_type, levels = c("EU", "Non-EU", "All"))) |>
  arrange(country_type, country_name) |>
  mutate(country_name = ifelse(country_type == "All", "Total", country_name)) |>
  mutate_at(vars(!matches("country")), ~replace(., is.na(.), "-")) |>
  mutate(across(!matches("country"), ~str_replace(., " \\(", "\n(")))
  
names(table_2_data_wide) <- names(table_2_data_wide) |> 
  stringr::str_remove_all("<sup>.*?</sup>") |> 
  stringr::str_replace_all("<br>", " ")

total_row_idx <- which(table_2_data_wide$country_name == "Total")

all_cols_t2 <- names(table_2_data_wide)
dynamic_cols_t2 <- setdiff(all_cols_t2, c("country_type", "country_name"))
width_per_dynamic_col_t2 <- 9.3 / length(dynamic_cols_t2)


# flextable matching Table 1 styling
table_2 <- table_2_data_wide |>
  flextable() |>
  set_header_labels(country_type = "Group",
                    country_name = "Country",
                    Total = "Total") |>
  # Apply superscript via flextable instead of raw HTML strings
  compose(j = "Others", part = "header", 
          value = as_paragraph("Others", as_sup("a"))) |>
  merge_v(j = "country_type") |>
  theme_zebra() |>
  bg(j = 1, bg = "transparent") |>
  bold(j = c(1,2),  part = "body") |>
  italic(i = ~ country_name == "Total",  part = "body") |>
  italic(j = "Total", part = "body") |>
  italic(j = "Total", part = "header") |>
  
  align(align = "center") |>
  align(j = "country_name", align = "left", part = "all") |>
  valign(valign = "center", part = "all") |>
  fontsize(size = 6.5, part = "body") |>
  fontsize(size = 7, part = "header") |>
  
  padding(
    padding.top = 2,
    padding.bottom = 2,
    padding.left = 1,
    padding.right = 1,
    part = "all") |>
  
  height_all(height = 0.3, unit = "in", part = "body") |>
  height_all(height = 0.45, unit = "in", part = "header") |>
  
  width(j = "country_type", width = 0.45) |>
  width(j = "country_name", width = 0.75) |>
  width(j = dynamic_cols_t2, width = width_per_dynamic_col_t2) |> 
  
  set_table_properties(layout = "fixed")


save_as_image(table_2, path = "figures/table_2.png")
figure_list[["table_2"]] <- table_2


