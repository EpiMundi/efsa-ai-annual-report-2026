
table_1_data <- 
  pop_data |>
  mutate(poultry_category_establishment = recode(poultry_category_establishment, "Other" = "Others")) |>
  summarize(.by=c(country_name, country_type, poultry_category_establishment),
            n_establishments=n_distinct(establishment_id),
            n_birds=sum(n_animals_present)) |>
  bind_rows(
    pop_data |>
      mutate(poultry_category_establishment = recode(poultry_category_establishment,"Other" = "Others")) |>
      summarize(.by=c(country_name, country_type),
                n_establishments=n_distinct(establishment_id),
                n_birds=sum(n_animals_present)) |>
      mutate(poultry_category_establishment="Z_Total")
    ) |>
  add_row(
    pop_data |>
      mutate(poultry_category_establishment = recode(poultry_category_establishment,"Other" = "Others")) |>
      summarize(.by=poultry_category_establishment,
                n_establishments=n_distinct(establishment_id),
                n_birds=sum(n_animals_present)) |>
      mutate(country_type="All", country_name="Total")
    ) |>
  add_row(
    pop_data |>
      mutate(poultry_category_establishment = recode(poultry_category_establishment,"Other" = "Others")) |>
      summarize(n_establishments=n_distinct(establishment_id),
                n_birds=sum(n_animals_present)) |>
      mutate(country_type="All", country_name="Total", poultry_category_establishment="Z_Total")
    ) |>
  mutate(n_combined=paste0(format_big_efsa(n_establishments), " (", format_big_efsa(n_birds), ")")) |> 
  mutate(n_combined = str_replace(n_combined, fixed("(0)"), "(No data)"))

table_1_data <- table_1_data |> 
  select(country_type, country_name, poultry_category_establishment , n_combined) |>
  mutate(poultry_category_establishment = factor( poultry_category_establishment, levels = c(levels_factor_poultry_group,"Mixed", "Others", "Z_Total"))
         ) |>
  arrange(poultry_category_establishment) |>
  mutate(
    poultry_category_establishment = as.character(poultry_category_establishment),
    n_combined = as.character(n_combined)
  ) |>
  pivot_wider(names_from="poultry_category_establishment", values_from="n_combined",values_fill="-") |>
  # bind_rows(
  #   wild_data |>
  #     filter(country_code %in% setdiff(data_reporting_countries, pop_reporting_countries)) |>
  #     select(country_name, country_type) |>
  #     unique() 
  # ) |>
  mutate(country_type=factor(country_type, levels=c("EU","Non-EU","All"))) |>
  arrange(country_type,country_name) |>
  mutate_at(vars(!matches("country")),~replace(., is.na(.), "-")) |>
  mutate(across(!matches("country"), ~str_replace(., " \\(", "\n("))) 
  
all_cols <- names(table_1_data)
dynamic_cols <- setdiff(all_cols, c("country_type", "country_name"))

width_per_dynamic_col <- 9.3 / length(dynamic_cols)

table_1 <- table_1_data |>
  flextable() |>
  set_header_labels(country_type = "Group",
                    country_name = "Country",
                    Z_Total = "Total") |>
  compose(j = "Mixed", part = "header", 
          value = as_paragraph("Mixed", as_sup("a"))) |>
  compose(j = "Others", part = "header", 
          value = as_paragraph("Others", as_sup("b"))) |>
  merge_v(j="country_type") |>
  theme_zebra() |>
  bg(j = 1, bg ="transparent") |>
  bold(j = c(1,2),  part = "body") |>
  italic(i = ~ country_name == "Total",  part = "body") |>
  italic(j = "Z_Total",  part = "all") |>
  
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
  width(j = dynamic_cols, width = width_per_dynamic_col) |> # Forces text wrapping on categories

  set_table_properties(layout = "fixed")


save_as_image(table_1, path = "figures/table_1.png")
figure_list[["table_1"]] <- table_1


# # Latest census available by country for information (to report in a footnote)
# table_1_notes <- pop_data |>
#   select(country_name, census_year) |>
#   unique() |>
#   flextable() |>
#   set_header_labels(country_name = "Country",
#                   census_year = "Latest census date available")
# 
# save_as_image(table_1_notes, path = "figures/table_1_notes.png")
# figure_list[["table_1_notes"]] <- table_1_notes
