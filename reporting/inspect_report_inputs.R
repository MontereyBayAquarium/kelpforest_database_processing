





recovery_path <- "/Volumes/enhydra/data/kelp_recovery/MBA_kelp_forest_database/processed/dissection/dissection_data_recovery.csv"
margin_path <- "/Volumes/enhydra/data/kelp_recovery/MBA_kelp_forest_database/processed/dissection/dissection_data_margin.csv"

recovery_dissection <- readr::read_csv(
  recovery_path,
  show_col_types = FALSE
)

margin_dissection <- readr::read_csv(
  margin_path,
  show_col_types = FALSE
)

recovery_derm <- googlesheets4::read_sheet(
  "https://docs.google.com/spreadsheets/d/1CDyHJqlKW5uRpg2Y9a7cfW5_a-5n_OkGv_RbiEKGDnA/edit?gid=344647275#gid=344647275",
  sheet = 2
) |>
  janitor::clean_names()

margin_derm <- googlesheets4::read_sheet(
  "https://docs.google.com/spreadsheets/d/17nqbsYx7L1kJ9hBbrU5GtaVjnZ1drI9uCs7adlb5x8g/edit?gid=931069509#gid=931069509",
  sheet = 2
) |>
  janitor::clean_names()

str(list(
  dimensions = dim(recovery_dissection),
  columns = names(recovery_dissection),
  first_rows = head(recovery_dissection, 3)
))

str(list(
  dimensions = dim(margin_dissection),
  columns = names(margin_dissection),
  first_rows = head(margin_dissection, 3)
))

str(list(
  dimensions = dim(recovery_derm),
  columns = names(recovery_derm),
  first_rows = head(recovery_derm, 3)
))

str(list(
  dimensions = dim(margin_derm),
  columns = names(margin_derm),
  first_rows = head(margin_derm, 3)
))
