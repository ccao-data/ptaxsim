# =============================================================================
# Summary tables: actual vs. counterfactual (vacant land at 25% LOA)
# (tidyverse version)
# Needs the .rds files saved by the counterfactual pipeline, plus the two agency
# files. The pipeline does not save those yet; add these lines to the end of it:
#   saveRDS(agency_actual, "counterfactual_agency_actual.rds")
#   saveRDS(agency_cf,     "counterfactual_agency_cf.rds")
# For county-wide results, run the pipeline with run_tax_codes <- NULL first.
# =============================================================================
library(bit64)       # agency EAVs are integer64; as.numeric() is wrong without this
library(tidyverse)   # needs dplyr >= 1.1.0 (for `.by`)

# as_tibble() lets this work with .rds files from either pipeline version
read_tbl <- function(path) readRDS(path) |> as_tibble()

res           <- read_tbl("counterfactual_pin_results.rds")
rates         <- read_tbl("counterfactual_taxcode_rates.rds")
vac           <- read_tbl("counterfactual_vacant_pins.rds")
agency_actual <- read_tbl("counterfactual_agency_actual.rds")
agency_cf     <- read_tbl("counterfactual_agency_cf.rds")

dir.create("summary_tables", showWarnings = FALSE)

# --- Helpers: municipality and major class -----------------------------------
save_table <- function(df, name) write_csv(df, file.path("summary_tables", name), na = "")
show_table <- function(df) print(df, n = Inf, width = Inf)

# Each tax code's municipality = the agency with minor type "MUNI"
muni <- agency_actual |>
  filter(agency_minor_type == "MUNI") |>
  summarise(muni = first(agency_name), .by = tax_code)

res <- res |>
  left_join(muni, by = "tax_code") |>
  mutate(
    muni = replace_na(muni, "NO MUNICIPALITY (UNINCORPORATED)"),
    major_class = case_match(
      str_sub(class, 1, 1),
      "1" ~ "1 Vacant land",
      "2" ~ "2 Residential",
      "3" ~ "3 Apartments",
      "5" ~ "5 Commercial/Industrial",
      .default = "Other"
    )
  ) |>
  arrange(tax_code)

res_major <- res |> filter(major_class != "Other")

summ <- function(df, by) {
  df |>
    summarise(
      n             = n(),
      median_actual = median(bill_actual),
      median_cf     = median(bill_cf),
      median_change = median(bill_cf - bill_actual),
      median_pct    = median(pct_change, na.rm = TRUE),
      total_actual  = sum(bill_actual),
      total_cf      = sum(bill_cf),
      .by = all_of(by)
    )
}

# --- 1. Vacant land: how much do AVs / EAVs change? --------------------------
vac_summary <- vac |>
  summarise(
    n_pins       = n(),
    n_in_tif     = sum(in_tif),
    total_av     = sum(as.numeric(av)),
    total_av_cf  = sum(as.numeric(av_cf)),
    total_eav    = sum(as.numeric(eav)),
    total_eav_cf = sum(as.numeric(eav_cf)),
    gain_to_base = sum(base_gain),
    gain_to_tif  = total_eav_cf - total_eav - gain_to_base
  )
cat("\n1. Vacant land AV/EAV change\n"); show_table(vac_summary)
save_table(vac_summary, "1_vacant_av_change.csv")

# --- 2. Countywide: median bills by major class ------------------------------
county_tbl <- res_major |> summ("major_class") |> arrange(major_class)
cat("\n2. Countywide median bills by major class\n"); show_table(county_tbl)
save_table(county_tbl, "2_county_by_class.csv")

# --- 3. Municipality x major class -------------------------------------------
muni_tbl <- res_major |> summ(c("muni", "major_class"))
save_table(muni_tbl, "3_muni_by_class_long.csv")

# Drop very small cells so medians are meaningful
muni_tbl_10 <- muni_tbl |> filter(n >= 10)

# Wide version
muni_wide <- muni_tbl_10 |>
  pivot_wider(
    id_cols     = muni,
    names_from  = major_class,
    values_from = c(median_actual, median_cf, median_pct),
    names_sort  = TRUE
  ) |>
  arrange(muni)
save_table(muni_wide, "3_muni_by_class_wide.csv")

# Which municipalities see the biggest impact? (vacant land bills, % change)
cat("\n3a. Municipalities: biggest median % increase for vacant land\n")
muni_tbl_10 |>
  filter(major_class == "1 Vacant land") |>
  arrange(desc(median_pct)) |>
  slice_head(n = 10) |>
  show_table()

cat("\n3b. Municipalities: biggest median % decrease for residential\n")
muni_tbl_10 |>
  filter(major_class == "2 Residential") |>
  arrange(median_pct) |>
  slice_head(n = 10) |>
  show_table()

# --- 4. Tax code rate changes (proxy for % change in non-vacant bills) -------
tc_eav <- res |>
  summarise(
    eav_total  = sum(as.numeric(eav_actual)),
    eav_vacant = sum(as.numeric(eav_actual[is_vacant])),
    .by = tax_code
  ) |>
  mutate(vacant_share = eav_vacant / eav_total)

rates2 <- rates |>
  left_join(muni, by = "tax_code") |>
  left_join(tc_eav, by = "tax_code") |>
  arrange(pct_change)
cat("\n4. Tax codes with the largest rate decreases\n")
rates2 |> slice_head(n = 10) |> show_table()
save_table(rates2, "4_taxcode_rate_change.csv")

# --- 5. Top 5 agencies by rate % change --------------------------------------
ag_a <- agency_actual |>
  distinct(agency_num, .keep_all = TRUE) |>
  transmute(
    agency_num, agency_name, agency_minor_type,
    eav = as.numeric(agency_total_eav),
    ext = as.numeric(agency_total_ext)
  )

ag_c <- agency_cf |>
  distinct(agency_num, .keep_all = TRUE) |>
  transmute(agency_num, eav_cf = as.numeric(agency_total_eav))

ag <- ag_a |>
  inner_join(ag_c, by = "agency_num") |>
  mutate(
    rate_actual = ext / eav,
    rate_cf     = ext / eav_cf,
    pct_change  = 100 * (rate_cf / rate_actual - 1)
  ) |>
  arrange(pct_change, agency_num)
cat("\n5. Top 5 agencies by rate % change\n")
ag |> slice_head(n = 5) |> show_table()
save_table(ag, "5_agency_rate_change.csv")

cat("\nTables written to ./summary_tables/\n")