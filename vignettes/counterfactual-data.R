# =============================================================================
# Vacant land LOA counterfactual (PTAXSIM) - start to finish (tidyverse version)
# Run top to bottom. Each section prints something you can sanity-check.
# =============================================================================
library(ptaxsim)
library(DBI)
library(bit64)
library(tidyverse)   # needs dplyr >= 1.1.0 (for `.by`); data.table is called via `::`

# --- 0. Parameters (the only things you should need to change) ---------------
tax_year                  <- 2024
counterfactual_class_list <- c("100", "190")
counterfactual_LOA_change <- 0.25 / 0.10          # = 2.5

# Quick test mode: set to a few tax codes (e.g. c("72082", "73105")) to only
# calculate bills for those. Set to NULL to run every PIN in Cook County.
# (Agency totals below always use ALL vacant PINs, so results stay correct.)
run_tax_codes <- c("72082", "73105")

chunk_size <- 25000   # PINs per tax_bill() call

ptaxsim_db_conn <- DBI::dbConnect(RSQLite::SQLite(), "./ptaxsim-2025.0.0.db")

# tax_bill() only accepts data.tables with the same keys the lookup_*()
# functions set, so tibbles are converted back with this just before the call.
to_keyed_dt <- function(df, key) data.table::as.data.table(df, key = key)

agency_key  <- c("year", "tax_code", "agency_num")
pin_key     <- c("year", "pin")
pin_tif_key <- c("year", "pin", "agency_num")

# --- 1. Vacant PINs: actual EAV, TIF frozen EAV, counterfactual EAV ----------
pins_all <- tbl(ptaxsim_db_conn, "pin") |>
  filter(year == !!tax_year) |>
  select(pin, class, tax_code_num, tax_bill_total) |>
  collect() |>
  mutate(tax_code = as.character(tax_code_num))

vac <- pins_all |>
  filter(class %in% counterfactual_class_list) |>
  select(pin, class, tax_code)
cat("Vacant PINs:", nrow(vac), "\n")

vac <- vac |>
  inner_join(
    lookup_pin(tax_year, vac$pin) |> as_tibble() |> select(pin, av, eav),
    by = "pin"
  )

# Frozen (base) EAV for PINs inside a TIF
tif_pin <- tbl(ptaxsim_db_conn, "pin_tif_distribution") |>
  filter(year == !!tax_year) |>
  select(pin, pin_frozen_eav) |>
  collect() |>
  filter(pin %in% vac$pin)

if (anyDuplicated(tif_pin$pin)) {
  warning("Some vacant PINs have more than one TIF row; check how to handle these.")
  tif_pin <- tif_pin |>
    summarise(pin_frozen_eav = max(pin_frozen_eav), .by = pin)
}

k <- counterfactual_LOA_change

vac <- vac |>
  left_join(tif_pin, by = "pin") |>
  mutate(
    in_tif = !is.na(pin_frozen_eav),
    av_cf  = as.integer(round(av  * k)),
    eav_cf = as.integer(round(eav * k)),

    # Gained EAV that goes into the agency tax BASE:
    #   non-TIF PIN: all of it
    #   TIF PIN:     only the part that stays below the frozen EAV (the rest is increment)
    base_old  = if_else(in_tif, pmin(eav,    pin_frozen_eav), as.numeric(eav)),
    base_new  = if_else(in_tif, pmin(eav_cf, pin_frozen_eav), as.numeric(eav_cf)),
    base_gain = base_new - base_old,

    # Share of each PIN's EAV above the frozen base (what goes to the TIF)
    tif_share_old = if_else(in_tif & eav    > 0, (eav    - base_old) / eav,    0),
    tif_share_cf  = if_else(in_tif & eav_cf > 0, (eav_cf - base_new) / eav_cf, 0)
  ) |>
  arrange(pin)

cat("Vacant PINs in a TIF:", sum(vac$in_tif), "\n")
cat("Total gained EAV:", format(sum(vac$eav_cf - vac$eav), big.mark = ","), "\n")
cat("  of which added to agency bases:", format(sum(vac$base_gain), big.mark = ","), "\n")

# Check that my TIF share formula matches PTAXSIM's tif_share for a sample
tif_sample <- vac |> filter(in_tif) |> slice_head(n = 500) |> pull(pin)

chk_tif <- lookup_pin_tif(tax_year, tif_sample) |>
  as_tibble() |>
  summarise(tif_share = sum(tif_share), .by = pin) |>
  inner_join(vac |> select(pin, tif_share_old), by = "pin")
cat("Max |tif_share - my formula|:", max(abs(chk_tif$tif_share - chk_tif$tif_share_old)), "\n")

# --- 2. Counterfactual agency data (county-wide) -----------------------------
all_tc <- unique(pins_all$tax_code)

agency_actual <- lookup_agency(tax_year, all_tc) |> as_tibble()

gain_tc <- vac |> summarise(tc_gain = sum(base_gain), .by = tax_code)

agency_cf <- agency_actual |>
  left_join(gain_tc, by = "tax_code") |>
  mutate(tc_gain = replace_na(tc_gain, 0)) |>
  mutate(agency_gain = sum(tc_gain), .by = agency_num) |>
  mutate(
    agency_total_eav = bit64::as.integer64(round(as.numeric(agency_total_eav) + agency_gain))
  ) |>
  select(all_of(names(agency_actual)))

# Tax code rates: sum of agency levy / agency EAV. Levies stay the same.
rate_fun <- function(agency_df) {
  agency_df |>
    summarise(
      tax_rate = sum(as.numeric(agency_total_ext) / as.numeric(agency_total_eav)),
      .by = tax_code
    )
}

rates <- inner_join(
  rate_fun(agency_actual), rate_fun(agency_cf),
  by = "tax_code", suffix = c("_actual", "_cf")
) |>
  mutate(pct_change = 100 * (tax_rate_cf / tax_rate_actual - 1)) |>
  arrange(tax_code)
cat("\nTax code rate % change (summary):\n"); print(summary(rates$pct_change))

# --- 3. Bills: actual vs. counterfactual -------------------------------------
pins_to_run <- if (is.null(run_tax_codes)) {
  pins_all$pin
} else {
  pins_all |> filter(tax_code %in% run_tax_codes) |> pull(pin)
}
chunks <- split(pins_to_run, ceiling(seq_along(pins_to_run) / chunk_size))
cat("\nCalculating bills for", length(pins_to_run), "PINs in", length(chunks), "chunk(s)\n")

# Keyed data.table versions for tax_bill() (converted once, outside the loop)
agency_actual_dt <- to_keyed_dt(agency_actual, agency_key)
agency_cf_dt     <- to_keyed_dt(agency_cf,     agency_key)

# Counterfactual replacement values: only vacant PINs change
vac_pin_updates <- vac |> select(pin, av = av_cf, eav = eav_cf)
vac_tif_updates <- vac |> select(pin, tif_share = tif_share_cf)

run_chunk <- function(p, i) {
  pin_a     <- lookup_pin(tax_year, p)
  pin_tif_a <- lookup_pin_tif(tax_year, p)

  pin_c <- pin_a |>
    as_tibble() |>
    rows_update(vac_pin_updates, by = "pin", unmatched = "ignore") |>
    to_keyed_dt(pin_key)

  pin_tif_c <- pin_tif_a |>
    as_tibble() |>
    rows_update(vac_tif_updates, by = "pin", unmatched = "ignore") |>
    to_keyed_dt(pin_tif_key)

  bill_a <- tax_bill(tax_year, p, agency_dt = agency_actual_dt, pin_dt = pin_a, pin_tif_dt = pin_tif_a)
  bill_c <- tax_bill(tax_year, p, agency_dt = agency_cf_dt,     pin_dt = pin_c, pin_tif_dt = pin_tif_c)

  # Collapse to one row per PIN
  actual <- bill_a |>
    as_tibble() |>
    summarise(bill_actual = sum(final_tax), eav_actual = max(eav), .by = c(pin, class, tax_code))
  cf <- bill_c |>
    as_tibble() |>
    summarise(bill_cf = sum(final_tax), eav_cf = max(eav), .by = pin)

  cat("  chunk", i, "of", length(chunks), "done\n")
  inner_join(actual, cf, by = "pin")
}

res <- chunks |>
  unname() |>
  imap(run_chunk) |>
  list_rbind() |>
  mutate(
    pct_change = if_else(bill_actual > 0, 100 * (bill_cf / bill_actual - 1), NA_real_),
    is_vacant  = class %in% counterfactual_class_list
  )

# --- 4. Sanity checks --------------------------------------------------------
# (a) Baseline: actual bills should match the stored totals
chk <- res |> inner_join(pins_all |> select(pin, tax_bill_total), by = "pin")
cat("\nBaseline check (bill_actual - tax_bill_total):\n")
print(summary(chk$bill_actual - chk$tax_bill_total))

# (b) Vacant PINs should rise; everyone else should fall slightly
cat("\nMedian % change in bill, vacant vs. non-vacant:\n")
res |>
  summarise(n = n(), median_pct = median(pct_change, na.rm = TRUE), .by = is_vacant) |>
  print()

# --- 5. Save -----------------------------------------------------------------
saveRDS(res,   "counterfactual_pin_results.rds")
saveRDS(rates, "counterfactual_taxcode_rates.rds")
saveRDS(vac,   "counterfactual_vacant_pins.rds")
cat("\nSaved results.\n")