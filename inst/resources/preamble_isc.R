# Extended pre-calculated quantities for ISC / international stock assessments
# Safely computes multi-year recent averages and dynamic B0 / target reference points
# alongside standard `preamble.R` quantities when `output` is loaded.

recent_yrs_n <- if (exists("f_avg_yrs") && !is.null(f_avg_yrs) && !is.na(suppressWarnings(as.numeric(f_avg_yrs)))) as.numeric(f_avg_yrs) else 3
dyn_b0_yrs_n <- if (exists("dyn_b0_yrs") && !is.null(dyn_b0_yrs) && !is.na(suppressWarnings(as.numeric(dyn_b0_yrs)))) as.numeric(dyn_b0_yrs) else 20
btgt_frac_val <- if (exists("btgt_frac") && !is.null(btgt_frac) && !is.na(suppressWarnings(as.numeric(btgt_frac)))) as.numeric(btgt_frac) else 0.20

if (!exists("start_year") || length(start_year) == 0 || !is.finite(start_year)) {
  start_year <- output |>
    dplyr::filter(tolower(era) == "time", !is.na(year)) |>
    dplyr::summarise(min_year = min(as.numeric(year), na.rm = TRUE)) |>
    dplyr::pull(min_year)
}
if (!exists("end_year") || length(end_year) == 0 || !is.finite(end_year)) {
  end_year <- output |>
    dplyr::filter(tolower(era) == "time", !is.na(year)) |>
    dplyr::summarise(max_year = max(as.numeric(year), na.rm = TRUE)) |>
    dplyr::pull(max_year)
}

recent_year_vec <- if (length(end_year) == 1 && is.finite(end_year)) seq(end_year - recent_yrs_n + 1, end_year) else numeric(0)

# Multi-year recent average fishing mortality
F_recent <- output2 |>
  dplyr::filter(label == "fishing_mortality", year %in% recent_year_vec) |>
  dplyr::summarise(val = mean(estimate, na.rm = TRUE)) |>
  dplyr::pull(val)

# Multi-year recent average spawning biomass
SB_recent <- output2 |>
  dplyr::filter(grepl("spawning_biomass$", label), year %in% recent_year_vec) |>
  dplyr::summarise(val = mean(estimate, na.rm = TRUE)) |>
  dplyr::pull(val)

# Multi-year recent average total catch
catch_recent <- output |>
  dplyr::filter(grepl("^catch$", label), year %in% recent_year_vec) |>
  dplyr::group_by(year) |>
  dplyr::summarise(yr_catch = sum(estimate, na.rm = TRUE), .groups = "drop") |>
  dplyr::summarise(val = mean(yr_catch, na.rm = TRUE)) |>
  dplyr::pull(val)

# Historical annual catch summary (min, max, mean)
annual_catch_ts <- output |>
  dplyr::filter(grepl("^catch$", label), year >= start_year, year <= end_year) |>
  dplyr::group_by(year) |>
  dplyr::summarise(catch_mt = sum(estimate, na.rm = TRUE), .groups = "drop")

catch_mean_hist <- if (nrow(annual_catch_ts) > 0) mean(annual_catch_ts$catch_mt, na.rm = TRUE) else NA_real_
catch_min_hist <- if (nrow(annual_catch_ts) > 0) min(annual_catch_ts$catch_mt, na.rm = TRUE) else NA_real_
catch_max_hist <- if (nrow(annual_catch_ts) > 0) max(annual_catch_ts$catch_mt, na.rm = TRUE) else NA_real_

# Target / Dynamic B0 reference points (falls back gracefully if absent in std_output)
SB_btgt <- output2 |>
  dplyr::filter(grepl("spawning_biomass.*target|spawning_biomass_btgt|dyn_b0_target", label)) |>
  dplyr::pull(estimate) |>
  dplyr::first()

F_btgt <- output2 |>
  dplyr::filter(grepl("fishing_mortality_biomass_target|f_btgt|f_target|fishing_mortality_btgt|fishing_mortality.*target", label)) |>
  dplyr::pull(estimate) |>
  dplyr::first()

SB_SBmsy <- if (length(SBmsy) > 0 && !is.na(SBmsy[1]) && SBmsy[1] > 0) SB_recent / SBmsy[1] else NA_real_
F_Fmsy <- if (length(Ftarg) > 0 && !is.na(Ftarg[1]) && Ftarg[1] > 0) F_recent / Ftarg[1] else NA_real_
SB_SBbtgt <- if (length(SB_btgt) > 0 && !is.na(SB_btgt) && SB_btgt > 0) SB_recent / SB_btgt else NA_real_
F_Fbtgt <- if (length(F_btgt) > 0 && !is.na(F_btgt) && F_btgt > 0) F_recent / F_btgt else NA_real_
