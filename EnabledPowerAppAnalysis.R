library(readr)
library(dplyr)
library(tidyr)
library(ggplot2)
library(lubridate)
library(zoo)
library(maps)
library(stringr)

years <- 2015:2025
district22_counties <- c("Harris", "Fort Bend", "Brazoria")
outage_floor <- 50

storm_windows_def <- list(
  "Winter Storm Uri"                   = c("2021-02-13", "2021-02-17"),
  "Christmas Tornado"                  = c("2024-12-24", "2024-12-28"),
  "Southeast Texas Tornado"            = c("2023-01-24", "2023-01-24"),
  "Houston Tornado and Flooding"       = c("2022-01-08", "2022-01-09"),
  "Tornado Outbreak"                   = c("2022-03-21", "2022-03-22"),
  "Houston Derecho"                    = c("2024-05-26", "2024-05-26"),
  "Hail Storm (Bryan/College Station)" = c("2021-04-08", "2021-04-08"),
  "Hurricane Beryl"                    = c("2024-06-28", "2024-07-11"),
  "Hurricane Nicholas"                 = c("2021-09-13", "2021-09-15")
)

storm_types <- data.frame(
  storm = names(storm_windows_def),
  storm_type = c(
    "Winter Storm", "Tornado", "Tornado", "Tornado", "Tornado",
    "Derecho", "Hail", "Hurricane", "Hurricane"
  )
)

ventilator_thresholds <- c("1hr" = 1, "3hr" = 3, "8hr" = 8)

dme_backup_ranges <- list(
  "8hr" = c(8, 24),
  "3hr" = c(3, 24),
  "1hr" = c(1, 24)
)

texas_outages_raw <- lapply(years, function(yr) {
  path <- paste0("~/Downloads/Texas_Outages/texas_outages_", yr, ".csv")
  if (!file.exists(path)) return(NULL)
  read_csv(path, show_col_types = FALSE)
})
names(texas_outages_raw) <- years
texas_outages_raw <- texas_outages_raw[!sapply(texas_outages_raw, is.null)]

texas_medical <- read_csv(
  "~/Desktop/Texas Outage Project/counties-data-power-dependent-devices-dme.csv",
  show_col_types = FALSE
)

county_medical <- texas_medical %>%
  rename(county = Geography, at_risk = `At-Risk Beneficiaries`)

texas_outages_raw <- lapply(texas_outages_raw, function(df) {
  if ("customers_out" %in% names(df) && !"sum" %in% names(df)) {
    df <- df %>% rename(sum = customers_out)
  }
  df
})

customer_base_years <- names(texas_outages_raw)[
  sapply(texas_outages_raw, function(df) "total_customers" %in% names(df))
]

county_customer_base <- bind_rows(
  lapply(customer_base_years, function(yr) texas_outages_raw[[yr]])
) %>%
  filter(!is.na(total_customers)) %>%
  distinct(county, state, fips_code, total_customers) %>%
  group_by(county, state, fips_code) %>%
  summarise(total_customers = max(total_customers, na.rm = TRUE), .groups = "drop")

district22_customer_base <- county_customer_base %>%
  filter(county %in% district22_counties) %>%
  summarise(total = sum(total_customers, na.rm = TRUE)) %>%
  pull(total)

all_counties <- unique(county_customer_base$county)

texas_outages <- bind_rows(texas_outages_raw, .id = "year") %>%
  mutate(year = as.integer(year)) %>%
  arrange(run_start_time) %>%
  group_by(year) %>%
  mutate(sum = ifelse(is.na(sum), mean(sum, na.rm = TRUE), sum)) %>%
  ungroup()

texas_outages_hourly <- texas_outages %>%
  arrange(run_start_time) %>%
  mutate(hour_block = floor_date(run_start_time, "hour")) %>%
  group_by(county, state, fips_code, hour_block) %>%
  summarise(sum = max(sum, na.rm = TRUE), .groups = "drop") %>%
  mutate(year = year(hour_block)) %>%
  left_join(
    county_customer_base %>% select(county, state, fips_code, total_customers),
    by = c("county", "state", "fips_code")
  )

county_outages <- texas_outages_hourly %>%
  arrange(county, hour_block) %>%
  group_by(county) %>%
  mutate(
    date = as.Date(hour_block),
    pct_customers_out = sum / total_customers
  ) %>%
  ungroup()

district22_outages <- county_outages %>%
  filter(county %in% district22_counties) %>%
  group_by(hour_block) %>%
  summarise(sum = sum(sum, na.rm = TRUE), .groups = "drop") %>%
  mutate(
    total_customers = district22_customer_base,
    date = as.Date(hour_block),
    pct_customers_out = sum / total_customers,
    year = year(hour_block)
  )

district22_hourly <- county_outages %>% filter(county %in% district22_counties)

get_season <- function(date) {
  m <- month(date)
  case_when(
    m %in% c(12, 1, 2) ~ "Winter",
    m %in% c(3, 4, 5)  ~ "Spring",
    m %in% c(6, 7, 8)  ~ "Summer",
    m %in% c(9, 10, 11) ~ "Fall"
  )
}

classify_duration_type <- function(hours) {
  case_when(
    hours < 24               ~ "Type 1 (<24h)",
    hours >= 24 & hours < 48 ~ "Type 2 (24-48h)",
    hours >= 48 & hours < 72 ~ "Type 3 (48-72h)",
    hours >= 72 & hours < 120 ~ "Type 4 (72-120h)",
    hours >= 120              ~ "Type 5 (>120h)"
  )
}

get_smoothing_window <- function(df, time_col = "hour_block") {
  duration_hours <- as.numeric(
    difftime(max(df[[time_col]]), min(df[[time_col]]), units = "hours")
  )
  case_when(
    duration_hours <= 72  ~ 3,
    duration_hours <= 168 ~ 6,
    TRUE ~ 12
  )
}

get_storm_window <- function(county_data, storm_name, buffer_days = 1) {
  win <- storm_windows_def[[storm_name]]
  start_d <- as.Date(win[1]) - buffer_days
  end_d   <- as.Date(win[2]) + buffer_days
  county_data %>% filter(date >= start_d, date <= end_d)
}

build_storm_windows <- function(county_data, buffer_days = 1) {
  setNames(
    lapply(names(storm_windows_def), function(nm) get_storm_window(county_data, nm, buffer_days)),
    names(storm_windows_def)
  )
}

find_inflection_generic <- function(df, value_col, time_col = "hour_block",
                                    k = NULL, min_d2_magnitude = NULL) {
  if (nrow(df) < 5) return(NULL)
  if (is.null(k)) k <- get_smoothing_window(df, time_col)
  if (k >= nrow(df)) k <- max(3, floor(nrow(df) / 2) * 2 - 1)
  df <- df %>%
    arrange(.data[[time_col]]) %>%
    mutate(smooth_val = rollmean(.data[[value_col]], k = k, fill = NA, align = "center"))
  clean <- df %>% filter(!is.na(smooth_val))
  if (nrow(clean) < 5 || max(clean$smooth_val, na.rm = TRUE) <= 0) return(NULL)
  clean$d1 <- c(NA, diff(clean$smooth_val))
  clean$d2 <- c(NA, diff(clean$d1))
  max_d2 <- max(abs(clean$d2), na.rm = TRUE)
  if (!is.finite(max_d2) || max_d2 == 0) return(NULL)
  if (is.null(min_d2_magnitude)) min_d2_magnitude <- 0.10 * max_d2
  clean$d2_filtered <- ifelse(abs(clean$d2) < min_d2_magnitude, 0, clean$d2)
  nonzero <- clean %>%
    mutate(d2_sign = sign(d2_filtered)) %>%
    filter(d2_sign != 0, !is.na(d2_sign))
  if (nrow(nonzero) < 2) return(NULL)
  inflection_rows <- which(diff(nonzero$d2_sign) != 0)
  if (length(inflection_rows) == 0) return(NULL)
  peak_index <- which.max(clean$smooth_val)
  candidate_times <- nonzero[[time_col]][inflection_rows]
  candidate_indices <- match(candidate_times, clean[[time_col]])
  possible <- candidate_indices[candidate_indices < peak_index]
  if (length(possible) == 0) return(NULL)
  chosen <- possible[which.max(abs(clean$d2[possible]))]
  data.frame(
    inflection_time  = clean[[time_col]][chosen],
    inflection_value = clean$smooth_val[chosen],
    peak_time        = clean[[time_col]][peak_index],
    peak_value       = clean$smooth_val[peak_index]
  )
}

get_outage_episodes <- function(df, value_col = "sum", time_col = "hour_block",
                                min_customers = outage_floor) {
  df <- df %>% arrange(.data[[time_col]])
  if (nrow(df) == 0) return(data.frame())
  run <- rle(df[[value_col]] > min_customers)
  ends <- cumsum(run$lengths)
  starts <- ends - run$lengths + 1
  episodes <- data.frame(start_idx = starts, end_idx = ends, in_outage = run$values) %>%
    filter(in_outage == TRUE)
  if (nrow(episodes) == 0) {
    return(data.frame(
      start_idx = integer(), end_idx = integer(),
      start_time = as.POSIXct(character()), end_time = as.POSIXct(character()),
      length_hours = numeric(), peak_outages = numeric(),
      duration_type = character()
    ))
  }
  episodes$start_time <- df[[time_col]][episodes$start_idx]
  episodes$end_time   <- df[[time_col]][episodes$end_idx]
  episodes$length_hours <- as.numeric(
    difftime(episodes$end_time, episodes$start_time, units = "hours")
  ) + 1
  episodes$peak_outages <- mapply(
    function(s, e) max(df[[value_col]][s:e], na.rm = TRUE),
    episodes$start_idx, episodes$end_idx
  )
  episodes$duration_type <- classify_duration_type(episodes$length_hours)
  episodes
}

compute_episode_inflections <- function(df, episodes, value_col = "sum",
                                        time_col = "hour_block",
                                        buffer_hours = 24) {
  if (nrow(episodes) == 0) return(data.frame())
  bind_rows(lapply(seq_len(nrow(episodes)), function(i) {
    ep <- episodes[i, ]
    window <- df %>%
      filter(
        .data[[time_col]] >= ep$start_time - hours(buffer_hours),
        .data[[time_col]] <= ep$end_time + hours(buffer_hours)
      )
    infl <- find_inflection_generic(window, value_col, time_col)
    Ts <- ep$start_time
    Tend <- ep$end_time
    if (is.null(infl)) {
      return(data.frame(
        episode_id = i, Ts = Ts, Tend = Tend,
        duration_hours = ep$length_hours, duration_type = ep$duration_type,
        peak_outages = ep$peak_outages,
        Ti = as.POSIXct(NA), Tp = as.POSIXct(NA),
        inflection_outages = NA_real_, peak_value = NA_real_,
        hours_Ts_to_inflection = NA_real_, hours_inflection_to_peak = NA_real_,
        hours_Ts_to_peak = NA_real_, has_inflection = FALSE
      ))
    }
    data.frame(
      episode_id = i, Ts = Ts, Tend = Tend,
      duration_hours = ep$length_hours, duration_type = ep$duration_type,
      peak_outages = ep$peak_outages,
      Ti = infl$inflection_time, Tp = infl$peak_time,
      inflection_outages = infl$inflection_value, peak_value = infl$peak_value,
      hours_Ts_to_inflection   = as.numeric(difftime(infl$inflection_time, Ts, units = "hours")),
      hours_inflection_to_peak = as.numeric(difftime(infl$peak_time, infl$inflection_time, units = "hours")),
      hours_Ts_to_peak         = as.numeric(difftime(infl$peak_time, Ts, units = "hours")),
      has_inflection = TRUE
    )
  }))
}

compute_storm_episode_inflections <- function(county_data, buffer_days = 1) {
  windows <- build_storm_windows(county_data, buffer_days)
  bind_rows(lapply(names(windows), function(storm_name) {
    storm_df <- windows[[storm_name]]
    if (nrow(storm_df) < 5) {
      return(data.frame(storm = storm_name, affected = FALSE))
    }
    episodes <- get_outage_episodes(storm_df)
    if (nrow(episodes) == 0) {
      return(data.frame(
        storm = storm_name, affected = FALSE,
        season = get_season(min(storm_df$hour_block))
      ))
    }
    infl <- compute_episode_inflections(storm_df, episodes)
    infl$storm <- storm_name
    infl$affected <- TRUE
    infl$season <- get_season(min(storm_df$hour_block))
    infl
  }))
}

compute_percentile_table <- function(df, value_col, group_cols) {
  df %>%
    group_by(across(all_of(group_cols))) %>%
    summarise(
      P10 = quantile(.data[[value_col]], 0.10, na.rm = TRUE),
      P20 = quantile(.data[[value_col]], 0.20, na.rm = TRUE),
      P30 = quantile(.data[[value_col]], 0.30, na.rm = TRUE),
      P40 = quantile(.data[[value_col]], 0.40, na.rm = TRUE),
      P50 = quantile(.data[[value_col]], 0.50, na.rm = TRUE),
      P60 = quantile(.data[[value_col]], 0.60, na.rm = TRUE),
      P70 = quantile(.data[[value_col]], 0.70, na.rm = TRUE),
      P80 = quantile(.data[[value_col]], 0.80, na.rm = TRUE),
      P90 = quantile(.data[[value_col]], 0.90, na.rm = TRUE),
      N = sum(!is.na(.data[[value_col]])),
      .groups = "drop"
    )
}

compute_ventilator_inflections <- function(cdata, episodes_df) {
  bind_rows(lapply(names(ventilator_thresholds), function(label) {
    thresh <- ventilator_thresholds[[label]]
    eps <- episodes_df %>% filter(length_hours >= thresh)
    if (nrow(eps) == 0) return(NULL)
    infl <- compute_episode_inflections(cdata, eps)
    infl$ventilator_type <- label
    infl
  }))
}

compute_capped_ventilator_inflections <- function(cdata, episodes_df) {
  bind_rows(lapply(names(dme_backup_ranges), function(label) {
    rng <- dme_backup_ranges[[label]]
    eps <- episodes_df %>% filter(length_hours >= rng[1], length_hours < rng[2])
    if (nrow(eps) == 0) return(NULL)
    infl <- compute_episode_inflections(cdata, eps)
    infl$ventilator_type <- label
    infl
  }))
}

compute_human_impact <- function(episodes_df, medical_df) {
  episodes_df %>%
    group_by(county) %>%
    summarise(
      episodes_1hr = sum(risk_1hr),
      episodes_3hr = sum(risk_3hr),
      episodes_8hr = sum(risk_8hr),
      .groups = "drop"
    ) %>%
    left_join(medical_df, by = "county") %>%
    mutate(
      human_impact_1hr = episodes_1hr * at_risk,
      human_impact_3hr = episodes_3hr * at_risk,
      human_impact_8hr = episodes_8hr * at_risk
    )
}

time_to_peak_from_threshold <- function(outage_df, episodes_df, threshold){
  bind_rows(lapply(seq_len(nrow(episodes_df)), function(i){
    ep <- episodes_df[i, ]
    curve <- outage_df %>%
      filter(hour_block >= ep$Ts, hour_block <= ep$Tend) %>%
      arrange(hour_block)
    if(nrow(curve) == 0) return(NULL)
    peak_idx <- which.max(curve$sum)
    crossed  <- which(curve$sum[seq_len(peak_idx)] >= threshold)
    cross_time <- if(length(crossed) > 0) curve$hour_block[crossed[1]] else curve$hour_block[NA_integer_]
    data.frame(
      storm = ep$storm,
      outage_start = ep$Ts,
      crossing_time = cross_time,
      peak_time = curve$hour_block[peak_idx],
      peak_customers = curve$sum[peak_idx],
      reached_threshold = length(crossed) > 0,
      hours_crossing_to_peak = as.numeric(
        difftime(curve$hour_block[peak_idx], cross_time, units = "hours")
      )
    )
  }))
}

all_county_episodes <- lapply(all_counties, function(cty) {
  df <- county_outages %>% filter(county == cty)
  eps <- get_outage_episodes(df)
  if (nrow(eps) == 0) return(NULL)
  eps$county <- cty
  eps
}) %>%
  bind_rows() %>%
  mutate(
    risk_1hr  = length_hours >= 1,
    risk_3hr  = length_hours >= 3,
    risk_8hr  = length_hours >= 8,
    risk_24hr = length_hours >= 24
  )

district22_episodes <- all_county_episodes %>% filter(county %in% district22_counties)

ggplot(district22_episodes, aes(x = length_hours)) +
  geom_histogram(binwidth = 1) +
  facet_wrap(~county) +
  geom_vline(xintercept = c(1, 3, 8, 24), linetype = "dashed") +
  labs(
    title = "Outage Duration Distribution -- District 22",
    x = "Outage Duration (hours)",
    y = "Number of Episodes"
  ) +
  theme_minimal()

district22_storm_inflections <- compute_storm_episode_inflections(district22_outages)

district22_storm_summary <- district22_storm_inflections %>%
  filter(affected == TRUE, has_inflection == TRUE) %>%
  select(
    storm, season, Ts, Ti, Tp, Tend, duration_hours, duration_type,
    hours_Ts_to_inflection, hours_inflection_to_peak, hours_Ts_to_peak,
    inflection_outages, peak_value
  )

district22_storm_summary

storms <- build_storm_windows(district22_outages)

for (storm_name in names(storms)) {
  storm_df <- storms[[storm_name]]
  if (nrow(storm_df) < 5) next
  episodes <- get_outage_episodes(storm_df)
  if (nrow(episodes) == 0) next
  infl <- compute_episode_inflections(storm_df, episodes) %>% filter(has_inflection == TRUE)
  k_plot <- get_smoothing_window(storm_df)
  plot_data <- storm_df %>%
    arrange(hour_block) %>%
    mutate(smooth_outages = rollmean(sum, k = k_plot, fill = NA, align = "center"))
  p <- ggplot(plot_data, aes(x = hour_block, y = smooth_outages)) +
    geom_line() +
    (if (nrow(infl) > 0) geom_point(data = infl, aes(x = Ti, y = inflection_outages),
                                    color = "red", size = 3, inherit.aes = FALSE) else NULL) +
    (if (nrow(infl) > 0) geom_point(data = infl, aes(x = Tp, y = peak_value),
                                    color = "blue", size = 3, inherit.aes = FALSE) else NULL) +
    (if (nrow(infl) > 0) geom_vline(data = infl, aes(xintercept = Ti), linetype = "dashed") else NULL) +
    labs(
      title = paste(storm_name, "-- District 22 (each outage episode marked separately)"),
      x = "Time", y = "Customers Affected"
    ) +
    theme_minimal()
  print(p)
}

district22_warning_stats <- district22_storm_inflections %>%
  filter(affected == TRUE, has_inflection == TRUE) %>%
  summarise(
    n = n(),
    mean_warning_hours  = mean(hours_inflection_to_peak, na.rm = TRUE),
    sd_warning_hours    = sd(hours_inflection_to_peak, na.rm = TRUE),
    min_warning_hours   = min(hours_inflection_to_peak, na.rm = TRUE),
    max_warning_hours   = max(hours_inflection_to_peak, na.rm = TRUE),
    range_warning_hours = max_warning_hours - min_warning_hours,
    mean_inflection_customers  = mean(inflection_outages, na.rm = TRUE),
    sd_inflection_customers    = sd(inflection_outages, na.rm = TRUE),
    min_inflection_customers   = min(inflection_outages, na.rm = TRUE),
    max_inflection_customers   = max(inflection_outages, na.rm = TRUE),
    range_inflection_customers = max_inflection_customers - min_inflection_customers
  )

district22_warning_stats

district22_season_stats <- district22_storm_inflections %>%
  filter(affected == TRUE, has_inflection == TRUE) %>%
  group_by(season) %>%
  summarise(
    n = n(),
    mean_inflection_customers = mean(inflection_outages, na.rm = TRUE),
    sd_inflection_customers   = sd(inflection_outages, na.rm = TRUE),
    ci_lower = tryCatch(t.test(inflection_outages)$conf.int[1], error = function(e) NA_real_),
    ci_upper = tryCatch(t.test(inflection_outages)$conf.int[2], error = function(e) NA_real_),
    .groups = "drop"
  )

district22_season_stats

ggplot(
  district22_storm_inflections %>% filter(affected == TRUE, has_inflection == TRUE),
  aes(x = inflection_outages)
) +
  geom_histogram(bins = 8) +
  facet_wrap(~season, scales = "free") +
  labs(
    title = "District 22: Inflection-Point Customers Affected, by Season",
    x = "Customers Affected at Inflection Point",
    y = "Number of Outage Episodes"
  ) +
  theme_minimal()

storms_not_affecting_district22 <- district22_storm_inflections %>%
  filter(affected == FALSE) %>%
  distinct(storm)

storms_not_affecting_district22

district22_storm_comparison <- district22_storm_inflections %>%
  filter(affected == TRUE, has_inflection == TRUE) %>%
  left_join(storm_types, by = "storm")

district22_storm_type_summary <- district22_storm_comparison %>%
  group_by(storm_type) %>%
  summarise(
    n = n(),
    mean_hours_Ts_to_inflection = mean(hours_Ts_to_inflection, na.rm = TRUE),
    sd_hours_Ts_to_inflection   = sd(hours_Ts_to_inflection, na.rm = TRUE),
    mean_peak_customers = mean(peak_value, na.rm = TRUE),
    mean_inflection_customers = mean(inflection_outages, na.rm = TRUE),
    .groups = "drop"
  )

district22_storm_type_summary

county_episode_inflections <- lapply(district22_counties, function(cty) {
  cdata <- county_outages %>% filter(county == cty)
  infl <- compute_storm_episode_inflections(cdata)
  infl$county <- cty
  infl
}) %>% bind_rows()

for (cty in district22_counties) {
  plot_df <- county_episode_inflections %>%
    filter(county == cty, affected == TRUE) %>%
    arrange(storm, Ts)
  if (nrow(plot_df) > 0) {
    p <- ggplot(plot_df, aes(x = peak_outages, y = duration_hours, color = storm)) +
      geom_point(size = 2) +
      geom_line(aes(group = storm), linetype = "dashed") +
      labs(
        title = paste(cty, "County: Outage Magnitude vs. Duration, by Storm"),
        x = "Customers Affected (peak)", y = "Outage Duration (hours)"
      ) +
      theme_minimal()
    print(p)
  }
}

warning_time_table <- county_episode_inflections %>%
  filter(affected == TRUE, has_inflection == TRUE) %>%
  group_by(storm, county) %>%
  slice_max(peak_value, n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  transmute(
    storm,
    county,
    inflection_time = Ti,
    peak_time = Tp,
    warning_hours = as.numeric(difftime(Tp, Ti, units = "hours")),
    customers_at_inflection = round(inflection_outages),
    peak_customers = round(peak_value)
  ) %>%
  arrange(storm, county)

warning_time_table

storm_episodes <- district22_storm_inflections %>% filter(affected == TRUE)

median_inflection_customers <- storm_episodes %>%
  filter(has_inflection == TRUE) %>%
  summarise(m = median(inflection_outages, na.rm = TRUE)) %>%
  pull(m)

median_inflection_customers

threshold_timing_all <- time_to_peak_from_threshold(
  district22_outages, storm_episodes, median_inflection_customers
)

threshold_timing_by_storm <- threshold_timing_all %>%
  group_by(storm) %>%
  slice_max(peak_customers, n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  arrange(outage_start)

threshold_timing_by_storm

threshold_timing_by_county <- bind_rows(lapply(district22_counties, function(cty){
  eps <- county_episode_inflections %>% filter(county == cty, affected == TRUE)
  out <- time_to_peak_from_threshold(
    county_outages %>% filter(county == cty), eps, median_inflection_customers
  )
  out$county <- cty
  out
})) %>%
  group_by(county, storm) %>%
  slice_max(peak_customers, n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  arrange(county, outage_start)

threshold_timing_by_county

threshold_timing_by_storm %>%
  filter(reached_threshold) %>%
  summarise(n = n(), median_hours_crossing_to_peak = median(hours_crossing_to_peak))

statewide_episode_inflections <- lapply(all_counties, function(cty) {
  cdata <- county_outages %>% filter(county == cty)
  if (nrow(cdata) < 5) {
    return(data.frame(county = cty, storm = names(storm_windows_def), affected = FALSE))
  }
  infl <- compute_storm_episode_inflections(cdata)
  infl$county <- cty
  infl
}) %>% bind_rows()

storm_reach_summary <- statewide_episode_inflections %>%
  distinct(county, storm, affected) %>%
  group_by(storm) %>%
  summarise(
    counties_affected = sum(affected, na.rm = TRUE),
    total_counties = n_distinct(county),
    pct_affected = round(100 * counties_affected / total_counties, 1),
    .groups = "drop"
  ) %>%
  left_join(storm_types, by = "storm") %>%
  arrange(desc(pct_affected))

storm_reach_summary

storm_type_reach_summary <- storm_reach_summary %>%
  group_by(storm_type) %>%
  summarise(
    n_storms = n(),
    mean_pct_affected = mean(pct_affected, na.rm = TRUE),
    sd_pct_affected = sd(pct_affected, na.rm = TRUE),
    min_pct_affected = min(pct_affected, na.rm = TRUE),
    max_pct_affected = max(pct_affected, na.rm = TRUE),
    .groups = "drop"
  )

storm_type_reach_summary

tx_counties_map <- map_data("county", "texas") %>%
  mutate(county = str_to_title(subregion))

plot_storm_reach_map <- function(storm_name) {
  reach <- statewide_episode_inflections %>%
    filter(storm == storm_name) %>%
    distinct(county, affected)
  map_df <- tx_counties_map %>% left_join(reach, by = "county")
  ggplot(map_df, aes(x = long, y = lat, group = group, fill = affected)) +
    geom_polygon(color = "white", linewidth = 0.05) +
    coord_map() +
    theme_void() +
    labs(title = paste("Counties Affected --", storm_name))
}

for (nm in names(storm_windows_def)) {
  print(plot_storm_reach_map(nm))
}

district22_regulator_episodes <- district22_episodes %>%
  filter(duration_type %in% c("Type 2 (24-48h)", "Type 3 (48-72h)"))

district22_regulator_inflections <- bind_rows(lapply(district22_counties, function(cty) {
  cdata <- county_outages %>% filter(county == cty)
  eps <- district22_regulator_episodes %>% filter(county == cty)
  if (nrow(eps) == 0) return(NULL)
  infl <- compute_episode_inflections(cdata, eps)
  infl$county <- cty
  infl$duration_type <- eps$duration_type[infl$episode_id]
  infl
}))

district22_major_storm_regulator_points <- district22_storm_inflections %>%
  filter(
    affected == TRUE, has_inflection == TRUE,
    duration_type %in% c("Type 2 (24-48h)", "Type 3 (48-72h)")
  )

ggplot(
  district22_regulator_inflections %>% filter(has_inflection == TRUE),
  aes(x = inflection_outages)
) +
  geom_histogram(
    binwidth = 500,
    boundary = 0,
    closed = "left"
  ) +
  geom_point(
    data = district22_major_storm_regulator_points,
    aes(x = inflection_outages, y = 0),
    shape = 8, color = "red", size = 3,
    inherit.aes = FALSE
  ) +
  scale_x_continuous(
    limits = c(0, NA),
    breaks = scales::breaks_width(500)
  ) +
  facet_wrap(~duration_type, scales = "free") +
  labs(
    title = "District 22: Inflection Points for 24-48h and 48-72h Outages",
    subtitle = "Red asterisks mark inflection points from named major storms",
    x = "Customers Affected at Inflection Point", y = "Number of Episodes"
  ) +
  theme_minimal()

district22_regulator_threshold <- district22_regulator_inflections %>%
  filter(has_inflection == TRUE) %>%
  group_by(duration_type) %>%
  summarise(
    p10 = quantile(inflection_outages, 0.10, na.rm = TRUE),
    p15 = quantile(inflection_outages, 0.15, na.rm = TRUE),
    .groups = "drop"
  )

district22_regulator_threshold

district22_regulator_percentiles <- compute_percentile_table(
  district22_regulator_inflections %>% filter(has_inflection == TRUE),
  "inflection_outages", "duration_type"
)

district22_regulator_percentiles

district22_regulator_medians <- district22_regulator_percentiles %>%
  select(duration_type, median = P50, N)

district22_regulator_medians

district22_regulator_percentiles_by_county <- compute_percentile_table(
  district22_regulator_inflections %>% filter(has_inflection == TRUE),
  "inflection_outages", c("county", "duration_type")
)

district22_regulator_percentiles_by_county

ggplot(
  district22_regulator_inflections %>% filter(has_inflection == TRUE),
  aes(x = inflection_outages)
) +
  geom_histogram(
    binwidth = 500,
    boundary = 0,
    closed = "left"
  ) +
  scale_x_continuous(
    limits = c(0, NA),
    breaks = scales::breaks_width(500)
  ) +
  facet_grid(county ~ duration_type, scales = "free") +
  labs(
    title = "District 22: Inflection Points for 24-48h and 48-72h Outages, by County",
    x = "Customers Affected at Inflection Point", y = "Number of Episodes"
  ) +
  theme_minimal()

district22_regulator_curves <- bind_rows(lapply(
  seq_len(nrow(district22_regulator_inflections)),
  function(i){
    ep <- district22_regulator_inflections[i, ]
    ep_county <- ep$county
    district22_hourly %>%
      filter(county == ep_county, hour_block >= ep$Ts, hour_block <= ep$Tend) %>%
      transmute(
        outage_id = paste(ep_county, ep$episode_id, ep$duration_type, sep = "-"),
        duration_type = ep$duration_type,
        time = as.numeric(difftime(hour_block, ep$Ts, units = "hours")),
        customers = .data$sum
      )
  }
))

district22_regulator_inflection_points <- district22_regulator_inflections %>%
  filter(has_inflection == TRUE) %>%
  transmute(
    duration_type,
    time = hours_Ts_to_inflection,
    customers = inflection_outages
  )

ggplot(
  district22_regulator_curves,
  aes(x = time, y = customers, group = outage_id)
) +
  geom_line(color = "steelblue", alpha = 0.15, linewidth = 0.5) +
  geom_point(
    data = district22_regulator_inflection_points,
    aes(x = time, y = customers),
    inherit.aes = FALSE,
    color = "red", size = 1.5, alpha = 0.7
  ) +
  facet_wrap(~duration_type, scales = "free_x") +
  labs(
    title = "District 22: Outage Trajectories (24-48h and 48-72h)",
    subtitle = "Each line is one outage; red dots mark each outage's inflection point",
    x = "Time since outage start (hours)",
    y = "Customers affected"
  ) +
  theme_minimal()

statewide_regulator_episodes <- all_county_episodes %>%
  filter(duration_type %in% c("Type 2 (24-48h)", "Type 3 (48-72h)"))

statewide_regulator_inflections <- bind_rows(lapply(all_counties, function(cty) {
  cdata <- county_outages %>% filter(county == cty)
  eps <- statewide_regulator_episodes %>% filter(county == cty)
  if (nrow(eps) == 0) return(NULL)
  infl <- compute_episode_inflections(cdata, eps)
  infl$county <- cty
  infl$duration_type <- eps$duration_type[infl$episode_id]
  infl
}))

statewide_regulator_threshold <- statewide_regulator_inflections %>%
  filter(has_inflection == TRUE) %>%
  group_by(duration_type) %>%
  summarise(
    p10 = quantile(inflection_outages, 0.10, na.rm = TRUE),
    p15 = quantile(inflection_outages, 0.15, na.rm = TRUE),
    .groups = "drop"
  )

statewide_regulator_threshold

median_inflection_24_48 <- district22_regulator_medians %>%
  filter(duration_type == "Type 2 (24-48h)") %>%
  pull(median)

median_inflection_24_48

type2_outages <- district22_regulator_inflections %>%
  filter(duration_type == "Type 2 (24-48h)")

type2_threshold_timing <- bind_rows(lapply(seq_len(nrow(type2_outages)), function(i){
  ep <- type2_outages[i, ]
  ep_county <- ep$county
  curve <- district22_hourly %>%
    filter(county == ep_county, hour_block >= ep$Ts, hour_block <= ep$Tend) %>%
    arrange(hour_block)
  if(nrow(curve) == 0) return(NULL)
  peak_idx <- which.max(curve$sum)
  reached  <- curve$sum[peak_idx] >= median_inflection_24_48
  cross_idx <- if(reached) {
    which(curve$sum[seq_len(peak_idx)] >= median_inflection_24_48)[1]
  } else {
    NA_integer_
  }
  data.frame(
    county = ep_county,
    outage_start = ep$Ts,
    crossing_time = curve$hour_block[cross_idx],
    peak_time = curve$hour_block[peak_idx],
    peak_customers = curve$sum[peak_idx],
    reached_median = reached,
    hours_to_peak = as.numeric(
      difftime(curve$hour_block[peak_idx], curve$hour_block[cross_idx], units = "hours")
    )
  )
}))

n_total_24_48   <- nrow(type2_threshold_timing)
n_reached_24_48 <- sum(type2_threshold_timing$reached_median)

type2_reach_summary <- data.frame(
  total_24_48h_outages = n_total_24_48,
  reached_median_value = n_reached_24_48,
  percent_reached = round(100 * n_reached_24_48 / n_total_24_48, 1)
)

type2_reach_summary

median_hours_to_peak_24_48 <- median(type2_threshold_timing$hours_to_peak, na.rm = TRUE)

median_hours_to_peak_24_48

ggplot(
  type2_threshold_timing %>% filter(reached_median),
  aes(x = hours_to_peak)
) +
  geom_histogram(
    binwidth = 2,
    boundary = 0,
    closed = "left"
  ) +
  geom_vline(xintercept = median_hours_to_peak_24_48,
             color = "red", linetype = "dashed") +
  scale_x_continuous(
    limits = c(0, NA),
    breaks = scales::breaks_width(4)
  ) +
  labs(
    title = "District 22 24-48h Outages: Time From Median Inflection Value to Peak",
    subtitle = paste0(
      "Red dashed line = median (", round(median_hours_to_peak_24_48, 1), " h). ",
      n_reached_24_48, " of ", n_total_24_48,
      " outages reached the median value of ", round(median_inflection_24_48), " customers"
    ),
    x = "Hours from reaching the median inflection value to the peak",
    y = "Number of Episodes"
  ) +
  theme_minimal()

district22_ventilator_inflections <- bind_rows(lapply(district22_counties, function(cty) {
  cdata <- county_outages %>% filter(county == cty)
  eps <- district22_episodes %>% filter(county == cty)
  infl <- compute_ventilator_inflections(cdata, eps)
  if (!is.null(infl) && nrow(infl) > 0) infl$county <- cty
  infl
}))

ggplot(
  district22_ventilator_inflections %>% filter(has_inflection == TRUE),
  aes(x = inflection_outages)
) +
  geom_histogram(bins = 8) +
  facet_wrap(~ventilator_type, scales = "free") +
  labs(
    title = "District 22: Inflection Points by Ventilator Backup Type",
    x = "Customers Affected at Inflection Point", y = "Number of Episodes"
  ) +
  theme_minimal()

district22_ventilator_summary <- district22_ventilator_inflections %>%
  filter(has_inflection == TRUE) %>%
  group_by(ventilator_type) %>%
  summarise(
    n = n(),
    mean_hours_Ts_to_inflection = mean(hours_Ts_to_inflection, na.rm = TRUE),
    sd_hours_Ts_to_inflection   = sd(hours_Ts_to_inflection, na.rm = TRUE),
    mean_warning_hours = mean(hours_inflection_to_peak, na.rm = TRUE),
    sd_warning_hours   = sd(hours_inflection_to_peak, na.rm = TRUE),
    mean_inflection_customers = mean(inflection_outages, na.rm = TRUE),
    sd_inflection_customers   = sd(inflection_outages, na.rm = TRUE),
    .groups = "drop"
  )

district22_ventilator_summary

statewide_ventilator_inflections <- bind_rows(lapply(all_counties, function(cty) {
  cdata <- county_outages %>% filter(county == cty)
  eps <- all_county_episodes %>% filter(county == cty)
  if (nrow(eps) == 0) return(NULL)
  infl <- compute_ventilator_inflections(cdata, eps)
  if (!is.null(infl) && nrow(infl) > 0) infl$county <- cty
  infl
}))

district22_dme_capped_inflections <- bind_rows(lapply(district22_counties, function(cty) {
  cdata <- county_outages %>% filter(county == cty)
  eps <- district22_episodes %>% filter(county == cty)
  infl <- compute_capped_ventilator_inflections(cdata, eps)
  if (!is.null(infl) && nrow(infl) > 0) infl$county <- cty
  infl
}))

ggplot(
  district22_dme_capped_inflections %>% filter(has_inflection == TRUE),
  aes(x = inflection_outages)
) +
  geom_histogram(
    binwidth = 500,
    boundary = 0,
    closed = "left"
  ) +
  scale_x_continuous(
    limits = c(0, NA),
    breaks = scales::breaks_width(500)
  ) +
  facet_wrap(~ventilator_type, scales = "free") +
  labs(
    title = "District 22: Inflection Points for DME Backup Types (capped at 24h)",
    subtitle = "8hr: outages 8-24h | 3hr: outages 3-24h | 1hr: outages 1-24h",
    x = "Customers Affected at Inflection Point", y = "Number of Episodes"
  ) +
  theme_minimal()

district22_dme_capped_percentiles <- compute_percentile_table(
  district22_dme_capped_inflections %>% filter(has_inflection == TRUE),
  "inflection_outages", "ventilator_type"
)

district22_dme_capped_percentiles

district22_dme_capped_medians <- district22_dme_capped_percentiles %>%
  select(ventilator_type, median = P50, N)

district22_dme_capped_medians

district22_median_summary <- bind_rows(
  district22_regulator_medians %>%
    transmute(
      segment = "Regulator (District 22 overall)",
      group = duration_type,
      median, N
    ),
  district22_regulator_percentiles_by_county %>%
    transmute(
      segment = "Regulator (by county)",
      group = paste(county, "--", duration_type),
      median = P50, N
    ),
  district22_dme_capped_medians %>%
    transmute(
      segment = "DME (capped at 24h)",
      group = ventilator_type,
      median, N
    )
)

district22_median_summary

district22_human_impact <- compute_human_impact(district22_episodes, county_medical)
statewide_human_impact  <- compute_human_impact(all_county_episodes, county_medical)

district22_human_impact
statewide_human_impact

district22_human_impact_long <- district22_human_impact %>%
  select(county, human_impact_1hr, human_impact_3hr, human_impact_8hr) %>%
  pivot_longer(-county, names_to = "backup_type", values_to = "human_impact")

ggplot(district22_human_impact_long, aes(x = human_impact)) +
  geom_histogram(bins = 8) +
  facet_wrap(~backup_type, scales = "free") +
  labs(
    title = "District 22: Aggregated Human Impact by Ventilator Backup Type",
    x = "Human Impact (episodes x at-risk beneficiaries)", y = "Count"
  ) +
  theme_minimal()

statewide_impact_long <- statewide_human_impact %>%
  select(county, human_impact_1hr, human_impact_3hr, human_impact_8hr) %>%
  pivot_longer(-county, names_to = "backup_type", values_to = "human_impact")

impact_map_df <- tx_counties_map %>% left_join(statewide_impact_long, by = "county")

ggplot(impact_map_df, aes(x = long, y = lat, group = group, fill = human_impact)) +
  geom_polygon(color = "white", linewidth = 0.05) +
  coord_map() +
  facet_wrap(~backup_type) +
  scale_fill_gradient(low = "grey90", high = "darkblue", na.value = "grey95") +
  theme_void() +
  labs(title = "Statewide Aggregated Human Impact by Ventilator Backup Type")

cross_corr_results <- lapply(
  c("human_impact_1hr", "human_impact_3hr", "human_impact_8hr"),
  function(col) {
    valid <- statewide_human_impact %>% filter(!is.na(at_risk), !is.na(.data[[col]]))
    test <- cor.test(valid$at_risk, valid[[col]], method = "pearson")
    data.frame(
      backup_type = col,
      r = unname(test$estimate),
      p_value = test$p.value,
      n = nrow(valid)
    )
  }
) %>% bind_rows()

cross_corr_results

grid_improvement <- all_county_episodes %>%
  mutate(
    year = year(start_time),
    period = case_when(
      year <= 2020 ~ "Pre-2021",
      year == 2021 ~ "2021",
      year >= 2022 ~ "Post-2021"
    )
  )

grid_improvement_summary <- grid_improvement %>%
  group_by(year, period) %>%
  summarise(
    total_episodes = n(),
    episodes_1hr  = sum(risk_1hr),
    episodes_3hr  = sum(risk_3hr),
    episodes_8hr  = sum(risk_8hr),
    episodes_24hr = sum(risk_24hr),
    mean_peak_customers = mean(peak_outages, na.rm = TRUE),
    .groups = "drop"
  )

grid_improvement_summary

grid_improvement_long <- grid_improvement_summary %>%
  select(year, period, episodes_1hr, episodes_3hr, episodes_8hr, episodes_24hr) %>%
  pivot_longer(
    cols = starts_with("episodes_"),
    names_to = "duration", values_to = "outage_episodes"
  ) %>%
  mutate(duration = recode(
    duration,
    episodes_1hr = "1+ hour", episodes_3hr = "3+ hours",
    episodes_8hr = "8+ hours", episodes_24hr = "24+ hours"
  ))

ggplot(grid_improvement_long, aes(x = year, y = outage_episodes)) +
  geom_line() +
  geom_point() +
  facet_wrap(~duration, scales = "free_y") +
  labs(
    title = "Outage Frequency by Duration Over Time",
    x = "Year", y = "Number of Outage Episodes"
  ) +
  theme_minimal()

grid_pre_post <- grid_improvement %>%
  filter(period %in% c("Pre-2021", "Post-2021")) %>%
  group_by(county, period) %>%
  summarise(
    episodes_1hr  = sum(risk_1hr),
    episodes_3hr  = sum(risk_3hr),
    episodes_8hr  = sum(risk_8hr),
    episodes_24hr = sum(risk_24hr),
    mean_peak_customers = mean(peak_outages, na.rm = TRUE),
    .groups = "drop"
  )

grid_pre_post

grid_tests <- data.frame(
  duration = c("1+ hour", "3+ hours", "8+ hours", "24+ hours"),
  p_value = c(
    wilcox.test(episodes_1hr ~ period, data = grid_pre_post)$p.value,
    wilcox.test(episodes_3hr ~ period, data = grid_pre_post)$p.value,
    wilcox.test(episodes_8hr ~ period, data = grid_pre_post)$p.value,
    wilcox.test(episodes_24hr ~ period, data = grid_pre_post)$p.value
  )
)

grid_tests