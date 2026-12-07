run_analysis <- function(
    data_path = "C:/Users/kikde/Downloads/STAT1560/Data/sample_bike.csv",
    total_bikes = 100,
    n_days = 100,
    seed = 1560
) {
  source("bike_placement.R")
  
  if (!file.exists(data_path)) stop("CSV not found: ", data_path)
  
  # Read and clean the CSV using the Lab 11 column names and time format.
  bikes <- read.csv(data_path, stringsAsFactors = FALSE)
  required <- c("start_station", "end_station", "start_time", "end_time")
  if (!all(required %in% names(bikes))) stop("CSV is missing required trip columns.")
  bikes$start_station <- as.character(bikes$start_station)
  bikes$end_station <- as.character(bikes$end_station)
  bikes$start_time <- as.POSIXct(bikes$start_time,
                                 format = "%Y-%m-%d %H:%M:%S", tz = "UTC")
  bikes$end_time <- as.POSIXct(bikes$end_time,
                               format = "%Y-%m-%d %H:%M:%S", tz = "UTC")
  if (anyNA(bikes[required])) stop("Trip rows have missing/invalid station or time values.")
  if (any(bikes$end_time < bikes$start_time)) stop("Found end_time before start_time.")
  
  # The sample contains six complete days, Feb 16 through Feb 21.
  # For a final course analysis, replace these observed-departure rates with
  # the availability-adjusted rates from the Lab 11 estimator.
  window_start <- as.POSIXct("2022-02-16 00:00:00", tz = "UTC")
  window_end <- as.POSIXct("2022-02-22 00:00:00", tz = "UTC")
  n_observation_days <- as.numeric(difftime(window_end, window_start,
                                            units = "days"))
  customer <- bikes[bikes$start_station != "R" & bikes$end_station != "R" &
                      bikes$start_time >= window_start & bikes$start_time < window_end, ]
  customer$hour <- as.integer(format(customer$start_time, "%H", tz = "UTC"))
  
  # Count departures for each OD pair and hour; divide by observation days.
  od_pairs <- unique(customer[c("start_station", "end_station")])
  if (!nrow(od_pairs)) stop("No customer departures found in estimation window.")
  rate_rows <- vector("list", nrow(od_pairs) * 24)
  row_number <- 0L
  for (i in seq_len(nrow(od_pairs))) {
    is_pair <- customer$start_station == od_pairs$start_station[i] &
      customer$end_station == od_pairs$end_station[i]
    hourly_counts <- tabulate(customer$hour[is_pair] + 1L, nbins = 24L)
    for (hour in 0:23) {
      row_number <- row_number + 1L
      rate_rows[[row_number]] <- data.frame(
        origin = od_pairs$start_station[i],
        destination = od_pairs$end_station[i],
        hour = hour,
        observed_rate = hourly_counts[hour + 1] / n_observation_days,
        availability = NA_real_,
        rate = hourly_counts[hour + 1] / n_observation_days
      )
    }
  }
  rates <- do.call(rbind, rate_rows)
  
  # Create both plans with the same total number of bikes.
  stations <- sort(unique(c(rates$origin, rates$destination)))
  demand <- demand_from_rates(rates, stations)
  candidate_placements <- make_placements(stations, total_bikes, demand)
  placements <- list(constant = candidate_placements$even,
                     rate_based = candidate_placements$demand)
  
  # Compare using the same generated request stream for each placement/day.
  comparison <- evaluate_placements(
    rates, placements, start_date = "2022-02-22", n_days = n_days, seed = seed
  )
  
  # Save tables so they can be reviewed outside the rendered report.
  dir.create("results", showWarnings = FALSE)
  placement_table <- data.frame(
    station = stations,
    expected_departures_per_day = unname(demand),
    constant_bikes = unname(placements$constant),
    rate_based_bikes = unname(placements$rate_based)
  )
  write.csv(rates, "results/estimated_rates.csv", row.names = FALSE)
  write.csv(placement_table, "results/placements.csv", row.names = FALSE)
  write.csv(comparison$daily, "results/daily_comparison.csv", row.names = FALSE)
  write.csv(comparison$overall, "results/overall_comparison.csv", row.names = FALSE)
  
  cat("Simulation complete:", n_days, "days;", total_bikes, "bikes.\n")
  cat("Reminder: these example rates are not availability-adjusted.\n")
  print(comparison$overall)
  
  return(list(rates = rates, demand = demand, placements = placements,
              placement_table = placement_table, comparison = comparison))
}
