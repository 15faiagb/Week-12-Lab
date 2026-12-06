# Run the Lab 12 placement comparison with sample_bike.csv.
# Usage from this folder:
# Rscript run_analysis.R "C:/Users/.../sample_bike.csv"

source("bike_placement.R")

args <- commandArgs(trailingOnly = TRUE)
data_path <- if (length(args)) args[1] else
  "C:/Users/kikde/Downloads/STAT1560/Data/sample_bike.csv"
if (!file.exists(data_path)) stop("CSV not found: ", data_path)

# Read and clean the supplied sample in the same basic way as Lab 11 Step 0.
bikes <- read.csv(data_path, stringsAsFactors = FALSE)
required <- c("start_station", "end_station", "start_time", "end_time")
if (!all(required %in% names(bikes))) stop("CSV is missing required trip columns.")
bikes$start_station <- as.character(bikes$start_station)
bikes$end_station <- as.character(bikes$end_station)
bikes$start_time <- as.POSIXct(bikes$start_time, format = "%Y-%m-%d %H:%M:%S",
                               tz = "UTC")
bikes$end_time <- as.POSIXct(bikes$end_time, format = "%Y-%m-%d %H:%M:%S",
                             tz = "UTC")
if (anyNA(bikes[required])) stop("Trip rows have missing/invalid station or time values.")
if (any(bikes$end_time < bikes$start_time)) stop("Found end_time before start_time.")

# This sample contains six complete estimation days (Feb 16 through Feb 21).
# Estimate hourly OD request rates from observed user departures. This compact
# CSV workflow uses observed departures / day; use Lab 11's availability-
# adjusted estimate_arrival_rates() instead when its tidyverse setup is loaded.
window_start <- as.POSIXct("2022-02-16 00:00:00", tz = "UTC")
window_end <- as.POSIXct("2022-02-22 00:00:00", tz = "UTC")
n_observation_days <- as.numeric(difftime(window_end, window_start, units = "days"))
customer <- bikes[bikes$start_station != "R" & bikes$end_station != "R" &
                    bikes$start_time >= window_start & bikes$start_time < window_end, ]
customer$hour <- as.integer(format(customer$start_time, "%H", tz = "UTC"))
od_pairs <- unique(customer[c("start_station", "end_station")])
if (!nrow(od_pairs)) stop("No customer departures found in estimation window.")

rate_rows <- vector("list", nrow(od_pairs) * 24)
z <- 0L
for (i in seq_len(nrow(od_pairs))) {
  pair <- customer$start_station == od_pairs$start_station[i] &
    customer$end_station == od_pairs$end_station[i]
  counts <- tabulate(customer$hour[pair] + 1L, nbins = 24L)
  for (h in 0:23) {
    z <- z + 1L
    rate_rows[[z]] <- data.frame(origin = od_pairs$start_station[i],
                                 destination = od_pairs$end_station[i],
                                 hour = h,
                                 observed_rate = counts[h + 1] / n_observation_days,
                                 availability = NA_real_,
                                 rate = counts[h + 1] / n_observation_days)
  }
}
rates <- do.call(rbind, rate_rows)
stations <- sort(unique(c(rates$origin, rates$destination)))
demand <- demand_from_rates(rates, stations)

# Set once so both candidate plans use the same fleet. Change this to the
# fleet size agreed on by your team before interpreting the comparison.
total_bikes <- 100L
candidate_placements <- make_placements(stations, total_bikes, demand)
placements <- list(constant = candidate_placements$even,
                   rate_based = candidate_placements$demand)
comparison <- evaluate_placements(rates, placements,
                                  start_date = "2022-02-22",
                                  n_days = 100, seed = 1560)

dir.create("results", showWarnings = FALSE)
write.csv(rates, "results/estimated_rates.csv", row.names = FALSE)
write.csv(data.frame(station = stations,
                     expected_departures_per_day = unname(demand),
                     constant_bikes = unname(placements$constant),
                     rate_based_bikes = unname(placements$rate_based)),
          "results/placements.csv", row.names = FALSE)
write.csv(comparison$daily, "results/daily_comparison.csv", row.names = FALSE)
write.csv(comparison$overall, "results/overall_comparison.csv", row.names = FALSE)

cat("Placement comparison complete.\n")
cat("Observation window: 2022-02-16 to 2022-02-21 (six complete days)\n")
cat("Simulation: 100 days starting 2022-02-22; fleet size:", total_bikes, "\n")
cat("Rates here are observed-departure rates, without the availability adjustment.\n")
print(comparison$overall)
cat("Files written under results/: placements.csv, daily_comparison.csv,",
    "overall_comparison.csv, estimated_rates.csv\n")
