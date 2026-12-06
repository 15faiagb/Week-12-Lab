# Bike-share placement analysis for Lab 12
#
# Workflow:
#   cleaned Week 11 trips -> estimate_arrival_rates() -> simulate_arrivals()
#   -> candidate starting placements -> arrival_inventory() -> compare metrics
#
# Source this file after the Week 11 functions have been defined or sourced.
# The simulator expects arrivals with origin, destination, arrival_time and
# the Week 11 hourly arrival rates in requests per hour.

#' Simulate requests against one placement of bikes
#'
#' Process arrivals chronologically. A request is served when its origin has
#' a bike; the bike is moved immediately to the destination. Requests from an
#' empty origin are counted as unserved and leave inventory unchanged.
#'
#' @param arrivals Data frame with `origin`, `destination`, and `arrival_time`.
#' @param initial_inventory Named nonnegative whole-number vector; names are
#'   station labels and values are starting bike counts.
#' @return A list with `results` (one row per request), `final_inventory`, and
#'   `summary`. Each results row records the origin inventory after the request,
#'   cumulative bikes taken from that origin, and cumulative unserved requests.
#' @examples
#' # sim <- arrival_inventory(arrivals, c("A" = 5, "B" = 5))
arrival_inventory <- function(arrivals, initial_inventory) {
  needed <- c("origin", "destination", "arrival_time")
  if (!is.data.frame(arrivals) || !all(needed %in% names(arrivals))) {
    stop("`arrivals` must have columns: origin, destination, arrival_time.")
  }
  if (!is.numeric(initial_inventory) || length(initial_inventory) == 0 ||
      is.null(names(initial_inventory)) || any(names(initial_inventory) == "") ||
      anyDuplicated(names(initial_inventory)) || any(!is.finite(initial_inventory)) ||
      any(initial_inventory < 0) || any(initial_inventory != floor(initial_inventory))) {
    stop("`initial_inventory` must be a named vector of nonnegative whole numbers.")
  }
  if (anyNA(arrivals$origin) || anyNA(arrivals$destination) ||
      any(!arrivals$origin %in% names(initial_inventory)) ||
      any(!arrivals$destination %in% names(initial_inventory))) {
    stop("Every arrival origin and destination must be in initial_inventory.")
  }
  if (!inherits(arrivals$arrival_time, "POSIXct") || anyNA(arrivals$arrival_time)) {
    stop("`arrival_time` must contain non-missing POSIXct values.")
  }

  arrivals <- arrivals[order(arrivals$arrival_time), , drop = FALSE]
  inventory <- initial_inventory
  cumulative_taken <- stats::setNames(rep(0, length(inventory)), names(inventory))
  served_total <- 0L
  unserved_total <- 0L
  n_requests <- nrow(arrivals)
  fulfilled <- logical(n_requests)
  inventory_after <- numeric(n_requests)
  taken_from_origin <- numeric(n_requests)
  unserved_running <- integer(n_requests)

  for (i in seq_len(n_requests)) {
    origin <- as.character(arrivals$origin[i])
    destination <- as.character(arrivals$destination[i])
    served <- inventory[origin] > 0
    if (served) {
      inventory[origin] <- inventory[origin] - 1
      inventory[destination] <- inventory[destination] + 1
      cumulative_taken[origin] <- cumulative_taken[origin] + 1
      served_total <- served_total + 1L
    } else {
      unserved_total <- unserved_total + 1L
    }
    fulfilled[i] <- served
    inventory_after[i] <- inventory[origin]
    taken_from_origin[i] <- cumulative_taken[origin]
    unserved_running[i] <- unserved_total
  }

  results <- data.frame(
    origin = as.character(arrivals$origin),
    destination = as.character(arrivals$destination),
    arrival_time = arrivals$arrival_time,
    event = ifelse(fulfilled, "served", "unserved"),
    inventory_after = inventory_after,
    bikes_taken_from_origin = taken_from_origin,
    fulfilled = fulfilled, unserved_total = unserved_running,
    stringsAsFactors = FALSE
  )

  summary <- data.frame(
    total_requests = nrow(arrivals), served = served_total,
    unserved = unserved_total,
    satisfaction_pct = if (nrow(arrivals)) 100 * served_total / nrow(arrivals) else NA_real_
  )
  list(results = results, final_inventory = inventory, summary = summary,
       cumulative_taken = cumulative_taken)
}

#' Create two candidate placements for a fixed fleet
#'
#' @param stations Character vector of station labels.
#' @param total_bikes Nonnegative whole number of bikes to allocate.
#' @param demand Named nonnegative numeric weights, usually estimated
#'   departures by station. Must have one value per station.
#' @return A list with named vectors `even` and `demand` summing to total_bikes.
#' @examples
#' make_placements(c("A", "B"), 20, c(A = 8, B = 2))
make_placements <- function(stations, total_bikes, demand) {
  if (!is.character(stations) || length(stations) == 0 || anyNA(stations) ||
      anyDuplicated(stations)) stop("`stations` must be unique station labels.")
  if (!is.numeric(total_bikes) || length(total_bikes) != 1 ||
      !is.finite(total_bikes) || total_bikes < 0 || total_bikes != floor(total_bikes)) {
    stop("`total_bikes` must be one nonnegative whole number.")
  }
  if (!is.numeric(demand) || is.null(names(demand)) || anyDuplicated(names(demand)) ||
      !setequal(names(demand), stations) || any(!is.finite(demand)) || any(demand < 0)) {
    stop("`demand` must be a nonnegative named value for every station.")
  }

  n <- length(stations)
  even <- rep(total_bikes %/% n, n)
  even[seq_len(total_bikes %% n)] <- even[seq_len(total_bikes %% n)] + 1
  names(even) <- stations

  weights <- demand[stations]
  if (sum(weights) == 0) weights[] <- 1
  raw <- total_bikes * weights / sum(weights)
  by_demand <- floor(raw)
  remainder <- total_bikes - sum(by_demand)
  if (remainder > 0) {
    order_remainder <- order(raw - by_demand, decreasing = TRUE)
    by_demand[order_remainder[seq_len(remainder)]] <-
      by_demand[order_remainder[seq_len(remainder)]] + 1
  }
  names(by_demand) <- stations
  list(even = even, demand = by_demand)
}

#' Summarize expected user arrivals by origin station
#'
#' Sum the hourly origin-destination rates over destinations and hours. Missing
#' estimates are omitted from the sum, matching the Lab 11 simulator's choice
#' to treat an unestimable pair-hour as zero for simulation.
#'
#' @param rates Data frame with origin, destination, hour, and rate columns.
#' @param stations Optional full set of station labels to retain, including
#'   stations with no rate rows.
#' @return A named numeric vector of expected departures per day by station.
#' @examples
#' # weights <- demand_from_rates(rates)
demand_from_rates <- function(rates, stations = NULL) {
  needed <- c("origin", "destination", "hour", "rate")
  if (!is.data.frame(rates) || !all(needed %in% names(rates))) {
    stop("`rates` must have origin, destination, hour, and rate columns.")
  }
  if (is.null(stations)) stations <- sort(unique(c(as.character(rates$origin),
                                                    as.character(rates$destination))))
  if (!is.character(stations) || length(stations) == 0 || anyNA(stations) ||
      anyDuplicated(stations)) stop("`stations` must be unique station labels.")
  if (any(!as.character(rates$origin) %in% stations) ||
      any(!as.character(rates$destination) %in% stations)) {
    stop("All rate-table stations must be included in `stations`.")
  }
  if (!is.numeric(rates$rate) || any(rates$rate < 0, na.rm = TRUE)) {
    stop("`rate` must be nonnegative numeric values or NA.")
  }
  weights <- stats::setNames(rep(0, length(stations)), stations)
  totals <- tapply(ifelse(is.na(rates$rate), 0, rates$rate),
                   as.character(rates$origin), sum)
  weights[names(totals)] <- totals
  weights
}

#' Simulate requests from hourly NHPP rates using thinning
#'
#' This is a base-R implementation of the Week 11 `simulate_arrivals()`
#' interface. It uses the maximum hourly rate for each OD pair to generate
#' candidates, then accepts each candidate at rate(hour) / maximum.
#'
#' @param rates Data frame with origin, destination, hour (0-23), and rate.
#'   NA rates are treated as zero, following the Week 11 simulation choice.
#' @param start_time,end_time POSIXct values or strings defining [start, end).
#' @return Time-sorted data frame with origin, destination, arrival_time.
#' @examples
#' # simulate_arrivals(rates, "2022-02-22", "2022-02-23")
simulate_arrivals <- function(rates, start_time, end_time) {
  needed <- c("origin", "destination", "hour", "rate")
  if (!is.data.frame(rates) || !all(needed %in% names(rates))) {
    stop("`rates` must have origin, destination, hour, and rate columns.")
  }
  if (!is.numeric(rates$hour) || anyNA(rates$hour) || any(!rates$hour %in% 0:23)) {
    stop("`hour` must contain integers from 0 through 23.")
  }
  if (!is.numeric(rates$rate) || any(rates$rate < 0, na.rm = TRUE) ||
      any(!is.finite(rates$rate[!is.na(rates$rate)]))) {
    stop("`rate` must contain nonnegative finite values or NA.")
  }
  if (anyDuplicated(rates[c("origin", "destination", "hour")])) {
    stop("There must be at most one rate per origin, destination, and hour.")
  }
  start_time <- as.POSIXct(start_time, tz = "UTC")
  end_time <- as.POSIXct(end_time, tz = "UTC")
  if (length(start_time) != 1 || length(end_time) != 1 || is.na(start_time) ||
      is.na(end_time) || end_time < start_time) {
    stop("`end_time` must be a valid time at or after `start_time`.")
  }
  arrivals <- data.frame(origin = character(), destination = character(),
                         arrival_time = as.POSIXct(character(), tz = "UTC"))
  duration_hours <- as.numeric(difftime(end_time, start_time, units = "hours"))
  if (duration_hours == 0 || nrow(rates) == 0) return(arrivals)

  pairs <- unique(rates[c("origin", "destination")])
  for (k in seq_len(nrow(pairs))) {
    pair_rows <- rates$origin == pairs$origin[k] &
      rates$destination == pairs$destination[k]
    hourly <- rep(0, 24)
    hourly[rates$hour[pair_rows] + 1] <- ifelse(is.na(rates$rate[pair_rows]),
                                                0, rates$rate[pair_rows])
    maximum <- max(hourly)
    if (maximum == 0) next
    candidate_hours <- numeric()
    elapsed <- 0
    repeat {
      elapsed <- elapsed + stats::rexp(1, rate = maximum)
      if (elapsed >= duration_hours) break
      candidate_hours <- c(candidate_hours, elapsed)
    }
    if (!length(candidate_hours)) next
    candidate_times <- start_time + candidate_hours * 3600
    candidate_hour <- as.integer(format(candidate_times, "%H", tz = "UTC"))
    keep <- stats::runif(length(candidate_times)) < hourly[candidate_hour + 1] / maximum
    if (any(keep)) {
      arrivals <- rbind(arrivals, data.frame(
        origin = as.character(pairs$origin[k]),
        destination = as.character(pairs$destination[k]),
        arrival_time = candidate_times[keep]
      ))
    }
  }
  arrivals[order(arrivals$arrival_time), , drop = FALSE]
}

#' Compare placements on the same simulated daily requests
#'
#' Calls the Week 11 `simulate_arrivals()` once per day, then applies each
#' placement to that same day's requests. Inventory carries over between days.
#'
#' @param rates Week 11 rate table with origin, destination, hour, rate.
#' @param placements Named list of named inventory vectors.
#' @param start_date First simulation date, convertible to Date.
#' @param n_days Positive whole number of simulated days.
#' @param seed Optional random seed for reproducibility.
#' @return List with `daily` placement-by-day metrics, `overall` summaries,
#'   and `final_inventory` for each placement.
#' @examples
#' # comparison <- evaluate_placements(rates, placements, "2022-02-22", 100)
evaluate_placements <- function(rates, placements, start_date, n_days = 100,
                                seed = NULL) {
  if (!is.list(placements) || length(placements) < 2 ||
      is.null(names(placements)) || any(names(placements) == "")) {
    stop("`placements` must be a named list with at least two inventory vectors.")
  }
  if (!is.numeric(n_days) || length(n_days) != 1 || !is.finite(n_days) ||
      n_days < 1 || n_days != floor(n_days)) stop("`n_days` must be a positive whole number.")
  if (!is.null(seed)) set.seed(seed)

  stations <- names(placements[[1]])
  if (is.null(stations) || anyDuplicated(stations) ||
      !all(vapply(placements, function(x) identical(names(x), stations), logical(1)))) {
    stop("Every placement must use the same station names in the same order.")
  }
  fleet_sizes <- vapply(placements, sum, numeric(1))
  if (length(unique(fleet_sizes)) != 1) stop("All placements must use the same fleet size.")

  day0 <- as.Date(start_date)
  if (is.na(day0)) stop("`start_date` must be a valid date.")
  inventory <- placements
  daily_rows <- vector("list", n_days * length(placements))
  row_i <- 0L

  for (d in seq_len(n_days)) {
    day <- day0 + (d - 1)
    day_start <- as.POSIXct(day, tz = "UTC")
    day_end <- as.POSIXct(day + 1, tz = "UTC")
    arrivals <- simulate_arrivals(rates, day_start, day_end)
    for (p in names(placements)) {
      sim <- arrival_inventory(arrivals, inventory[[p]])
      inventory[[p]] <- sim$final_inventory
      row_i <- row_i + 1L
      daily_rows[[row_i]] <- data.frame(
        day = day, placement = p,
        total_requests = sim$summary$total_requests,
        served = sim$summary$served, unserved = sim$summary$unserved,
        satisfaction_pct = sim$summary$satisfaction_pct
      )
    }
  }
  daily <- do.call(rbind, daily_rows)
  rownames(daily) <- NULL
  overall <- aggregate(cbind(total_requests, served, unserved) ~ placement,
                       data = daily, FUN = sum)
  overall$mean_served_per_day <- overall$served / n_days
  overall$satisfaction_pct <- ifelse(overall$total_requests > 0,
                                     100 * overall$served / overall$total_requests,
                                     NA_real_)
  list(daily = daily, overall = overall, final_inventory = inventory)
}

# Example wiring (run after sourcing Week 11 functions and loading `arrivals`):
#
# stations <- sort(unique(c(as.character(rates$origin),
#                           as.character(rates$destination))))
# demand <- demand_from_rates(rates, stations)
# placements <- make_placements(stations, total_bikes = 100, demand = demand)
# comparison <- evaluate_placements(rates, placements, "2022-02-22",
#                                   n_days = 100, seed = 1560)
# comparison$overall
