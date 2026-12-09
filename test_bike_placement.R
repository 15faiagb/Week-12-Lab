source("bike_placement.R")
source("run_analysis.R")

# A bike can serve one request, then the next request from that empty station goes unserved
two_requests <- data.frame(
  origin = c("A", "A"),
  destination = c("B", "B"),
  arrival_time = as.POSIXct(
    c("2024-01-01 08:00:00", "2024-01-01 08:01:00"),
    tz = "UTC"
  )
)

result <- arrival_inventory(two_requests, c(A = 1, B = 0))

stopifnot(
  result$summary$served == 1,
  result$summary$unserved == 1,
  result$final_inventory["A"] == 0,
  result$final_inventory["B"] == 1,
  sum(result$final_inventory) == 1
)

# hourly rates by station
rates <- data.frame(
  origin = c("A", "A", "B"),
  destination = c("B", "B", "A"),
  hour = c(8, 9, 8),
  rate = c(2, NA, 3)
)

demand <- demand_from_rates(rates, c("A", "B", "C"))

stopifnot(
  demand["A"] == 2,
  demand["B"] == 3,
  demand["C"] == 0
)


# zero rates should produce no requests
zero_rates <- data.frame(
  origin = "A",
  destination = "B",
  hour = 0,
  rate = 0
)

arrivals <- simulate_arrivals(
  zero_rates,
  "2024-01-01",
  "2024-01-02"
)

stopifnot(
  nrow(arrivals) == 0,
  all(c("origin", "destination", "arrival_time") %in% names(arrivals))
)


# 
toy_arrivals <- data.frame(
  origin = c("A", "A", "B", "A"),
  destination = c("B", "B", "A", "B"),
  arrival_time = as.POSIXct(c("2024-01-01 08:00:00", "2024-01-01 08:01:00",
                              "2024-01-01 08:02:00", "2024-01-01 08:03:00"),
                            tz = "UTC")
)

toy_arrivals


{
  same <- data.frame(origin = "A", destination = "A",
                     arrival_time = as.POSIXct("2024-01-01 09:00:00", tz = "UTC"))
  out <- arrival_inventory(same, c(A = 2))
  expect_equal(out$summary$served, 1)
  expect_equal(unname(out$final_inventory), 2)
  empty <- toy_arrivals[FALSE, ]
  empty_out <- arrival_inventory(empty, c(A = 1, B = 1))
  expect_equal(empty_out$summary$total_requests, 0)
  expect_equal(unname(empty_out$final_inventory), c(1, 1))
  expect_error(arrival_inventory(toy_arrivals, c(A = -1, B = 2)))
}

{
  plans <- make_placements(c("A", "B", "C"), 10, c(A = 8, B = 2, C = 0))
  expect_equal(sum(plans$even), 10)
  expect_equal(sum(plans$demand), 10)
  expect_equal(unname(plans$even), c(4, 3, 3))
  expect_equal(unname(plans$demand), c(8, 2, 0))
  expect_error(make_placements(c("A", "B"), 3, c(A = 1)))
}

{
  rates <- data.frame(origin = c("A", "A", "B"),
                      destination = c("B", "B", "A"),
                      hour = c(8, 9, 8), rate = c(2, NA, 3))
  expect_equal(demand_from_rates(rates, c("A", "B", "C")),
               c(A = 2, B = 3, C = 0))
}

{
  rates <- data.frame(origin = c("A", "B"), destination = c("B", "A"),
                      hour = c(8, 17), rate = c(2, 1))
  plans <- list(constant = c(A = 5, B = 5),
                arrival_rate = c(A = 7, B = 3))
  result <- evaluate_placements(rates, plans, "2024-01-01", n_days = 4, seed = 1560)
  expect_equal(nrow(result$daily), 8)
  expect_true(all(result$daily$total_requests >= 0))
  expect_true(all(result$daily$served + result$daily$unserved ==
                    result$daily$total_requests))
  per_day_requests <- split(result$daily$total_requests, result$daily$day)
  expect_true(all(vapply(per_day_requests, function(x) length(unique(x)) == 1,
                         logical(1))))
  expect_equal(unname(vapply(result$final_inventory, sum, numeric(1))), c(10, 10))
  expect_true(all(result$overall$mean_served_per_day >= 0))
  expect_true(all(result$overall$satisfaction_pct >= 0 &
                    result$overall$satisfaction_pct <= 100))
}

cat("All bike placement checks passed.\n")
<<<<<<< Updated upstream
=======

>>>>>>> Stashed changes
