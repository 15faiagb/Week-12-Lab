source("bike_placement.R")

expect_equal <- function(object, expected, tolerance = 1e-8) {
  if (!isTRUE(all.equal(object, expected, tolerance = tolerance))) {
    stop("Check failed: values differ.\nActual: ", paste(object, collapse = ", "),
         "\nExpected: ", paste(expected, collapse = ", "))
  }
}
expect_true <- function(value) if (!isTRUE(value)) stop("Check failed: expected TRUE.")
expect_error <- function(expr) {
  failed <- FALSE
  tryCatch(force(expr), error = function(e) failed <<- TRUE)
  if (!failed) stop("Check failed: expected an error.")
}

toy_arrivals <- data.frame(
  origin = c("A", "A", "B", "A"),
  destination = c("B", "B", "A", "B"),
  arrival_time = as.POSIXct(c("2024-01-01 08:00:00", "2024-01-01 08:01:00",
                              "2024-01-01 08:02:00", "2024-01-01 08:03:00"),
                            tz = "UTC")
)

{
  out <- arrival_inventory(toy_arrivals, c(A = 1, B = 0))
  expect_equal(out$summary$total_requests, 4)
  expect_equal(out$summary$served, 3)
  expect_equal(out$summary$unserved, 1)
  expect_equal(out$summary$satisfaction_pct, 75)
  expect_equal(unname(out$final_inventory), c(0, 1))
  expect_equal(sum(out$final_inventory), 1)
  expect_equal(out$results$unserved_total, c(0, 1, 1, 1))
  expect_equal(out$results$bikes_taken_from_origin, c(1, 1, 1, 2))
  expect_true(all(out$results$inventory_after >= 0))
}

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


#Rate Estimation

bikes_test <- bikes |> 
  filter(start_station == "10",
         end_station == "12",
         start_time >= as.POSIXct("2022-02-16", tz = "UTC"),
         start_time < as.POSIXct("2022-02-22", tz = "UTC"),
         hour(start_time) == 8) |> 
  mutate(date = as.Date(start_time)) |> 
  count(date) |> 
  complete(date = seq(as.Date("2022-02-16"),
                      as.Date("2022-02-22"),
                      by = "day"))

bikes_test
# 2/6 = 1/3


inventory_test <- inventory |> 
  filter(station == "10",
         hour(time) == 8,
         time >= as.POSIXct("2022-02-16 08:00:00", tz = "UTC"),
         time < as.POSIXct("2022-02-22 09:00:00", tz = "UTC")) |> 
  select(time, change, count, next_time)
inventory_test

inventory_test <- inventory_test |> 
  mutate(seconds = as.numeric(
    difftime(next_time, time, units = "secs")
  ),
  seconds_available = ifelse(count > 0,
                             seconds, 0)) |>
  select(time, count, next_time, seconds, seconds_available)
inventory_test
sum(inventory_test$seconds)
sum(inventory_test$seconds_available)
# 21600/21600 = 1.0

#bike_test/inventory_test = 1/3 / 1 = 0.33
result <- estimate_arrival_rates(bikes, "2022-02-16", "2022-02-22")
head(result)

rates <- result$rates
inventory <- result$inventory

rate_test <- rates |> 
  filter(
    origin == "10",
    destination =="12",
    hour == 8) |> 
  select(observed_rate, availability, rate)
rate_test
# rate = 0.33 - matches!!


#arrival sim checks
#zero rates
zero_rate <- data.frame(origin = "9",
                        destination = "12",
                        hour = 0:23,
                        rate = rep(0, 24))
zero_arrival <- simulate_arrivals(zero_rate, 
                                  "2022-02-16 00:00:00",
                                  "2022-02-17 00:00:00")

test_that("zero rates = no arrivals", {
  expect_equal(nrow(zero_arrival), 0)
})

#simulated times, stations, acceptance probabilities = valid
#simulated times
start = as.POSIXct("2022-02-22 08:00:00", tz = "UTC")
end = as.POSIXct("2023-02-22 00:00:00", tz = "UTC")

test_that("simulated times are valid", {
  expect_true(all(arrivals$arrival_time >= start))
  expect_true(all(arrivals$arrival_time < end))
})

#stations
test_that("simulated stations are valid", {
  expect_true(all(arrivals$destination %in% rates$destination))
  expect_true(all(arrivals$origin %in% rates$origin))
  expect_true(all(c(arrivals$origin, arrivals$destination)
                  %in% (c(rates$origin, rates$destination))))
  
})

#acceptance probabilities
test_that("acceptance probabilities are valid", {
  accept_prob <- rates |> 
    group_by(origin, destination) |> 
    mutate(max_hour_rate = max(rate),
           prob = ifelse(max_hour_rate > 0 & !is.na(rate),
                         rate / max_hour_rate, 0)) |> 
    ungroup()
  expect_true(all(accept_prob$prob >= 0))
  expect_true(all(accept_prob$prob <= 1))
})


#comparing counts
count_test <- rates |> 
  filter(!is.na(rate), rate > 0) |> 
  arrange(desc(rate)) |>
  select(origin, destination)

count_test_rate <- rates |> 
  filter(origin == count_test$origin,
         destination == count_test$destination)

count_sim <- replicate(100, {
  simulation <- simulate_arrivals(count_test_rate, 
                                  "2022-02-16 00:00:00",
                                  "2022-02-22 00:00:00")
  nrow(simulation)
})

actual_count <- 7 * sum(count_test_rate$rate)

actual_count
mean(count_sim, na.rm = TRUE)
