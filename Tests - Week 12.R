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


inventry_test <- inventory |> 
  filter(station == "10",
         hour(time) == 8,
         time >= as.POSIXct("2022-02-16 08:00:00", tz = "UTC"),
         time < as.POSIXct("2022-02-22 09:00:00", tz = "UTC")) |> 
  select(time, change, count, next_time)
inventry_test

inventry_test <- inventry_test |> 
  mutate(seconds = as.numeric(
    difftime(next_time, time, units = "secs")
  ),
  seconds_available = ifelse(count > 0,
                             seconds, 0)) |>
  select(time, count, next_time, seconds, seconds_available)
inventry_test
sum(inventry_test$seconds)
sum(inventry_test$seconds_available)
# 21600/21600 = 1.0

#bike_test/inventory_test = 1/3 / 1 = 0.33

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
  expect_equal(nrow(zero_arrivals), 0)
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
                  %in% (C(rates$origin, rates$destination))))
  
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
                                  "2022-03-01, 00:00:00",
                                  "2022-03-08 00:00:00")
  nrow(simulation)
})

actual_count <- 7 * sum(count_test_rate$rate)

actual_count
mean(count_sim, na.rm = TRUE)
