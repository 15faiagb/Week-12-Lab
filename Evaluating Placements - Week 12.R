#making inventory tracker/simulating requests

arrival_inventory <- function(arrivals, initial_inventory){
  if(!all(c("origin", "destination", "arrival_time") %in% names(arrivals))) {
    stop("arrivals must have origin, destination, arrival_time")
  }
  stations <- names(initial_inventory)
  
  if(any(initial_inventory < 0)){
    stop("initial_inventory must be a value greater than 0")
  }
  
  arrivals <- arrivals[order(arrivals$arrival_time), ]
  inventory <- initial_inventory
  fufilled_sum <- 0
  
  results <- data.frame(station = character(),
                        time = as.POSIXct(character(),
                                          tz = "UTC"),
                        event = character(),
                        change = numeric(),
                        inventory = numeric(),
                        fufilled_req = logical(),
                        fufilled_sum = numeric()
  )
  for (i in seq_len(nrow(arrivals))) {
    origin <- arrivals$origin[i]
    destination <- arrivals$destination[i]
    time <- arrivals$arrival_time[i]
    
    
    if(!origin %in% stations || !destination %in% stations){
      stop ("arrivals has unknown station value")
    }
    
    fufilled <- inventory[origin] > 0
    
    
    if (fufilled) {
      inventory[origin] <- inventory[origin] - 1
      inventory[destination] <- inventory[destination] + 1
      fufilled_sum <- fufilled_sum + 1
    }
    
    results <- rbind(results, data.frame(station = origin,
                                         time = time,
                                         event = "trip",
                                         change = -1,
                                         inventory = as.numeric(inventory[stations]),
                                         fufilled_req = fufilled,
                                         fufilled_sum = fufilled_sum
    ))
  }
  return(list(results = results))
}



#simulating placements

arrivals_ex <- data.frame(origin = c("12", "9", "12", "9"), 
                          destination = c("9", "12", "9", "12"),
                          arrival_time = as.POSIXct(
                            c("2022-02-22 05:45:32",
                              "2022-02-22 08:04:50",
                              "2022-02-22 11:11:58",
                              "2022-02-22 13:31:50"
                            ),
                            tz = "UTC"))

even_dist <- c("9" = 25, "12" = 25)
demand_dist <- c("9" = 40, "12" = 10)

even_dist_df <- arrival_inventory(arrivals_ex, even_dist)
even_dist_df

demand_dist_df <- arrival_inventory(arrivals_ex, demand_dist)
demand_dist_df





#evaluating placements - 1 day sim

one_day <- arrivals |> 
  filter(as.Date(arrivals$arrival_time) == as.Date("2022-02-22"),
         origin %in% c("9", "12"),
         destination %in% c("9", "12"))

even_dist_small <- arrival_inventory(one_day, even_dist)
even_dist_small




#evaluating placements - 100 day sim

less_stations <- arrivals |> 
  mutate(origin = as.character(origin),
         destination = as.character(destination)) |> 
  filter(origin %in% c("9", "12"),
         destination %in% c("9", "12"))

simulation_100 <- function(less_stations, initial_even, initial_demand){
  
  days <- seq(min(as.Date(less_stations$arrival_time)),
              by = "day",
              length = 100)
  
  inventory_even <- initial_even
  daily_results_even <- list()
  
  inventory_demand <- initial_demand
  daily_results_demand <- list()

             
  for (d in days) {
        
        daily_arrivals <- less_stations[
          as.Date(less_stations$arrival_time) == d,
        ]
        even_sim <- arrival_inventory(daily_arrivals, inventory_even)
        inventory_even <- even_sim$final_inventory
        daily_results_even[[as.character(d)]] <- even_sim$results
        
        demand_sim <- arrival_inventory(daily_arrivals, inventory_demand)
        inventory_demand <- demand_sim$final_inventory
        daily_results_demand[[as.character(d)]] <- demand_sim$results

  }
  results <- list(inventory_even = inventory_even,
                  even_results = daily_results_even,
                  inventory_demand = inventory_demand,
                  demand_results = daily_results_demand)
  
  return(results)
  }


simulation_100(less_stations, even_dist, demand_dist)
demand_dist_small <- arrival_inventory(one_day, demand_dist)
demand_dist_small

