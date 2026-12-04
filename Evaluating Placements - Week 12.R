#making inventory tracker

arrival_inventory <- function(arrivals, initial_inventory){
  if(!all(c("origin", "destination", "arrival_time") %in% names(arrivals))) {
    stop("arrivals must have origin, destination, arrival_time")
  }
  stations <- names(initial_inventory)
  
  if(any(initial_inventory < 0)){
    stop("initial_inventory must be a value greater than 0")
  }
  
  inventory <- initial_inventory
  
  results <- data.frame(station = character(),
                        time = as.POSIXct(character(),
                                          tz = "UTC"),
                        event = character(),
                        change = numeric(),
                        availability = numeric(),
                        fufilled_req = logical()
  )
  for (i in seq_len(nrow(arrivals))) {
    origin <- arrivals$origin[i]
    destination <- arrivals$destination[i]
    time <- arrivals$arrival_time[i]
    
    
    if(!origin %in% stations || !destination %in% stations){
      stop ("arrivals has unknown station value")
    }
    if (inventory[origin] > 0) {
      inventory[origin] <- inventory[origin] - 1
      inventory[destination] <- inventory[destination] + 1
      
      
      results <- rbind(results, data.frame(station = origin,
                                           time = time,
                                           event = "trip",
                                           change = -1,
                                           inventory = inventory[origin],
                                           fufilled_req = TRUE
      ))
    }
  }
  return(results)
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