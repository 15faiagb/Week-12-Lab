# Week-12-Lab

## Overview

This repository contains two functions that work together to help determine which stations bikes should be placed at within a bike-share network to facilitate maximum availability.

Together, these functions generate simulated bike-share network arrivals based on real bike share network data (corrected for gaps in availability to accurately represent demand), and evaluate bike placement decisions based on their ability to meet demand.

## Packages Required

The following packages are required to run the functions in this repository:

- tidyverse

- lubridate
  
- testthat
  
- dplyr
  
- hms

## Repository Structure

### README.MD

- This file, a markdown file explaining the repository, its structure, and the packages that are required to run it.

### Data

- bike_df.csv

  - Copy of sample_bike.csv from the week 10 lab, a CSV file consisting of 6,389 real events (a departure and its respective arrival) with origin, destination, start time, end time, and customer type columns for each event.

### Evaluating Placements - Week 12.R

- A set of simulations and tests using the functions in bike_placement.R to generated simulated and non-simulated data, conduct outcomes for the simulated data, and evaluate placements.

### bike_placement.R

- R script file containing five functions:

  - arrival_inventory()

    - Compares simulated requests to a placement number of bikes at each station

    - Assesses whether requests are served or un-served depending on placement number

  - make_placements()

    - Creates candidate placements based on a fixed fleet number and supplied demand for a set of supplied stations

  - demand_from_rates()

    - Determines depatures per day for each station based on rates for each origin-destination station pair

  - simulate_arrivals()

    - Generates simulated bike-share network data based on week 11 hourly rate data generated through a NHPP using thinning

  - evaluate_placements()

    -  Determines the efficiency of bike-share network placements by using week 11 hourly rate data to assess the percentage of requests that are served at each station

### run_analysis.R

- R script file that:
  - Reads the original, real bike arrival/departure CSV
  - Estimates true availability-corrected rates based on the real bike data
  - Runs the comparison between real and simulated data
  - Saves result tables

### test_bike_placement.R

- R script file containing lightweight checks on the functions in bike_placement.R that evaluate:

  - Whether bikes are conserved by performing the function

  - Whether un-served requests are properly accounted for
