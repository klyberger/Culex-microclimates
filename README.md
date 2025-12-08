# Culex-microclimates
This holds the data and code for the manuscript "Microclimate habitats of Culex mosquitoes in urban desert environments". 

Overview

This repository contains the data processing, statistical modeling, and visualization workflow used in the manuscript. The analysis quantifies microclimate conditions recorded by HOBO temperature loggers, compares them with paired macroclimate observations from nearby weather stations, and evaluates how vegetation structure and mosquito species identity influence these relationships. The project also assesses the frequency with which temperatures exceed species specific thermal limits.

All analyses were performed in R using the tidyverse ecosystem and nlme for mixed models.

Required Data

Place the following input files in the working directory:

all_hobos_trimmed.csv
Hourly or sub hourly temperature data from individual HOBO loggers, including logger ID and site ID.

all_weather.csv
Weather station temperature observations with timestamps matching the HOBO deployment period.

species_canopy.csv
Lookup table linking HOBO loggers to mosquito species identity, canopy cover percentage, and species specific thermal maxima.

These files must include the following variables:

HOBO data: hobo_number, Site_Number, Date_Time, Temperature

Weather data: Date_Time, Temperature

Species and habitat data: hobo_number, species, percent_cover, therm_max

Required R Packages

The workflow uses the following libraries:

tidyverse
lubridate
patchwork
viridis
nlme
