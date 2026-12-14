# Indian Aviation Delay Dashboard

An interactive R Shiny dashboard that explores flight delays across Indian airports from January 2023 to December 2025. You can look at airport traffic, compare how airlines perform, see which factors actually drive delays, and estimate the chance that a given flight will be delayed.

**Live dashboard:** [link](https://01a23060-da97-7491-e794-28a4a02ba9cb.share.connect.posit.cloud/)

## Dataset

- **Source:** [Indian Flight Delay Datasets](https://www.kaggle.com/datasets/leofire123/indian-flight-delay-datasets) on Kaggle
- **File used:** `india_flight_delay_model_input.csv`
- **Size:** 150,000 flights, 23 columns, 9 airlines, 86 airports
- **Key columns:** flight date, airline, origin and destination airport, scheduled departure time, weekend and peak-hour flags, weather readings (temperature, humidity, wind, visibility, rainfall, cloud cover), origin congestion index, previous flight delay, turnaround risk index, and departure delay in minutes
- `india_states.geojson` holds the India state boundaries used to draw the map.

## What the dashboard shows

| Tab | What you can do |
|---|---|
| **Overview** | See an airport traffic map, a delay-severity donut chart (filter by airline), route performance (filter by origin and destination) and the daily delay trend (filter by date and severity). |
| **Analysis** | Compare delay performance and trends across airlines. |
| **Delay Factors** | Pick a factor and see how departure delay changes with it (a scatter plot you can resample) next to that factor's distribution. Shows which variables matter and that weather plays only a small role. |
| **Chance of Delay** | Enter your origin, destination, date and time to get the probability of your flight being delayed by more or less than a chosen number of minutes, plus the probability of each delay category (On Time, Short, Moderate, Heavy). |

## How the delay predictor works

1. Flights are split into 8 groups by three yes/no questions: is the origin one of the 8 busiest airports, is the destination one of them, and is the departure in peak hours.
2. For each group, a **lognormal distribution** is fitted to the delays of delayed flights using **maximum likelihood estimation** (`optim` in R). Lognormal fit better than normal when the two were compared using AIC.
3. When you enter your flight details, the app finds your group and reads probabilities off that group's fitted distribution.

## Run it on your own computer

1. Install [R](https://cran.r-project.org/) and [RStudio](https://posit.co/download/rstudio-desktop/).
2. Download this repo (green **Code** button → **Download ZIP**) and unzip it, or clone it with Git.
3. Double-click `Indian Aviation Delay Dashboard.Rproj` to open the project in RStudio.
4. In the R Console, install the exact package versions this project uses:
   ```r
   renv::restore()
   ```
5. Run the app:
   ```r
   shiny::runApp()
   ```

## Files in this repo

| File | Purpose |
|---|---|
| `app.R` | The whole Shiny app (UI and server) |
| `india_flight_delay_model_input.csv` | Flight data |
| `india_states.geojson` | Map boundaries |
| `renv.lock`, `renv/`, `.Rprofile` | Record and restore the R package versions |
| `Indian Aviation Delay Dashboard.Rproj` | RStudio project file |

## Author

**Fathima Sadique**, MSc Data Science, Chennai Mathematical Institute
