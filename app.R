#-----------------------------------
#-----------------------------------

#libraries
library(shiny)
library(ggthemes)
library(tidyverse)
library(bslib)
library(leaflet)
library(sf)
library(plotly)

#-----------------------------------
#-----------------------------------

#Data
df <- read.csv("india_flight_delay_model_input.csv")

#-----------------------------------
#-----------------------------------

#Data Prep:

#-Date conversion
df$Flight_Date <- as.Date(df$Flight_Date)

#- Add column 'Delay_Severity'
df <- df %>%
  mutate(Delay_Severity = case_when(
    Departure_Delay == 0 ~ "On Time",
    Departure_Delay < 40 ~ "Short Delay",
    Departure_Delay < 60 ~ "Moderate Delay",
    Departure_Delay >= 60 ~ "Heavy Delay"
  ))

df <- df %>%
  mutate(Delay_Severity = factor(Delay_Severity,
                                 levels = c("On Time", "Short Delay", "Moderate Delay", "Heavy Delay")))

#-Create a new table for Airports Latitude/Longitude
airports <- tribble(
  ~code,  ~lon,   ~lat,
  "BOM",  72.87,  19.09,
  "CCU",  88.45,  22.65,
  "HYD",  78.43,  17.24,
  "BLR",  77.71,  13.20,
  "AMD",  72.63,  23.07,
  "BHU",  72.19,  21.75,
  "AKD",  77.06,  20.70,
  "GWL",  78.23,  26.29,
  "COK",  76.40,  10.15,
  "BBI",  85.82,  20.24,
  "MAA",  80.17,  12.99,
  "DEL",  77.10,  28.56,
  "DIB",  95.02,  27.48,
  "VDY",  76.63,  15.17,
  "JDH",  73.05,  26.26,
  "KNU",  80.37,  26.44,
  "BKB",  73.21,  28.07,
  "JRH",  94.18,  26.73,
  "AGR",  77.96,  27.16,
  "SHL",  91.98,  25.70,
  "SXV",  78.07,  11.78,
  "ISK",  73.91,  20.12,
  "PNQ",  73.92,  18.58,
  "BHO",  77.34,  23.29,
  "IXA",  91.24,  23.89,
  "LKO",  80.88,  26.76,
  "CJB",  77.04,  11.03,
  "PBD",  69.66,  21.65,
  "IXY",  70.10,  23.11,
  "DIU",  70.92,  20.71,
  "IXG",  74.62,  15.86,
  "IDR",  75.80,  22.72,
  "IXR",  85.32,  23.31,
  "DBR",  85.92,  26.19,
  "LEH",  77.55,  34.14,
  "IXU",  75.40,  19.86,
  "IXE",  74.89,  12.96,
  "VOPN", 77.79,  14.15,
  "VTU",  NA,     NA,
  "HBX",  75.09,  15.36,
  "NDC",  77.32,  19.18,
  "IXW",  86.17,  22.81,
  "MYQ",  76.66,  12.23,
  "VOBL", 77.71,  13.20,
  "GOI",  73.83,  15.38,
  "RDP",  87.24,  23.62,
  "BDQ",  73.23,  22.34,
  "DMU",  93.77,  25.88,
  "IXC",  76.79,  30.67,
  "IXJ",  74.84,  32.69,
  "JAI",  75.81,  26.82,
  "AJL",  92.62,  23.84,
  "BHJ",  69.67,  23.29,
  "STV",  72.74,  21.11,
  "DED",  78.18,  30.19,
  "IXB",  88.33,  26.68,
  "IXZ",  92.73,  11.64,
  "PAT",  85.09,  25.59,
  "TRZ",  78.71,  10.77,
  "RAJ",  70.78,  22.31,
  "SLV",  77.07,  31.08,
  "TRV",  76.92,   8.48,
  "IXM",  78.09,   9.83,
  "CNN",  75.55,  11.92,
  "KUU",  77.15,  31.88,
  "VNS",  82.86,  25.45,
  "VTZ",  83.22,  17.72,
  "NAG",  79.05,  21.09,
  "JLR",  80.05,  23.18,
  "TIR",  79.54,  13.63,
  "VGA",  80.80,  16.53,
  "SXR",  74.77,  33.99,
  "IMF",  93.90,  24.76,
  "GOP",  83.45,  26.74,
  "JGA",  70.01,  22.46,
  "DHM",  76.26,  32.16,
  "GAU",  91.59,  26.11,
  "REW",  81.22,  24.50,
  "RPR",  81.74,  21.18,
  "GAY",  84.95,  24.74,
  "JSA",  70.86,  26.89,
  "TCR",  78.03,   8.72,
  "VOPC", 79.81,  11.97,
  "ATQ",  74.80,  31.71,
  "IXD",  81.73,  25.44,
  "UDR",  73.89,  24.62
)

#-Create a new table for Airport traffic (departures, arrivals and total for every airport)
departures <- df %>% count(Origin_Airport, name = "departures") %>%
  rename(code = Origin_Airport)

arrivals <- df %>% count(Destination_Airport, name = "arrivals") %>%
  rename(code = Destination_Airport)

airport_traffic <- full_join(departures, arrivals, by = "code") %>%
  mutate(departures = replace_na(departures, 0),
         arrivals   = replace_na(arrivals, 0),
         total      = departures + arrivals) %>%
  left_join(airports, by = "code") %>%
  filter(!is.na(lat)) %>%
  arrange(desc(total)) %>%
  mutate(
    radius = scales::rescale(sqrt(total), to = c(4, 24)),
    hover  = paste0("<b>", code, "</b><br>",
                    "Departures: ", scales::comma(departures), "<br>",
                    "Arrivals: ",   scales::comma(arrivals),   "<br>",
                    "Total: ",      scales::comma(total))
  )

#-State boundaries
states_file <- "india_states.geojson"

states <- st_read(states_file, quiet = TRUE) %>%
  mutate(name = str_to_title(STNAME))

state_labels <- suppressWarnings(st_point_on_surface(states))

#- All Routes table

route_stats <- df |>
  group_by(Origin_Airport, Destination_Airport) |>
  summarise(
    flights = n(),
    avg_delay = mean(Departure_Delay, na.rm = TRUE),
    .groups = "drop"
  ) |>
  mutate(
    Route = paste(Origin_Airport, "→", Destination_Airport)
  )

all_routes <- route_stats |>
  filter(is.finite(avg_delay)) |>
  arrange(desc(avg_delay)) |>
  mutate(
    avg_delay = round(avg_delay, 1)
  )

#-Average daily delay table
daily <- df %>%
  filter(!is.na(Flight_Date)) %>%
  group_by(Flight_Date) %>%
  summarise(
    avg_delay = mean(Departure_Delay, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(Flight_Date)

# Centered 7-day rolling average
daily$rolling7 <- as.numeric(
  stats::filter(daily$avg_delay, rep(1/7, 7), sides = 2)
)

#-Default window for the trend chart: the last 6 months of data
last_date          <- max(df$Flight_Date, na.rm = TRUE)
trend_default_start <- seq(last_date, by = "-6 months", length.out = 2)[2]

#-Extra EDA (Analysis tab): weather variables
weather_vars <- c(
  "Temperature (Celsius)" = "Temperature_C",
  "Rainfall (mm)"     = "Rainfall_mm",
  "Humidity (%)"      = "Humidity_pct",
  "Wind speed (km/h)" = "Wind_Speed_kmh",
  "Visibility (km)"   = "Visibility_km",
  "Cloud cover (%)"   = "Cloud_Cover_pct"
)

# Weather categories in a sensible order ("Cloudy" has only 4 flights, so it is left out)
weather_levels <- c("Clear/Partly Cloudy", "Rain", "Heavy Rain")

#For Delay Variables tab:

# Factors used in the tab: column name = label shown to the user
factor_labels <- c(
  Origin_Congestion_Index       = "Origin congestion",
  Turnaround_Risk_Index         = "Turnaround risk",
  Peak_Hour                     = "Peak hour",
  Previous_Flight_Delay_Minutes = "Previous flight delay",
  Rainfall_mm                   = "Rainfall",
  Is_Weekend                    = "Weekend",
  Temperature_C                 = "Temperature",
  Humidity_pct                  = "Humidity",
  Wind_Speed_kmh                = "Wind speed",
  Visibility_km                 = "Visibility",
  Cloud_Cover_pct               = "Cloud cover"
)

# Spearman correlation of each factor with delay MINUTES
corr_df <- tibble(
  variable = names(factor_labels),
  label    = unname(factor_labels),
  rho      = unname(vapply(
    names(factor_labels),
    function(v) cor(df[[v]], df$Departure_Delay, method = "spearman"),
    numeric(1)
  ))
)

# Yes/No factors: what to call 0 and 1 on the charts
binary_labels <- list(
  Peak_Hour  = c("Non-Peak", "Peak"),
  Is_Weekend = c("Weekday", "Weekend")
)

# Choices for the "Pick a factor" dropdown
factor_choices <- setNames(names(factor_labels), unname(factor_labels))

#For Predictor tab:

#-Major airports = the 8 busiest origin airports
major_airports <- df %>%
  count(Origin_Airport, sort = TRUE) %>%
  slice_head(n = 8) %>%
  pull(Origin_Airport)

#-Peak hours, read from the data (7-10 and 17-21)
peak_hours <- sort(unique(df$Scheduled_Departure_Hour[df$Peak_Hour == 1]))

#-Label each flight's origin and destination as Major or Other
df <- df %>%
  mutate(
    origin_tier = if_else(Origin_Airport %in% major_airports, "Major", "Other"),
    dest_tier   = if_else(Destination_Airport %in% major_airports, "Major", "Other")
  )

#-Lognormal MLE for the delayed minutes (same idea as your optim code)
neg_log_likelihood <- function(theta, x) {
  -sum(dlnorm(x, meanlog = theta[1], sdlog = theta[2], log = TRUE))
}

fit_lognormal <- function(x) {
  modl <- optim(par = c(mean(log(x)), sd(log(x))),
                fn = neg_log_likelihood, x = x,
                method = "L-BFGS-B",
                lower = c(-Inf, 1e-6), upper = c(Inf, Inf))
  modl$par   # c(meanlog, sdlog)
}

#-Table 1: one fitted lognormal curve per group (8 rows)
delay_curves <- df %>%
  filter(Departure_Delay > 0) %>%
  group_by(origin_tier, dest_tier, Peak_Hour) %>%
  summarise(
    n_delayed = n(),
    meanlog   = fit_lognormal(Departure_Delay)[1],
    sdlog     = fit_lognormal(Departure_Delay)[2],
    .groups   = "drop"
  )

#-Table 2: chance of being on time, per group AND weekday/weekend (16 rows)
on_time_rates <- df %>%
  group_by(origin_tier, dest_tier, Peak_Hour, Is_Weekend) %>%
  summarise(
    n_flights = n(),
    p0        = mean(Departure_Delay == 0),
    .groups   = "drop"
  )

#-Chance the delay is MORE than t minutes
prob_more_than <- function(t, p0, meanlog, sdlog) {
  (1 - p0) * (1 - plnorm(t + 0.5, meanlog = meanlog, sdlog = sdlog))
}

#-Chance the delay is BETWEEN a and b minutes (both included, a >= 1)
prob_between <- function(a, b, p0, meanlog, sdlog) {
  (1 - p0) * (plnorm(b + 0.5, meanlog = meanlog, sdlog = sdlog) -
                plnorm(a - 0.5, meanlog = meanlog, sdlog = sdlog))
}

#-Chance of each delay category
category_probs <- function(p0, meanlog, sdlog) {
  a <- plnorm(39.5, meanlog = meanlog, sdlog = sdlog)
  b <- plnorm(59.5, meanlog = meanlog, sdlog = sdlog)
  tibble(
    Delay_Severity = factor(levels(df$Delay_Severity), levels = levels(df$Delay_Severity)),
    prob = c(p0, (1 - p0) * a, (1 - p0) * (b - a), (1 - p0) * (1 - b))
  )
}

#-Airports for the From/To boxes
airport_choices <- sort(union(df$Origin_Airport, df$Destination_Airport))

#-AM/PM helpers
# 13 -> "1 PM"
fmt_hour <- function(h) {
  paste0(ifelse(h %% 12 == 0, 12, h %% 12), ifelse(h < 12, " AM", " PM"))
}
# "13:30" -> "1:30 PM"
fmt_time <- function(x) {
  h <- as.integer(substr(x, 1, 2))
  paste0(ifelse(h %% 12 == 0, 12, h %% 12), ":", substr(x, 4, 5), ifelse(h < 12, " AM", " PM"))
}
# "13:30" -> 13
hour_of <- function(x) as.integer(substr(x, 1, 2))

#-Departure times users can pick: every 15 minutes from 5:00 AM to 11:45 PM
#  (the data only has departures between 5 AM and midnight)
time_slots   <- sprintf("%02d:%02d", rep(5:23, each = 4), rep(c(0, 15, 30, 45), times = 19))
time_choices <- setNames(time_slots, fmt_time(time_slots))

#-Numbers for the Overview tab
overview_stats <- list(
  flights   = nrow(df),
  airlines  = n_distinct(df$Airline),
  airports  = length(airport_choices),
  routes    = nrow(route_stats),
  delayed   = mean(df$Departure_Delay > 0),
  avg_delay = mean(df$Departure_Delay[df$Departure_Delay > 0])
)

#-----------------------------------
#-----------------------------------

#Themes and Colours

#-Dashboard palette (dark navy background, bright accents)
dash_bg     <- "#0A1628"
dash_text   <- "#E2E8F0"
dash_muted  <- "#94A3B8"
dash_grid   <- "#1E3352"
dash_accent <- "#38BDF8"   # cyan
dash_yellow <- "#FBBF24"
dash_green  <- "#34D399"
dash_violet <- "#A78BFA"

#-bslib theme for the whole app
dash_theme <- bs_theme(
  version      = 5,
  bg           = dash_bg,
  fg           = dash_text,
  primary      = dash_accent,
  secondary    = "#1E293B",
  success      = dash_green,
  warning      = dash_yellow,
  danger       = "#F87171",
  info         = "#60A5FA",
  base_font    = font_collection(font_google("Outfit", local = FALSE),
                                 "Segoe UI", "Helvetica Neue", "Arial", "sans-serif"),
  heading_font = font_collection(font_google("Outfit", local = FALSE),
                                 "Segoe UI", "Helvetica Neue", "Arial", "sans-serif")
)

#-ggplot theme used by every chart (transparent background, light text)
theme_dash <- function(base_size = 12) {
  theme_minimal(base_size = base_size) +
    theme(
      plot.background   = element_rect(fill = "transparent", colour = NA),
      panel.background  = element_rect(fill = "transparent", colour = NA),
      panel.grid.major  = element_line(colour = dash_grid, linewidth = 0.4),
      panel.grid.minor  = element_blank(),
      text              = element_text(colour = dash_text),
      axis.text         = element_text(colour = dash_muted),
      axis.title        = element_text(colour = dash_muted),
      plot.title        = element_text(colour = "#F8FAFC"),
      plot.subtitle     = element_text(colour = dash_muted),
      legend.background = element_rect(fill = "transparent", colour = NA),
      legend.key        = element_rect(fill = "transparent", colour = NA),
      legend.text       = element_text(colour = dash_text),
      strip.text        = element_text(colour = dash_text)
    )
}

#-Colour scale for the map markers (busier airports are brighter)
traffic_pal <- colorBin(
  palette = c("#1E40AF", "#2563EB", "#38BDF8", "#A5F3FC"),
  domain  = airport_traffic$total,
  bins    = c(0, 1000, 20000, 35000, 60000)
)

#Colours for delay severity (used by the donut and every severity chart)
severity_colours <- c(
  "On Time"        = "#34D399",
  "Short Delay"    = "#38BDF8",
  "Moderate Delay" = "#FBBF24",
  "Heavy Delay"    = "#F87171"
)

#Text colour on top of each segment (dark text reads well on all the bright fills)
severity_text <- c(
  "On Time"        = "#0A1628",
  "Short Delay"    = "#0A1628",
  "Moderate Delay" = "#0A1628",
  "Heavy Delay"    = "#0A1628"
)

#Colours for the weather categories
weather_colours <- c(
  "Clear/Partly Cloudy" = dash_yellow,
  "Rain"                = dash_accent,
  "Heavy Rain"          = dash_violet
)

#-----------------------------------
#-----------------------------------

#UI
ui <- page_navbar(
  title = tagList(icon("plane"), "Indian Aviation Delay Analysis"),
  id = "page",
  theme = dash_theme,
  header = tags$head(
    tags$style(HTML("
  /* Whole page: allow vertical scrolling */
  html, body {
    min-height: 100%;
    height: auto;
    overflow-y: auto !important;
    overflow-x: hidden;
  }

  html { background-color: #060E1A; }

  body {
    position: static;
    min-height: 100vh;
    background: radial-gradient(circle at 15% 0%, #15305A 0%, #0A1628 45%, #060E1A 100%) #060E1A !important;
    background-attachment: fixed !important;
  }

  .bslib-page-fill {
    height: auto !important;
    min-height: 0 !important;
    overflow: visible !important;
  }

  /* Navbar: transparent bar with pill-shaped tabs */
  .navbar {
    background: transparent !important;
    border-bottom: 1px solid rgba(148, 163, 184, 0.12);
  }
  .navbar-brand { color: #F8FAFC !important; font-weight: 500; }
  .navbar .nav-link {
    border-radius: 999px;
    padding: 6px 18px !important;
    margin: 0 4px;
    color: #CBD5E1 !important;
    background: rgba(255, 255, 255, 0.04);
    border: 1px solid rgba(148, 163, 184, 0.18);
  }
  .navbar .nav-link:hover { background: rgba(56, 189, 248, 0.12); }
  .navbar .nav-link.active {
    background: #F8FAFC !important;
    color: #0A1628 !important;
    border-color: #F8FAFC;
  }

  /* Cards: dark glass panels */
  .card, .accordion-item {
    background: rgba(255, 255, 255, 0.035) !important;
    border: 1px solid rgba(148, 163, 184, 0.15) !important;
    border-radius: 18px !important;
    backdrop-filter: blur(8px);
  }
  .card-header, .card-footer {
    background: transparent !important;
    border-color: rgba(148, 163, 184, 0.12) !important;
    color: #F1F5F9;
    font-weight: 500;
  }
  .card-footer { color: #94A3B8; font-weight: 400; font-size: 13px; }
  .accordion-button {
    background: transparent !important;
    color: #F1F5F9 !important;
    box-shadow: none !important;
  }
  .text-muted { color: #94A3B8 !important; }

  /* Overview tab */
  .hero-title { font-size: 34px; font-weight: 500; color: #F8FAFC; margin-bottom: 6px; }
  .hero-sub   { color: #94A3B8; font-size: 16px; max-width: 900px; }
  .kpi {
    background: rgba(255, 255, 255, 0.04);
    border: 1px solid rgba(148, 163, 184, 0.15);
    border-radius: 16px;
    padding: 14px 18px;
  }
  .kpi-label { color: #94A3B8; font-size: 13px; }
  .kpi-value { color: #F8FAFC; font-size: 26px; font-weight: 500; }
  .kpi-dot { display: inline-block; width: 9px; height: 9px; border-radius: 50%; margin-right: 6px; }
  .guide-step { font-size: 13px; color: #38BDF8; letter-spacing: 0.05em; }
  .overview-list li { margin-bottom: 6px; color: #CBD5E1; }
  .sev-chip {
    display: inline-block; padding: 2px 10px; border-radius: 999px;
    font-size: 13px; color: #0A1628; margin: 2px 4px 2px 0;
  }

  /* Map: dark legend and background */
  .leaflet-container { background: #0A1628 !important; border-radius: 12px; }
  .info.legend {
    background: rgba(10, 22, 40, 0.9) !important;
    color: #E2E8F0 !important;
    border: 1px solid rgba(148, 163, 184, 0.2);
    border-radius: 10px;
  }

  /* Route Performance: expand naturally within its card */
  .route-scroll {
  height: 320px;
  overflow-y: auto;
  overflow-x: hidden;
  padding: 12px;
}

  /* Spacing between routes */
  .route-item {
    margin-bottom: 18px;
  }

  /* Route name and average delay */
  .route-labels {
    display: flex;
    justify-content: space-between;
    align-items: center;
    gap: 12px;
    margin-bottom: 7px;
  }

  .route-name {
    font-size: 13px;
    color: #E2E8F0;
  }

  .route-value {
    font-size: 14px;
    white-space: nowrap;
    color: #F8FAFC;
  }

  /* Background track for each bar */
  .route-track {
    height: 7px;
    background: rgba(148, 163, 184, 0.15);
    border-radius: 10px;
    overflow: hidden;
  }

  /* Route delay bar */
  .route-bar {
    height: 100%;
    background: linear-gradient(90deg, #2563EB, #38BDF8);
    border-radius: 10px;
  }

  /* Better options buttons */
  .option-btn {
    background: rgba(56, 189, 248, 0.08);
    border: 1px solid rgba(56, 189, 248, 0.45);
    color: #E2E8F0;
    border-radius: 14px;
    padding: 10px 16px;
  }
  .option-btn:hover { background: rgba(56, 189, 248, 0.2); color: #F8FAFC; }
  .option-btn .opt-title { color: #38BDF8; font-weight: 500; }
"))
    
  ),
  
  #---------------- Tab 1: Overview ----------------
  nav_panel("Overview",
            
            # Title and one-line summary
            div(
              class = "mt-2 mb-3",
              div(class = "hero-title", "Why are Indian flights delayed, and will yours be?"),
              div(class = "hero-sub",
                  "This dashboard explores three years of domestic flight records (January 2023 to ",
                  "December 2025) to show how often flights are delayed, which factors move with ",
                  "longer delays, and the chance that a flight you choose will be delayed.")
            ),
            
            # Key numbers
            layout_column_wrap(
              width = 1/6, fill = FALSE, class = "mb-3",
              div(class = "kpi", div(class = "kpi-label", "Flights"),
                  div(class = "kpi-value", scales::comma(overview_stats$flights))),
              div(class = "kpi", div(class = "kpi-label", "Airlines"),
                  div(class = "kpi-value", overview_stats$airlines)),
              div(class = "kpi", div(class = "kpi-label", "Airports"),
                  div(class = "kpi-value", overview_stats$airports)),
              div(class = "kpi", div(class = "kpi-label", "Routes"),
                  div(class = "kpi-value", scales::comma(overview_stats$routes))),
              div(class = "kpi", div(class = "kpi-label", "Flights delayed"),
                  div(class = "kpi-value", scales::percent(overview_stats$delayed, accuracy = 0.1))),
              div(class = "kpi", div(class = "kpi-label", "Average delay when delayed"),
                  div(class = "kpi-value", paste0(round(overview_stats$avg_delay), " min")))
            ),
            
            # How to use the dashboard
            layout_columns(
              col_widths = c(4, 4, 4), fill = FALSE,
              card(
                div(class = "guide-step", "STEP 1"),
                h5("Analysis"),
                p(class = "text-muted",
                  "See where flights go and how delays look overall: airport traffic on a map, ",
                  "the delay mix by airline, the slowest routes, the daily trend, and how the ",
                  "weather and schedule vary."),
                actionButton("go_analysis", "Open Analysis", class = "btn-outline-info btn-sm")
              ),
              card(
                div(class = "guide-step", "STEP 2"),
                h5("Delay Factors"),
                p(class = "text-muted",
                  "Find out which factors move with longer delays. Pick any factor to see its ",
                  "relationship with delay next to how it is spread across flights."),
                actionButton("go_factors", "Open Delay Factors", class = "btn-outline-info btn-sm")
              ),
              card(
                div(class = "guide-step", "STEP 3"),
                h5("Chance of Delay"),
                p(class = "text-muted",
                  "Enter where you are flying, the date and the time, and get the chance of a ",
                  "delay longer than, shorter than or between the minutes you choose, additionally better ",
                  "times to fly if any."),
                actionButton("go_chance", "Open Chance of Delay", class = "btn-outline-info btn-sm")
              )
            ),
            
            # Findings, definitions and limitations
            layout_columns(
              col_widths = c(4, 4, 4), fill = FALSE,
              card(
                card_header("What the data shows"),
                tags$ul(
                  class = "overview-list",
                  tags$li("Delays are the norm: about 87% of flights leave late, most by 40 to 60 minutes."),
                  tags$li("Airport congestion, turnaround risk and peak hours move most with longer delays."),
                  tags$li("Weekends sharply lower the chance of leaving on time at smaller airports."),
                  tags$li("Airline, month and most weather measures barely change delays; heavy rain adds a few minutes.")
                )
              ),
              card(
                card_header("Terms used"),
                p(class = "mb-1 text-muted", "Delay severity"),
                div(
                  class = "mb-2",
                  tags$span(class = "sev-chip", style = "background:#34D399;", "On time: 0 min"),
                  tags$span(class = "sev-chip", style = "background:#38BDF8;", "Short: 1-39 min"),
                  tags$span(class = "sev-chip", style = "background:#FBBF24;", "Moderate: 40-59 min"),
                  tags$span(class = "sev-chip", style = "background:#F87171;", "Heavy: 60+ min")
                ),
                p(class = "mb-1 text-muted", "Peak hours"),
                p("7 AM to 10 AM and 5 PM to 9 PM departures."),
                p(class = "mb-1 text-muted", "Major airports"),
                p(paste(sort(major_airports), collapse = ", "),
                  " (the 8 busiest). All others count as smaller airports.")
              ),
              card(
                card_header("Limitations"),
                tags$ul(
                  class = "overview-list",
                  tags$li("The data looks simulated: no flight is delayed by 1 to 18 minutes, and weather is almost the same at every airport."),
                  tags$li("Flight numbers do not follow a real timetable, so the dashboard suggests better times, not specific flights."),
                  tags$li("Chances of delay are averages for similar past flights. They cannot see live conditions such as a late incoming aircraft."),
                  tags$li("The model was checked on 2025 flights it had not seen. Very long delays are underestimated: above about 70 minutes, the real chance is higher than what the dashboard shows."),
                  tags$li("Findings describe this dataset only, not real-world Indian aviation. Do not use it for real travel decisions.")
                )
              )
            )
  ),
  
  #---------------- Tab 2: Analysis ----------------
  nav_panel("Analysis",
            
            # Row 1
            layout_columns(
              col_widths = c(8, 4),
              
              card(
                card_header("Airport traffic"),
                leafletOutput("traffic_map", height = "320px")
              ),
              
              card(
                card_header("Delay severity by airline"),
                selectizeInput(
                  "airline",
                  "Airline",
                  choices = c(
                    "All airlines" = "All",
                    sort(unique(df$Airline))
                  ),
                  selected = "All",
                  multiple = TRUE,
                  options = list(
                    placeholder = "Search airlines...",
                    plugins = list("remove_button")
                  )
                ),
                plotOutput("severity_donut", height = "320px")
              )
            ),
            layout_columns(
              col_widths = c(6, 6),
              
              card(
                card_header("Route Performance"),
                
                layout_columns(
                  col_widths = c(6, 6),
                  
                  selectizeInput(
                    "route_origin",
                    "Origin Airport",
                    choices = c(
                      "All airports" = "All",
                      sort(unique(df$Origin_Airport))
                    ),
                    selected = "All",
                    multiple = TRUE,
                    options = list(
                      placeholder = "Search origin airports...",
                      plugins = list("remove_button")
                    )
                  ),
                  
                  selectizeInput(
                    "route_destination",
                    "Destination Airport",
                    choices = c(
                      "All airports" = "All",
                      sort(unique(df$Destination_Airport))
                    ),
                    selected = "All",
                    multiple = TRUE,
                    options = list(
                      placeholder = "Search destination airports...",
                      plugins = list("remove_button")
                    )
                  )
                ),
                
                sliderInput(
                  "route_congestion",
                  "Origin congestion index at departure",
                  min = 0, max = 100, value = c(0, 100), step = 1,
                  ticks = FALSE, width = "100%"
                ),
                
                uiOutput("route_card")
              ),
              card(
                card_header("Daily Flight Delay Trend"),
                
                
                layout_columns(
                  col_widths = c(4, 4, 4),
                  
                  dateInput(
                    "trend_start",
                    "Start date",
                    value = trend_default_start,
                    min = min(df$Flight_Date, na.rm = TRUE),
                    max = max(df$Flight_Date, na.rm = TRUE),
                    format = "dd M yyyy"
                  ),
                  
                  dateInput(
                    "trend_end",
                    "End date",
                    value = max(df$Flight_Date, na.rm = TRUE),
                    min = min(df$Flight_Date, na.rm = TRUE),
                    max = max(df$Flight_Date, na.rm = TRUE),
                    format = "dd M yyyy"
                  ),
                  
                  selectizeInput(
                    "trend_severity",
                    "Delay Severity",
                    choices = c(
                      "All severities" = "All",
                      levels(df$Delay_Severity)
                    ),
                    selected = "All",
                    multiple = TRUE,
                    options = list(
                      plugins = list("remove_button"),
                      placeholder = "Select severity"
                    )
                  )
                ),
                
                plotlyOutput("daily_trend_plot", height = "320px")
                
                
              )
            ),
            
            # Row 3: weather explorer
            card(
              fill = FALSE,
              card_header("Weather explorer"),
              selectInput("weather_pick", "Weather measure", choices = weather_vars,
                          selected = "Temperature_C", width = "260px"),
              layout_columns(
                col_widths = c(6, 6),
                plotOutput("weather_month_plot", height = "300px"),
                plotOutput("weather_condition_plot", height = "300px")
              ),
              card_footer("Left: monthly average, with the band covering the middle half of flights. ",
                          "Right: how the measure is spread under each weather condition.")
            ),
            
            # Row 4: weather conditions and schedule pattern
            layout_columns(
              col_widths = c(5, 7), fill = FALSE,
              card(
                card_header("Weather conditions across all flights"),
                plotOutput("weather_mix_plot", height = "300px"),
                card_footer("4 flights recorded as 'Cloudy' are left out.")
              ),
              card(
                card_header("Average delay by day and departure hour"),
                plotOutput("schedule_heatmap", height = "300px")
              )
            )
  ),
  
  #---------------- Tab 3: Delay Factors ----------------
  nav_panel("Delay Factors",
            
            layout_columns(
              col_widths = c(12, 12),
              
              # Chart 1: Which factors matter
              card(
                card_header("Which factors move with longer delays?"),
                plotOutput("corr_plot", height = "420px"),
                card_footer(
                  "Spearman correlation between each factor and departure delay (minutes). ",
                  "Closer to 1 means the factor rises together with longer delays; closer to -1 means ",
                  "it rises with shorter delays; near 0 means no consistent up-or-down trend."
                )
              ),
              
              # Chart 2: How one factor changes the severity mix
              card(
                card_header("How a factor relates to delay"),
                selectInput(
                  "factor_pick",
                  "Pick a factor",
                  choices = factor_choices,
                  selected = "Origin_Congestion_Index"
                ),
                
                layout_columns(
                  col_widths = c(6, 6),
                  
                  # Left: relationship with delay, plus the resample button
                  div(
                    plotOutput("relation_plot", height = "380px"),
                    div(
                      class = "d-flex align-items-center gap-2 mt-2",
                      actionButton("resample", "Resample", icon = icon("shuffle"),
                                   class = "btn-outline-info btn-sm"),
                      tags$small(class = "text-muted",
                                 "Showing a random sample of 3,000 flights")
                    )
                  ),
                  
                  # Right: how the factor itself is distributed
                  plotOutput("distribution_plot", height = "380px")
                )
              )
            )
  ),
  
  #---------------- Tab 4: Chance of Delay ----------------
  nav_panel("Chance of Delay",
            
            layout_columns(
              col_widths = c(4, 8),
              fill = FALSE,
              
              # Left: what the user enters
              card(
                card_header("Your flight"),
                layout_columns(
                  col_widths = c(6, 6),
                  selectizeInput("pred_from", "From", choices = airport_choices, selected = "DEL"),
                  selectizeInput("pred_to",   "To",   choices = airport_choices, selected = "BLR")
                ),
                layout_columns(
                  col_widths = c(6, 6),
                  dateInput("pred_date", "Date", value = Sys.Date(), format = "dd M yyyy"),
                  selectizeInput(
                    "pred_time", "Departure time",
                    choices  = time_choices,
                    selected = "13:00",
                    options  = list(placeholder = "Type a time, e.g. 7:30 PM")
                  )
                ),
                hr(),
                radioButtons(
                  "pred_direction", "Chance of a delay of",
                  choices = c("More than" = "more", "Less than" = "less", "Between" = "between"),
                  inline  = TRUE
                ),
                conditionalPanel(
                  "input.pred_direction != 'between'",
                  sliderInput("pred_minutes", NULL, min = 1, max = 75, value = 30,
                              step = 1, post = " min", ticks = FALSE)
                ),
                conditionalPanel(
                  "input.pred_direction == 'between'",
                  sliderInput("pred_range", NULL, min = 1, max = 75, value = c(30, 60),
                              step = 1, post = " min", ticks = FALSE)
                )
              ),
              
              # Right: the answer
              card(
                card_header("Prediction"),
                uiOutput("pred_headline"),
                plotOutput("pred_category_plot", height = "220px")
              )
            ),
            
            # Better options: suggestion buttons + clickable hour chart
            card(
              fill = FALSE,
              card_header("Better options"),
              uiOutput("pred_options"),
              div(
                style = "cursor: pointer;",
                plotOutput("pred_hour_plot", height = "300px", click = "pred_hour_click")
              )
            ),
            
            # The fitted curve, folded away unless the user opens it
            accordion(
              open = FALSE,
              accordion_panel(
                "How is this calculated?",
                plotOutput("pred_curve_plot", height = "320px")
              )
            )
  )
)

#-----------------------------------
#-----------------------------------

#server
server <- function(input, output, session) {
  
  #Tab: Overview (buttons that jump to the other tabs)
  observeEvent(input$go_analysis, nav_select("page", "Analysis"))
  observeEvent(input$go_factors,  nav_select("page", "Delay Factors"))
  observeEvent(input$go_chance,   nav_select("page", "Chance of Delay"))
  
  #Tab: Analysis
  
  # Plot 1: Map (zoomed to India and locked to the area around it)
  output$traffic_map <- renderLeaflet({
    leaflet(airport_traffic,
            options = leafletOptions(minZoom = 4, maxZoom = 9, zoomSnap = 0.25,
                                     maxBoundsViscosity = 1)) %>%
      addTiles(
        urlTemplate = "https://server.arcgisonline.com/ArcGIS/rest/services/Canvas/World_Dark_Gray_Base/MapServer/tile/{z}/{y}/{x}",
        attribution = "Tiles &copy; Esri",
        options = tileOptions(maxNativeZoom = 16)
      ) %>%
      setView(lng = 82, lat = 22.5, zoom = 4.25) %>%
      setMaxBounds(lng1 = 64, lat1 = 4, lng2 = 100, lat2 = 38) %>%
      # State outlines
      addPolygons(
        data = states,
        color = "#38BDF8", weight = 0.6, opacity = 0.6,
        fillColor = "#0F2747", fillOpacity = 0.35,
        label = ~name,
        highlightOptions = highlightOptions(weight = 2, color = "#FBBF24")
      ) %>%
      # State names written on the map (shown once zoomed in)
      addLabelOnlyMarkers(
        data = state_labels,
        label = ~name,
        labelOptions = labelOptions(noHide = TRUE, textOnly = TRUE, direction = "center",
                                    style = list("font-size" = "10px", "color" = "#94A3B8")),
        options = markerOptions(interactive = FALSE),
        group = "state_labels"
      ) %>%
      groupOptions("state_labels", zoomLevels = 5:18) %>%
      addCircleMarkers(
        lng = ~lon, lat = ~lat,
        radius = ~radius,
        color = "#0A1628", weight = 1,
        fillColor = ~traffic_pal(total), fillOpacity = 0.9,
        label = ~lapply(hover, HTML)
      ) %>%
      addLegend("bottomright", pal = traffic_pal, values = ~total,
                title = "Total flights<br>(arrivals + departures)",
                labFormat = labelFormat(big.mark = ","))
  })
  
  # Filter for Plot 2: Delay Severity by filtered Airline
  severity_data <- reactive({
    
    d <- df
    
    # Filter by selected airlines
    if (
      length(input$airline) > 0 &&
      !("All" %in% input$airline)
    ) {
      d <- d %>%
        filter(Airline %in% input$airline)
    }
    
    d %>%
      filter(!is.na(Delay_Severity)) %>%
      count(Delay_Severity) %>%
      mutate(pct = n / sum(n) * 100)
    
  })
  
  # Plot 2: Delay Severity by filtered Airline
  
  output$severity_donut <- renderPlot({
    
    d <- severity_data()
    
    # Determine the label for the centre of the donut
    selected_airline_label <- if (
      length(input$airline) == 0 ||
      "All" %in% input$airline
    ) {
      "All airlines"
    } else if (length(input$airline) == 1) {
      input$airline
    } else {
      "Selected airlines"
    }
    
    # Create the donut chart
    ggplot(d, aes(x = 2, y = pct, fill = Delay_Severity)) +
      geom_col(aes(colour = Delay_Severity), width = 1, alpha = 0.4, linewidth = 0.8) +
      coord_polar(theta = "y") +
      xlim(c(0.5, 2.5)) +
      scale_fill_manual(
        values = severity_colours,
        drop = FALSE
      ) +
      scale_colour_manual(values = severity_colours, drop = FALSE) +
      geom_text(
        aes(label = ifelse(pct >= 3, paste0(round(pct), "%"), "")),
        position = position_stack(vjust = 0.5),
        colour = dash_text
      ) +
      annotate(
        "text",
        x = 0.5,
        y = 0,
        size = 5,
        colour = dash_text,
        label = paste0(
          selected_airline_label,
          "\n",
          scales::comma(sum(d$n)),
          " flights"
        )
      ) +
      labs(fill = "Delay severity", colour = "Delay severity") +
      theme_void() +
      theme(legend.text  = element_text(colour = dash_text),
            legend.title = element_text(colour = dash_text))
  }, bg = "transparent")
  
  
  # Plot 3: Route Performance with airport and congestion filters
  output$route_card <- renderUI({
    
    req(input$route_congestion)
    
    # Rebuild the routes table from flights whose origin congestion index
    # falls inside the chosen range (same steps as all_routes)
    routes <- df |>
      filter(Origin_Congestion_Index >= input$route_congestion[1],
             Origin_Congestion_Index <= input$route_congestion[2]) |>
      group_by(Origin_Airport, Destination_Airport) |>
      summarise(
        flights = n(),
        avg_delay = mean(Departure_Delay, na.rm = TRUE),
        .groups = "drop"
      ) |>
      mutate(
        Route = paste(Origin_Airport, "→", Destination_Airport)
      ) |>
      filter(is.finite(avg_delay)) |>
      arrange(desc(avg_delay)) |>
      mutate(
        avg_delay = round(avg_delay, 1)
      )
    
    
    # Filter by selected origin airports
    if (
      length(input$route_origin) > 0 &&
      !("All" %in% input$route_origin)
    ) {
      routes <- routes %>%
        filter(Origin_Airport %in% input$route_origin)
    }
    
    # Filter by selected destination airports
    if (
      length(input$route_destination) > 0 &&
      !("All" %in% input$route_destination)
    ) {
      routes <- routes %>%
        filter(Destination_Airport %in% input$route_destination)
    }
    
    
    # Handle cases where no routes match the filters
    if (nrow(routes) == 0) {
      return(div(class = "text-muted", "No routes match the selected filters."))
    }
    
    # Maximum average delay among the filtered routes
    max_delay <- max(routes$avg_delay, na.rm = TRUE)
    
    # Drawing thousands of bars is slow, so show the 100 most delayed routes
    n_routes <- nrow(routes)
    routes   <- head(routes, 100)
    
    div(
      class = "route-scroll",
      
      tags$p(class = "text-muted small mb-2",
             if (n_routes > 100) paste("Showing the 100 most delayed of",
                                       scales::comma(n_routes), "routes.")
             else paste("Showing all", n_routes, "routes.")),
      
      lapply(seq_len(nrow(routes)), function(i) {
        
        route <- routes[i, ]
        
        # Calculate bar width relative to the filtered maximum
        bar_width <- if (is.finite(max_delay) && max_delay > 0) {
          max(0, min(100, route$avg_delay / max_delay * 100))
        } else {
          0
        }
        
        div(
          class = "route-item",
          
          div(
            class = "route-labels",
            tags$span(class = "route-name", route$Route),
            tags$span(
              class = "route-value",
              paste0(
                route$avg_delay, " min",
                " · ",
                scales::comma(route$flights), " flights"
              )
            )
          ),
          
          div(
            class = "route-track",
            div(
              class = "route-bar",
              style = paste0("width: ", bar_width, "%;")
            )
          )
        )
      })
    )
  })
  
  #Plot 4: Daily Flight Delay Trend
  
  output$daily_trend_plot <- renderPlotly({
    
    req(input$trend_start, input$trend_end)
    
    validate(need(
      input$trend_start <= input$trend_end,
      "Start date must be on or before end date."
    ))
    
    # Start with the flights within the selected date range
    filtered_flights <- df %>%
      filter(
        !is.na(Flight_Date),
        Flight_Date >= input$trend_start,
        Flight_Date <= input$trend_end,
        !is.na(Departure_Delay),
        !is.na(Delay_Severity)
      )
    
    # Apply the severity filter
    if (
      length(input$trend_severity) > 0 &&
      !("All" %in% input$trend_severity)
    ) {
      filtered_flights <- filtered_flights %>%
        filter(Delay_Severity %in% input$trend_severity)
    }
    
    validate(need(
      nrow(filtered_flights) > 0,
      "No flights match the selected dates and severity."
    ))
    
    # Calculate the daily average using the filtered flights
    d <- filtered_flights %>%
      group_by(Flight_Date) %>%
      summarise(
        avg_delay = mean(Departure_Delay),
        .groups = "drop"
      ) %>%
      arrange(Flight_Date)
    
    # Calculate the centred 7-observation rolling average
    d$rolling7 <- as.numeric(
      stats::filter(
        d$avg_delay,
        rep(1 / 7, 7),
        sides = 2
      )
    )
    
    # Create the time-series plot
    p <- ggplot(d, aes(x = Flight_Date)) +
      geom_line(
        aes(y = avg_delay, colour = "Daily average"),
        linewidth = 0.6,
        na.rm = TRUE
      ) +
      geom_line(
        aes(y = rolling7, colour = "7-day rolling average"),
        linewidth = 1.1,
        na.rm = TRUE
      ) +
      scale_colour_manual(
        values = c(
          "Daily average" = "#475569",
          "7-day rolling average" = dash_accent
        )
      ) +
      labs(
        x = NULL,
        y = "Average delay (minutes)",
        colour = NULL
      ) +
      theme_dash() +
      theme(
        legend.position = "bottom",
        legend.direction = "horizontal"
      )
    
    ggplotly(p, tooltip = "x") %>%
      layout(
        hovermode = "x unified",
        margin = list(t = 10, b = 65),
        paper_bgcolor = "rgba(0,0,0,0)",
        plot_bgcolor  = "rgba(0,0,0,0)",
        font = list(color = dash_text),
        hoverlabel = list(bgcolor = "#0F2747", font = list(color = dash_text)),
        legend = list(
          orientation = "h",
          x = 0.5,
          xanchor = "center",
          y = -0.25,
          yanchor = "top"
        )
      ) %>%
      config(displayModeBar = FALSE)
  })
  
  # Plot 5: monthly profile of the chosen weather measure
  output$weather_month_plot <- renderPlot({
    req(input$weather_pick)
    v     <- input$weather_pick
    label <- names(weather_vars)[weather_vars == v]
    
    d <- df %>%
      group_by(Month) %>%
      summarise(
        avg = mean(.data[[v]]),
        q25 = quantile(.data[[v]], 0.25),
        q75 = quantile(.data[[v]], 0.75),
        .groups = "drop"
      )
    
    ggplot(d, aes(x = Month)) +
      geom_ribbon(aes(ymin = q25, ymax = q75), fill = dash_accent, alpha = 0.15) +
      geom_line(aes(y = avg), colour = dash_accent, linewidth = 1.2) +
      geom_point(aes(y = avg), colour = dash_accent, size = 2.5) +
      scale_x_continuous(breaks = 1:12, labels = month.abb) +
      labs(title = paste(label, "through the year"), x = NULL, y = label) +
      theme_dash(13)
  }, bg = "transparent")
  
  # Plot 6: spread of the chosen weather measure under each weather condition
  output$weather_condition_plot <- renderPlot({
    req(input$weather_pick)
    v     <- input$weather_pick
    label <- names(weather_vars)[weather_vars == v]
    
    d <- df %>%
      filter(Weather %in% weather_levels) %>%
      mutate(Weather = factor(Weather, levels = weather_levels))
    
    ggplot(d, aes(x = .data[[v]], fill = Weather, colour = Weather)) +
      geom_density(alpha = 0.25, linewidth = 0.8) +
      scale_fill_manual(values = weather_colours) +
      scale_colour_manual(values = weather_colours) +
      labs(title = paste(label, "by weather condition"), x = label, y = "Density",
           fill = NULL, colour = NULL) +
      theme_dash(13) +
      theme(legend.position = "top")
  }, bg = "transparent")
  
  # Plot 7: how common each weather condition is
  output$weather_mix_plot <- renderPlot({
    d <- df %>%
      filter(Weather %in% weather_levels) %>%
      count(Weather) %>%
      mutate(
        Weather = factor(Weather, levels = rev(weather_levels)),
        pct     = n / sum(n)
      )
    
    ggplot(d, aes(x = n, y = Weather, fill = Weather)) +
      geom_col(aes(colour = Weather), width = 0.6, alpha = 0.5, linewidth = 0.8) +
      geom_text(aes(label = paste0(scales::comma(n), "  (", scales::percent(pct, accuracy = 0.1), ")")),
                hjust = -0.08, colour = dash_text, size = 4) +
      scale_fill_manual(values = weather_colours, guide = "none") +
      scale_colour_manual(values = weather_colours, guide = "none") +
      scale_x_continuous(labels = scales::comma, expand = expansion(mult = c(0, 0.45))) +
      labs(x = "Number of flights", y = NULL) +
      theme_dash(13) +
      theme(panel.grid.major.y = element_blank())
  }, bg = "transparent")
  
  # Plot 8: average delay for each day of the week and departure hour
  output$schedule_heatmap <- renderPlot({
    d <- df %>%
      group_by(Day_of_Week, Scheduled_Departure_Hour) %>%
      summarise(avg_delay = mean(Departure_Delay), .groups = "drop") %>%
      mutate(day = factor(Day_of_Week, levels = 6:0,
                          labels = rev(c("Mon", "Tue", "Wed", "Thu", "Fri", "Sat", "Sun"))))
    
    ggplot(d, aes(x = Scheduled_Departure_Hour, y = day, fill = avg_delay)) +
      geom_tile(colour = dash_bg, linewidth = 0.8) +
      geom_text(aes(label = round(avg_delay)), colour = dash_bg, size = 3) +
      scale_fill_gradientn(colours = c("#1E3A8A", "#2563EB", "#38BDF8", "#FBBF24"),
                           name = "Avg delay\n(min)") +
      scale_x_continuous(breaks = 5:23, labels = fmt_hour(5:23), expand = c(0, 0),
                         guide = guide_axis(n.dodge = 2)) +
      labs(x = "Scheduled departure", y = NULL) +
      theme_dash(12) +
      theme(panel.grid = element_blank())
  }, bg = "transparent")
  
  #Tab: Delay variables
  # Chart 1: Spearman correlation with delay severity
  output$corr_plot <- renderPlot({
    
    ggplot(corr_df, aes(x = reorder(label, abs(rho)), y = rho)) +
      geom_col(fill = dash_accent, width = 0.7) +
      geom_text(
        aes(label = sprintf("%.2f", rho),
            hjust = ifelse(rho >= 0, -0.15, 1.15)),
        size = 4, colour = dash_text
      ) +
      coord_flip() +
      scale_y_continuous(expand = expansion(mult = c(0.1, 0.15))) +
      labs(x = NULL, y = "Spearman correlation with delay severity") +
      theme_dash(13)
  }, bg = "transparent")
  
  # Data for Chart 2: severity mix for each level of the chosen factor
  flight_sample <- eventReactive(input$resample, {
    df %>% sample_n(3000)
  }, ignoreNULL = FALSE)
  
  # Left chart: factor vs departure delay (scatter, or jitter for Yes/No factors)
  output$relation_plot <- renderPlot({
    
    req(input$factor_pick)
    v     <- input$factor_pick
    label <- factor_labels[[v]]
    d     <- flight_sample()
    
    is_binary <- v %in% names(binary_labels)
    
    # Show Yes/No factors with words instead of 0 and 1
    if (is_binary) {
      d[[v]] <- factor(d[[v]], levels = c(0, 1), labels = binary_labels[[v]])
    }
    
    p <- ggplot(d, aes(x = .data[[v]], y = Departure_Delay, colour = Delay_Severity))
    
    p <- if (is_binary) {
      p + geom_jitter(alpha = 0.4, width = 0.2, size = 1)
    } else {
      p + geom_point(alpha = 0.55, size = 1.5)
    }
    
    p +
      scale_colour_manual(values = severity_colours, drop = FALSE) +
      labs(
        title  = paste(label, "vs Departure Delay"),
        x      = label,
        y      = "Departure Delay (minutes)",
        colour = "Delay Severity"
      ) +
      theme_dash()
  }, bg = "transparent")
  
  # Right chart: distribution of the chosen factor (uses ALL flights, not the sample)
  output$distribution_plot <- renderPlot({
    
    req(input$factor_pick)
    v     <- input$factor_pick
    label <- factor_labels[[v]]
    
    if (v %in% names(binary_labels)) {
      
      d <- df
      d[[v]] <- factor(d[[v]], levels = c(0, 1), labels = binary_labels[[v]])
      
      ggplot(d, aes(x = .data[[v]])) +
        geom_bar(fill = dash_accent, colour = dash_bg) +
        labs(
          title = paste("Distribution of", label),
          x = label,
          y = "Number of Flights"
        ) +
        theme_dash()
      
    } else {
      
      ggplot(df, aes(x = .data[[v]])) +
        geom_histogram(bins = 30, fill = dash_accent, colour = dash_bg) +
        labs(
          title = paste("Distribution of", label),
          x = label,
          y = "Frequency"
        ) +
        theme_dash()
    }
  }, bg = "transparent")
  
  #Tab: Predictor
  
  # Step 1: turn the user's inputs into a group, and look up its numbers
  pred_group <- reactive({
    
    req(input$pred_from, input$pred_to, input$pred_date, input$pred_time)
    validate(need(input$pred_from != input$pred_to,
                  "Choose different airports for From and To."))
    
    o_tier  <- if (input$pred_from %in% major_airports) "Major" else "Other"
    d_tier  <- if (input$pred_to   %in% major_airports) "Major" else "Other"
    peak    <- as.integer(hour_of(input$pred_time) %in% peak_hours)
    weekend <- as.integer(as.integer(format(input$pred_date, "%u")) >= 6)  # 6 = Sat, 7 = Sun
    
    curve <- delay_curves %>%
      filter(origin_tier == o_tier, dest_tier == d_tier, Peak_Hour == peak)
    
    rate <- on_time_rates %>%
      filter(origin_tier == o_tier, dest_tier == d_tier,
             Peak_Hour == peak, Is_Weekend == weekend)
    
    list(
      o_tier = o_tier, d_tier = d_tier, peak = peak, weekend = weekend,
      p0 = rate$p0, n_flights = rate$n_flights,
      meanlog = curve$meanlog, sdlog = curve$sdlog
    )
  })
  
  # The chance for the user's chosen question (more than / less than / between)
  prob_from_inputs <- function(p0, meanlog, sdlog) {
    if (input$pred_direction == "more") {
      prob_more_than(input$pred_minutes, p0, meanlog, sdlog)
    } else if (input$pred_direction == "less") {
      1 - prob_more_than(input$pred_minutes - 1, p0, meanlog, sdlog)  # less than t = at most t - 1
    } else {
      prob_between(input$pred_range[1], input$pred_range[2], p0, meanlog, sdlog)
    }
  }
  
  # The question in words, e.g. "more than 30 minutes"
  threshold_text <- function() {
    if (input$pred_direction == "more") {
      paste("more than", input$pred_minutes, "minutes")
    } else if (input$pred_direction == "less") {
      paste("less than", input$pred_minutes, "minutes")
    } else {
      paste("between", input$pred_range[1], "and", input$pred_range[2], "minutes")
    }
  }
  
  # Probability on the user's route for ANY hour and weekday/weekend
  prob_for <- function(hour, weekend) {
    g    <- pred_group()
    peak <- as.integer(hour %in% peak_hours)
    
    curve <- delay_curves %>%
      filter(origin_tier == g$o_tier, dest_tier == g$d_tier, Peak_Hour == peak)
    rate <- on_time_rates %>%
      filter(origin_tier == g$o_tier, dest_tier == g$d_tier,
             Peak_Hour == peak, Is_Weekend == weekend)
    
    prob_from_inputs(rate$p0, curve$meanlog, curve$sdlog)
  }
  
  # Step 2: the probability for the user's own choice
  pred_prob <- reactive({
    prob_for(hour_of(input$pred_time), pred_group()$weekend)
  })
  
  # Rounds very small/large probabilities to readable text
  pct_label <- function(p) {
    if (p < 0.01) "Less than 1%" else if (p > 0.99) "More than 99%" else scales::percent(p, accuracy = 1)
  }
  
  # Output 1: the headline number
  output$pred_headline <- renderUI({
    g <- pred_group()
    
    tier_text <- function(x) if (x == "Major") "a major airport" else "a smaller airport"
    
    upper <- if (input$pred_direction == "between") input$pred_range[2] else input$pred_minutes
    
    tagList(
      tags$h2(class = "mb-0", style = "color:#38BDF8;", pct_label(pred_prob())),
      tags$p(paste0("chance of a delay of ", threshold_text(),
                    " for a ", fmt_time(input$pred_time), " departure on ",
                    format(input$pred_date, "%a %d %b %Y"))),
      if (input$pred_direction != "less" && upper > 70)
        tags$small(class = "text-warning",
                   "Above about 70 minutes the model tends to underestimate; treat this as rough.")
    )
  })
  
  # Output 2: chance of each delay category
  output$pred_category_plot <- renderPlot({
    g <- pred_group()
    d <- category_probs(g$p0, g$meanlog, g$sdlog)
    
    ggplot(d, aes(x = prob, y = fct_rev(Delay_Severity), fill = Delay_Severity)) +
      geom_col(width = 0.6) +
      geom_text(aes(label = scales::percent(prob, accuracy = 0.1)), hjust = -0.15,
                size = 4, colour = dash_text) +
      scale_fill_manual(values = severity_colours, guide = "none") +
      scale_x_continuous(labels = scales::percent, limits = c(0, 1.12)) +
      labs(x = "Probability", y = NULL) +
      theme_dash(13) +
      theme(panel.grid.major.y = element_blank())
  }, bg = "transparent")
  
  #- Better options
  
  # Only suggest a change if it improves the chance by at least 3 percentage points
  min_gain <- 0.03
  
  # How much better a probability is than the user's choice (positive = better)
  # "More than t": lower is better.  "Less than t" and "Between": higher is better.
  gain_of <- function(p, now) {
    if (input$pred_direction == "more") now - p else p - now
  }
  
  # Same minutes as the user's time, at a different hour: (14, "13:30") -> "14:30"
  time_at_hour <- function(h, time) sprintf("%02d:%s", as.integer(h), substr(time, 4, 5))
  
  # The probability at every hour of the day, for the user's route and day type
  hour_table <- reactive({
    g <- pred_group()
    tibble(hour = 5:23) %>%
      mutate(prob = sapply(hour, prob_for, weekend = g$weekend))
  })
  
  # Up to three suggestions: an earlier hour, a later hour, a weekday
  better_options <- reactive({
    g   <- pred_group()
    h   <- hour_of(input$pred_time)
    now <- pred_prob()
    
    ht <- hour_table() %>%
      mutate(gain = gain_of(prob, now))
    
    opts <- list()
    
    earlier <- ht %>% filter(hour < h, gain >= min_gain) %>% slice_max(hour, n = 1)
    if (nrow(earlier) == 1) {
      opts$earlier <- list(title = "Leave earlier", time = time_at_hour(earlier$hour, input$pred_time),
                           date = input$pred_date, prob = earlier$prob)
    }
    
    later <- ht %>% filter(hour > h, gain >= min_gain) %>% slice_min(hour, n = 1)
    if (nrow(later) == 1) {
      opts$later <- list(title = "Leave later", time = time_at_hour(later$hour, input$pred_time),
                         date = input$pred_date, prob = later$prob)
    }
    
    # Weekend chosen? Try the nearest weekday (Saturday -> Friday, Sunday -> Monday)
    if (g$weekend == 1) {
      d        <- input$pred_date
      new_date <- if (format(d, "%u") == "6") d - 1 else d + 1
      p        <- prob_for(h, 0)
      if (gain_of(p, now) >= min_gain) {
        opts$weekday <- list(title = paste("Fly on", format(new_date, "%A")), time = input$pred_time,
                             date = new_date, prob = p)
      }
    }
    
    opts
  })
  
  # Output 3: suggestion buttons (clicking one switches the inputs)
  output$pred_options <- renderUI({
    opts <- better_options()
    now  <- pred_prob()
    
    if (length(opts) == 0) {
      return(tags$p(class = "text-muted",
                    "No other time or day is clearly better for the details entered."))
    }
    
    buttons <- lapply(opts, function(o) {
      tags$button(
        type  = "button",
        class = "btn option-btn text-start",
        onclick = sprintf(
          "Shiny.setInputValue('pred_apply', {time: '%s', date: '%s'}, {priority: 'event'})",
          o$time, format(o$date)
        ),
        tags$div(class = "opt-title", o$title),
        tags$div(class = "small text-muted", paste0(fmt_time(o$time), " · ", format(o$date, "%a %d %b"))),
        tags$div(paste0(pct_label(now), " → ", pct_label(o$prob)))
      )
    })
    
    div(class = "d-flex flex-wrap gap-2 mb-2", buttons)
  })
  
  # When a suggestion is clicked, update the time and date boxes
  observeEvent(input$pred_apply, {
    updateSelectizeInput(session, "pred_time", selected = input$pred_apply$time)
    updateDateInput(session, "pred_date", value = as.Date(input$pred_apply$date))
  })
  
  # Output 4: the chance at every hour (click a bar to switch to that hour)
  output$pred_hour_plot <- renderPlot({
    ht  <- hour_table()
    h   <- hour_of(input$pred_time)
    now <- pred_prob()
    
    ht <- ht %>%
      mutate(status = case_when(
        hour == h                      ~ "Your time",
        gain_of(prob, now) >= min_gain ~ "Better",
        TRUE                           ~ "Similar or worse"
      ))
    
    y_label <- paste("Chance of a delay of", threshold_text())
    
    ggplot(ht, aes(x = hour, y = prob, fill = status)) +
      geom_col(width = 0.8) +
      geom_text(data = filter(ht, hour == h),
                aes(label = scales::percent(prob, accuracy = 1)), vjust = -0.5,
                size = 4, colour = dash_text) +
      scale_fill_manual(breaks = c("Your time", "Better", "Similar or worse"),
                        values = c("Your time"        = dash_yellow,
                                   "Better"           = dash_accent,
                                   "Similar or worse" = "#334155")) +
      scale_x_continuous(breaks = 5:23, labels = fmt_hour(5:23),
                         guide = guide_axis(n.dodge = 2)) +
      scale_y_continuous(labels = scales::percent, limits = c(0, 1.05)) +
      labs(
        x = "Departure hour (click a bar to switch)",
        y = str_wrap(y_label, 22),
        fill = NULL
      ) +
      theme_dash(13) +
      theme(legend.position = "top", panel.grid.major.x = element_blank(),
            plot.margin = margin(5, 5, 15, 5))
  }, bg = "transparent")
  
  # Clicking a bar switches the departure time (keeping the same minutes)
  observeEvent(input$pred_hour_click, {
    clicked <- round(input$pred_hour_click$x)
    if (clicked >= 5 && clicked <= 23) {
      updateSelectizeInput(session, "pred_time",
                           selected = time_at_hour(clicked, input$pred_time))
    }
  })
  
  # Output 5: fitted lognormal curve over the group's real delays
  output$pred_curve_plot <- renderPlot({
    g <- pred_group()
    
    delayed <- df %>%
      filter(origin_tier == g$o_tier, dest_tier == g$d_tier,
             Peak_Hour == g$peak, Departure_Delay > 0)
    
    curve_df <- tibble(
      minutes = seq(15, 110, by = 0.5),
      density = dlnorm(minutes, meanlog = g$meanlog, sdlog = g$sdlog)
    )
    
    # The shaded part of the curve, and where to draw the dashed line(s)
    if (input$pred_direction == "more") {
      shade <- curve_df %>% filter(minutes >= input$pred_minutes + 0.5)
      lines <- input$pred_minutes
    } else if (input$pred_direction == "less") {
      shade <- curve_df %>% filter(minutes <= input$pred_minutes - 0.5)
      lines <- input$pred_minutes
    } else {
      shade <- curve_df %>% filter(minutes >= input$pred_range[1] - 0.5,
                                   minutes <= input$pred_range[2] + 0.5)
      lines <- input$pred_range
    }
    
    ggplot() +
      geom_histogram(data = delayed, aes(x = Departure_Delay, y = after_stat(density)),
                     binwidth = 2, fill = "#334155", colour = dash_bg) +
      geom_area(data = shade, aes(x = minutes, y = density), fill = dash_accent, alpha = 0.45) +
      geom_line(data = curve_df, aes(x = minutes, y = density), colour = dash_yellow, linewidth = 1) +
      geom_vline(xintercept = lines, linetype = "dashed", colour = dash_text) +
      labs(
        x = "Departure delay (minutes), delayed flights only",
        y = "Density",
        subtitle = "Grey bars: real delays in this group. Yellow line: fitted lognormal curve. Shaded: your question."
      ) +
      theme_dash(13)
  }, bg = "transparent")
  
}

shinyApp(ui, server)