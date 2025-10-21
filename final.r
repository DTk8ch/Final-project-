library(arrow)
library(duckdb)
library(dplyr)
library(lubridate)
library(httr)
library(jsonlite)
library(ggplot2)

#1
con <- dbConnect(duckdb::duckdb(), dbdir = ":memory:")

#2
taxi_url <- "https://d37ci6vzurychx.cloudfront.net/trip-data/yellow_tripdata_2023-01.parquet"
taxi_file <- "yellow_tripdata_2023-01.parquet"

if (!file.exists(taxi_file)) {
  download.file(taxi_url, taxi_file, mode = "wb")
}

taxi_data <- arrow::read_parquet(taxi_file)

#3
url <- paste0(
  "https://archive-api.open-meteo.com/v1/archive?",
  "latitude=40.7128&longitude=-74.0060&",
  "start_date=2023-01-01&end_date=2023-01-31&",
  "hourly=temperature_2m,precipitation&timezone=America/New_York"
)
response <- httr::GET(url)
weather_raw <- jsonlite::fromJSON(content(response, "text"))

#4
weather_df <- tibble(
  time = ymd_hm(weather_raw$hourly$time),
  temperature_2m = weather_raw$hourly$temperature_2m,
  precipitation = weather_raw$hourly$precipitation
)

weather_df <- weather_df %>%
  mutate(
    hour_str = format(time, "%Y-%m-%d %H:00"),
    date = as.Date(time)
  )
weather_df
#5
taxi_sample <- taxi_data %>%
  mutate(
    pickup_hour = floor_date(with_tz(tpep_pickup_datetime, tzone = "America/New_York"), "hour"),
    hour_str = format(pickup_hour, "%Y-%m-%d %H:%M:%S")
  ) %>%
  select(tpep_pickup_datetime, pickup_hour, hour_str, trip_distance, total_amount)
taxi_sample
#6

weather_df <- weather_df |>
  mutate(hour_str = format(time, "%Y-%m-%d %H:%M:%S"))
weather_df
#7
merged_data <- inner_join(taxi_sample, weather_df, by = "hour_str")
merged_data
cat("Rows after join:", nrow(merged_data))

#8
clean_data <- merged_data |>
  filter(trip_distance > 0, total_amount > 0) |>
  mutate(
    temperature_c = temperature_2m,
    rain_mm = precipitation
  ) |>
  select(pickup_hour, trip_distance, total_amount, temperature_c, rain_mm)
clean_data
#9
summary_data <- clean_data |>
  group_by(pickup_hour) |>
  summarise(
    avg_distance = mean(trip_distance, na.rm = TRUE),
    avg_fare = mean(total_amount, na.rm = TRUE),
    avg_temp = mean(temperature_c, na.rm = TRUE),
    avg_rain = mean(rain_mm, na.rm = TRUE),
    trips = n()
  )
summary_data
#10
print(head(summary_data))

#11
ggplot(summary_data, aes(x = pickup_hour, y = trips)) +
  geom_line(colour = "steelblue") +
  labs(
    title = "Taxi Trips per Hour (NYC, January 2023)",
    x = "Time",
    y = "Number of Trips"
  )


loess_fit <- loess(trips ~ avg_temp, data = summary_data)

summary_data$predicted <- predict(loess_fit, summary_data$avg_temp)

summary_data <- summary_data %>%
  mutate(position = ifelse(trips > predicted, "Above trend", "Below trend"))

ggplot(summary_data, aes(x = avg_temp, y = trips)) +
  geom_point(aes(colour = position), alpha = 0.7, size = 3) +
  geom_smooth(method = "loess", se = FALSE, colour = "black", linewidth = 1) +
  scale_colour_manual(values = c("Above trend" = "darkgreen", "Below trend" = "firebrick")) +
  labs(
    title = "Relationship Between Temperature and Taxi Activity",
    x = "Average Temperature (°C)",
    y = "Number of Trips",
    colour = "Position vs Trend"
  ) +
  theme_minimal(base_size = 14)

ggplot(summary_data, aes(x = avg_rain, y = avg_fare)) +
  geom_point(alpha = 0.6, colour = "darkgreen") +
  geom_smooth(method = "lm", se = FALSE) +
  labs(
    title = "Does Rain Affect Average Taxi Fares?",
    x = "Average Rainfall (mm)",
    y = "Average Fare ($)"
  )

summary_data <- summary_data %>%
  mutate(
    weather_type = case_when(
      avg_rain > 0.5 ~ "Rainy",
      avg_temp < 5 ~ "Cold",
      TRUE ~ "Normal"
    ),
    hour_of_day = hour(pickup_hour) 
  )

weather_stats <- summary_data %>%
  group_by(weather_type) %>%
  summarise(avg_trips = mean(trips))

ggplot(weather_stats, aes(x = weather_type, y = avg_trips, fill = weather_type)) +
  geom_col() +
  labs(
    title = "Average Trips by Weather Type",
    x = "Weather Condition",
    y = "Average Trips per Hour"
  ) +
  theme_minimal() +
  theme(legend.position = "none")

ggplot(summary_data, aes(x = hour_of_day, y = trips, color = weather_type)) +
  geom_smooth(se = FALSE, linewidth = 1.2) +
  labs(
    title = "Hourly Demand Pattern by Weather Type",
    x = "Hour of Day",
    y = "Number of Trips",
    color = "Weather"
  ) +
  theme_minimal()

