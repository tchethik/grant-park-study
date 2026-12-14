library(tidyverse)
library(sf)
library(janitor)

# Import and clean traffic data
lakeshoredrivespatial <- st_read(
  "Average_Annual_Daily_Traffic_-_2025/Average_Annual_Daily_Traffic_-_2025.shp"
) |>
  clean_names()

# Import and clean crash data
crashes_raw <- read.csv("Traffic_Crashes_-_Crashes_20261211.csv") |>
  clean_names()


# Filter crashes to Grant Park
study <- crashes_raw |>
  filter(
    latitude > 41.8674,
    latitude < 41.8810,
    longitude > -87.6244,
    longitude < -87.6130
  ) |>
  mutate(
    street_name = str_to_lower(street_name),
    road = case_when(
      str_detect(street_name, "lake shore") ~ "Lake Shore",
      str_detect(street_name, "columbus") ~ "Columbus",
      str_detect(street_name, "balbo") ~ "Balbo",
      str_detect(street_name, "jackson") ~ "Jackson",
      str_detect(street_name, "monroe") ~ "Monroe"
    )
  ) |>
  filter(!is.na(road))


#Filter traffic data to Grant Park
lsd_segment <- lakeshoredrivespatial |>
  st_transform(4326) |>
  st_crop(
    xmin = -87.6244,
    xmax = -87.6130,
    ymin = 41.8674,
    ymax = 41.8810
  ) |>
  mutate(
    road_name = str_squish(str_to_lower(road_name)),
    road = case_when(
      str_detect(road_name, "lake shore") ~ "Lake Shore",
      str_detect(road_name, "columbus") ~ "Columbus",
      str_detect(road_name, "balbo") ~ "Balbo",
      str_detect(road_name, "jackson") ~ "Jackson",
      str_detect(road_name, "monroe") ~ "Monroe"
    )
  ) |>
  filter(!is.na(road))


#Calculate average daily traffic by road

traffic_counts <- lsd_segment |>
  st_drop_geometry() |>
  group_by(road) |>
  summarize(
    average_aadt = mean(aadt, na.rm = TRUE),
    .groups = "drop"
  )


#Calculate crash rate

crash_rates <- study |>
  count(road, name = "total_crashes") |>
  left_join(traffic_counts, by = "road") |>
  mutate(
    crash_rate = total_crashes * 1000000 /
      (average_aadt * 365 * 10)
  ) |>
  arrange(desc(crash_rate))

write.csv(crash_rates,
          "grant_park_crash_rates.csv",
          row.names = FALSE)


#Filter for intersection crashes

intersection_crashes <- study |>
  filter(intersection_related_i == "Y")


#Create intersection heat map data
intersection_heatmap <- intersection_crashes |>
  mutate(
    latitude = round(latitude, 4),
    longitude = round(longitude, 4)
  ) |>
  count(latitude, longitude, name = "crashes")

write.csv(intersection_heatmap,
          "grant_park_intersection_heatmap.csv",
          row.names = FALSE)


#Count intersection crashes by address
intersection_counts <- intersection_crashes |>
  count(street_no, street_direction, street_name,
        name = "total_crashes") |>
  arrange(desc(total_crashes))

write.csv(intersection_counts,
          "grant_park_intersection_counts.csv",
          row.names = FALSE)

#I cleaned the rest of the intersection data in google sheets

#Export heat map
ggplot() +
  geom_sf(data = lsd_segment, color = "grey60", linewidth = 1) +
  geom_point(
    data = intersection_heatmap,
    aes(x = longitude, y = latitude,
        size = crashes, color = crashes),
    alpha = 0.6
  ) +
  geom_sf_text(
    data = lsd_segment |>
      group_by(road) |>
      summarize(),
    aes(label = road),
    size = 3
  ) +
  scale_color_gradient(low = "orange", high = "red") +
  scale_size(range = c(1, 10)) +
  theme_minimal() +
  labs(
    title = "Intersection Crashes in Grant Park",
    color = "Crashes",
    size = "Crashes",
    x = NULL,
    y = NULL
  )

ggsave(
  "grant_park_crash_map.png",
  width = 7,
  height = 9,
  dpi = 300
)