# Homework 3
library(ggplot2)
library(dplyr)
library(tidyr)
library(readr)
library(sf)
library(jsonlite)

out_dir <- 'HW3_outputs'
dir.create(out_dir, showWarnings = FALSE)
run_date <- as.character(Sys.Date())

# Problem 1
vehicles <- ggplot2::mpg
gems <- ggplot2::diamonds

# 1A
# copy of the plot 
p_A <- ggplot(vehicles, aes(x = displ, y = hwy)) +
  geom_point(aes(color = drv), alpha = 0.6) +
  geom_smooth(method = 'lm', formula = y ~ x, se = FALSE, color = 'blue') + 
  facet_wrap(~drv, nrow = 1) +
  labs(x = 'Engine displacement (litres)',
       y = 'Highway fuel economy (mpg)', color = 'drv') +
  theme_bw()


print(p_A) # Its like a line of best fit for each graph, and each color has its own graph

# 1B
# copy of the plot 
vehicles <- vehicles %>% mutate(cyl_group = factor(cyl, levels = c(4, 5, 6, 8)))

p_B_counts <- ggplot(vehicles, aes(x = drv, fill = cyl_group)) +
   geom_bar(position = 'stack') +
   scale_fill_manual(values = c('4' = 'red', '5' = 'green',
                                '6' = 'cyan', '8' = 'purple')) +
   labs(x = 'drv', y = 'count', fill = 'factor(cyl)') + theme_bw()


p_B_proportion <- ggplot(vehicles, aes(x = drv, fill = cyl_group)) +
   geom_bar(position = 'fill') +
   scale_fill_manual(values = c('4' = 'red', '5' = 'green',
                                '6' = 'blue', '8' = 'purple')) +
   labs(x = 'drv', y = 'Proportion within drive type', fill = 'factor(cyl)') +
   theme_bw()

print(p_B_counts)
print(p_B_proportion)


print(vehicles %>% count(drv, name = 'n_vehicles'))
# Since we set position to fill it makes everything relative (out of 100) so its going to be out of a different scale


# 1C
small_gems <- gems %>% filter(!is.na(carat), carat > 0, carat <= 3)
cat('1C records retained:', nrow(small_gems), '\n')
cat('1C records excluded:', nrow(gems) - nrow(small_gems), '\n')
print(tibble(carat = c(0.99, 1.00),
count = c(sum(gems$carat == 0.99), sum(gems$carat == 1.00))))


make_carat_hist <- function(bw) {
   ggplot(small_gems, aes(x = carat)) +
     geom_histogram(binwidth = bw, boundary = 0, closed = 'right',
                    fill = 'blue', color = 'white', linewidth = 0.15) +
     coord_cartesian(xlim = c(0, 2)) +
     labs(title = paste('Diamond carat distribution: bin width', bw),
          x = 'Carat', y = 'Count') + theme_bw()
}

p_fine <- make_carat_hist(0.01)
p_coarse <- make_carat_hist(0.5)

print(p_fine)
print(p_coarse)

# When the bins are more narrow we see stronger spikes as it gets rounded as it can only display the spike its closest to

# Problem 2
# I chose the Chicago public library data set and the file is titled
# Libraries_-_Locations,__Contact_Information,_and_Usual_Hours_of_Operation.csv

data_sources <- tibble(
  dataset_name = c("Chicago Public Libraries", "Chicago Community Area Boundaries"),
  source_url = c("https://data.cityofchicago.org/", "https://data.cityofchicago.org/"),
  date_accessed = run_date
)
write_csv(data_sources, file.path(out_dir, "data_sources.csv"))

raw_libs <- read_csv("Libraries_-_Locations,__Contact_Information,_and_Usual_Hours_of_Operation_20261109.csv")
raw_libs

before_count<- nrow(raw_libs)

clean_libs<- raw_libs %>%
  mutate(
    LOCATION_clean = gsub("[()]", "", LOCATION),
    lat = as.numeric(sub(",.*", "", LOCATION_clean)),
    lon = as.numeric(sub(".*,", "", LOCATION_clean))
  ) %>%
  filter(!is.na(lat) & !is.na(lon)) %>%
  mutate(site_id = row_number()) %>%
  select(site_id, facility_name = BRANCH, address = ADDRESS, lat, lon)

after_count <- nrow(clean_libs)
after_count
# We had no null values or other issues that would cause us to remove a row, so we have the same amount as when we started but in the format we want

sites_m <- st_as_sf(clean_libs, coords = c("lon", "lat"), crs = 4326) %>%
  st_transform(crs = 32616)

buf_500_union  <- st_union(st_buffer(sites_m, dist = 500))
buf_1000_union <- st_union(st_buffer(sites_m, dist = 1000))

area_500_km2  <- as.numeric(st_area(buf_500_union)) / 1e6
area_1000_km2 <- as.numeric(st_area(buf_1000_union)) / 1e6
area_1000_km2

buffer_summary <- tibble(
  radius_m = c(500, 1000),
  union_area_km2 = round(c(area_500_km2, area_1000_km2), 4)
)

print(buffer_summary)


# Map 1
p_sites <- ggplot() +
  geom_sf(data = sites_m, color = "navy", size = 2, alpha = 0.8) +
  theme_bw() +
  labs(
    title = "Chicago Public Library Locations",
    subtitle = paste0("Total Retained Facilities: ", after_count),
    caption = "Source: City of Chicago Open Data Portal (2026)",
    x = "Easting (m)",
    y = "Northing (m)"
  )

#Map 2
p_buffers <- ggplot() +
  geom_sf(data = buf_500_union, fill = "lightblue", color = "blue", alpha = 0.4) +
  geom_sf(data = sites_m, color = "darkred", size = 1.5) +
  theme_bw() +
  labs(
    title = "Chicago Public Libraries with 500m Buffer Coverage",
    subtitle = paste0("Total Union Area Covered: ", buffer_summary$union_area_km2[1], " sq km"),
    caption = "Source: City of Chicago Open Data Portal (2026)",
    x = "Easting (m)",
    y = "Northing (m)"
  )

# Output
p_sites
p_buffers

# Problem 3

boundaries_raw <- read_csv("Boundaries_-_Community_Areas_20261109.csv")
# colnames(boundaries_raw)

boundaries_m <- boundaries_raw %>%
  st_as_sf(wkt = "the_geom", crs = 4326) %>%
  st_transform(crs = st_crs(sites_m)) %>%
  st_make_valid() %>%
  mutate(
    district_id = as.character(AREA_NUMBE),
    district_name = COMMUNITY
  )

boundaries_m$area_km2 <- as.numeric(st_area(boundaries_m)) / 1e6

# boundaries_m

matches <- st_intersects(sites_m, boundaries_m)

site_match_audit <- sites_m %>%
  st_drop_geometry() %>%
  mutate(match_count = lengths(matches)) %>%
  select(site_id, facility_name, match_count)

write_csv(site_match_audit, "site_match_audit.csv")

valid_sites <- sites_m %>%
  filter(lengths(matches) == 1)

valid_matches <- st_join(valid_sites, boundaries_m,
                         join = st_intersects)

site_counts <- valid_matches %>%
  st_drop_geometry() %>%
  group_by(district_id) %>%
  summarise(n_sites = n(), .groups = "drop")

district_counts <- boundaries_m %>%
  st_drop_geometry() %>%
  left_join(site_counts, by = "district_id") %>%
  mutate(
    n_sites = ifelse(is.na(n_sites), 0, n_sites),
    sites_per_km2 = n_sites / area_km2
  ) %>%
  select(district_id, district_name, n_sites, area_km2, sites_per_km2) %>%
  arrange(desc(sites_per_km2))


district_counts

boundaries_mapped <- boundaries_m %>%
  left_join(district_counts %>% select(district_id, n_sites, sites_per_km2), by = "district_id")

unassigned_count <- sum(site_match_audit$match_count != 1)

p_count <- ggplot(boundaries_mapped) +
  geom_sf(aes(fill = n_sites), color = "white", size = 0.2) +
  scale_fill_viridis_c(option = "viridis", name = "Library Count") +
  theme_bw() +
  labs(
    title = "Chicago Library Count by Community Area",
    caption = paste0("Source: City of Chicago Open Data Portal (2026) | Unassigned sites: ", unassigned_count)
  )

p_density <- ggplot(boundaries_mapped) +
  geom_sf(aes(fill = sites_per_km2), color = "white", size = 0.2) +
  scale_fill_viridis_c(option = "plasma", name = "Libraries / km²") +
  theme_bw() +
  labs(
    title = "Chicago Library Density by Community Area",
    caption = paste0("Source: City of Chicago Open Data Portal (2026) | Unassigned sites: ", unassigned_count)
  )

p_count
p_density

# All the libraries matched the one commmunity area
# If we account for size then the p count makes larger outer districts look bigger due to simply being larger. 
# But then on the other hand the density map shows that the smaller center districts actually have much better coverage when you look at  per kilometer
