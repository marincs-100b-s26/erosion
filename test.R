library(tidyverse)
library(sbtools)
library(terra)
library(tidyterra)
library(ggspatial)

shoreline_item <- query_sb_doi("10.5066/P94J0K7Z")
shoreline_item

item_list_children(shoreline_item[[1]])

# Investigate California: south (Socal) intersect points used in long-term (LT) shoreline change analysis
socal_item <- item_list_children(shoreline_item[[1]])[[9]]
socal_files <- item_list_files(socal_item)

# Download socal intersects vector data
for (i in 1:nrow(socal_files)) {
  local_path <- file.path("data", "Socal_intersects_LT", socal_files$fname[i])
  download.file(socal_files$url[i], local_path)
}
socal_intersects <- vect("data/Socal_intersects_LT/")

# Just santa barbara county
library(tigris)
sb_county <- counties(state = "CA", cb = TRUE) |>
  subset(NAME == "Santa Barbara") |>
  vect() |>
  buffer(1e3) |>
  project(crs(socal_intersects))

sbc_intersects <- socal_intersects |>
  group_by(TransectID) |>
  filter(n() >= 7) |>
  ungroup() |>
  crop(sb_county)

ggplot(sbc_intersects) +
  annotation_map_tile(
    type = "osm",
    zoom = 11
  ) +
  geom_spatvector(shape = 21) +
  scale_x_continuous(expand = expansion(mult = 0.2)) +
  scale_y_continuous(expand = expansion(mult = 0.6)) +
  theme_classic()

# Thin sample - 8 (approx) evenly spaced
sbc_transects <- sbc_intersects |>
  aggregate(by = "TransectID") |>
  centroids()
sbc_transect_dist <- sbc_transects |>
  distance(sequential = TRUE) |>
  cumsum()
sample_dists <- seq(1, max(sbc_transect_dist), length.out = 8)
sbc_transect_sample <- approx(
  x = sbc_transect_dist,
  y = 1:length(sbc_transect_dist),
  xout = sample_dists,
  method = "constant"
)$y
max(table(sbc_transect_sample))
plot(1:length(sbc_transect_dist), sbc_transect_dist)
points(sbc_transect_sample, sample_dists, col = "red")
sbc_sample <- sbc_intersects |>
  filter(TransectID %in% sbc_transects$TransectID[sbc_transect_sample])

ggplot(sbc_sample) +
  annotation_map_tile(
    type = "osm",
    zoom = 11
  ) +
  geom_spatvector(shape = 21) +
  scale_x_continuous(expand = expansion(mult = 0.2)) +
  scale_y_continuous(expand = expansion(mult = 0.6)) +
  theme_classic()

sbc_sample_transects <- sbc_transects |>
  filter(TransectID %in% sbc_sample$TransectID)

sbc_tbl <- as_tibble(sbc_sample, geom = "XY") |>
  select(TransectID, ShorelineI, Distance, lon = x, lat = y) |>
  mutate(ShorelineI = mdy(ShorelineI),
         TransectID = factor(TransectID))
write_csv(sbc_tbl, "data/socal_shorelines.csv")
ggplot(sbc_tbl, aes(ShorelineI, Distance)) +
  geom_point() +
  geom_smooth(method = "lm", se = FALSE) +
  facet_wrap(~TransectID) +
  theme_classic()

sbc_sample_transects$RateOfChange <- NA
for (i in 1:length(sbc_sample_transects)) {
  transect_id <- sbc_sample_transects$TransectID[i]
  transect_mod <- lm(Distance ~ ShorelineI,
                     filter(sbc_tbl, TransectID == transect_id))
  sbc_sample_transects$RateOfChange[i] <- coef(transect_mod)["ShorelineI"] * 365
}

ggplot(sbc_sample_transects) +
  annotation_map_tile(
    type = "osm",
    zoom = 11
  ) +
  geom_spatvector(aes(color = RateOfChange), size = 3) +
  geom_spatvector(shape = 21, size = 3) +
  scale_x_continuous(expand = expansion(mult = 0.2)) +
  scale_y_continuous(expand = expansion(mult = 0.6)) +
  scale_color_gradient2() +
  theme_classic()




