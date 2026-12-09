library(dplyr)
library(tidytransit)
library(sf)
library(mapview)
library(dodgr)
library(tidyr)
library(purrr)
library(concaveman)

# Download latest GTFS data
download.file("https://gtfsrt.api.translink.com.au/GTFS/SEQ_GTFS.zip", destfile = "seq_gtfs.zip", mode = "wb")

# read GTFS data
gtfs <- read_gtfs("seq_gtfs.zip")

# Aggregate stops by parent station
Stop_times <- gtfs$stop_times |> 
  left_join(
    gtfs$stops |> select(stop_id, parent_station),
    by = "stop_id",
    relationship = "many-to-one"
  ) |> 
  mutate(parent_station = coalesce(parent_station, stop_id))

#Calendar lookup
day_cols <- c("monday", "tuesday", "wednesday", "thursday", "friday", "saturday", "sunday")
empty_days <- as.data.frame(setNames(replicate(length(day_cols), integer(0), simplify = FALSE), day_cols))

cal_base <- if (!is.null(gtfs$calendar) && nrow(gtfs$calendar) > 0) {
  gtfs$calendar |>
    select(service_id, any_of(day_cols)) |>
    bind_rows(empty_days) |>
    mutate(across(all_of(day_cols), ~ as.integer(coalesce(.x, 0L))))
} else {
  tibble::tibble(service_id = character()) |> bind_cols(empty_days)
}

cd_added <- if (!is.null(gtfs$calendar_dates) && nrow(gtfs$calendar_dates) > 0) {
  cd_filtered <- gtfs$calendar_dates |>
    filter(exception_type == 1) |>
    mutate(
      d = as.Date(as.character(date), format = "%Y%m%d"),
      wday = tolower(weekdays(d, abbreviate = FALSE))
    ) |>
    filter(wday %in% day_cols) |>
    distinct(service_id, wday) |>
    mutate(val = 1L)
  
  if (nrow(cd_filtered) > 0) {
    cd_filtered |>
      tidyr::pivot_wider(names_from = wday, values_from = val, values_fill = 0L) |>
      bind_rows(empty_days) |>
      mutate(across(all_of(day_cols), ~ as.integer(coalesce(.x, 0L))))
  } else {
    tibble::tibble(service_id = character()) |> bind_cols(empty_days)
  }
} else {
  tibble::tibble(service_id = character()) |> bind_cols(empty_days)
}

Calendar_days <- bind_rows(cal_base, cd_added) |>
  group_by(service_id) |>
  summarise(across(all_of(day_cols), ~ as.integer(any(.x == 1L, na.rm = TRUE))), .groups = "drop")

# 1. Join trips with service_id (keep service_id intact for headway calculation)
rail_replacement_ids <- gtfs$routes |> 
  filter(
    grepl("^R[0-9]+", route_id, ignore.case = TRUE) |
      grepl("^R[0-9]+", coalesce(route_short_name, ""), ignore.case = TRUE)
  ) |> 
  pull(route_id)


trips <- gtfs$trips |>
  filter(!route_id %in% rail_replacement_ids) |>
  select(trip_id, route_id, service_id, direction_id)

# 2. Calculate headways per service_id in chronological order
Headways <- Stop_times |>
  inner_join(trips, by = "trip_id") |>
  mutate(dep_time_sec = hms::as_hms(departure_time)) |>
  arrange(parent_station, route_id, direction_id, service_id, dep_time_sec) |>
  group_by(parent_station, route_id, direction_id, service_id) |>
  mutate(headway_mins = as.numeric(dep_time_sec - lag(dep_time_sec)) / 60) |>
  ungroup() |>
  filter(!is.na(headway_mins), headway_mins > 0, headway_mins <= 120)

# Time windows
start_win <- hms::parse_hm("7:00")
end_win <- hms::parse_hm("19:00")

# 3. Summarise gaps per service_id first, then join Calendar days
Headways_by_service <- Headways |>
  group_by(parent_station, route_id, direction_id, service_id) |>
  summarise(
    max_in_win_gap = {
      g <- headway_mins[
        dep_time_sec >= start_win &
          dep_time_sec <= end_win
      ]
      if (length(g) == 0) NA_real_ else max(g)
    },
    late_start_gap = {
      after_7 <- dep_time_sec[dep_time_sec >= start_win]
      if (length(after_7) == 0) Inf else as.numeric(min(after_7) - start_win) / 60
    },
    early_finish_gap = {
      before_7 <- dep_time_sec[dep_time_sec <= end_win]
      if (length(before_7) == 0) Inf else as.numeric(end_win - max(before_7)) / 60
    },
    .groups = "drop"
  ) |>
  mutate(
    max_headway = pmax(max_in_win_gap, late_start_gap, early_finish_gap, na.rm = TRUE)
  )

# 4. Evaluate weekday (<= 20 min) and weekend (<= 30 min) across the route's service_ids
station_service_pass <- Headways_by_service |>
  filter(is.finite(max_headway)) |>
  inner_join(Calendar_days, by = "service_id") |>
  left_join(
    gtfs$routes |> select(route_id, route_short_name, route_long_name),
    by = "route_id"
  ) |>
  mutate(
    route_label = coalesce(route_short_name, route_id),
    is_weekday_svc = monday == 1 | tuesday == 1 | wednesday == 1 | thursday == 1 | friday == 1,
    is_weekend_svc = saturday == 1 | sunday == 1,
    qual_weekday_svc = is_weekday_svc & max_headway <= 20,
    qual_weekend_svc = is_weekend_svc & max_headway <= 30
  )

qualifying_route_dirs <- station_service_pass |>
  group_by(parent_station, route_id, direction_id) |>
  summarise(
    passes_all_weekdays = all(c(
      any(monday == 1 & max_headway <= 20),
      any(tuesday == 1 & max_headway <= 20),
      any(wednesday == 1 & max_headway <= 20),
      any(thursday == 1 & max_headway <= 20),
      any(friday == 1 & max_headway <= 20)
    )),
    passes_all_weekends = all(c(
      any(saturday == 1 & max_headway <= 30),
      any(sunday == 1 & max_headway <= 30)
    )),
    .groups = "drop"
  ) |>
  filter(passes_all_weekdays & passes_all_weekends)

qualifying_rows <- station_service_pass |>
  semi_join(
    qualifying_route_dirs,
    by = c("parent_station", "route_id", "direction_id")
  )

# Helper to get max headway and matching route labels (handling ties cleanly)
weekday_max_by_station <- qualifying_rows |>
  filter(qual_weekday_svc) |>
  group_by(parent_station) |>
  mutate(max_weekday_headway = max(max_headway, na.rm = TRUE)) |>
  filter(max_headway == max_weekday_headway) |>
  summarise(
    max_weekday_headway = first(max_weekday_headway),
    weekday_max_route = paste(unique(route_label), collapse = ", "),
    .groups = "drop"
  )

weekend_max_by_station <- qualifying_rows |>
  filter(qual_weekend_svc) |>
  group_by(parent_station) |>
  mutate(max_weekend_headway = max(max_headway, na.rm = TRUE)) |>
  filter(max_headway == max_weekend_headway) |>
  summarise(
    max_weekend_headway = first(max_weekend_headway),
    weekend_max_route = paste(unique(route_label), collapse = ", "),
      .groups = "drop"
  )

station_headway_summary <- qualifying_rows |>
  distinct(parent_station, route_id) |>
  group_by(parent_station) |>
  summarise(n_qualifying_routes = n_distinct(route_id), .groups = "drop") |>
  left_join(weekday_max_by_station, by = "parent_station") |>
  left_join(weekend_max_by_station, by = "parent_station")

# Add parent stop join to stops
parent_stops <- gtfs$stops |>
  mutate(parent_station = coalesce(parent_station, stop_id))

# Convert to spatial features with headway metrics and routes attached
Qualifying_stops <- station_headway_summary |>
  inner_join(parent_stops, "parent_station", relationship = "many-to-many") |>
  st_as_sf(coords = c("stop_lon", "stop_lat"), crs = 4326) |>
  st_transform(7856)

# Inspect QA table with station names, headways, and driving routes
Qualifying_stops |>
  sf::st_drop_geometry() |>
  distinct(
    parent_station, stop_name,
    max_weekday_headway, weekday_max_route,
    max_weekend_headway, weekend_max_route,
    n_qualifying_routes
  ) |>
  arrange(desc(max_weekday_headway), desc(max_weekend_headway)) |>
  print(n = 50)

# View stations colored by max_weekday_headway
mapview(
  Qualifying_stops,
  zcol = "max_weekend_headway",
  layer.name = "Max Weekend Headway (mins)"
)






# ==============================================================================
# 400m Walking Catchment Pipeline (~1,200 stops, osmextract + dodgr)
# ==============================================================================

library(dplyr)
library(sf)
library(osmextract)
library(dodgr)
library(mapview)

stopifnot(exists("Qualifying_stops"), inherits(Qualifying_stops, "sf"))

# 1. Prepare qualifying stops in GDA2020 / MGA Zone 56 (EPSG:7856)
stops_7856 <- Qualifying_stops |>
  st_transform(7856) |>
  filter(!st_is_empty(geometry)) |>
  mutate(stop_row_id = row_number())

stopifnot(nrow(stops_7856) > 0)

# 2. SEQ bounding box (+ 1km buffer) in WGS84 for osmextract
bbox_4326 <- stops_7856 |>
  st_bbox() |>
  st_as_sfc() |>
  st_buffer(dist = 1000) |>
  st_transform(4326)

# 3. Load OSM walking edges safely and build dodgr graph using 'highway' column
osm_dir <- file.path(tempdir(), "osm_cache")
dir.create(osm_dir, showWarnings = FALSE, recursive = TRUE)

load_walk_edges <- function(boundary_sf, cache_dir, force_redownload = FALSE) {
  if (force_redownload) {
    stale_files <- list.files(
      cache_dir,
      pattern = "\\.(pbf|gpkg)$",
      full.names = TRUE,
      recursive = TRUE
    )
    if (length(stale_files) > 0) unlink(stale_files, force = TRUE)
  }
  
  oe_get_network(
    place = "Queensland",
    mode = "walking",
    boundary = boundary_sf,
    boundary_type = "clipsrc",
    download_directory = cache_dir,
    quiet = TRUE
  )
}

walk_edges <- tryCatch(
  load_walk_edges(bbox_4326, osm_dir, force_redownload = FALSE),
  error = function(e) {
    message("OSM read error (", conditionMessage(e), ") — clearing cache and retrying download...")
    load_walk_edges(bbox_4326, osm_dir, force_redownload = TRUE)
  }
)

if (is.null(walk_edges) || nrow(walk_edges) == 0) {
  stop("walk_edges has 0 rows. Check your connection to the Queensland OSM mirror.")
}

walk_edges <- walk_edges[!st_is_empty(st_geometry(walk_edges)), c("highway", "geometry")]
stopifnot(nrow(walk_edges) > 0)

# Normalize MULTILINESTRING / GEOMETRYCOLLECTION features into LINESTRINGs for dodgr
walk_edges <- suppressWarnings(
  walk_edges |>
    st_collection_extract("LINESTRING") |>
    st_line_merge() |>
    st_cast("LINESTRING")
)
walk_edges <- walk_edges[!st_is_empty(st_geometry(walk_edges)), ]
stopifnot(nrow(walk_edges) > 0)

net_graph <- weight_streetnet(
  walk_edges,
  wt_profile = c(walk = 1),
  type_col = "highway"
)
rm(walk_edges, bbox_4326)
gc()

net_verts <- dodgr_vertices(net_graph)

# Project all network vertices once to EPSG:7856 for fast coordinate lookup
verts_7856_xy <- st_coordinates(
  st_transform(
    st_as_sf(as.data.frame(net_verts[, c("x", "y")]), coords = c("x", "y"), crs = 4326),
    7856
  )
)

# 4. Snap stops to nearest vertex, prune distant edges (>600m), and compute catchments with progress
stops_7856_xy <- st_coordinates(stops_7856)

verts_4326_sf <- st_as_sf(
  as.data.frame(net_verts[, c("x", "y")]),
  coords = c("x", "y"),
  crs = 4326
)
verts_7856_xy <- st_coordinates(st_transform(verts_4326_sf, 7856))
rm(verts_4326_sf)

near_stop_dists <- RANN::nn2(
  data = stops_7856_xy,
  query = verts_7856_xy,
  k = 1
)$nn.dists[, 1]

keep_vert_ids <- net_verts$id[near_stop_dists <= 600]
net_graph <- net_graph[
  net_graph$from_id %in% keep_vert_ids & net_graph$to_id %in% keep_vert_ids,
]
gc()

net_verts <- dodgr_vertices(net_graph)
verts_7856_xy <- st_coordinates(
  st_transform(
    st_as_sf(as.data.frame(net_verts[, c("x", "y")]), coords = c("x", "y"), crs = 4326),
    7856
  )
)

nearest_idx <- RANN::nn2(
  data = verts_7856_xy,
  query = stops_7856_xy,
  k = 1
)$nn.idx[, 1]

from_verts <- net_verts$id[nearest_idx]
unique_from_verts <- unique(from_verts)
vert_id_to_row <- setNames(seq_len(nrow(net_verts)), net_verts$id)

n_u <- length(unique_from_verts)
chunk_size <- 250L
chunks <- split(seq_len(n_u), ceiling(seq_len(n_u) / chunk_size))
ckpt_dir <- file.path(tempdir(), "catchment_ckpts")
dir.create(ckpt_dir, showWarnings = FALSE, recursive = TRUE)

t0 <- proc.time()[["elapsed"]]
message("Computing 400m network distances for ", n_u, " unique vertices in ", length(chunks), " chunks...")

raw_polys <- unlist(
  lapply(seq_along(chunks), function(c_idx) {
    ckpt_file <- file.path(ckpt_dir, sprintf("chunk_%02d.rds", c_idx))
    if (file.exists(ckpt_file)) {
      cached <- tryCatch(readRDS(ckpt_file), error = function(e) NULL)
      if (!is.null(cached)) {
        message(sprintf("Chunk %d/%d already cached — loading.", c_idx, length(chunks)))
        return(cached)
      }
      unlink(ckpt_file, force = TRUE)
    }
    
    idxs <- chunks[[c_idx]]
    chunk_polys <- lapply(idxs, function(i) {
      if (i %% 100L == 0L || i == n_u) {
        elapsed <- proc.time()[["elapsed"]] - t0
        rate <- i / max(elapsed, 0.01)
        eta <- (n_u - i) / max(rate, 0.01)
        message(sprintf(
          "Progress: %d / %d (%.0f%%) | Elapsed: %.0fs | ETA: %.0fs",
          i, n_u, 100 * i / n_u, elapsed, eta
        ))
      }
      
      v <- unique_from_verts[i]
      v_row <- vert_id_to_row[[v]]
      if (is.na(v_row)) return(sf::st_polygon())
      
      ox <- verts_7856_xy[v_row, 1]
      oy <- verts_7856_xy[v_row, 2]
      
      dx <- verts_7856_xy[, 1] - ox
      dy <- verts_7856_xy[, 2] - oy
      cand_rows <- which((dx * dx + dy * dy) <= (400 * 400))
      if (length(cand_rows) == 0) return(sf::st_polygon())
      
      cand_ids <- net_verts$id[cand_rows]
      d_mat <- dodgr::dodgr_dists(graph = net_graph, from = v, to = cand_ids)
      dists <- as.numeric(d_mat[1, ])
      
      reach_rows <- cand_rows[!is.na(dists) & dists <= 400]
      if (length(reach_rows) == 0) return(sf::st_polygon())
      
      xy <- verts_7856_xy[reach_rows, , drop = FALSE]
      if (nrow(xy) < 3) {
        xr <- range(xy[, 1]) + c(-5, 5)
        yr <- range(xy[, 2]) + c(-5, 5)
        ring <- matrix(
          c(xr[1], yr[1], xr[2], yr[1], xr[2], yr[2], xr[1], yr[2], xr[1], yr[1]),
          ncol = 2, byrow = TRUE
        )
        return(sf::st_polygon(list(ring)))
      }
      
      hull_idx <- chull(xy[, 1], xy[, 2])
      hull_coords <- xy[c(hull_idx, hull_idx[1]), , drop = FALSE]
      sf::st_polygon(list(hull_coords))
    })
    
    saveRDS(chunk_polys, ckpt_file)
    gc()
    chunk_polys
  }),
  recursive = FALSE
)

rm(net_graph, net_verts, verts_7856_xy, stops_7856_xy, nearest_idx, near_stop_dists, keep_vert_ids, vert_id_to_row)
gc()

raw_sfc <- st_sfc(raw_polys, crs = 7856)
non_empty <- !st_is_empty(raw_sfc)
buffered_sfc <- raw_sfc
if (any(non_empty)) {
  buffered_sfc[non_empty] <- st_buffer(raw_sfc[non_empty], dist = 35)
}

idx <- match(from_verts, unique_from_verts)
idx[is.na(idx)] <- 1L
catchment_geoms <- st_sfc(as.list(buffered_sfc)[idx], crs = 7856)
rm(raw_polys, raw_sfc, buffered_sfc, idx)
gc()

# 5. Assemble final sf polygon layer with headway attributes
attr_cols <- intersect(
  c(
    "stop_row_id", "parent_station", "stop_name",
    "max_weekday_headway", "weekday_max_route",
    "max_weekend_headway", "weekend_max_route",
    "n_qualifying_routes"
  ),
  names(stops_7856)
)

out_df <- as.data.frame(st_drop_geometry(stops_7856)[, attr_cols, drop = FALSE])
out_df$geometry <- catchment_geoms
walk_catchments_400m <- st_as_sf(out_df, sf_column_name = "geometry", crs = 7856)

rm(vert_polys, vert_sfc, idx, catchment_geoms, out_df, vert_id_to_row)
gc()

# 6. Visualise results in RStudio
mapview(
  walk_catchments_400m,
  zcol = "max_weekday_headway",
  alpha.regions = 0.25,
  layer.name = "400m Walking Catchment"
) +
  mapview(
    stops_7856,
    col.regions = "red",
    cex = 3,
    layer.name = "Qualifying Stops"
  )

#7 save as geopackage
gpkg_path <- "seq_walk_catchments_400m.gpkg"

# Overwrite when re-run
sf::st_write(
  obj = walk_catchments_400m,
  dsn = gpkg_path,
  layer = "walk_cathcments_400m",
  delete_layer = TRUE,
  quiet = TRUE
)

# Clean valid polygons before unioning
valid_catchments <- walk_catchments_400m |>
  dplyr::filter(!sf::st_is_empty(geometry)) |>
  sf::st_make_valid()

frequent_pt_union <- sf::st_union(valid_catchments) |>
  sf::st_make_valid()

frequent_pt_layer <- sf::st_sf(
  layer_name = "Frequent PT",
  stop_count = nrow(stops_7856),
  area_km2 = as.numeric(sf::st_area(frequent_pt_union)) / 1e6,
  geometry = sf::st_sfc(frequent_pt_union, crs = sf::st_crs(valid_catchments))
) |>
  sf::st_transform(4326)

included_stops_layer <- stops_7856 |>
  dplyr::filter(!sf::st_is_empty(geometry)) |>
  sf::st_make_valid() |>
  dplyr::mutate(catchment_group = "Frequent PT") |>
  sf::st_transform(4326)

# Quick sanity check before writing
print(sf::st_bbox(frequent_pt_layer))
print(sf::st_bbox(included_stops_layer))

# Export layers to GeoJSON files within the project folder
sf::st_write(frequent_pt_layer, "Frequent_PT_Catchment.geojson", delete_dsn = TRUE)
sf::st_write(included_stops_layer, "Frequent_PT_Stop.geojson", delete_dsn = TRUE)