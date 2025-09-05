# Link spatial vector species data from Malaria Atlas Project
source("./02_code/data_and_libraries.R")

# load land cover raster and project
# https://2016africalandcover20m.esrin.esa.int/download.php
# https://link.springer.com/chapter/10.1007/978-3-030-90998-7_17#Sec5
land_cover <- raster(file.path("./01_data/ESACCI-LC-L4-LC10-Map-20m-P1Y-2016-v1.0.tif"))
summary(land_cover)

# look at list of available vector species rasters
malariaAtlas::listRaster()

# load vector related surfaces
vector_surface <- malariaAtlas::getRaster(
  surface = "Dominant Vectors") # or "Secondary Dominant Vectors", 2010

global(vector_surface, fun = range, na.rm = TRUE)

# vector values from malaria atlas project
# 30: An. arabiensis; An. funestus; An. gambiae
# 31: An. arabiensis, An. funestus
# 32: An. funestus, An. gambiae
# 33: An. gambiae
# 34: An. funestus
# 35: An. arabiensis

# landcover values from ESA
# 0: no data
# 1: trees cover areas
# 2: shrubs cover areas
# 3: grassland
# 4: cropland
# 5: vegetation aquatic or regularly flooded
# 6: lichen mosses / sparse vegetation
# 7: bare areas
# 8: built up areas
# 9: snow and/or ice
# 10: open water

arabiensis <- malariaAtlas::getRaster(
  surface = "Anopheles arabiensis Patton, 1905")

funestus <- malariaAtlas::getRaster(
  surface = "Anopheles funestus")

gambiae <- malariaAtlas::getRaster(
  surface = "Anopheles gambiae Giles, 1902")


# check crs
raster::crs(land_cover)

raster::crs(vector_surface); raster::crs(arabiensis); raster::crs(funestus); raster::crs(gambiae)

raster::crs(vector_surface) == raster::crs(arabiensis)
raster::crs(arabiensis) == raster::crs(funestus)
raster::crs(funestus) == raster::crs(gambiae)


# to read in if already saved:
# vector_surface <- raster(file.path("./01_data/vector_surface.tif"))
# arabiensis <- raster(file.path("./01_data/arabiensis.tif"))
# funestus <- raster(file.path("./01_data/funestus.tif"))
# gambiae <- raster(file.path("./01_data/gambiae.tif"))

# visualize
plot(vector_surface)


# load dhs_clean data and transform to shapefile
dhs_clean <- readRDS(paste0(path, "01_data/dhs_clean.rds"))

dhs_map <- dhs_clean |>
  filter(LONGNUM != 0 & LATNUM != 0) |>  # remove missings where lat and long == 0
  filter(!is.na(LONGNUM)) |>  # remove missings where lat and long == 0
  st_as_sf(coords = c("LONGNUM", "LATNUM"), crs = 4326)

# transform for creation of buffer in meters and select unique clusters
dhs_map_sm <- st_transform(dhs_map |>
                             dplyr::select(SurveyId, cluster, residence) |>
                             dplyr::distinct(.keep_all = T), crs = raster::crs(vector_surface))

# find dominant vector species around 5km buffers
# urban = 2km, rural = 5km, up to 10km displacement
# per DHS manual, use 5km buffer for both urban and rural points with raster data
# section 4.4 continuous raster data: https://dhsprogram.com/pubs/pdf/SAR8/SAR8.pdf

# this method does not work for finding the mode!
# get_buffer1 <- function(x){ # x = raster
#
#   e <- raster::extract(x = x, y = dhs_map_sm,
#                   fun = raster::modal, na.rm = T) # removed buffer as model is not performing correctly
#   return(e)
#
# }

# mode
# create buffers around each point
# using ESRI:102022 projection
africa_albers <- "+proj=aea +lat_1=20 +lat_2=-23 +lat_0=0 +lon_0=25 +x_0=0 +y_0=0 +ellps=WGS84 +datum=WGS84 +units=m +no_defs"

# transform to projected CRS
dhs_map_projected <- st_transform(dhs_map_sm, crs = africa_albers)

# create buffers in meters
buffers <- st_buffer(dhs_map_projected, dist = 5000)

# transform back to EPSG:4326 if needed
buffers_4326 <- st_transform(buffers, 4326)

# plot
ggplot(data = buffers_4326) + geom_sf()

# convert sf buffer to SpatVector (terra format)
buffers_vect <- vect(buffers_4326)

# extract vector species
values_list_vector <- extract(vector_surface, buffers_vect)

# find the mode value for each cluster
get_mode <- function(x) {
  uniq_x <- unique(x)
  uniq_x[which.max(tabulate(match(x, uniq_x)))]
}

values_list_vector <- values_list_vector |> group_by(ID) |>
  summarize(vector = get_mode(`Dominant Vectors`)) |> dplyr::select(vector)

# extract land cover
# first, make sure buffers are in the same CRS as land_cover
land_cover <- terra::rast(land_cover)
buffers_lc <- st_transform(buffers, st_crs(raster::crs(land_cover)))

# plot
ggplot(data = buffers_lc) + geom_sf()

buffers_vect_lc <- vect(buffers_lc)

# find mode
find_mode <- function(x){
  # extract all pixels within buffer
  values_list_land <- terra::extract(land_cover, buffers_vect_lc[x])
  # take out aquatic vegetation (small sample size), lichen mosses (small sample size),
    # snow (not realistic), and open water (not realistic)
  values_list_land <- values_list_land |>
    filter(!(ESACCI.LC.L4.LC10.Map.20m.P1Y.2016.v1.0 %in% c(5, 6, 9, 10)))
  # find the mode
  mode <- which.max(tabulate(values_list_land$ESACCI.LC.L4.LC10.Map.20m.P1Y.2016.v1.0))
  return(as.data.frame(mode))
}

# extracting land cover data will take a long time due to the high resolution
values_list_land <- map_dfr(seq(1:nrow(dhs_map_sm)), find_mode)

saveRDS(values_list_land, "./01_data/values_list_land.rds")


# median
get_buffer2 <- function(x){ # x = raster

  e <- raster::extract(x = x, y = dhs_map_sm,
                       buffer = 5000, fun = median, na.rm = T)
  return(e)

}


ara_5km <- get_buffer2(arabiensis)
fun_5km <- get_buffer2(funestus)
gam_5km <- get_buffer2(gambiae)

table(values_list_vector$vector, useNA = "always")
table(values_list_land$mode, useNA = "always")

summary(ara_5km, useNA = "always")
summary(fun_5km, useNA = "always")
summary(gam_5km, useNA = "always")


# assign buffer values to clusters
vs <- dhs_map_sm |>
  mutate(vector = values_list_vector$vector,
         arabiensis = ara_5km[,2],
         funestus = fun_5km[,2],
         gambiae = gam_5km[,2],
         land = values_list_land$mode) |>
  # replace NAs with 0s
  rowwise() |>
  mutate(across(c("arabiensis", "funestus", "gambiae"), ~ replace_na(.x,0))) |>
  # normalize vector species to sum to 1
  mutate(sum_species = sum(arabiensis, funestus, gambiae, na.rm = T),
         arabiensis_n = arabiensis / sum_species,
         funestus_n = funestus / sum_species,
         gambiae_n = gambiae / sum_species) |>
  # create var for the vector with the highest proportion
  mutate(vector_max = {
    col_values <- replace_na(c_across(arabiensis_n:gambiae_n), -Inf)
    col_names <- c("arabiensis_n", "funestus_n", "gambiae_n")
    col_names[which.max(col_values)]}) |>
  # select vars
  dplyr::select(SurveyId, cluster, land, vector, arabiensis, funestus, gambiae, arabiensis_n, funestus_n, gambiae_n, vector_max) |>
  ungroup()

# vector values from malaria atlas project
# 30: An. arabiensis; An. funestus; An. gambiae
# 31: An. arabiensis, An. funestus
# 32: An. funestus, An. gambiae
# 33: An. gambiae
# 34: An. funestus
# 35: An. arabiensis

# landcover values from ESA
# 0: no data
# 1: trees cover areas
# 2: shrubs cover areas
# 3: grassland
# 4: cropland
# 5: vegetation aquatic or regularly flooded
# 6: lichen mosses / sparse vegetation
# 7: bare areas
# 8: built up areas
# 9: snow and/or ice
# 10: open water

table(vs$vector, vs$vector_max, useNA = "always")

plot(vs["vector"])
plot(vs["arabiensis"])
plot(vs["land"])

st_geometry(vs) <- NULL; class(vs) # removing geometry, prep to link to main dataset

# merge vector data with clean dhs datasets
dhs_clean_spatial <- dhs_clean |>
  left_join(vs, by = c("SurveyId", "cluster"))

dhs_map <- dhs_map |>
  left_join(vs, by = c("SurveyId", "cluster"))

table(dhs_clean_spatial$vector, dhs_clean_spatial$vector_max, useNA = "always")
table(dhs_clean_spatial$land, useNA = "always")


# write out and plot in QGIS - shapefiles overlap well
st_write(dhs_map_sm, './01_data/dhs.shp', delete_layer = T)
writeRaster(vector_surface, filename = file.path("./01_data/vector_surface.tif"), overwrite = T)
writeRaster(arabiensis, filename = file.path("./01_data/arabiensis.tif"), overwrite = T)
writeRaster(funestus, filename = file.path("./01_data/funestus.tif"), overwrite = T)
writeRaster(gambiae, filename = file.path("./01_data/gambiae.tif"), overwrite = T)

# save as .rds
saveRDS(dhs_clean_spatial, paste0(path, "01_data/dhs_clean_spatial.rds"))
saveRDS(dhs_clean_spatial, paste0(HPCpath, "dhs_clean_spatial.rds"))
saveRDS(dhs_map, paste0(path, "01_data/dhs_map.rds"))
