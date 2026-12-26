# Builds inst/extdata/district_points.csv: one point inside each district of
# the 2011 Census, from DataMeet's district boundaries
# (https://github.com/datameet/maps, Districts/Census_2011/2011_Dist.shp),
# by the DataMeet India community, CC BY 4.0.
# The point is st_point_on_surface(), which always lies inside the district.
library(sf)
base <- "https://raw.githubusercontent.com/datameet/maps/master/Districts/Census_2011/2011_Dist"
dir <- tempfile(); dir.create(dir)
for (ext in c("shp", "shx", "dbf", "prj")) {
  utils::download.file(paste0(base, ".", ext), file.path(dir, paste0("2011_Dist.", ext)), mode = "wb")
}
d <- st_read(file.path(dir, "2011_Dist.shp"), quiet = TRUE)
pt <- suppressWarnings(st_point_on_surface(st_make_valid(d)))
xy <- st_coordinates(st_transform(pt, 4326))
out <- data.frame(state = d$ST_NM, district = d$DISTRICT,
                  lat = round(xy[, 2], 4), lon = round(xy[, 1], 4))
out <- out[order(out$state, out$district), ]
utils::write.csv(out, "inst/extdata/district_points.csv", row.names = FALSE)
