# Builds inst/extdata/india_outline.csv: simplified state outlines for the
# dashboard's map, from DataMeet's state boundaries
# (https://github.com/datameet/maps, States/Admin2.shp), by the DataMeet
# India community, CC BY 4.0.
# Outlines are simplified to about 6 km in an Indian metric projection
# (EPSG:7755), and pieces of fewer than 6 points (small islands) are dropped.
library(sf)
base <- "https://raw.githubusercontent.com/datameet/maps/master/States/Admin2"
dir <- tempfile(); dir.create(dir)
for (ext in c("shp", "shx", "dbf", "prj")) {
  utils::download.file(paste0(base, ".", ext), file.path(dir, paste0("Admin2.", ext)), mode = "wb")
}
s <- st_read(file.path(dir, "Admin2.shp"), quiet = TRUE)
s <- st_make_valid(s)
s <- st_simplify(st_transform(s, 7755), dTolerance = 6000)
s <- st_transform(s, 4326)
name <- if ("ST_NM" %in% names(s)) s$ST_NM else s[[1]]
rows <- list()
piece <- 0L
for (i in seq_len(nrow(s))) {
  polys <- st_cast(st_geometry(s)[i], "POLYGON")
  for (p in seq_along(polys)) {
    ring <- st_coordinates(polys[p])
    if (!"L1" %in% colnames(ring)) next                # emptied by simplifying
    ring <- ring[ring[, "L1"] == 1, , drop = FALSE]   # outer ring only
    if (nrow(ring) < 6) next
    piece <- piece + 1L
    rows[[length(rows) + 1]] <- data.frame(state = name[i], piece = piece,
                                           lon = round(ring[, "X"], 3), lat = round(ring[, "Y"], 3))
  }
}
out <- do.call(rbind, rows)
utils::write.csv(out, "inst/extdata/india_outline.csv", row.names = FALSE)
