#' Where markets are
#'
#' Agmarknet gives each market's state and district but no coordinates.
#' MandiPulse places each market at a point inside its district, from the
#' 2011 Census district boundaries published by the DataMeet India
#' community (<https://github.com/datameet/maps>, CC BY 4.0;
#' `data-raw/district_points.R` builds the file). Distances between
#' markets are therefore straight-line distances between district points:
#' rough, and shorter than by road.
#'
#' District names are matched in this order: the same state and name; a
#' known rename or a district created after 2011, mapped to the district it
#' came from (`inst/extdata/district_aliases.csv`); a name found in only one
#' state; and a close spelling in the same state (at most a quarter of the
#' letters different, one best candidate). Panel markets use their own
#' coordinates from the panel file instead.
#'
#' * `mp_district_points()`: the district points.
#' * `mp_locate_markets()`: adds `lat`, `lon` and `located` (how the
#'   district was matched, or `NA`) to a table of markets.
#' * `mp_distance_km()`: great-circle distance in km.
#'
#' @name places
NULL

#' @rdname places
#' @param path CSV with `state`, `district`, `lat`, `lon`.
#' @export
mp_district_points <- function(path = system.file("extdata", "district_points.csv",
                                                  package = "mandipulse")) {
  utils::read.csv(path, stringsAsFactors = FALSE)
}

#' @rdname places
#' @param markets A table with `state` and `district` (for example
#'   [mp_india_latest()]).
#' @param points Output of `mp_district_points()`.
#' @param aliases CSV of `from` and `to` district names (letters only, lower
#'   case).
#' @return `mp_locate_markets()`: `markets` with `lat`, `lon` and `located`
#'   (`"exact"`, `"alias"`, `"name"`, `"close"` or `NA`).
#' @export
mp_locate_markets <- function(markets, points = mp_district_points(),
                              aliases = system.file("extdata", "district_aliases.csv",
                                                    package = "mandipulse")) {
  ali <- utils::read.csv(aliases, stringsAsFactors = FALSE)
  pts <- points
  pts$skey <- state_key(pts$state)
  pts$dkey <- norm_letters(pts$district)
  pairs <- unique(markets[c("state", "district")])
  pairs$lat <- NA_real_
  pairs$lon <- NA_real_
  pairs$located <- NA_character_
  for (i in seq_len(nrow(pairs))) {
    hit <- match_district(pairs$state[i], pairs$district[i], pts, ali)
    if (!is.null(hit)) {
      pairs$lat[i] <- pts$lat[hit$row]
      pairs$lon[i] <- pts$lon[hit$row]
      pairs$located[i] <- hit$how
    }
  }
  key <- function(d) paste(d$state, d$district, sep = "\r")
  m <- match(key(markets), key(pairs))
  markets$lat <- pairs$lat[m]
  markets$lon <- pairs$lon[m]
  markets$located <- pairs$located[m]
  markets
}

#' @rdname places
#' @param lat1,lon1,lat2,lon2 Coordinates in decimal degrees (vectors are
#'   recycled).
#' @export
mp_distance_km <- function(lat1, lon1, lat2, lon2) {
  rad <- pi / 180
  dlat <- (lat2 - lat1) * rad
  dlon <- (lon2 - lon1) * rad
  a <- sin(dlat / 2)^2 + cos(lat1 * rad) * cos(lat2 * rad) * sin(dlon / 2)^2
  2 * 6371 * asin(pmin(1, sqrt(a)))
}

norm_letters <- function(x) gsub("[^a-z]", "", tolower(x))

# State names as Agmarknet spells them, mapped to the 2011 Census names
# (Telangana was part of Andhra Pradesh in 2011).
state_key <- function(x) {
  k <- norm_letters(x)
  alias <- c(chattisgarh = "chhattisgarh", keralam = "kerala", uttrakhand = "uttarakhand",
             jammuandkashmir = "jammukashmir", andamanandnicobar = "andamannicobarisland",
             telangana = "andhrapradesh", arunachalpradesh = "arunanchalpradesh")
  hit <- k %in% names(alias)
  k[hit] <- unname(alias[k[hit]])
  k
}

match_district <- function(state, district, pts, ali) {
  if (is.na(state) || is.na(district)) return(NULL)
  k <- norm_letters(district)
  how <- "exact"
  if (k %in% ali$from) {
    k <- ali$to[match(k, ali$from)]
    how <- "alias"
  }
  in_state <- which(pts$skey == state_key(state))
  same <- in_state[pts$dkey[in_state] == k]
  if (length(same) > 0) return(list(row = same[1], how = how))
  anywhere <- which(pts$dkey == k)
  if (length(anywhere) == 1) return(list(row = anywhere, how = "name"))
  if (length(in_state) == 0 || !nzchar(k)) return(NULL)
  d <- utils::adist(k, pts$dkey[in_state])[1, ]
  rel <- d / pmax(nchar(k), nchar(pts$dkey[in_state]))
  ok <- which(rel <= 0.25)
  if (length(ok) == 0 || sum(d[ok] == min(d[ok])) > 1) return(NULL)
  list(row = in_state[ok[which.min(d[ok])]], how = "close")
}
