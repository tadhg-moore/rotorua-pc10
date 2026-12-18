# Retrieve latitude/longitude for a BOPRC environmental data location
# (AQUARIUS WebPortal) using httr2.
#
# The location page is rendered by JavaScript, so the coordinates are not in the
# HTML you get from the page URL. The page fetches them from these endpoints:
#   GET  /Data/GetDropDownAll               -> maps "DL230552" to numeric id (18167)
#   POST /Data/Data_Location?location=<id>  -> JSON with LocX (lon) / LocY (lat), WGS 84
#
# Packages used (no library() calls; all functions are prefixed): httr2, jsonlite, dplyr

portal_req <- function(path) {
  # Cookie file worked out here, not stored in a global: a global tempfile() path differs in every
  # R session, so targets saw this function (and get_location_coords) as changed each time and
  # rebuilt ohau_site_sf and every bop_site_coords_branch. Same file for the whole session.
  cookie_jar <- file.path(tempdir(), "boprc_portal_cookies.txt")
  base_url   <- "https://envdata.boprc.govt.nz"
  httr2::request(base_url) |>
    httr2::req_url_path_append(path) |>
    httr2::req_user_agent("R httr2 script") |>
    httr2::req_cookie_preserve(cookie_jar) |>  # keeps any session/disclaimer cookies
    httr2::req_retry(max_tries = 3)
}

get_location_coords <- function(identifier) {
  # 1. Look up the numeric location id from the identifier (e.g. "DL230552").
  #    The endpoint returns a JSON string that itself contains JSON.
  site_info <- portal_req("Data/GetDropDownAll") |>
    httr2::req_perform() |>
    httr2::resp_body_string() |>
    jsonlite::fromJSON() |>
    jsonlite::fromJSON() |>
    dplyr::filter(Id == identifier)
  
  id <- site_info |> 
    dplyr::pull(IDNumber)
  
  site_name <- site_info[["WidgetVariables"]][["Name"]]
  
  if (length(id) != 1) stop("Location not found: ", identifier)
  
  # 2. Fetch the location's datasets; each row carries the coordinates
  pnt <- portal_req("Data/Data_Location") |>
    httr2::req_url_query(location = id) |>
    httr2::req_body_form(sort = "", page = 1, pageSize = 100, group = "", filter = "") |>  # form body sets Content-Length and makes it a POST
    httr2::req_perform() |>
    httr2::resp_body_json(simplifyVector = TRUE) |>
    purrr::pluck("Data") |>
    dplyr::distinct(LocIdentifier, LocationId, LocY, LocX) |>
    dplyr::mutate(site_name = site_name) |> 
    dplyr::rename(
      identifier  = LocIdentifier,
      location_id = LocationId,
      latitude    = LocY,
      longitude   = LocX
    )
  
  out <- pnt |> 
    sf::st_as_sf(coords = c("longitude", "latitude"), crs = 4326)
  
  # tm_shape(out) +
  #   tm_dots()
  
  return(out)
  
}

# coords <- get_location_coords("DL230552")
# print(coords)
#   identifier location_id  latitude longitude
# 1   DL230552       18167 -38.03738  176.1026