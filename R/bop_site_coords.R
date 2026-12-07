# Coordinates for every BOPRC (AQUARIUS) site used in the project, via get_location_coords().
#
# Site identifiers are two letters and six digits (e.g. "EK577135"). They are collected from
# the raw data file names ("...@EK577135.EntireRecord.csv"), the BulkExport URLs in the
# pipeline, and site tables already in the pipeline (lake chemistry, river WQ).

#' Collect BOPRC site identifiers
#'
#' @param raw_dir directory scanned recursively for file names containing "@<ID>"
#' @param ... character vectors of further text (URLs, site columns) to scan for identifiers;
#'   suffixes such as "_BOT" on lake chemistry sites are dropped
#' @return sorted unique identifiers
collect_bop_site_ids <- function(raw_dir, ...) {
  pat <- "[A-Z]{2}[0-9]{6}"
  files <- list.files(raw_dir, recursive = TRUE)
  from_files <- regmatches(files, regexpr(paste0("@", pat), files))
  from_files <- sub("^@", "", from_files)
  txt <- unlist(list(...), use.names = FALSE)
  from_txt <- unlist(regmatches(txt, gregexpr(paste0("(?<![A-Za-z0-9])", pat, "(?![0-9])"), txt, perl = TRUE)))
  sort(unique(c(from_files, from_txt)))
}

#' get_location_coords() that never stops a pipeline branch
#'
#' Returns NULL (with a warning) for an identifier the portal does not know, so one bad
#' identifier does not fail the whole set.
get_location_coords_safe <- function(identifier) {
  tryCatch(get_location_coords(identifier),
           error = function(e) {
             warning("no coordinates for ", identifier, ": ", conditionMessage(e), call. = FALSE)
             NULL
           })
}

#' Bind the per-site results into one sf table (WGS 84) with NZTM coordinates added
#'
#' @param x list of per-site results from [get_location_coords_safe()]
#' @param fallback optional sf of further sites (columns `identifier`, `site_name`) used for
#'   identifiers the portal does not list (e.g. lake chemistry sites, river WQ sites)
#' @param ids all identifiers wanted; any left without coordinates are reported in a warning
bind_bop_site_coords <- function(x, fallback = NULL, ids = NULL) {
  x <- Filter(function(z) !is.null(z) && nrow(z) > 0, x)
  out <- do.call(rbind, x)
  out$source <- "BOPRC WebPortal"
  out <- out[, c("identifier", "site_name", "source")]
  if (!is.null(fallback) && nrow(fallback)) {
    fb <- sf::st_transform(fallback, 4326)
    fb <- fb[!fb$identifier %in% out$identifier & !duplicated(fb$identifier), c("identifier", "site_name")]
    if (nrow(fb)) { fb$source <- "pipeline site table"; out <- rbind(out, fb) }
  }
  nztm <- sf::st_coordinates(sf::st_transform(out, 2193))
  ll   <- sf::st_coordinates(out)
  out$longitude <- ll[, 1]; out$latitude <- ll[, 2]
  out$easting   <- nztm[, 1]; out$northing <- nztm[, 2]
  if (!is.null(ids)) {
    miss <- setdiff(ids, out$identifier)
    if (length(miss)) warning(length(miss), " BOPRC identifiers have no coordinates (not on the public portal ",
                              "location list; mostly spot-gauging sites): ", paste(miss, collapse = ", "), call. = FALSE)
  }
  out[order(out$identifier), ]
}
