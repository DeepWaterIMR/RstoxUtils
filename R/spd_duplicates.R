#' @title Find hauls that occur both in SPD files and in Biotic
#' @description Matches legacy SPD hauls with Biotic (NMD) hauls by position and start time.
#'   Some SPD cruises were later entered into Biotic under other serial numbers and often under
#'   another cruise series (for example "Other"), so a combined SPD + Biotic station table can
#'   contain the same tow twice: same catch, depth and density under two identifiers.
#' @param data Data frame of stations (one or more rows per haul) containing both sources.
#' @param source_col Name of the column identifying the data source.
#' @param spd,nmd Values of \code{source_col} for SPD and Biotic rows.
#' @param id_cols Columns that together identify a haul within a source. Cruise numbers are
#'   reused by different vessels, so include the platform.
#' @param series_col Name of the cruise-series column, reported for both copies.
#' @param time_col Name of the haul start-time column (\code{POSIXct}).
#' @param lat_col,lon_col Names of the start latitude and longitude columns (decimal degrees).
#' @param max_km Largest distance between start positions of a matched pair, in km.
#' @param max_hours Largest difference between start times of a matched pair, in hours. SPD
#'   start times can be offset from Biotic by about two hours.
#' @details Candidate pairs are SPD and Biotic hauls that start within one calendar day of
#'   each other. Pairs within \code{max_km} (great-circle distance) and \code{max_hours} are
#'   kept, and each Biotic haul is matched to its closest SPD haul.
#' @return A tibble with one row per matched Biotic haul: the SPD identifiers (prefixed
#'   \code{spd_}), the Biotic identifiers (prefixed \code{nmd_}), both cruise series, and the
#'   distance (\code{km}) and time difference (\code{hours}) of the pair. Pass it to
#'   \code{\link{drop_spd_duplicates}}.
#' @author Mikko Vihtakari
#' @family Biotic functions
#' @examples
#' stn <- data.frame(
#'   source = c("SPD", "SPD", "NMD", "NMD"),
#'   cruiseseries = c("Svalbardtokt", "Svalbardtokt", "Other", "Other"),
#'   platformname = c("Vessel A", "Vessel A", "Vessel A", "Vessel A"),
#'   cruise = c("1994001", "1994001", "1994101", "1994101"),
#'   serialnumber = c("1", "2", "501", "502"),
#'   stationstartdate = as.POSIXct(c("1994-08-01 10:00", "1994-08-01 16:00",
#'                                   "1994-08-01 12:00", "1994-08-02 09:00"), tz = "UTC"),
#'   latitudestart = c(76, 76.5, 76.002, 77),
#'   longitudestart = c(15, 16, 15.01, 18)
#' )
#' m <- match_spd_biotic(stn)
#' m
#' drop_spd_duplicates(stn, m)
#' @importFrom dplyr .data
#' @export

match_spd_biotic <- function(
    data,
    source_col = "source",
    spd = "SPD",
    nmd = "NMD",
    id_cols = c("platformname", "cruise", "serialnumber"),
    series_col = "cruiseseries",
    time_col = "stationstartdate",
    lat_col = "latitudestart",
    lon_col = "longitudestart",
    max_km = 1,
    max_hours = 3
) {
  cols <- c(source_col, id_cols, series_col, time_col, lat_col, lon_col)
  missing_cols <- setdiff(cols, names(data))
  if (length(missing_cols) > 0) {
    stop("data has no column(s) ", paste(missing_cols, collapse = ", "), ".")
  }
  if (!inherits(data[[time_col]], "POSIXct")) {
    stop(time_col, " must be POSIXct.")
  }

  pos <- dplyr::distinct(data[cols])
  pos$.date <- as.Date(pos[[time_col]])
  spd_pos <- pos[pos[[source_col]] == spd, setdiff(names(pos), source_col)]
  nmd_pos <- pos[pos[[source_col]] == nmd, setdiff(names(pos), source_col)]
  names(spd_pos) <- c(paste0("spd_", setdiff(cols, source_col)), ".date")
  names(nmd_pos) <- c(paste0("nmd_", setdiff(cols, source_col)), ".date")

  pairs <- dplyr::bind_rows(lapply(-1:1, function(d) {
    nmd_shift <- nmd_pos
    nmd_shift$.date <- nmd_shift$.date + d
    dplyr::inner_join(spd_pos, nmd_shift, by = ".date", relationship = "many-to-many")
  }))

  if (nrow(pairs) == 0) {
    out <- pairs[0, setdiff(names(pairs), ".date")]
    out$km <- numeric(0)
    out$hours <- numeric(0)
    return(dplyr::as_tibble(out))
  }

  rad <- pi / 180
  lat1 <- pairs[[paste0("spd_", lat_col)]] * rad
  lat2 <- pairs[[paste0("nmd_", lat_col)]] * rad
  dlon <- (pairs[[paste0("nmd_", lon_col)]] - pairs[[paste0("spd_", lon_col)]]) * rad
  pairs$km <- 6371 * 2 * asin(sqrt(
    sin((lat2 - lat1) / 2)^2 + cos(lat1) * cos(lat2) * sin(dlon / 2)^2
  ))
  pairs$hours <- abs(as.numeric(difftime(
    pairs[[paste0("nmd_", time_col)]], pairs[[paste0("spd_", time_col)]], units = "hours"
  )))

  nmd_ids <- paste0("nmd_", id_cols)
  pairs[pairs$km <= max_km & pairs$hours <= max_hours, ] %>%
    dplyr::select(-".date") %>%
    dplyr::group_by(dplyr::across(dplyr::all_of(nmd_ids))) %>%
    dplyr::slice_min(.data$km, n = 1, with_ties = FALSE) %>%
    dplyr::ungroup()
}

#' @title Remove SPD hauls that are duplicated in Biotic
#' @description Removes legacy SPD records already present in Biotic, keeping the Biotic copy
#'   and giving it the cruise series of the SPD copy.
#' @param data The data frame passed to \code{\link{match_spd_biotic}} (or another table with
#'   the same source, identifier and cruise-series columns, e.g. a length-distribution table).
#' @param matches The result of \code{\link{match_spd_biotic}}.
#' @param drop Character. \code{"cruise"} (default) drops every SPD record of an SPD cruise with
#'   at least one matched haul: the unmatched hauls of such cruises were usually left out of
#'   Biotic on purpose or have duplicates that could not be matched. \code{"haul"} drops only
#'   the matched SPD hauls.
#' @param relabel Logical. Give the matched Biotic hauls the SPD cruise series? Default
#'   \code{TRUE}.
#' @inheritParams match_spd_biotic
#' @return \code{data} without the duplicated SPD records. The attribute \code{"spd_duplicates"}
#'   holds a per-cruise summary: SPD cruise, number of matched hauls, and number of SPD rows
#'   removed.
#' @author Mikko Vihtakari
#' @family Biotic functions
#' @export

drop_spd_duplicates <- function(
    data,
    matches,
    drop = c("cruise", "haul"),
    relabel = TRUE,
    source_col = "source",
    spd = "SPD",
    nmd = "NMD",
    id_cols = c("platformname", "cruise", "serialnumber"),
    series_col = "cruiseseries"
) {
  drop <- match.arg(drop)
  key <- function(df, cols) do.call(paste, c(unname(as.list(df[cols])), sep = "\r"))
  cruise_cols <- id_cols[-length(id_cols)]
  if (length(cruise_cols) == 0) cruise_cols <- id_cols

  is_spd <- data[[source_col]] == spd
  is_nmd <- data[[source_col]] == nmd

  if (drop == "cruise") {
    spd_keys <- unique(key(matches, paste0("spd_", cruise_cols)))
    remove <- is_spd & key(data, cruise_cols) %in% spd_keys
  } else {
    spd_keys <- unique(key(matches, paste0("spd_", id_cols)))
    remove <- is_spd & key(data, id_cols) %in% spd_keys
  }

  if (relabel && nrow(matches) > 0) {
    lookup <- stats::setNames(
      matches[[paste0("spd_", series_col)]],
      key(matches, paste0("nmd_", id_cols))
    )
    hit <- is_nmd & key(data, id_cols) %in% names(lookup)
    data[[series_col]][hit] <- unname(lookup[key(data[hit, , drop = FALSE], id_cols)])
  }

  summary <- dplyr::tibble(spd_cruise = key(matches, paste0("spd_", cruise_cols))) %>%
    dplyr::count(.data$spd_cruise, name = "matched_hauls")
  removed <- table(key(data[remove, , drop = FALSE], cruise_cols))
  summary$removed_rows <- as.integer(removed[summary$spd_cruise])
  summary$removed_rows[is.na(summary$removed_rows)] <- 0L
  summary$spd_cruise <- gsub("\r", " ", summary$spd_cruise)

  out <- data[!remove, , drop = FALSE]
  attr(out, "spd_duplicates") <- summary
  out
}
