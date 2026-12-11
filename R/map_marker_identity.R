#' Compare map coordinates
#'
#' @param x,y Numeric coordinates in degrees.
#' @return A logical vector indicating matches within 1e-7 degrees.
#' @noRd
map_marker_coordinates_match <- function(x, y) {
    abs(x - y) <= 1e-7
}

#' Create map marker identities
#'
#' Encode each marker's type, taxon, site, organisation and coordinates.
#'
#' @param data A data frame with `sampling_site`, `organisation`, `LAT` and
#'   `LONG` columns.
#' @param type The marker type.
#' @param taxa The selected taxon, or an empty string for ARMI markers.
#' @return A character vector of JSON marker identities.
#' @noRd
map_marker_ids <- function(data, type, taxa = "") {
    vapply(seq_len(nrow(data)), function(i) {
        as.character(jsonlite::toJSON(
            list(
                type = type,
                taxa = taxa,
                sampling_site = as.character(data$sampling_site[[i]]),
                organisation = as.character(data$organisation[[i]]),
                LAT = data$LAT[[i]],
                LONG = data$LONG[[i]]
            ),
            auto_unbox = TRUE,
            digits = NA,
            na = "null"
        ))
    }, character(1))
}

#' Match a map marker click to a site
#'
#' Check the marker identity and click coordinates against the current data.
#' An invalid, outdated, missing or ambiguous match raises an error.
#'
#' @param click A Leaflet click event containing `id`, `lat` and `lng`.
#' @param data A data frame with `sampling_site`, `organisation`, `LAT` and
#'   `LONG` columns.
#' @param type The expected marker type.
#' @param taxa The expected taxon, or an empty string for ARMI markers.
#' @return The single matching row of `data`.
#' @noRd
match_map_marker <- function(click, data, type, taxa = "") {
    valid_string <- function(x) {
        is.character(x) && length(x) == 1L && !is.na(x) && nzchar(x)
    }
    valid_coordinate <- function(x) {
        is.numeric(x) && length(x) == 1L && is.finite(x)
    }
    if (!valid_string(click$id)) {
        stop("The selected marker has no valid identity.", call. = FALSE)
    }
    identity <- tryCatch(
        jsonlite::fromJSON(click$id, simplifyVector = FALSE),
        error = function(e) {
            stop("The selected marker has an invalid identity.", call. = FALSE)
        }
    )
    if (
        !is.list(identity) ||
            !identical(identity$type, type) ||
            !identical(identity$taxa, taxa) ||
            !valid_string(identity$sampling_site) ||
            !valid_string(identity$organisation) ||
            !valid_coordinate(identity$LAT) ||
            !valid_coordinate(identity$LONG) ||
            !valid_coordinate(click$lat) ||
            !valid_coordinate(click$lng)
    ) {
        stop("The selected marker has an invalid or outdated identity.", call. = FALSE)
    }
    if (
        !map_marker_coordinates_match(identity$LAT, click$lat) ||
            !map_marker_coordinates_match(identity$LONG, click$lng)
    ) {
        stop("The selected marker's coordinates do not match its identity.", call. = FALSE)
    }
    matches <- if (is.null(data)) NULL else marker_observations(data, identity)
    if (is.null(matches) || nrow(matches) == 0L) {
        stop("No site matches the selected marker's identity and coordinates.", call. = FALSE)
    }
    if (nrow(matches) > 1L) {
        stop("Multiple sites match the selected marker's identity and coordinates.", call. = FALSE)
    }
    matches
}

#' Find observations for a map marker
#'
#' @param data A data frame with `sampling_site`, `organisation`, `LAT` and
#'   `LONG` columns.
#' @param marker A data frame or list identifying the selected marker.
#' @return Rows of `data` matching the marker's site, organisation and coordinates.
#' @noRd
marker_observations <- function(data, marker) {
    matches <- which(
        data$sampling_site == marker$sampling_site[[1]] &
            data$organisation == marker$organisation[[1]] &
            map_marker_coordinates_match(data$LAT, marker$LAT[[1]]) &
            map_marker_coordinates_match(data$LONG, marker$LONG[[1]])
    )
    data[matches, , drop = FALSE]
}
