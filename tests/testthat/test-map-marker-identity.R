test_that("marker clicks match site, organisation and coordinates independently of row order", {
  points <- data.frame(
    sampling_site = c("Site A", "Site B", "Site A"),
    organisation = c("Group 1", "Group 1", "Group 2"),
    LAT = c(52.4, 52.4, 52.4),
    LONG = c(-1.9, -1.9, -1.9)
  )
  ids <- map_marker_ids(points, "species", "mayfly")
  expect_length(unique(ids), 3)

  click <- list(id = ids[[3]], lat = 52.4, lng = -1.9)
  reordered <- rbind(
    data.frame(sampling_site = NA, organisation = NA, LAT = NA, LONG = NA),
    points[c(3, 1, 2), ]
  )
  matched <- match_map_marker(click, reordered, "species", "mayfly")
  expect_equal(matched$sampling_site, "Site A")
  expect_equal(matched$organisation, "Group 2")
  expect_equal(marker_observations(points, matched), points[3, , drop = FALSE])
  expect_equal(nrow(marker_observations(points[1:2, ], matched)), 0L)
  wrong_coordinates <- matched
  wrong_coordinates$LONG <- wrong_coordinates$LONG + 0.01
  expect_equal(nrow(marker_observations(points, wrong_coordinates)), 0L)
})

test_that("invalid, stale, missing and ambiguous marker matches fail explicitly", {
  points <- data.frame(
    sampling_site = "A, Site",
    organisation = "A \"group\"",
    LAT = 52.4123456789,
    LONG = -1.9123456789
  )
  id <- map_marker_ids(points, "ARMI")
  click <- list(id = id, lat = points$LAT, lng = points$LONG)
  expect_equal(match_map_marker(click, points, "ARMI"), points)
  expect_equal(
    match_map_marker(
      modifyList(click, list(lat = click$lat + 1e-8)),
      points,
      "ARMI"
    ),
    points
  )
  changed_points <- points
  changed_points$LAT <- changed_points$LAT + 1e-8
  expect_equal(match_map_marker(click, changed_points, "ARMI"), changed_points)
  different_site <- points
  different_site$LAT <- different_site$LAT + 0.001
  # Marker IDs no longer encode coordinates, so points differing only by
  # coordinates share an identity; they are told apart by the click
  # coordinates when matching (see the "No site matches" case below).
  expect_length(
    unique(map_marker_ids(rbind(points, different_site), "ARMI")),
    1
  )
  expect_error(
    match_map_marker(
      modifyList(click, list(lat = click$lat + 0.001)),
      points,
      "ARMI"
    ),
    "No site matches the selected marker's identity and coordinates"
  )
  expect_error(match_map_marker(click, points, "species", "mayfly"), "outdated")
  expect_error(
    match_map_marker(modifyList(click, list(id = "bad")), points, "ARMI"),
    "invalid identity"
  )
  expect_error(match_map_marker(click, points[0, ], "ARMI"), "No site matches")
  expect_error(
    match_map_marker(click, rbind(points, points), "ARMI"),
    "Multiple sites match"
  )
})

test_that("both marker types send stable identities for the points actually plotted", {
  points <- data.frame(
    sampling_site = c("Site A", "Site B", "Site A"),
    organisation = c("Group 1", "Group 1", "Group 2"),
    LAT = c(52.4, 52.4, 52.4),
    LONG = c(-1.9, -1.9, -1.9),
    ARMI = c(7, 8, 9),
    Riverfly_Species_Colour = factor(rep("grey", 3), levels = "grey"),
    extra = c(1, NA, 1)
  )
  armi <- addARMIMarkers(leaflet::leaflet(), points, NULL, NULL)
  armi_call <- Filter(
    function(x) x$method == "addCircleMarkers",
    armi$x$calls
  )[[1]]
  expect_equal(armi_call$args[[4]], map_marker_ids(points, "ARMI"))

  species <- addRiverflySpeciesMarkers(
    leaflet::leaflet(),
    points,
    NULL,
    "mayfly",
    NULL
  )
  species_call <- Filter(
    function(x) x$method == "addCircleMarkers",
    species$x$calls
  )[[1]]
  expect_equal(
    species_call$args[[4]],
    map_marker_ids(points[c(1, 3), ], "species", "mayfly")
  )
})
