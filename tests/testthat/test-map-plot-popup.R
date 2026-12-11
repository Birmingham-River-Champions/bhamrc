test_that("map plot popups contain a scalable SVG at the requested size", {
  plot <- ggplot2::ggplot(
    data.frame(x = 1:2, y = 1:2),
    ggplot2::aes(x, y)
  ) + ggplot2::geom_point()

  popup <- map_plot_popup(plot, width = 400, height = 275)
  expect_match(popup, '^<img src="data:image/svg\\+xml;base64,')
  expect_match(popup, 'width="400"')
  expect_match(popup, 'height="275"')
  expect_false(grepl("<style", popup, fixed = TRUE))

  encoded <- sub('^.*base64,([^"]+)".*$', "\\1", popup)
  image <- rawToChar(base64enc::base64decode(encoded))
  expect_match(image, "<svg ")
  expect_match(image, "viewBox='0 0 400\\.00 275\\.00'")
  expect_match(image, "<circle ")
  expect_false(grepl("<image ", image, fixed = TRUE))
})

test_that("map plots prefer all partners at the matched site and coordinates", {
  data <- data.frame(
    sampling_site = c("Ley Hill", "Ley Hill", "Ley Hill", "Other", "Ley Hill"),
    organisation = c(
      "BRC project team", "Friends of Leyhill Park", "Another partner",
      "Unrelated group", "Different location"
    ),
    LAT = c(52.4, 52.4, 52.4, 52.4, 52.5),
    LONG = c(-1.9, -1.9, -1.9, -1.9, -1.9)
  )
  marker <- data[1, , drop = FALSE]
  expect_equal(preferred_map_plot_data(data, marker), data[2:3, ])
  expect_equal(preferred_map_plot_data(data, data[2, , drop = FALSE]), data[2:3, ])
  expect_equal(preferred_map_plot_data(data[1:2, ], marker), data[2, , drop = FALSE])
  expect_equal(preferred_map_plot_data(data[1, , drop = FALSE], marker), marker)
  expect_equal(nrow(preferred_map_plot_data(data[-1, ], marker)), 0L)
})

test_that("plot titles credit every displayed organisation", {
  expect_equal(
    format_sampling_organisations("Friends of Leyhill Park"),
    "the Friends of Leyhill Park"
  )
  expect_equal(
    format_sampling_organisations(c("Friends of Leyhill Park", "BRC project team")),
    "the BRC project team and the Friends of Leyhill Park"
  )
  expect_equal(
    format_sampling_organisations(c(
      "Hall Green's Keepin' It Clean", "Birmingham Conservation Society", "A group"
    )),
    "the A group, Birmingham Conservation Society and Hall Green's Keepin' It Clean"
  )
})
