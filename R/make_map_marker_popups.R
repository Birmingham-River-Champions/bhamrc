#' Build an ARMI popup plot
#'
#' Plot one site's ARMI observations for display in a Leaflet marker popup.
#'
#' @param row_data A data frame with `survey_date` and `ARMI`
#' columns.
#' @param breaks_vector Numeric interval breaks used to classify ARMI values.
#' @param date_range The date limits to display on the x-axis.
#' @param title_text Text to wrap and display as the plot title.
#' @param title_wrap_width Maximum character width for the wrapped title.
#' @param width Popup plot width in pixels.
#' @param height Popup plot height in pixels.
#' @return HTML containing an SVG image for a Leaflet popup.
#' @importFrom ggplot2 aes element_text geom_point ggplot ggtitle
#' @importFrom ggplot2 scale_fill_manual scale_x_date scale_y_continuous theme theme_minimal xlab ylab
#' @importFrom RColorBrewer brewer.pal
#' @importFrom stringr str_wrap
#' @keywords internal
#' @noRd
# These plot builders are based on the popup plots in the performance branch;
# they are called by the marker-click observer so rendering is deferred until
# a user asks to inspect a site's history.
make_armi_popup <- function(
    row_data,
    breaks_vector,
    date_range,
    title_text,
    title_wrap_width,
    width,
    height
) {
    plot <- ggplot(
        row_data,
        aes(
            x = as.Date(survey_date),
            y = ARMI,
            fill = cut(
                ARMI,
                breaks = breaks_vector,
                labels = brewer.pal(n = 5, name = "RdBu")
            )
        )
    ) +
        geom_point(size = 5, pch = 21, colour = "black") +
        theme_minimal() +
        scale_fill_manual(
            name = "ARMI",
            values = brewer.pal(n = 6, name = "RdBu"),
            drop = FALSE
        ) +
        xlab("Survey Date") +
        ylab("ARMI Score") +
        scale_x_date(
            date_breaks = "1 month",
            date_labels = "%b '%y",
            limits = date_range
        ) +
        theme(
            plot.title.position = "plot",
            axis.title.x = element_text(face = "bold"),
            axis.title.y = element_text(face = "bold"),
            legend.position = "none",
            plot.title = element_text(
                size = 13,
                face = "bold",
                hjust = 0.5
            ),
            axis.text.x = element_text(angle = 45, hjust = 1)
        ) +
        ggtitle(
            str_wrap(title_text, width = title_wrap_width)
        )

    map_plot_popup(
        plot,
        width = width,
        height = height
    )
}

#' Build a riverfly species popup plot
#'
#' Plot one site's riverfly abundance observations using
#' the abundance categories shown in the map legend.
#'
#' @param row_data A data frame with `survey_date` and `abundance` columns.
#' @param breaks_vector Numeric interval breaks for the abundance categories.
#' @param date_range The date limits to display on the x-axis.
#' @param title_text Text to wrap and display as the plot title.
#' @param title_wrap_width Maximum character width for the wrapped title.
#' @param width Popup plot width in pixels.
#' @param height Popup plot height in pixels.
#' @return HTML containing an SVG image for a Leaflet popup.
#' @keywords internal
#' @noRd
make_riverflySpecies_popup <- function(
    row_data,
    breaks_vector,
    date_range,
    title_text,
    title_wrap_width,
    width,
    height
) {
    plot <- ggplot(
        row_data,
        aes(
            x = as.Date(survey_date),
            y = abundance,
            fill = cut(
                abundance,
                breaks = breaks_vector,
                labels = c("0", "1-9", "10-99", "100-999", ">1000")
            )
        )
    ) +
        geom_point(size = 5, pch = 21, colour = "black") +
        theme_minimal() +
        scale_fill_manual(
            values = brewer.pal(n = 5, name = "Greys"),
            drop = FALSE
        ) +
        xlab("Date") +
        ylab("Abundance") +
        scale_x_date(
            date_breaks = "1 month",
            date_labels = "%b '%y",
            limits = date_range
        ) +
        # Match the numeric y positions to the five abundance bands above.
        scale_y_continuous(
            breaks = c(0, 1, 2, 3, 4),
            labels = c("0", "1-9", "10-99", "100-999", ">1000"),
            limits = c(0, 4)
        ) +
        theme(
            plot.title.position = "plot",
            axis.title.x = element_text(face = "bold"),
            axis.title.y = element_text(face = "bold"),
            legend.position = "none",
            plot.title = element_text(
                size = 13,
                face = "bold",
                hjust = 0.5
            ),
            axis.text.x = element_text(angle = 45, hjust = 1)
        ) +
        ggtitle(
            str_wrap(title_text, width = title_wrap_width)
        )

    map_plot_popup(
        plot,
        width = width,
        height = height
    )
}

map_plot_popup <- function(plot, width = 600, height = 350) {
    file <- tempfile(fileext = ".svg")
    on.exit(unlink(file), add = TRUE)
    svglite::svglite(file, width = width / 72, height = height / 72)
    tryCatch(
        print(plot),
        finally = grDevices::dev.off()
    )
    as.character(shiny::tags$img(
        src = base64enc::dataURI(file = file, mime = "image/svg+xml"),
        width = width,
        height = height,
        alt = "Survey observations over time"
    ))
}

#' Select partner observations for a map plot
#'
#' @param data Site observation data with organisation and coordinate columns.
#' @param marker The matched map marker.
#' @return Matching partner observations, or the marker's observations if no
#'   partner has sampled the site. Returns no rows if the marker has no data.
#' @noRd
preferred_map_plot_data <- function(data, marker) {
    marker_data <- marker_observations(data, marker)
    if (nrow(marker_data) == 0L) {
        return(marker_data)
    }

    site_data <- data[which(
        data$sampling_site == marker$sampling_site[[1]] &
            map_marker_coordinates_match(data$LAT, marker$LAT[[1]]) &
            map_marker_coordinates_match(data$LONG, marker$LONG[[1]])
    ), , drop = FALSE]
    partner <- !is.na(site_data$organisation) &
        nzchar(site_data$organisation) &
        site_data$organisation != "BRC project team"
    if (any(partner)) site_data[partner, , drop = FALSE] else marker_data
}

#' Format sampling organisations for a plot title
#'
#' @param organisations Names of the organisations whose observations are shown.
#' @return A character string listing the organisations.
#' @noRd
format_sampling_organisations <- function(organisations) {
    organisations <- sort(unique(organisations))
    organisations <- ifelse(
        organisations %in% c(
            "Hall Green's Keepin' It Clean",
            "Birmingham Conservation Society"
        ),
        organisations,
        paste("the", organisations)
    )
    if (length(organisations) == 1L) {
        return(organisations)
    }
    paste(
        paste(organisations[-length(organisations)], collapse = ", "),
        organisations[[length(organisations)]],
        sep = " and "
    )
}
