#' @importFrom ggplot2 aes coord_sf geom_sf geom_text ggplot ggtitle
#'   labs scale_color_manual scale_shape_discrete theme_minimal xlab ylab
#' @title Filter Spatial Points Falling Within a Polygon
#' @description This function filters observation data points (`data`) to return only
#' those points that are geographically contained within the provided spatial polygon
#' (`polygon`). It handles automatic conversion of raw data into an sf object and ensures
#' Coordinate Reference Systems (CRS) match before performing the spatial join.
#'
#' @param polygon An object of class \code{sf} (or coercible to \code{sf}) representing
#' the area of interest (the spatial filter). Must be provided.
#' @param data A \code{data.table} or \code{sf} object containing observation points.
#' If \code{NULL}, the full dataset is loaded via \code{open_data()}. The data must contain
#' columns named 'decimalLongitude' and 'decimalLatitude' if passed as a \code{data.table}.
#' @param verbose Logical. If \code{TRUE}, messages about automatic data loading, CRS
#' conversion, and data conversion are printed. Defaults to \code{FALSE}.
#'
#' @return An object of class \code{sf} containing only the points from the input
#' \code{data} that fall strictly within the \code{polygon}.
#'
#' @details The function uses \code{sf::st_within} with \code{left = FALSE} to
#' ensure only points entirely inside the polygon are returned, and only once.
#' If the CRS of the \code{polygon} and \code{points} do not match, the
#' \code{polygon} is transformed to match the \code{points}' CRS.
#'
#' @importFrom sf st_crs st_transform st_as_sf st_join st_within st_sf st_zm st_read
#' @export
#'
#' @examples
#' \dontrun{
#' # Assuming 'my_polygon_sf' is a pre-loaded sf polygon and 'my_data_dt' is a data.table
#'
#' # 1. Filter a pre-loaded data.table
#' filtered_data <- points_in_polygon(polygon = my_polygon_sf, data = my_data_dt)
#'
#' # 2. Filter the full dataset (data = NULL)
#' filtered_full <- points_in_polygon(polygon = my_polygon_sf, verbose = TRUE)
#' }
points_in_polygon <- function(polygon = NULL, data = NULL, verbose = FALSE) {
  if (is.null(polygon)) {
    stop("You myst provide a spatial polygon to extract points from it.", call. = FALSE)
  }

  if (is.null(data)) {
    if (verbose == TRUE) {
      message("No data specified, RBiologer will process the full dataset...")
    }
    data <- open_data(verbose = verbose)
  }

  ########################################################
  # Preparing the data points
  ########################################################

  if (inherits(data, "sf")) {
    if (verbose == TRUE) {
      message("Poits are already given as sf object.")
    }
    points_data <- data
  } else {
    if (verbose == TRUE) {
      message("Points are given as data.frame or data.table > converting into sf points.")
    }
    points_data <- st_as_sf(
      data,
      coords = c("decimalLongitude", "decimalLatitude"),
      crs = 4326,
      remove = FALSE
    )
  }

  ########################################################
  # Preparing the polygons
  ########################################################

  if (is.character(polygon)) {
    if (length(polygon) != 1L || is.na(polygon) || !nzchar(polygon)) {
      stop("`polygon` must be a single non-empty file path.", call. = FALSE)
    }

    polygon_path <- path.expand(polygon)
    if (!file.exists(polygon_path) || dir.exists(polygon_path)) {
      stop("Polygon file does not exist or is a directory: ", polygon, call. = FALSE)
    }

    if (verbose == TRUE) {
      message("Reading polygon from file: ", polygon)
    }

    polygon <- st_read(polygon_path, quiet = TRUE)
  }

  if (inherits(polygon, "sfc") && !inherits(polygon, "sf")) {
    if (verbose == TRUE) message("Input polygon is a geometry set (sfc). Converting to sf object.")
    polygon <- st_sf(geometry = polygon)
  }

  if (!inherits(polygon, "sf")) {
    polygon <- st_as_sf(polygon)
  }

  polygon <- st_zm(polygon, drop = TRUE, what = "ZM")

  if (st_crs(points_data) != st_crs(polygon)) {
    if (verbose == TRUE) {
      message("CRS of the points and polygon does not match. Converting the polygon.")
    }
    polygon <- st_transform(polygon, st_crs(points_data))
  }

  if (verbose == TRUE) {
    message(paste0(
      "Performing spatial join: ",
      nrow(points_data), " points (CRS:",
      st_crs(points_data)$epsg, ") vs. ",
      length(polygon), " polygon (CRS:",
      st_crs(polygon)$epsg, ")."
    ))
  }

  st_join(
    x = points_data,
    y = polygon,
    join = st_within,
    left = FALSE
  )
}

#' @title Filter and Standardize Data Based on License Restrictions
#' @description
#' This function processes observation data, applying license-based filters and
#' coordinate coarsening to meet data access requirements. It removes fully closed data,
#' coarsens coordinates for geographically limited data, and manages a 3-year time embargo
#' by updating licenses or removing observations that are still restricted.
#'
#' @param data A \code{data.table} or \code{data.frame} containing observation records. If
#' \code{NULL}, the full dataset is loaded via \code{open_data()}. The data must contain 'year',
#' 'month', 'day', 'mgrs10k', 'decimalLongitude', 'decimalLatitude', 'dcterms:accessRights',
#' and 'dcterms:license' columns.
#' @param verbose Logical. If \code{TRUE}, messages about automatic data loading are printed.
#' Defaults to \code{FALSE}.
#'
#' @return A \code{data.table} containing only the records that are publicly available (open
#' access or embargo passed), with coordinates coarsened for geographically restricted data.
#'
#' @details The function performs three main actions:
#' \enumerate{
#'   \item **Removal:** Data with \code{dcterms:accessRights} set to "Closed"
#'     are permanently removed.
#'   \item **Coarsening:** Data with "CC BY-NC-SA 4.0 (limited coordinates)" are spatially
#'          protected by replacing 'decimalLongitude' and 'decimalLatitude' with the centroid of the
#'          MGRS 10x10 km grid cell, and setting \code{coordinateUncertaintyInMeters} to
#'          7071m. \strong{Requires the \code{mgrs} package.}
#'   \item **Embargo Management:** Data with "CC BY-SA 4.0 (closed for 3 years)" are checked against
#'          the current date. If 3 years have passed, the access rights and
#'          license are updated to "CC BY-SA 4.0".
#'          If the embargo is ongoing, the records are permanently removed.
#' }
#'
#' @export
#'
#' @examples
#' \dontrun{
#' # Assuming 'my_data' is a data.table loaded from a Biologer server
#' processed_data <- filter_data_by_license(data = my_data)
#'
#' # Process the full dataset with verbose output
#' full_processed_data <- filter_data_by_license(verbose = TRUE)
#' }
filter_data_by_license <- function(data = NULL, verbose = FALSE) {
  coarse_uncertainty <- 7000L # Precission of the UTM centroid
  current_date <- Sys.Date()
  embargo_years <- 3
  closed_access <- "Closed"
  geographically_limited_access <- "CC BY-NC-SA 4.0 (limited coordinates)"
  temporary_limited_access <- "CC BY-SA 4.0 (closed for 3 years)"
  new_access_rights <- "CC BY-SA 4.0"
  new_license_url <- "https://creativecommons.org/licenses/by-sa/4.0/"
  data_no <- nrow(data)

  if (is.null(data)) {
    if (verbose == TRUE) {
      message("No data specified, RBiologer will process the full dataset...")
    }
    data <- open_data(verbose = verbose)
  }

  # Ensure we are working on a copy, not the original dataset
  data <- data.table::copy(data)

  if (inherits(data, "data.frame") && !inherits(data, "data.table")) {
    data.table::setDT(data)
  }

  # year/month/day columns are required by the coarsening/embargo logic below.
  # Without them, bare references inside data.table expressions silently bind to
  # data.table's own year()/month()/day() helper functions (data.table is a
  # Depends of this package), producing confusing coercion errors.
  missing_cols <- setdiff(c("year", "month", "day"), names(data))
  if (length(missing_cols) > 0) {
    stop("filter_data_by_license() requires column(s): ",
      paste(missing_cols, collapse = ", "),
      call. = FALSE
    )
  }

  # Part 1. Completely remove data with restricted license
  if (verbose == TRUE) {
    message(paste0(
      "Removing ", sum(data$`dcterms:accessRights` == closed_access),
      " data with closed license."
    ))
  }
  data <- data[get("dcterms:accessRights") != closed_access, ]

  # Part 2. Get the polygon centroids for restricted data
  is_limited_coords <- data[["dcterms:accessRights"]] %in% geographically_limited_access
  is_restricted_flag <- if ("restricted" %in% names(data)) {
    data$restricted %in% TRUE
  } else {
    rep(FALSE, nrow(data))
  }
  idx_coarse <- which(is_limited_coords | is_restricted_flag)
  if (length(idx_coarse) > 0) {
    if (verbose == TRUE) {
      message(paste0(
        "Processing ", length(idx_coarse),
        " geographically restricted records."
      ))
    }
    coarse_subset <- data[idx_coarse, ]

    if (inherits(coarse_subset, "sf")) {
      # Input is sf
      coords <- sf::st_coordinates(coarse_subset)
      coarse_subset$decimalLongitude <- coords[, "X"]
      coarse_subset$decimalLatitude <- coords[, "Y"]
      coarse_data_for_centroid <- coarse_subset
    } else if ("geometry" %in% names(coarse_subset)) {
      # Input is a data.table with geometry column
      if (inherits(coarse_subset$geometry, "sfc")) {
        temp_sfc <- coarse_subset$geometry
      } else {
        temp_sfc <- sf::st_as_sfc(coarse_subset$geometry, crs = 4326)
      }
      coords <- sf::st_coordinates(temp_sfc)
      coarse_subset$decimalLongitude <- coords[, "X"]
      coarse_subset$decimalLatitude <- coords[, "Y"]

      coarse_data_for_centroid <- sf::st_as_sf(
        as.data.frame(coarse_subset),
        coords = c("decimalLongitude", "decimalLatitude"),
        crs = 4326,
        remove = FALSE
      )
    } else if ("decimalLongitude" %in% names(coarse_subset) &&
      "decimalLatitude" %in% names(coarse_subset)) {
      # Input is standard data.table with decimalLongitude and decimalLatitude
      coarse_data_for_centroid <- sf::st_as_sf(
        coarse_subset,
        coords = c("decimalLongitude", "decimalLatitude"),
        crs = 4326,
        remove = FALSE
      )
    } else {
      stop("Could not find a 'geometry' column or 'decimalLatitude'/'decimalLongitude' ",
        "columns for coarsening.",
        call. = FALSE
      )
    }
    coarsened_data <- add_utm_centroid(
      data = coarse_data_for_centroid,
      cell_size = 10000
    )

    # Strip the coordinates. Round to 6 decimal places (~0.1 m precision at the
    # equator) since the UTM-to-WGS84 round-trip produces long, noisy decimal
    # tails that are meaningless at 10x10 km coarsening resolution.
    data[idx_coarse, `:=`(
      decimalLongitude = round(coarsened_data$mgrs10k_centroid_lon, digits = 6),
      decimalLatitude = round(coarsened_data$mgrs10k_centroid_lat, digits = 6),
      coordinateUncertaintyInMeters = coarse_uncertainty
    )]

    # Strip the date
    if (verbose == TRUE) {
      message("  - Stripping date and time precision for restricted records (Year-only).")
    }
    data[idx_coarse, `:=`(
      dateIdentified = NA_character_, # Remove full date of identification
      eventTime = NA_character_, # Remove time
      eventDate = as.character(year), # Restrict to Year only (e.g., "2023")
      day = 0L, # Set Day to 0
      month = 0L, # Set Month to 0
      modified = NA_real_ # Remove modification timestamp
    )]

    # For sf object we need to recreate geometry using new coordinates
    if (inherits(data, "sf")) {
      data <- sf::st_as_sf(
        as.data.frame(data),
        coords = c("decimalLongitude", "decimalLatitude"),
        crs = 4326,
        remove = FALSE
      )
    }

    # Add column dataGeneralizations for denoting the restricted data
    if (!"dataGeneralizations" %in% names(data)) {
      data[, dataGeneralizations := NA_character_]
    }
    data[idx_coarse, `dataGeneralizations` :=
      "Coordinates generalized to 10x10 km UTM centroid for privacy, date restricted."]
  } else if (verbose == TRUE) {
    message("No records found with geographically restricted license for coarsening.")
  }

  # Part 3. Make data restricted for 3 years open after 3 years
  message(paste0(
    "Processing ", sum(data$`dcterms:accessRights` == temporary_limited_access),
    " data closed for 3 years."
  ))
  if (nrow(data[`dcterms:accessRights` == temporary_limited_access]) > 0) {
    data[
      `dcterms:accessRights` == temporary_limited_access,
      `:=`(
        # Default missing month and day to 1 for calculation safety
        obs_month = data.table::fifelse(is.na(month), 1L, month),
        obs_day = data.table::fifelse(is.na(day), 1L, day)
      )
    ]
    # Calculate embargo end date based on the safest available date
    data[
      `dcterms:accessRights` == temporary_limited_access,
      `:=`(
        observation_date = as.Date(paste(year, obs_month, obs_day, sep = "-")),
        embargo_end_date = as.Date(
          format(as.Date(paste(year, obs_month, obs_day, sep = "-")), "%Y-%m-%d")
        ) + as.difftime(embargo_years * 365.25, units = "days")
      )
    ]
    # Update the data (make open if embargo period is over)
    data[
      embargo_end_date < current_date,
      `:=`(
        `dcterms:accessRights` = new_access_rights,
        `dcterms:license` = new_license_url,
        dataGeneralizations = "Data was under 3-year embargo; released on embargo end date."
      )
    ]
    # Delete records where the data is still restricted
    data <- data[
      !(get("dcterms:accessRights") == temporary_limited_access &
        embargo_end_date >= current_date),
    ]
    data[, `:=`(observation_date = NULL, embargo_end_date = NULL, obs_month = NULL, obs_day = NULL)]
  }

  if (verbose == TRUE) {
    message(paste0(
      "A total of ", nrow(data), " data remain after processing (of the ",
      data_no, " data before)"
    ))
  }

  data
}

#' Subset Biologer Data
#'
#' Subset a Biologer dataframe based on specified column-value conditions.
#'
#' @param df A dataframe to subset. Defaults to the result of `open_data()` if NULL.
#' @param ... Named arguments specifying column names and the values to subset by.
#'            For example: `sex = "value"`, `scientificName = "value"`, or
#'            `taxon.id = c("value1", "value2")`.
#' @return A subsetted dataframe.
#' @export
subset_biologer <- function(df = NULL, ...) {
  # Load default dataset if df is not supplied
  if (is.null(df)) {
    df <- open_data()
  }

  # Convert variable conditions into a list
  conditions <- list(...)

  # Ensure all provided column names exist in the dataframe
  invalid_cols <- setdiff(names(conditions), names(df))
  if (length(invalid_cols) > 0) {
    stop("Invalid column names: ", paste(invalid_cols, collapse = ", "))
  }

  # Dynamically build filtering logic
  subset_df <- df
  for (col in names(conditions)) {
    values <- conditions[[col]]
    # `%in%` works for both single and multiple values and, unlike `==`,
    # never produces NA results when the column contains missing values
    subset_df <- subset_df[subset_df[[col]] %in% values, ]
  }

  # Return the subsetted dataframe
  subset_df
}


#############################################################

#' Plot Country Borders
#'
#' Downloads country borders from the Eurostat GISCO service (via the
#' \pkg{giscoR} package) and plots them. This replaces the obsolete
#' \code{RH_2018.shp} file that was previously shipped with the package.
#'
#' @param country Character. Biologer country code: "rs", "me", "ba" or "hr".
#'   Default is "hr".
#'
#' @return A ggplot object showing the country map.
#' @export
plot_country <- function(country = "hr") {
  # Download country borders online from Eurostat GISCO
  country_sf <- sf::st_as_sf(get_country_polygon(country = country))

  # Create the plot
  ggplot(data = country_sf) +
    geom_sf(fill = "lightblue", color = "black") +
    theme_minimal()
}


#' Plot Administrative Regions of a Country
#'
#' Downloads sub-national administrative boundaries (županije in Croatia,
#' statistical regions or districts in Serbia, entities in Bosnia and
#' Herzegovina) from the Eurostat GISCO service via the \pkg{giscoR} package
#' and plots them with labels. This replaces the obsolete \code{zupanije.json}
#' file. For Montenegro, where GISCO publishes no sub-national units, the
#' country border is shown as a single region.
#'
#' @param country Character. Biologer country code: "rs", "me", "ba" or "hr".
#'   Default is "hr".
#' @param level Integer or NULL. NUTS level to plot (e.g. 3 for Croatian
#'   županije and Serbian districts, 2 for planning statistical regions).
#'   \code{NULL} selects the finest available level.
#'
#' @return A ggplot object showing the administrative region map.
#' @export
plot_region <- function(country = "hr", level = NULL) {
  # Download administrative regions online from Eurostat GISCO
  regions_sf <- get_admin_regions(country = country, level = level)

  # Add region centroids for labeling
  regions_sf$centroid <- sf::st_centroid(regions_sf$geometry)
  centroids <- sf::st_coordinates(regions_sf$centroid)
  regions_sf$lon <- centroids[, 1]
  regions_sf$lat <- centroids[, 2]

  # Plot with labels
  ggplot(data = regions_sf) +
    geom_sf(fill = "lightgreen", color = "darkgreen") +
    geom_text(aes(x = lon, y = lat, label = name), size = 2, color = "blue") +
    theme_minimal()
}


#' Plot Biologer Species Observations on a Map
#'
#' Plots latitude and longitude of observations from the Biologer dataframe (`data`) on
#' country borders or administrative regions downloaded online from Eurostat GISCO.
#' Points are colored by species (the 'scientificName' column). If `species` is
#' given, only observations of those species are plotted.
#' Observations falling outside the selected map layer (e.g. mis-georeferenced
#' outliers from other continents) are removed before plotting. If more than
#' \code{max_points} observations remain, they are aggregated into grid
#' squares (by default 10 x 10 km) colored by observation count, to keep the
#' plot responsive for large datasets.
#'
#' @param species Character vector of species names ('scientificName' values)
#'   to plot. If NULL (default), all species in `data` are plotted.
#' @param shape Column name to use for point shapes. Default is NULL (no shapes).
#' @param layer Map layer to use: "rh" or "country" for country borders, or
#'   "zupanije" or "regions" for sub-national administrative regions (županije,
#'   statistical regions, districts...). Layers are downloaded online from the
#'   Eurostat GISCO service via \pkg{giscoR}.
#' @param data A dataframe containing Biologer data with decimalLongitude and decimalLatitude columns.
#' @param title Plot title. Default is NULL (no title).
#' @param x_axis_label X-axis label. Default is NULL (no label).
#' @param y_axis_label Y-axis label. Default is NULL (no label).
#' @param legend_fill_title Title for the species legend. Default is NULL
#'   (the legend is titled "Species").
#' @param legend_shape_title Title for the shape legend. Default is NULL (no title).
#' @param dot_size Size of the points. Default is 2.
#' @param layer_fill_color Fill color for the map layer. Default is "lightblue".
#' @param layer_border_color Border color for the map layer. Default is "black".
#' @param layer_border_width Border width for the map layer. Default is 0.5.
#' @param palette Color palette for points. Can be a predefined name or a custom named vector.
#' @param country Character. Biologer country code ("rs", "me", "ba", "hr")
#'   used to download the map layer borders. Default is "hr".
#' @param region_level Integer or NULL. NUTS level of the administrative
#'   regions to use when \code{layer} is "zupanije"/"regions". \code{NULL}
#'   selects the finest available level.
#' @param max_points Integer. Maximum number of observations to plot as
#'   individual points. If more observations remain after clipping, the
#'   behaviour controlled by \code{aggregate} applies. Default is 5000.
#' @param aggregate Logical. If \code{TRUE} (default) and more than
#'   \code{max_points} observations remain, they are aggregated into grid
#'   squares of \code{cell_size} meters and plotted colored by observation
#'   count (the \code{shape} argument is ignored). If \code{FALSE}, the
#'   function stops with an informative message instead.
#' @param cell_size Numeric. Size in meters of the aggregation grid squares
#'   (default 10000, i.e. 10 x 10 km).
#'
#' @return A ggplot object showing observations on the selected map layer.
#' @export
plot_biologer_species <- function(species = NULL, shape = NULL, layer = "rh", data,
                                  title = NULL, x_axis_label = NULL, y_axis_label = NULL,
                                  legend_fill_title = NULL, legend_shape_title = NULL,
                                  dot_size = 2,
                                  layer_fill_color = "lightblue",
                                  layer_border_color = "black",
                                  layer_border_width = 0.5,
                                  palette = "viridis",
                                  country = "hr",
                                  region_level = NULL,
                                  max_points = 5000,
                                  aggregate = TRUE,
                                  cell_size = 10000) {
  # Remove rows with missing coordinates
  data <- data[!is.na(data$decimalLatitude) & !is.na(data$decimalLongitude), , drop = FALSE]
  message(nrow(data), " rows remain after removing rows with missing latitude or longitude.")

  # Fail early with a clear message instead of producing an empty plot
  if (nrow(data) == 0) {
    stop("No observations with complete coordinates remain after filtering. ",
      "Check that the dataframe contains 'decimalLatitude' and ",
      "'decimalLongitude' columns with non-missing values.",
      call. = FALSE
    )
  }

  # Subset to the requested species, if any
  if (!is.null(species)) {
    data <- subset_biologer(data, scientificName = species)
    message(nrow(data), " observations remain for the requested species.")
    if (nrow(data) == 0) {
      stop("No observations remain for the requested species: ",
        paste(species, collapse = ", "),
        ". Check the 'species' spelling against the 'scientificName' ",
        "column values.",
        call. = FALSE
      )
    }
  }

  # Load the selected map layer (downloaded online from Eurostat GISCO)
  map_layer <- NULL
  if (layer %in% c("rh", "country")) {
    map_layer <- sf::st_as_sf(get_country_polygon(country = country))
  } else if (layer %in% c("zupanije", "regions")) {
    map_layer <- get_admin_regions(country = country, level = region_level)
  } else {
    stop(
      "Invalid layer specified. Use 'rh'/'country' for country borders or ",
      "'zupanije'/'regions' for administrative regions."
    )
  }

  # Convert the Biologer data to an sf object
  df_sf <- sf::st_as_sf(
    data,
    coords = c("decimalLongitude", "decimalLatitude"),
    crs = 4326,
    remove = FALSE
  )

  # Transform Biologer data to match the CRS of the map layer
  df_sf <- sf::st_transform(df_sf, crs = sf::st_crs(map_layer))

  # Clip observations to the selected map layer so that points outside the
  # country/regions (e.g. mis-georeferenced outliers from other continents)
  # are not plotted. First a fast bounding-box filter, then a precise
  # point-in-polygon check against the layer geometry.
  layer_union <- sf::st_union(map_layer)
  bbox <- sf::st_bbox(layer_union)
  coords <- sf::st_coordinates(df_sf)
  n_before_clip <- nrow(df_sf)
  inside_bbox <- coords[, "X"] >= bbox["xmin"] & coords[, "X"] <= bbox["xmax"] &
    coords[, "Y"] >= bbox["ymin"] & coords[, "Y"] <= bbox["ymax"]
  keep_idx <- which(inside_bbox)
  df_sf <- df_sf[keep_idx, , drop = FALSE]
  if (nrow(df_sf) > 0) {
    inside_poly <- lengths(sf::st_within(df_sf, layer_union, sparse = TRUE)) > 0
    keep_idx <- keep_idx[inside_poly]
    df_sf <- df_sf[inside_poly, , drop = FALSE]
  }
  # Keep the original (WGS84) rows in sync with the clipped sf object; the
  # WGS84 coordinates are needed later when aggregating into grid squares
  data <- data[keep_idx, , drop = FALSE]
  message(
    nrow(df_sf), " of ", n_before_clip,
    " observations fall inside the selected map layer."
  )
  if (nrow(df_sf) == 0) {
    stop("No observations fall inside the selected map layer. ",
      "Check the 'country' and 'layer' arguments, and the coordinate ",
      "values in data.",
      call. = FALSE
    )
  }

  # Decide how to draw the observations. Individual points are fine for
  # small datasets, but tens of thousands of geom_sf points are slow and
  # memory hungry, so large datasets are aggregated into grid squares.
  if (nrow(data) > max_points) {
    if (!aggregate) {
      stop("More than max_points = ", max_points, " observations remain ",
        "inside the map layer. Set aggregate = TRUE to plot them as ",
        cell_size / 1000, " x ", cell_size / 1000, " km squares instead, ",
        "or increase max_points.",
        call. = FALSE
      )
    }
    message(
      "Too many observations to plot individually (max_points = ",
      max_points, "). Plotting ", nrow(data), " observations aggregated ",
      "into ", cell_size / 1000, " x ", cell_size / 1000,
      " km squares colored by observation count. The 'shape' ",
      "argument is ignored in this mode."
    )

    # Snap the WGS84 coordinates to the grid and count observations per cell
    agg <- add_utm_centroid(
      data.table::as.data.table(data),
      cell_size = cell_size
    )
    counts <- data.table::as.data.table(agg)[
      , .(count = .N),
      by = .(mgrs10k_centroid_lon, mgrs10k_centroid_lat)
    ]

    # Plot one square marker per occupied cell, colored by count
    cells_sf <- sf::st_as_sf(
      counts,
      coords = c("mgrs10k_centroid_lon", "mgrs10k_centroid_lat"),
      crs = 4326
    )
    cells_sf <- sf::st_transform(cells_sf, crs = sf::st_crs(map_layer))

    legend_title <- if (is.null(legend_fill_title)) "Observations" else legend_fill_title
    p <- ggplot() +
      geom_sf(
        data = map_layer,
        fill = layer_fill_color,
        color = layer_border_color,
        linewidth = layer_border_width
      ) +
      geom_sf(data = cells_sf, aes(fill = count), shape = 22, size = dot_size * 2) +
      ggplot2::scale_fill_viridis_c(name = legend_title) +
      theme_minimal()
    aggregated <- TRUE
  } else {
    aggregated <- FALSE

    # Validate the columns so the error points at the user's input rather
    # than deep inside ggplot2
    if (!"scientificName" %in% names(data)) {
      stop("Column 'scientificName' not found in data. ",
        "Available columns: ", paste(utils::head(names(data), 20), collapse = ", "),
        call. = FALSE
      )
    }
    if (!is.null(shape) && !shape %in% names(data)) {
      stop("Column '", shape, "' (the 'shape' argument) not found in data.",
        call. = FALSE
      )
    }

    # Generate a dynamic palette if needed
    unique_fill_values <- unique(df_sf[["scientificName"]])
    if (is.character(palette) && !is.null(names(palette))) {
      # Custom palette provided
      if (!all(unique_fill_values %in% names(palette))) {
        missing_values <- setdiff(unique_fill_values, names(palette))
        stop("The custom palette is missing colors for: ", paste(missing_values, collapse = ", "))
      }
      colors <- palette
    } else if (is.character(palette) && length(palette) == 1) {
      # Predefined palette
      color_count <- length(unique_fill_values)
      if (palette == "viridis") {
        colors <- viridis::viridis(color_count)
      } else if (palette == "plasma") {
        colors <- viridis::plasma(color_count)
      } else if (palette == "rainbow") {
        colors <- rainbow(color_count)
      } else {
        colors <- scales::hue_pal()(color_count)
      }
      names(colors) <- unique_fill_values
    } else {
      stop("Invalid palette. Use a predefined palette name or a named list of colors.")
    }

    # Build the ggplot
    species_legend <- if (is.null(legend_fill_title)) "Species" else legend_fill_title
    p <- ggplot() +
      geom_sf(
        data = map_layer,
        fill = layer_fill_color,
        color = layer_border_color,
        linewidth = layer_border_width
      ) +
      geom_sf(
        data = df_sf,
        aes(
          color = .data[["scientificName"]],
          shape = if (is.null(shape)) NULL else .data[[shape]]
        ),
        size = dot_size
      ) +
      scale_color_manual(name = species_legend, values = colors) +
      theme_minimal()
  }

  # Add custom title and axis labels
  if (!is.null(title)) {
    p <- p + ggtitle(title)
  }
  if (!is.null(x_axis_label)) {
    p <- p + xlab(x_axis_label)
  }
  if (!is.null(y_axis_label)) {
    p <- p + ylab(y_axis_label)
  }

  # Customize the shape legend if a title is provided
  if (!aggregated && !is.null(legend_shape_title)) {
    p <- p + scale_shape_discrete(name = legend_shape_title)
  }

  p
}


#' Count Observations Per Administrative Region
#'
#' Counts the number of observations per administrative region (županija in
#' Croatia, statistical regions or districts in Serbia, entities in Bosnia and
#' Herzegovina) based on the coordinates of rows in the dataframe. Regions are
#' downloaded online from the Eurostat GISCO service via the \pkg{giscoR}
#' package. For Montenegro, where GISCO publishes no sub-national units, the
#' whole country is treated as a single region.
#'
#' @param fill Column name to group and count rows by. Default is "scientificName".
#' @param df A dataframe containing decimalLongitude and decimalLatitude columns.
#' @param selected_regions Optional vector of region names to filter by.
#'   Default is NULL (all regions).
#' @param country Character. Biologer country code ("rs", "me", "ba", "hr").
#'   Default is "hr" for backward compatibility.
#' @param level Integer or NULL. NUTS level of regions to use. NULL selects the
#'   finest available level (3 for Croatia and Serbia, 2 for Bosnia and
#'   Herzegovina).
#'
#' @return A dataframe with counts for each region and a TOTAL row.
#' @export
region_counts <- function(fill = "scientificName", df, selected_regions = NULL,
                          country = "hr", level = NULL) {
  # Remove rows with missing coordinates
  df <- df[!is.na(df$decimalLatitude) & !is.na(df$decimalLongitude), ]
  message(nrow(df), " rows remain after removing rows with missing latitude or longitude.")

  # Download administrative regions online from Eurostat GISCO
  regions_sf <- get_admin_regions(country = country, level = level)

  # Filter regions if specified
  if (!is.null(selected_regions)) {
    if (!all(selected_regions %in% regions_sf$name)) {
      invalid_regions <- selected_regions[!selected_regions %in% regions_sf$name]
      stop("Invalid region names: ", paste(invalid_regions, collapse = ", "))
    }
    regions_sf <- regions_sf[regions_sf$name %in% selected_regions, ]
  }

  # Convert the Biologer data to an sf object
  df_sf <- sf::st_as_sf(
    df,
    coords = c("decimalLongitude", "decimalLatitude"),
    crs = 4326,
    remove = FALSE
  )

  # Spatial join to find which region each point falls into
  joined_data <- sf::st_join(df_sf, regions_sf, join = sf::st_within)

  # Count rows per region and grouping variable
  if (fill == "none") {
    counts <- data.table::as.data.table(joined_data)[, .(count = .N), by = "name"]
    counts[, (fill) := "ALL"] # Add a default "ALL" column when no grouping
  } else {
    counts <- data.table::as.data.table(joined_data)[, .(count = .N), by = c(fill, "name")]
  }

  # Add TOTAL row for each group and for the entire dataset
  total_per_group <- counts[, .(name = "TOTAL", count = sum(count)), by = fill]

  total_overall <- counts[, .(count = sum(count))]
  total_overall[, (fill) := "TOTAL"]
  total_overall[, name := "TOTAL"]

  # Combine everything into a single dataframe
  final_counts <- data.table::rbindlist(list(counts, total_per_group, total_overall), use.names = TRUE)

  # Arrange for better readability
  final_counts <- final_counts[order(final_counts[[fill]], final_counts$name)]

  # Print the result
  print(final_counts)
  final_counts
}


#' Plot Biologer Observations Within Specific Administrative Regions
#'
#' Plots observations within one or more administrative regions (županije,
#' statistical regions, districts...) based on coordinates and user
#' specifications. Regions are downloaded online from the Eurostat GISCO
#' service via the \pkg{giscoR} package.
#'
#' @param fill Column name to use for coloring points. Default is "scientificName".
#' @param shape Column name to use for point shapes. Default is NULL (no shapes).
#' @param regions Vector of region names to filter and plot.
#' @param df A dataframe containing decimalLongitude and decimalLatitude columns.
#' @param title Plot title. Default is NULL (no title).
#' @param x_axis_label X-axis label. Default is NULL (no label).
#' @param y_axis_label Y-axis label. Default is NULL (no label).
#' @param legend_fill_title Title for the fill legend. Default is NULL (no title).
#' @param legend_shape_title Title for the shape legend. Default is NULL (no title).
#' @param dot_size Size of the points. Default is 2.
#' @param layer_fill_color Fill color for the map layer. Default is "lightblue".
#' @param layer_border_color Border color for the map layer. Default is "black".
#' @param layer_border_width Border width for the map layer. Default is 0.5.
#' @param palette Color palette for points. Can be a predefined name or a custom named vector.
#' @param country Character. Biologer country code ("rs", "me", "ba", "hr").
#'   Default is "hr" for backward compatibility.
#' @param level Integer or NULL. NUTS level of regions to use. NULL selects the
#'   finest available level.
#'
#' @return A ggplot object showing observations for the specified regions.
#' @export
plot_regions <- function(fill = "scientificName", shape = NULL, regions, df,
                         title = NULL, x_axis_label = NULL, y_axis_label = NULL,
                         legend_fill_title = NULL, legend_shape_title = NULL,
                         dot_size = 2,
                         layer_fill_color = "lightblue",
                         layer_border_color = "black",
                         layer_border_width = 0.5,
                         palette = "viridis",
                         country = "hr",
                         level = NULL) {
  # Remove rows with missing coordinates
  df <- df[!is.na(df$decimalLatitude) & !is.na(df$decimalLongitude), ]
  message(nrow(df), " rows remain after removing rows with missing latitude or longitude.")

  # Download administrative regions online from Eurostat GISCO
  regions_sf <- get_admin_regions(country = country, level = level)

  # Filter for the selected regions
  regions_filtered <- regions_sf[regions_sf$name %in% regions, ]
  if (nrow(regions_filtered) == 0) stop("None of the specified regions were found.")

  # Convert the Biologer data to an sf object
  df_sf <- sf::st_as_sf(
    df,
    coords = c("decimalLongitude", "decimalLatitude"),
    crs = 4326,
    remove = FALSE
  )

  # Transform Biologer data to match the CRS of the region map layer
  df_sf <- sf::st_transform(df_sf, crs = sf::st_crs(regions_sf))

  # Spatial join to filter points within the selected regions
  points_in_regions <- sf::st_join(df_sf, regions_filtered, join = sf::st_within, left = FALSE)

  # Generate a dynamic palette if needed
  unique_fill_values <- unique(points_in_regions[[fill]])
  if (is.character(palette) && !is.null(names(palette))) {
    # Custom palette provided
    if (!all(unique_fill_values %in% names(palette))) {
      missing_values <- setdiff(unique_fill_values, names(palette))
      stop("The custom palette is missing colors for: ", paste(missing_values, collapse = ", "))
    }
    colors <- palette
  } else if (is.character(palette) && length(palette) == 1) {
    # Predefined palette
    color_count <- length(unique_fill_values)
    if (palette == "viridis") {
      colors <- viridis::viridis(color_count)
    } else if (palette == "plasma") {
      colors <- viridis::plasma(color_count)
    } else if (palette == "rainbow") {
      colors <- rainbow(color_count)
    } else {
      colors <- scales::hue_pal()(color_count)
    }
    names(colors) <- unique_fill_values
  } else {
    stop("Invalid palette. Use a predefined palette name or a named list of colors.")
  }

  # Build the ggplot
  p <- ggplot() +
    geom_sf(
      data = regions_filtered,
      fill = layer_fill_color,
      color = layer_border_color,
      linewidth = layer_border_width
    ) +
    geom_sf(
      data = points_in_regions,
      aes(color = .data[[fill]], shape = if (is.null(shape)) NULL else .data[[shape]]),
      size = dot_size
    ) +
    scale_color_manual(values = colors) +
    theme_minimal()

  # Add custom title and axis labels
  if (!is.null(title)) {
    p <- p + ggtitle(title)
  }
  if (!is.null(x_axis_label)) {
    p <- p + xlab(x_axis_label)
  }
  if (!is.null(y_axis_label)) {
    p <- p + ylab(y_axis_label)
  }

  # Customize the legends if titles are provided
  if (!is.null(legend_fill_title)) {
    p <- p + scale_color_manual(name = legend_fill_title, values = colors)
  }
  if (!is.null(legend_shape_title)) {
    p <- p + scale_shape_discrete(name = legend_shape_title)
  }

  p
}


#################################### 3
#' Plot Observations Within a Polygon
#'
#' This function plots observations within a user-defined polygon,
#' providing both a detailed plot with observations and a location overview.
#'
#' @param fill Column name for coloring points. Default is "scientificName".
#' @param shape Column name for point shapes. Default is NULL (no shapes).
#' @param polygon_coords A data frame or list of data frames defining polygon(s)
#'   with decimalLongitude and decimalLatitude columns.
#' @param df A dataframe containing decimalLongitude and decimalLatitude columns, as well as
#'   any additional data for plotting.
#' @param layer Map layer to use for the background: "rh"/"country" for country
#'   borders, or "zupanije"/"regions" for administrative regions. Default is
#'   "zupanije". Layers are downloaded online from Eurostat GISCO.
#' @param regions Vector of region names to filter and plot. Default is NULL (plots all).
#' @param padding Padding in meters around the polygon to adjust the map extent. Default is 0.
#' @param title Title for the plot with observations. Default is NULL.
#' @param x_axis_label Label for the X-axis. Default is NULL.
#' @param y_axis_label Label for the Y-axis. Default is NULL.
#' @param legend_fill_title Title for the fill legend. Default is NULL.
#' @param legend_shape_title Title for the shape legend. Default is NULL.
#' @param dot_size Size of the observation points. Default is 2.
#' @param layer_fill_color Fill color for the map layer. Default is "lightblue".
#' @param layer_border_color Border color for the map layer. Default is "black".
#' @param layer_border_width Border width for the map layer. Default is 0.5.
#' @param polygon_fill_color Fill color for the polygon. Default is "orange".
#' @param polygon_border_color Border color for the polygon. Default is "red".
#' @param polygon_border_width Border width for the polygon. Default is 1.
#' @param palette Color palette for points. Can be a predefined palette (e.g., "viridis")
#' or a custom named vector. Default is "viridis".
#' @param country Character. Biologer country code ("rs", "me", "ba", "hr") used
#'   to download the map layer borders. Default is "hr".
#' @param region_level Integer or NULL. NUTS level of the administrative
#'   regions to use when \code{layer} is "zupanije"/"regions". \code{NULL}
#'   selects the finest available level.
#'
#' @return A list containing two ggplot objects:
#'   - `plot_with_points`: Plot showing the observations within the polygon.
#'   - `polygon_location`: Plot showing only the polygon over the selected map layer.
#' @export
plot_polygon <- function(fill = "scientificName",
                         shape = NULL,
                         polygon_coords,
                         df,
                         layer = "zupanije",
                         regions = NULL,
                         padding = 0,
                         title = NULL,
                         x_axis_label = NULL,
                         y_axis_label = NULL,
                         legend_fill_title = NULL,
                         legend_shape_title = NULL,
                         dot_size = 2,
                         layer_fill_color = "lightblue",
                         layer_border_color = "black",
                         layer_border_width = 0.5,
                         polygon_fill_color = "orange",
                         polygon_border_color = "red",
                         polygon_border_width = 1,
                         palette = "viridis",
                         country = "hr",
                         region_level = NULL) {
  # Handle single polygon or list of polygons
  if (inherits(polygon_coords, "data.frame")) {
    polygon_coords_list <- list(polygon_coords)
  } else if (is.list(polygon_coords) && all(sapply(polygon_coords, inherits, "data.frame"))) {
    polygon_coords_list <- polygon_coords
  } else {
    stop("polygon_coords must be a data frame or a list of data frames.")
  }

  # Create sf polygons with closing points
  create_polygon <- function(coords) {
    # Ensure the first and last points match to 'close' the polygon
    if (!all(coords[1, ] == coords[nrow(coords), ])) {
      coords <- rbind(coords, coords[1, ])
    }
    sf::st_polygon(list(as.matrix(coords)))
  }

  polygons_sfg <- lapply(polygon_coords_list, create_polygon)
  polygons_sfc <- sf::st_sfc(polygons_sfg, crs = 4326)
  polygons_sf <- sf::st_sf(geometry = polygons_sfc)

  # Calculate bounding box with optional padding
  if (padding > 0) {
    combined_poly <- sf::st_union(polygons_sf)
    centroid <- sf::st_centroid(combined_poly)
    coords <- sf::st_coordinates(centroid)
    lon <- coords[1, "X"]
    lat <- coords[1, "Y"]
    zone <- floor((lon + 180) / 6) + 1
    hemisphere <- ifelse(lat >= 0, "north", "south")
    crs_utm <- sprintf("+proj=utm +zone=%d +%s +datum=WGS84", zone, hemisphere)

    combined_poly_utm <- sf::st_transform(combined_poly, crs = crs_utm)
    buffered_utm <- sf::st_buffer(combined_poly_utm, dist = padding)
    buffered_poly <- sf::st_transform(buffered_utm, crs = 4326)
    bbox <- sf::st_bbox(buffered_poly)
  } else {
    bbox <- sf::st_bbox(polygons_sf)
  }
  xlim <- c(bbox["xmin"], bbox["xmax"])
  ylim <- c(bbox["ymin"], bbox["ymax"])

  # Remove rows with missing coordinates
  df <- df[!is.na(df$decimalLatitude) & !is.na(df$decimalLongitude), ]
  message(nrow(df), " rows remain after removing NA coordinates.")
  df_sf <- sf::st_as_sf(
    df,
    coords = c("decimalLongitude", "decimalLatitude"),
    crs = 4326,
    remove = FALSE
  )

  # Load the requested map layer (downloaded online from Eurostat GISCO)
  if (layer %in% c("rh", "country")) {
    map_layer <- sf::st_as_sf(get_country_polygon(country = country))
  } else if (layer %in% c("zupanije", "regions")) {
    map_layer <- get_admin_regions(country = country, level = region_level)

    # Filter if specific regions are provided
    if (!is.null(regions)) {
      map_layer <- map_layer[map_layer$name %in% regions, ]
      if (nrow(map_layer) == 0) {
        stop("None of the specified region names were found in the map layer.")
      }
    }
  } else {
    stop("Invalid layer. Use 'rh'/'country' or 'zupanije'/'regions'.")
  }

  # Ensure map layer has correct CRS
  map_layer <- sf::st_transform(map_layer, crs = 4326)

  # Filter points that fall within the polygons
  points_in_poly <- sf::st_join(df_sf, polygons_sf, join = sf::st_within, left = FALSE)

  # Prepare color palette
  unique_fill <- unique(points_in_poly[[fill]])
  if (is.null(unique_fill)) {
    warning("No points found within the polygon(s). No points will be plotted.")
    unique_fill <- character(0) # handle empty
  }

  if (is.character(palette) && !is.null(names(palette))) {
    # A custom named palette was provided
    if (!all(unique_fill %in% names(palette))) {
      missing <- setdiff(unique_fill, names(palette))
      stop("The provided palette is missing colors for: ", paste(missing, collapse = ", "))
    }
    colors <- palette
  } else if (is.character(palette) && length(palette) == 1) {
    # One of the predefined palettes
    n <- length(unique_fill)
    colors <- switch(palette,
      "viridis" = viridis::viridis(n),
      "plasma"  = viridis::plasma(n),
      "rainbow" = rainbow(n),
      # default fallback:
      scales::hue_pal()(n)
    )
    names(colors) <- unique_fill
  } else {
    stop("Invalid palette. Use a named vector of colors or a predefined palette (e.g., 'viridis').")
  }

  # Main plot (with points)
  plot_main <- ggplot() +
    geom_sf(
      data = map_layer,
      fill = layer_fill_color,
      color = layer_border_color,
      linewidth = layer_border_width
    ) +
    geom_sf(
      data = polygons_sf,
      fill = polygon_fill_color,
      color = polygon_border_color,
      linewidth = polygon_border_width
    ) +
    # Only add geom_sf for points if we have any
    {
      if (nrow(points_in_poly) > 0) {
        geom_sf(
          data = points_in_poly,
          aes(color = .data[[fill]], shape = if (is.null(shape)) NULL else .data[[shape]]),
          size = dot_size
        )
      }
    } +
    {
      if (length(unique_fill) > 0) {
        scale_color_manual(values = colors)
      }
    } +
    coord_sf(xlim = xlim, ylim = ylim) +
    labs(
      title = title,
      x = x_axis_label,
      y = y_axis_label,
      color = legend_fill_title,
      shape = legend_shape_title
    ) +
    theme_minimal()

  # Location overview plot (just the polygons and the chosen layer)
  plot_location <- ggplot() +
    geom_sf(
      data = map_layer,
      fill = layer_fill_color,
      color = layer_border_color,
      linewidth = layer_border_width
    ) +
    geom_sf(
      data = polygons_sf,
      fill = polygon_fill_color,
      color = polygon_border_color,
      linewidth = polygon_border_width
    ) +
    coord_sf() +
    labs(title = "Polygon Location Overview") +
    theme_minimal()

  # Return both plots in a list
  list(
    plot_with_points = plot_main,
    polygon_location = plot_location
  )
}


#' Count Observations Per Polygon
#'
#' Counts the number of observations that fall within each provided polygon.
#'
#' @param fill Column name to group and count rows by. Default is "scientificName".
#' @param polygon_coords A data frame or list of data frames defining polygon(s)
#'   with decimalLongitude and decimalLatitude columns.
#' @param polygon_names Optional vector of names for the polygons. If not
#'   provided, polygons will be numbered.
#' @param df A dataframe containing decimalLongitude and decimalLatitude columns, as well as
#'   the column specified in fill.
#'
#' @return A dataframe with counts for each polygon and a TOTAL row.
#' @export
polygon_counts <- function(fill = "scientificName", polygon_coords, polygon_names = NULL, df) {
  # Remove rows with missing coordinates
  df <- df[!is.na(df$decimalLatitude) & !is.na(df$decimalLongitude), ]
  message(nrow(df), " rows remain after removing rows with missing latitude or longitude.")

  # Handle single polygon or list of polygons
  if (inherits(polygon_coords, "data.frame")) {
    polygon_coords_list <- list(polygon_coords)
  } else if (is.list(polygon_coords) && all(sapply(polygon_coords, inherits, "data.frame"))) {
    polygon_coords_list <- polygon_coords
  } else {
    stop("polygon_coords must be a data frame or a list of data frames.")
  }

  # Create polygon names if not provided
  if (is.null(polygon_names)) {
    polygon_names <- paste("Polygon", seq_along(polygon_coords_list))
  }
  if (length(polygon_names) != length(polygon_coords_list)) {
    stop("Length of polygon_names must match the number of polygons.")
  }

  # Create sf polygons with closing points
  create_polygon <- function(coords) {
    if (!all(coords[1, ] == coords[nrow(coords), ])) {
      coords <- rbind(coords, coords[1, ])
    }
    sf::st_polygon(list(as.matrix(coords)))
  }

  polygons_sfg <- lapply(polygon_coords_list, create_polygon)
  polygons_sfc <- sf::st_sfc(polygons_sfg, crs = 4326)
  polygons_sf <- sf::st_sf(
    name = polygon_names,
    geometry = polygons_sfc
  )

  # Convert the data to an sf object
  df_sf <- sf::st_as_sf(
    df,
    coords = c("decimalLongitude", "decimalLatitude"),
    crs = 4326,
    remove = FALSE
  )

  # Spatial join to find which polygon each point falls into
  joined_data <- sf::st_join(df_sf, polygons_sf, join = sf::st_within)

  # Count rows per polygon and grouping variable
  if (fill == "none") {
    counts <- data.table::as.data.table(joined_data)[, .(count = .N), by = "name"]
    counts[, (fill) := "ALL"] # Add a default "ALL" column when no grouping
  } else {
    counts <- data.table::as.data.table(joined_data)[, .(count = .N), by = c(fill, "name")]
  }

  # Add TOTAL row for each group and for the entire dataset
  total_per_group <- counts[, .(name = "TOTAL", count = sum(count)), by = fill]

  total_overall <- counts[, .(count = sum(count))]
  total_overall[, (fill) := "TOTAL"]
  total_overall[, name := "TOTAL"]

  # Combine everything into a single dataframe
  final_counts <- data.table::rbindlist(list(counts, total_per_group, total_overall), use.names = TRUE)

  # Arrange for better readability
  final_counts <- final_counts[order(final_counts[[fill]], final_counts$name)]

  # Print the result
  print(final_counts)
  final_counts
}


###############################################################
#' Plot Observations Within EEA Grid Square(s)
#'
#' This function plots observations within user-selected EEA grid square(s). It provides both
#' a detailed plot with observations (if any fall within the squares) and a location overview
#' of the selected squares.
#'
#' @param fill Column name for coloring points. Default is "scientificName".
#' @param shape Column name for point shapes. Default is NULL (no shapes). If provided, this
#'   column must exist in \code{df}; otherwise shape aesthetics are omitted.
#' @param grid_type Which grid layer to use: "1km" or "10km". Default is "1km".
#'   Grids are generated programmatically (see \code{get_grid}) and clipped to
#'   the country borders, replacing the obsolete EEA shapefiles.
#' @param square_id A vector of square IDs (cell codes) to filter and plot
#'   (e.g., c("E4596N2472", "E459N247")).
#'   Default is NULL (plots all squares in the chosen grid).
#' @param df A data frame containing \strong{at least} `decimalLongitude` and
#'   `decimalLatitude` columns, plus any additional columns you want for
#'   \code{fill} or \code{shape}.
#' @param layer Map layer to use for the background: "rh"/"country" for country
#'   borders, or "zupanije"/"regions" for administrative regions. Default is
#'   "zupanije". Layers are downloaded online from Eurostat GISCO.
#' @param regions Vector of region names to filter and plot. Default is NULL (plots all).
#' @param padding Padding in meters around the selected square(s) to adjust
#'   the map extent. Default is 0.
#' @param title Title for the plot with observations. Default is NULL.
#' @param x_axis_label Label for the X-axis. Default is NULL.
#' @param y_axis_label Label for the Y-axis. Default is NULL.
#' @param legend_fill_title Title for the fill legend. Default is NULL.
#' @param legend_shape_title Title for the shape legend. Default is NULL.
#' @param dot_size Size of the observation points. Default is 2.
#' @param layer_fill_color Fill color for the map layer. Default is "lightblue".
#' @param layer_border_color Border color for the map layer. Default is "black".
#' @param layer_border_width Border width for the map layer. Default is 0.5.
#' @param grid_fill_color Fill color for the selected grid squares. Default is "orange".
#' @param grid_border_color Border color for the selected grid squares. Default is "red".
#' @param grid_border_width Border width for the selected grid squares. Default is 1.
#' @param palette Color palette for points. Can be a predefined palette (e.g., "viridis", "plasma",
#'   "rainbow") or a custom named vector. Default is "viridis".
#' @param country Character. Biologer country code ("rs", "me", "ba", "hr") used
#'   for the grid and map layer borders. Default is "hr".
#' @param region_level Integer or NULL. NUTS level of the administrative
#'   regions to use when \code{layer} is "zupanije"/"regions". \code{NULL}
#'   selects the finest available level.
#'
#' @return A list containing two ggplot objects:
#'   \itemize{
#'     \item \code{plot_with_points}: Plot showing the observations (if any)
#'       within the selected square(s).
#'     \item \code{square_location}: Plot showing only the selected square(s)
#'       over the chosen map layer.
#'   }
#' @export
#'
#' @examples
#' \dontrun{
#' # Example data
#' my_data <- data.frame(
#'   scientificName = c("Species A", "Species B"),
#'   decimalLongitude = c(16.0, 15.5),
#'   decimalLatitude = c(45.8, 45.9),
#'   shape_col = c("Circle", "Triangle") # Example shape column
#' )
#'
#' # Plot single 10×10 km square with shape
#' single_10km <- plot_squares(
#'   fill               = "scientificName",
#'   shape              = "shape_col",
#'   grid_type          = "10km",
#'   square_id          = c("E459N248"),
#'   df                 = my_data,
#'   layer              = "zupanije",
#'   regions            = c("Grad Zagreb"),
#'   padding            = 5000,
#'   title              = "Single 10×10 km Square",
#'   x_axis_label       = "Longitude",
#'   y_axis_label       = "Latitude",
#'   legend_fill_title  = "Taxon Legend",
#'   legend_shape_title = "Shape Legend",
#'   dot_size           = 3,
#'   layer_fill_color   = "grey90",
#'   layer_border_color = "blue",
#'   layer_border_width = 0.8,
#'   grid_fill_color    = "yellow",
#'   grid_border_color  = "red",
#'   grid_border_width  = 1.5,
#'   palette            = "plasma"
#' )
#'
#' # Access the plots
#' single_10km$plot_with_points
#' single_10km$square_location
#' }
plot_squares <- function(fill = "scientificName",
                         shape = NULL,
                         grid_type = c("1km", "10km"),
                         square_id = NULL,
                         df,
                         layer = "zupanije",
                         regions = NULL,
                         padding = 0,
                         title = NULL,
                         x_axis_label = NULL,
                         y_axis_label = NULL,
                         legend_fill_title = NULL,
                         legend_shape_title = NULL,
                         dot_size = 2,
                         layer_fill_color = "lightblue",
                         layer_border_color = "black",
                         layer_border_width = 0.5,
                         grid_fill_color = "orange",
                         grid_border_color = "red",
                         grid_border_width = 1,
                         palette = "viridis",
                         country = "hr",
                         region_level = NULL) {
  grid_type <- match.arg(grid_type)

  #------------------------------------------------------------------------
  # 1) Generate the grid (1km or 10km) clipped to the country borders
  #------------------------------------------------------------------------
  cell_km <- if (grid_type == "1km") 1 else 10
  grid_layer <- get_grid(country = country, cell_km = cell_km)

  #------------------------------------------------------------------------
  # 2) Filter squares if square_id provided; else all squares
  #------------------------------------------------------------------------
  if (!is.null(square_id)) {
    sel_idx <- which(grid_layer$cellcode %in% square_id)
    if (length(sel_idx) == 0) {
      stop("None of the specified square_id values were found in the chosen grid.")
    }
    grid_layer <- grid_layer[sel_idx, ]
  }

  #------------------------------------------------------------------------
  # 3) Compute bounding box with optional padding
  #------------------------------------------------------------------------
  combined_grid <- sf::st_union(grid_layer)
  if (padding > 0) {
    centroid <- sf::st_centroid(combined_grid)
    coords <- sf::st_coordinates(centroid)
    lon <- coords[1, "X"]
    lat <- coords[1, "Y"]
    zone <- floor((lon + 180) / 6) + 1
    hemisphere <- ifelse(lat >= 0, "north", "south")
    crs_utm <- sprintf("+proj=utm +zone=%d +%s +datum=WGS84", zone, hemisphere)

    combined_grid_utm <- sf::st_transform(combined_grid, crs = crs_utm)
    buffered_utm <- sf::st_buffer(combined_grid_utm, dist = padding)
    buffered_grid <- sf::st_transform(buffered_utm, crs = 4326)
    bbox <- sf::st_bbox(buffered_grid)
  } else {
    bbox <- sf::st_bbox(combined_grid)
  }
  xlim <- c(bbox["xmin"], bbox["xmax"])
  ylim <- c(bbox["ymin"], bbox["ymax"])

  #------------------------------------------------------------------------
  # 4) Prepare points data: remove NAs, convert to sf
  #------------------------------------------------------------------------
  df <- df[!is.na(df$decimalLatitude) & !is.na(df$decimalLongitude), ]
  message(nrow(df), " rows remain after removing NA coordinates.")

  df_sf <- sf::st_as_sf(
    df,
    coords = c("decimalLongitude", "decimalLatitude"),
    crs = 4326,
    remove = FALSE
  )

  #------------------------------------------------------------------------
  # 5) Load the map layer (country or regions), filter by regions if needed
  #------------------------------------------------------------------------
  if (layer %in% c("rh", "country")) {
    map_layer <- sf::st_as_sf(get_country_polygon(country = country))
  } else if (layer %in% c("zupanije", "regions")) {
    map_layer <- get_admin_regions(country = country, level = region_level)

    if (!is.null(regions)) {
      map_layer <- map_layer[map_layer$name %in% regions, ]
      if (nrow(map_layer) == 0) {
        stop("None of the specified region names were found in the map layer.")
      }
    }
  } else {
    stop("Invalid layer. Use 'rh'/'country' or 'zupanije'/'regions'.")
  }

  map_layer <- sf::st_transform(map_layer, crs = 4326)

  #------------------------------------------------------------------------
  # 6) Join points with the selected grid squares
  #------------------------------------------------------------------------
  points_in_grid <- sf::st_join(df_sf, grid_layer, join = sf::st_within, left = FALSE)

  #------------------------------------------------------------------------
  # 7) Prepare color palette
  #------------------------------------------------------------------------
  unique_fill <- unique(points_in_grid[[fill]])
  if (is.null(unique_fill) || length(unique_fill) == 0) {
    # No points found
    warning("No points found within the selected square(s). Plotting squares only.")
    unique_fill <- character(0)
  }

  if (is.character(palette) && !is.null(names(palette))) {
    # A custom named palette was provided
    if (!all(unique_fill %in% names(palette))) {
      missing <- setdiff(unique_fill, names(palette))
      stop("The provided palette is missing colors for: ", paste(missing, collapse = ", "))
    }
    colors <- palette
  } else if (is.character(palette) && length(palette) == 1) {
    # A known palette name
    n <- length(unique_fill)
    colors <- switch(palette,
      "viridis" = viridis::viridis(n),
      "plasma"  = viridis::plasma(n),
      "rainbow" = rainbow(n),
      scales::hue_pal()(n) # fallback
    )
    names(colors) <- unique_fill
  } else {
    stop("Invalid palette. Use a named vector of colors or a predefined palette (e.g., 'viridis').")
  }

  #------------------------------------------------------------------------
  # 8) Build the main plot
  #------------------------------------------------------------------------
  # We will conditionally include the points layer if we have any points.
  # Also we check if the shape column is valid in points_in_grid.

  have_points <- nrow(points_in_grid) > 0
  shape_is_valid <- have_points && !is.null(shape) && shape %in% names(points_in_grid)

  # Start the plot with the base layer (map + grid squares)
  plot_main <- ggplot() +
    geom_sf(
      data = map_layer,
      fill = layer_fill_color,
      color = layer_border_color,
      linewidth = layer_border_width
    ) +
    geom_sf(
      data = grid_layer,
      fill = grid_fill_color,
      color = grid_border_color,
      linewidth = grid_border_width
    )

  # If there are any points within the squares, add them
  if (have_points) {
    if (shape_is_valid) {
      plot_main <- plot_main +
        geom_sf(
          data = points_in_grid,
          aes(color = .data[[fill]], shape = if (is.null(shape)) NULL else .data[[shape]]),
          size = dot_size
        )
    } else {
      # shape column doesn't exist => color only
      plot_main <- plot_main +
        geom_sf(
          data = points_in_grid,
          aes(color = .data[[fill]]),
          size = dot_size
        )
    }
    # scale_color_manual for fill
    if (length(unique_fill) > 0) {
      plot_main <- plot_main + scale_color_manual(values = colors)
    }
  }

  # Add the rest of the labels, coords, theme
  plot_main <- plot_main +
    coord_sf(xlim = xlim, ylim = ylim) +
    labs(
      title = title,
      x = x_axis_label,
      y = y_axis_label,
      color = legend_fill_title,
      shape = legend_shape_title
    ) +
    theme_minimal()

  #------------------------------------------------------------------------
  # 9) Build the location overview (no points, just squares & map)
  #------------------------------------------------------------------------
  plot_location <- ggplot() +
    geom_sf(
      data = map_layer,
      fill = layer_fill_color,
      color = layer_border_color,
      linewidth = layer_border_width
    ) +
    geom_sf(
      data = grid_layer,
      fill = grid_fill_color,
      color = grid_border_color,
      linewidth = grid_border_width
    ) +
    coord_sf() +
    labs(title = "Selected Square(s) Location Overview") +
    theme_minimal()

  #------------------------------------------------------------------------
  # 10) Return both plots in a list
  #------------------------------------------------------------------------
  list(
    plot_with_points = plot_main,
    square_location  = plot_location
  )
}


########################################
#' Count Observations per Grid Square
#'
#' Counts the number of observations that fall within each grid square (1×1 km or 10×10 km). Grids are generated programmatically (see \code{get_grid}) and clipped to the country borders, replacing the obsolete EEA shapefiles.
#'
#' @param fill Character. Column name to group and count rows by. Default is `"scientificName"`.
#'   If you set \code{fill = "none"}, it won't group by any column and will count total
#'   observations per square.
#' @param grid_type Which grid layer to use: `"1km"` or `"10km"`. Default is `"1km"`.
#' @param square_id Optional vector of square IDs (cell codes, e.g., \code{"E459N247"}) to filter.
#'   If not provided, all squares in the chosen grid layer will be included.
#' @param df A data frame containing \strong{at least} \code{decimalLongitude},
#'   \code{decimalLatitude}, and any column specified by \code{fill}.
#' @param country Character. Biologer country code ("rs", "me", "ba", "hr") used
#'   for the grid. Default is "hr".
#'
#' @return A \code{data.frame} with counts for each square (identified by \code{cellcode})
#'   and a \strong{TOTAL} row. Columns:
#'   \itemize{
#'     \item The grouping column specified by \code{fill} (or "ALL" if \code{fill = "none"}).
#'     \item \code{cellcode} (the grid square ID or "TOTAL").
#'     \item \code{count} (the number of observations).
#'   }
#'
#' @export
#'
#' @examples
#' \dontrun{
#' # Example data with 2 observations:
#' obs <- data.frame(
#'   scientificName = c("Species A", "Species B"),
#'   decimalLongitude = c(16.0, 15.5),
#'   decimalLatitude = c(45.8, 45.9)
#' )
#'
#' # Count how many observations of each taxon fall into each 10km square
#' # that you specify:
#' grid_counts <- squares_count(
#'   fill      = "scientificName",
#'   grid_type = "10km",
#'   square_id = c("E459N247", "E460N244"),
#'   df        = obs
#' )
#'
#' # If you want to count all squares in the 1km grid, do:
#' all_1km_counts <- squares_count(
#'   fill      = "scientificName",
#'   grid_type = "1km",
#'   square_id = NULL, # all squares
#'   df        = obs
#' )
#'
#' # Or if you just want total counts per square (no grouping),
#' # use fill = "none":
#' all_10km_nogroup <- squares_count(
#'   fill      = "none",
#'   grid_type = "10km",
#'   df        = obs
#' )
#' }
squares_count <- function(fill = "scientificName",
                          grid_type = c("1km", "10km"),
                          square_id = NULL,
                          df,
                          country = "hr") {
  grid_type <- match.arg(grid_type)

  # 1) Remove rows with missing lat/long in the observation data
  df <- df[!is.na(df$decimalLatitude) & !is.na(df$decimalLongitude), ]
  message(nrow(df), " rows remain after removing rows with missing latitude or longitude.")

  # 2) Generate the requested grid (1km or 10km) clipped to the country borders
  cell_km <- if (grid_type == "1km") 1 else 10
  squares_sf <- get_grid(country = country, cell_km = cell_km)

  # 3) Optionally filter squares by square_id
  if (!is.null(square_id)) {
    sel_idx <- which(squares_sf$cellcode %in% square_id)
    if (length(sel_idx) == 0) {
      stop("None of the specified square_id values were found in the chosen grid.")
    }
    squares_sf <- squares_sf[sel_idx, ]
  }

  # 4) Convert observation data to sf
  df_sf <- sf::st_as_sf(
    df,
    coords = c("decimalLongitude", "decimalLatitude"),
    crs = 4326,
    remove = FALSE
  )

  # 5) Spatial join: which square does each observation fall into?
  joined_data <- sf::st_join(df_sf, squares_sf, join = sf::st_within)

  # 6) Summarize the counts per square
  if (fill == "none") {
    # No grouping => just total counts per square
    counts <- data.table::as.data.table(joined_data)[, .(count = .N), by = "cellcode"]
    counts[, (fill) := "ALL"] # add a filler column for uniform structure
  } else {
    # Group by the specified fill column + the square cellcode
    counts <- data.table::as.data.table(joined_data)[, .(count = .N), by = c(fill, "cellcode")]
  }

  # 7) Create TOTAL row(s)
  #  - One total row per fill group
  #  - One overall TOTAL row
  total_per_group <- counts[, .(cellcode = "TOTAL", count = sum(count)), by = fill]

  total_overall <- counts[, .(count = sum(count))]
  total_overall[, (fill) := "TOTAL"]
  total_overall[, cellcode := "TOTAL"]

  # Combine them into one data frame
  final_counts <- data.table::rbindlist(list(counts, total_per_group, total_overall), use.names = TRUE)

  # 8) Arrange for better readability
  final_counts <- final_counts[order(final_counts[[fill]], final_counts$cellcode)]

  # 9) Print and return
  print(final_counts)
  final_counts
}
