# Identifikasi Area Tumpang Tindih ----------------------------------------

#' Identify intersections between two polygon layers
#'
#' @description
#' Performs a spatial intersection operation between two polygon layers, returning
#' only the overlapping areas with preserved attributes from both layers.
#'
#' @param x First layer: `sf` object with polygons
#' @param y Second layer: `sf` object with polygons
#'
#' @return An `sf` object with columns:
#'   - `id_pu`: Sequential ID
#'   - `stat_pu`: Type ("intersection")
#'   - `id_rtrw`: Row number from original `x`
#'   - `id_rzwp3k`: Row number from original `y`
#'   - All attributes from both inputs
#'
#' @examples
#' \dontrun{
#' library(sf)
#' poly1 <- st_read("layer1.shp")
#' poly2 <- st_read("layer2.shp")
#' result <- identify_overlaps(poly1, poly2)
#' }
#'
#' @importFrom sf st_geometry_type st_as_sf st_sfc st_crs st_is_empty
#' @importFrom terra vect makeValid same.crs project intersect nrow crs
#' @importFrom dplyr mutate select rename row_number everything
#'
#' @export
identify_overlaps <- function(x, y) {
  if (!inherits(x, "sf")) stop("x must be an sf object")
  if (!inherits(y, "sf")) stop("y must be an sf object")
  
  geom_type <- c("POLYGON", "MULTIPOLYGON")
  if (!all(sf::st_geometry_type(x, by_geometry = FALSE) %in% geom_type))
    stop("x must contain polygons or multipolygons")
  if (!all(sf::st_geometry_type(y, by_geometry = FALSE) %in% geom_type))
    stop("y must contain polygons or multipolygons")
  
  x_tmp <- x |> dplyr::mutate(.temp_row_id_x = dplyr::row_number())
  y_tmp <- y |> dplyr::mutate(.temp_row_id_y = dplyr::row_number())
  
  x_v <- terra::vect(x_tmp) |> terra::makeValid()
  y_v <- terra::vect(y_tmp) |> terra::makeValid()
  
  if (!terra::same.crs(x_v, y_v)) {
    warning("CRS differ. Reprojecting y to the CRS of x.")
    y_v <- terra::project(y_v, terra::crs(x_v))
  }
  
  # Intersection 
  intersect_v <- terra::intersect(x_v, y_v)
  
  if (terra::nrow(intersect_v) == 0) {
    result <- sf::st_sf(
      geometry = sf::st_sfc(),
      crs = sf::st_crs(terra::crs(x_v))
    )
    result$id_pu <- integer(0)
    result$stat_pu <- character(0)
    result$id_rtrw <- integer(0)
    result$id_rzwp3k <- integer(0)
    all_attr <- unique(c(names(x), names(y)))
    for (col in all_attr) {
      if (!col %in% names(result)) {
        result[[col]] <- logical(0) 
      }
    }
    cols <- c("id_pu", "stat_pu", "id_rtrw", "id_rzwp3k",
              setdiff(names(result), c("id_pu", "stat_pu", "id_rtrw", "id_rzwp3k", "geometry")))
    result <- result[, cols]
    return(result)
  }
  
  result <- sf::st_as_sf(intersect_v)
  
  # Rename temporary row IDs to the required names
  result <- result |>
    dplyr::rename(id_rtrw = .temp_row_id_x,
                  id_rzwp3k = .temp_row_id_y)
  
  result$stat_pu <- "intersection"
  
  all_attr <- unique(c(names(x), names(y)))
  for (col in all_attr) {
    if (!col %in% names(result)) result[[col]] <- NA
  }
  
  result <- result[!sf::st_is_empty(result), ]
  result <- result |>
    dplyr::mutate(id_pu = dplyr::row_number())
  
  cols <- c("id_pu", "stat_pu", "id_rtrw", "id_rzwp3k",
            setdiff(names(result), c("id_pu", "stat_pu", "id_rtrw", "id_rzwp3k", "geometry")),
            "geometry")
  result <- result[, cols]
  
  return(result)
}

#' Identify overlaps between two polygon layers (ArcMap-like union)
#'
#' @description
#' Performs a spatial union operation between two polygon layers, returning
#' intersection, x-only, and y-only areas with preserved attributes.
#'
#' @param x First layer: `sf` object with polygons
#' @param y Second layer: `sf` object with polygons
#'
#' @return An `sf` object with columns:
#'   - `id_pu`: Sequential ID
#'   - `stat_pu`: Type ("intersection", x name, or y name)
#'   - All attributes from both inputs (NAs for missing side)
#'
#' @examples
#' \dontrun{
#' library(sf)
#' poly1 <- st_read("layer1.shp")
#' poly2 <- st_read("layer2.shp")
#' result <- identify_overlaps_union(poly1, poly2)
#' overlaps <- result[result$stat_pu == "intersection", ]
#' }
#'
#' @importFrom sf st_geometry_type st_as_sf st_sfc st_crs st_is_empty
#' @importFrom terra vect makeValid same.crs project intersect erase nrow crs
#' @importFrom dplyr bind_rows mutate select
#'
#' @export
identify_overlaps_union <- function(x, y) {
  if (!inherits(x, "sf")) stop("x must be an sf object")
  if (!inherits(y, "sf")) stop("y must be an sf object")
  
  geom_type <- c("POLYGON", "MULTIPOLYGON")
  if (!all(sf::st_geometry_type(x, by_geometry = FALSE) %in% geom_type))
    stop("x must contain polygons or multipolygons")
  if (!all(sf::st_geometry_type(y, by_geometry = FALSE) %in% geom_type))
    stop("y must contain polygons or multipolygons")
  
  x_v <- terra::vect(x) |> terra::makeValid()
  y_v <- terra::vect(y) |> terra::makeValid()
  
  if (!terra::same.crs(x_v, y_v)) {
    warning("CRS differ. Reprojecting y to the CRS of x.")
    y_v <- terra::project(y_v, terra::crs(x_v))
  }
  
  # Intersection
  intersect_v <- terra::intersect(x_v, y_v)
  if (terra::nrow(intersect_v) == 0) {
    intersect_sf <- sf::st_sf(geometry = sf::st_sfc(), crs = sf::st_crs(terra::crs(x_v)))
  } else {
    intersect_sf <- sf::st_as_sf(intersect_v)
    intersect_sf$stat_pu <- "intersection"
  }
  
  # X only
  x_only_v <- terra::erase(x_v, y_v)
  if (terra::nrow(x_only_v) == 0) {
    x_only_sf <- sf::st_sf(geometry = sf::st_sfc(), crs = sf::st_crs(terra::crs(x_v)))
  } else {
    x_only_sf <- sf::st_as_sf(x_only_v)
    x_only_sf$stat_pu <- as.character(names(x)[1])
    y_attr <- setdiff(names(y_v), names(x_only_sf))
    for (col in y_attr) x_only_sf[[col]] <- NA
  }
  
  # Y only
  y_only_v <- terra::erase(y_v, x_v)
  if (terra::nrow(y_only_v) == 0) {
    y_only_sf <- sf::st_sf(geometry = sf::st_sfc(), crs = sf::st_crs(terra::crs(x_v)))
  } else {
    y_only_sf <- sf::st_as_sf(y_only_v)
    y_only_sf$stat_pu <- as.character(names(y)[1])
    x_attr <- setdiff(names(x_v), names(y_only_sf))
    for (col in x_attr) y_only_sf[[col]] <- NA
  }
  
  # Combine
  result <- dplyr::bind_rows(x_only_sf, y_only_sf, intersect_sf)
  all_cols <- unique(c(names(x_v), names(y_v), "stat_pu"))
  for (col in all_cols) if (!col %in% names(result)) result[[col]] <- NA
  
  result <- result[, c(all_cols[all_cols != "geometry"], "geometry")]
  result <- result[!sf::st_is_empty(result), ]
  result <- result |>
    dplyr::mutate(id_pu = dplyr::row_number()) |>
    dplyr::select(id_pu, stat_pu, dplyr::everything())
  
  return(result)
}

#' Process overlap results: add IDs, area, size flag, and optional administrative partitioning
#'
#' @description
#' Adds sequential ID, calculates area in hectares, and flags features based
#' on area threshold. Automatically reprojects to appropriate UTM zone.
#' If administrative boundaries are provided, cleanly partitions parcels along
#' administrative borders into singlepart polygons.
#'
#' @param sf_obj An `sf` object with polygon geometry containing a `stat_pu` column
#' @param threshold_ha Numeric threshold for area flag (default 156.25)
#' @param min_sliver_ha Minimum area threshold in hectares to retain polygons (default 1.0)
#' @param admin_sf Optional `sf` object with administrative boundary polygons (default NULL)
#' @param admin_col Optional column name in `admin_sf` containing administrative unit names (default NULL)
#'
#' @return An `sf` object with additional columns:
#'   - `id_pu`: Sequential ID
#'   - `stat_pu`: Planning unit status
#'   - `admin`: Administrative unit name (if admin_sf was provided)
#'   - `area_ha`: Area in hectares
#'   - `area_flag`: "luas terpenuhi" or "luas tidak terpenuhi"
#'
#' @examples
#' \dontrun{
#' overlaps <- identify_overlaps(poly1, poly2)
#' result <- filter_overlaps(overlaps)
#' }
#'
#' @importFrom sf st_collection_extract st_is_empty st_make_valid st_union
#'   st_centroid st_coordinates st_is_longlat st_transform st_area st_cast st_geometry
#'   st_intersection st_crs
#' @importFrom dplyr mutate row_number select if_else filter everything any_of
#'
#' @export
filter_overlaps <- function(sf_obj, threshold_ha = 156.25, min_sliver_ha = 1.0, admin_sf = NULL, admin_col = NULL) {
  if (!inherits(sf_obj, "sf")) stop("sf_obj must be an sf object.")
  if (!"stat_pu" %in% names(sf_obj)) stop("sf_obj must contain 'stat_pu' column.")
  
  if (!is.null(admin_sf)) {
    if (!inherits(admin_sf, "sf")) stop("admin_sf must be an sf object.")
    if (is.null(admin_col) || !is.character(admin_col) || length(admin_col) != 1 ||
        is.na(admin_col) || !nzchar(admin_col) ||
        !admin_col %in% names(admin_sf) ||
        admin_col == attr(admin_sf, "sf_column")) {
      stop("admin_col must be a valid column name in admin_sf.")
    }
  }
  
  # Remove empty geometries
  sf_obj <- sf_obj[!sf::st_is_empty(sf_obj), ]
  if (nrow(sf_obj) == 0) stop("No polygon features remaining.")
  
  # Extract polygon features from geometry collections if present
  geom_types <- as.character(sf::st_geometry_type(sf_obj))
  if (any(geom_types %in% c("GEOMETRYCOLLECTION", "GEOMETRY"))) {
    sf_obj <- suppressWarnings(sf::st_collection_extract(sf_obj, "POLYGON"))
    sf_obj <- sf_obj[!sf::st_is_empty(sf_obj), ]
    if (nrow(sf_obj) == 0) stop("No polygon features remaining.")
  }
  
  # Keep only polygon / multipolygon geometries (discard accidental points, linestrings)
  geom_types <- as.character(sf::st_geometry_type(sf_obj))
  is_poly <- geom_types %in% c("POLYGON", "MULTIPOLYGON")
  if (!any(is_poly)) stop("No polygon features remaining.")
  sf_obj <- sf_obj[is_poly, ]
  
  # Ensure valid geometry
  sf_obj <- sf::st_make_valid(sf_obj)
  sf_obj <- sf_obj[!sf::st_is_empty(sf_obj), ]
  if (nrow(sf_obj) == 0) stop("No polygon features remaining.")
  
  # If st_make_valid introduced geometry collections, extract polygons again
  geom_types <- as.character(sf::st_geometry_type(sf_obj))
  if (any(geom_types %in% c("GEOMETRYCOLLECTION", "GEOMETRY"))) {
    sf_obj <- suppressWarnings(sf::st_collection_extract(sf_obj, "POLYGON"))
    sf_obj <- sf_obj[!sf::st_is_empty(sf_obj), ]
    if (nrow(sf_obj) == 0) stop("No polygon features remaining.")
  }
  
  get_utm_epsg <- function(x) {
    union_geom <- sf::st_union(x) |> sf::st_make_valid()
    centroid <- suppressWarnings(sf::st_centroid(union_geom))
    coords <- sf::st_coordinates(centroid)
    lon <- coords[1, "X"]; lat <- coords[1, "Y"]
    zone <- floor((lon + 180) / 6) + 1
    as.integer(ifelse(lat >= 0, 32600 + zone, 32700 + zone))
  }
  
  if (isTRUE(sf::st_is_longlat(sf_obj))) {
    target_epsg <- get_utm_epsg(sf_obj)
    message("Reprojecting to UTM zone ", target_epsg %% 100, " (EPSG:", target_epsg, ")")
    sf_obj <- sf::st_transform(sf_obj, target_epsg)
  }
  
  sf_obj <- suppressWarnings(sf::st_cast(sf_obj, "POLYGON", warn = FALSE))
  sf_obj <- sf_obj[!sf::st_is_empty(sf_obj), ]
  if (nrow(sf_obj) == 0) stop("No polygon features remaining.")
  
  # Administrative boundary partitioning (if provided)
  if (!is.null(admin_sf)) {
    admin_sub <- admin_sf[, admin_col, drop = FALSE]
    names(admin_sub)[names(admin_sub) == admin_col] <- "admin"
    admin_sub$admin <- as.character(admin_sub$admin)
    
    if (is.na(sf::st_crs(admin_sub)) && !is.na(sf::st_crs(sf_obj))) {
      stop("admin_sf has missing CRS while sf_obj has defined CRS.")
    }
    if (!is.na(sf::st_crs(admin_sub)) && is.na(sf::st_crs(sf_obj))) {
      stop("sf_obj has missing CRS while admin_sf has defined CRS.")
    }
    if (!is.na(sf::st_crs(sf_obj)) && !is.na(sf::st_crs(admin_sub)) && sf::st_crs(admin_sub) != sf::st_crs(sf_obj)) {
      admin_sub <- sf::st_transform(admin_sub, sf::st_crs(sf_obj))
    }
    admin_sub <- sf::st_make_valid(admin_sub)
    admin_types <- as.character(sf::st_geometry_type(admin_sub))
    if (any(admin_types %in% c("GEOMETRYCOLLECTION", "GEOMETRY"))) {
      admin_sub <- suppressWarnings(sf::st_collection_extract(admin_sub, "POLYGON"))
    }
    admin_sub <- admin_sub[!sf::st_is_empty(admin_sub), ]
    admin_types <- as.character(sf::st_geometry_type(admin_sub))
    admin_is_poly <- admin_types %in% c("POLYGON", "MULTIPOLYGON")
    if (!any(admin_is_poly)) stop("admin_sf must contain polygon or multipolygon geometries.")
    admin_sub <- admin_sub[admin_is_poly, ]
    if (nrow(admin_sub) == 0) stop("admin_sf has no valid polygon features.")
    
    if ("admin" %in% names(sf_obj) && attr(sf_obj, "sf_column") != "admin") {
      sf_obj$admin <- NULL
    }
    
    sf_obj <- suppressWarnings(sf::st_intersection(sf_obj, admin_sub))
    sf_obj <- sf_obj[!sf::st_is_empty(sf_obj), ]
    if (nrow(sf_obj) == 0) stop("No polygon features remaining.")
    
    # Ensure singlepart POLYGON integrity after intersection
    geom_types <- as.character(sf::st_geometry_type(sf_obj))
    if (any(geom_types %in% c("GEOMETRYCOLLECTION", "GEOMETRY"))) {
      sf_obj <- suppressWarnings(sf::st_collection_extract(sf_obj, "POLYGON"))
      sf_obj <- sf_obj[!sf::st_is_empty(sf_obj), ]
      if (nrow(sf_obj) == 0) stop("No polygon features remaining.")
    }
    geom_types <- as.character(sf::st_geometry_type(sf_obj))
    is_poly <- geom_types %in% c("POLYGON", "MULTIPOLYGON")
    if (!any(is_poly)) stop("No polygon features remaining.")
    sf_obj <- sf_obj[is_poly, ]
    
    sf_obj <- suppressWarnings(sf::st_cast(sf_obj, "POLYGON", warn = FALSE))
    sf_obj <- sf_obj[!sf::st_is_empty(sf_obj), ]
    if (nrow(sf_obj) == 0) stop("No polygon features remaining.")
  }
  
  sf_obj$area_ha <- as.numeric(sf::st_area(sf::st_geometry(sf_obj))) / 10000
  
  sf_obj <- sf_obj |>
    dplyr::filter(area_ha >= min_sliver_ha) |>
    dplyr::mutate(
      id_pu = dplyr::row_number(),
      area_flag = dplyr::if_else(
        area_ha >= threshold_ha, "luas terpenuhi", "luas tidak terpenuhi"
      )
    ) |>
    dplyr::select(id_pu, stat_pu, dplyr::any_of("admin"), dplyr::everything())
  
  return(sf_obj)
}

#' Validate class names in overlap results against reference tibbles
#'
#' @description
#' Compares class values in columns 3 and 4 of an sf object against allowed
#' values from reference tibbles. NA values are ignored in the validation.
#'
#' @param sf_obj An `sf` object with at least 4 non-geometry columns
#' @param tibble1 Data frame with at least 2 columns; 2nd column contains allowed classes for column 3
#' @param tibble2 Data frame with at least 2 columns; 2nd column contains allowed classes for column 4
#'
#' @return Invisibly returns a list with `mismatch_col3` and `mismatch_col4`
#'
#' @examples
#' \dontrun{
#' validate_zone_class(overlap_result, tibble_class1, tibble_class2)
#' }
#'
#' @export
validate_zone_class <- function(sf_obj, tibble1, tibble2) {
  if (!inherits(sf_obj, "sf")) stop("sf_obj must be an sf object.")
  
  n_data_cols <- ncol(sf_obj) - 1
  if (n_data_cols < 4) stop("sf_obj must have at least 4 non-geometry columns.")
  
  col3_name <- if ("RTRW" %in% names(sf_obj)) "RTRW" else names(sf_obj)[3]
  col4_name <- if ("RZWP3K" %in% names(sf_obj)) "RZWP3K" else names(sf_obj)[4]
  col3_values <- sf_obj[[col3_name]]
  col4_values <- sf_obj[[col4_name]]
  allowed1 <- unique(tibble1[[2]])
  allowed2 <- unique(tibble2[[2]])
  
  # Ignore NA values when checking mismatches
  col3_non_na <- col3_values[!is.na(col3_values)]
  col4_non_na <- col4_values[!is.na(col4_values)]
  
  mismatches3 <- unique(col3_non_na[!col3_non_na %in% allowed1])
  mismatches4 <- unique(col4_non_na[!col4_non_na %in% allowed2])
  
  cat("\n=== Zone Class Validation Report ===\n")
  if (length(mismatches3) == 0) {
    cat("✓", col3_name, " : All non-NA classes match.\n", sep = "")
  } else {
    cat("✗", col3_name, " : Mismatches:\n", sep = "")
    for (val in mismatches3) cat("    - '", val, "'\n", sep = "")
  }
  if (length(mismatches4) == 0) {
    cat("✓", col4_name, " : All non-NA classes match.\n", sep = "")
  } else {
    cat("✗", col4_name, " : Mismatches:\n", sep = "")
    for (val in mismatches4) cat("    - '", val, "'\n", sep = "")
  }
  cat("===================================\n")
  
  invisible(list(mismatch_col3 = mismatches3, mismatch_col4 = mismatches4))
}


# Indentifikasi Area Bersentuhan ------------------------------------------

#' Identify adjacent pairs between two spatial layers (RTRW and RZWP3K)
#'
#' This function finds all pairs of features that touch each other between two
#' spatial layers (RTRW and RZWP3K), creates a new layer where each
#' touching pair is represented as two separate rows (one for each source
#' feature) linked by a common mapping unit ID (id_pu), and saves the result to a
#' GeoPackage. The function also applies optional geometry simplification and
#' area filtering.
#'
#' @param rtrw An `sf` object representing the first layer (e.g., RTRW).
#'            Must be a valid `sf` object (no `st_make_valid()` is performed
#'            inside the function – assume it is already valid).
#' @param rzwp An `sf` object representing the second layer (e.g., RZWP3K).
#'            Must be a valid `sf` object.
#' @param out_gpkg Character string: file path to the output GeoPackage.
#' @param min_area_ha Numeric: minimum area in hectares for features to be
#'        considered. Features below this threshold are excluded. Default = 0.
#' @param nama_field_rtrw Character: name of the column in `rtrw` that contains
#'        the area name. Default = "RTRW".
#' @param nama_field_rzwp Character: name of the column in `rzwp` that contains
#'        the area name. Default = "RZWP3K".
#' @param simplify_geometry Logical: if `TRUE`, simplifies geometries using
#'        `st_simplify()` to reduce file size. Default = FALSE.
#' @param simplify_tolerance Numeric: tolerance (in meters) for simplification
#'        when `simplify_geometry = TRUE`. Default = 5.
#' @param batch_progress_interval Integer: show progress message every
#'        N processed pairs. Default = 250.
#' @param show_detailed_progress Logical: if `TRUE`, shows progress per RTRW
#'        feature. Default = TRUE.
#'
#' @return Invisibly returns the resulting `sf` object (the combined adjacent
#'         pairs) after writing it to `out_gpkg`. The object contains columns:
#'         `id`, `id_pu` (mapping unit ID), `RTRW`, `RZWP3K`, and
#'         `geometry`.
#'
#' @details The function performs the following steps:
#' \enumerate{
#'   \item Aligns CRS if different (projects RZWP3K to RTRW's CRS).
#'   \item Optionally simplifies geometries using `st_simplify()`.
#'   \item Calculates area in hectares and filters features below `min_area_ha`.
#'   \item Finds touching pairs using `st_touches()` with a progress bar.
#'   \item Builds a data frame where each touching pair contributes two rows
#'         (one for RTRW feature, one for RZWP3K feature) sharing the same `id_pu`.
#'   \item Combines all rows, converts to `sf`, adds an `id`, and saves to
#'         GeoPackage.
#' }
#'
#' @note The function does NOT run `st_make_valid()` on the input objects.
#'       Ensure the input `sf` objects are geometrically valid before calling
#'       this function. All console messages are printed in Indonesian.
#'
#' @examples
#' \dontrun{
#' library(sf)
#' rtrw <- st_read("path_to_rtrw.gpkg")
#' rzwp <- st_read("path_to_rzwp.gpkg")
#'
#' result <- identify_adjacent(
#'   rtrw = rtrw,
#'   rzwp = rzwp,
#'   out_gpkg = "adjacent_pairs.gpkg",
#'   min_area_ha = 0.5,
#'   nama_field_rtrw = "RTRW_NAME",
#'   simplify_geometry = TRUE,
#'   simplify_tolerance = 2
#' )
#' }
#'
#' @importFrom sf st_crs st_transform st_touches st_geometry st_as_sf st_write st_simplify st_zm st_is_longlat st_bbox
#' @importFrom dplyr bind_rows mutate select
#' @importFrom units set_units
#' @importFrom utils object.size
#' @export
identify_adjacent <- function(rtrw,
                              rzwp,
                              min_area_ha = 1,
                              nama_field_rtrw = "RTRW",
                              nama_field_rzwp = "RZWP3K",
                              batch_progress_interval = 250,
                              show_detailed_progress = TRUE,
                              m_precision = 1
) {
  # Input validation
  if (!inherits(rtrw, "sf")) stop("rtrw harus berupa objek sf")
  if (!inherits(rzwp, "sf")) stop("rzwp harus berupa objek sf")
  
  # Ensure 2D geometry (drop Z/M coordinates if present)
  rtrw <- sf::st_zm(rtrw, drop = TRUE, what = "ZM")
  rzwp <- sf::st_zm(rzwp, drop = TRUE, what = "ZM")
  
  rtrw <- rtrw %>% sf::st_make_valid()
  rzwp <- rzwp %>% sf::st_make_valid()
  
  # Ensure projected metric CRS for accurate spatial operations, precision, and buffer
  if (isTRUE(sf::st_is_longlat(rtrw))) {
    bbox <- sf::st_bbox(rtrw)
    mean_lon <- (bbox[["xmin"]] + bbox[["xmax"]]) / 2
    mean_lat <- (bbox[["ymin"]] + bbox[["ymax"]]) / 2
    utm_zone <- floor((mean_lon + 180) / 6) + 1
    epsg_metric <- if (mean_lat >= 0) 32600 + utm_zone else 32700 + utm_zone
    message("Transformasi dari CRS geografis ke UTM zone ", utm_zone, " (EPSG:", epsg_metric, ")")
    rtrw <- sf::st_transform(rtrw, epsg_metric) %>% sf::st_make_valid()
    rzwp <- sf::st_transform(rzwp, epsg_metric) %>% sf::st_make_valid()
  } else if (sf::st_crs(rtrw) != sf::st_crs(rzwp)) {
    rzwp <- sf::st_transform(rzwp, sf::st_crs(rtrw)) %>% sf::st_make_valid()
  } 
  
  # Calculate and filter based on area size
  rtrw_filter <- rtrw %>%
    dplyr::mutate(
      id_SRC  = paste0("R", dplyr::row_number()),
      area_ha = as.numeric(units::set_units(sf::st_area(geometry), "ha"))
    ) %>%
    dplyr::filter(area_ha >= min_area_ha)
  
  rzwp_filter <- rzwp %>%
    dplyr::mutate(
      id_SRC  = paste0("Z", dplyr::row_number()),
      area_ha = as.numeric(units::set_units(sf::st_area(geometry), "ha"))
    ) %>%
    dplyr::filter(area_ha >= min_area_ha)
  
  if (nrow(rtrw_filter) == 0 | nrow(rzwp_filter) == 0) {
    stop("Tidak ada pasangan yang mungkin karena salah satu layer kosong setelah filter area.")
  }
  
  # Convert n_precision (in meters) to acceptable value for sf_set_precision
  n_precision <- st_get_precision_for_meters(rtrw_filter, m_precision, silent = FALSE)
  
  # Set precision
  rtrw_fixed <- sf::st_set_precision(rtrw_filter, n_precision) |> sf::st_make_valid()
  rzwp_fixed <- sf::st_set_precision(rzwp_filter, n_precision) |> sf::st_make_valid() 
  
  # Identify touches
  message("Identifikasi area RTRW dan RZWP3K yang berdampingan.")
  pairs_idx <- sf::st_touches(rtrw_fixed, rzwp_fixed)
  total_pairs <- sum(lengths(pairs_idx))
  message("Total pasangan ditemukan: ", total_pairs)
  
  if (total_pairs == 0) {
    stop("Tidak ditemukan pasangan yang saling berdampingan antara RTRW dan RZWP3K.")
  }
  
  # Function to safely extract the class name
  safe_name <- function(row_sf, field_name) {
    if (field_name %in% names(row_sf)) {
      val <- row_sf[[field_name]][1]
      if (is.na(val) || length(val) == 0) return(NA_character_)
      val <- gsub("[^A-Za-z0-9[:space:]\\-\\(\\)]", "", as.character(val))
      val <- trimws(val)
      if (nchar(val) > 100) val <- substr(val, 1, 100)
      return(val)
    } else {
      return(NA_character_)
    }
  }
  
  # Construct pairing table
  message("Menyusun dataframe pasangan area berdampingan")
  
  df_list <- list()
  PU_counter <- 1
  pairs_processed <- 0
  features_with_pairs <- 0
  
  for (i in seq_len(nrow(rtrw_filter))) {
    idxs <- pairs_idx[[i]]
    if (length(idxs) > 0) {
      features_with_pairs <- features_with_pairs + 1
      if (show_detailed_progress && i %% 50 == 0) {
        pct_rtrw <- round(i / nrow(rtrw_filter) * 100, 1)
        message("      >> Memproses RTRW ke-", i, " dari ", nrow(rtrw_filter),
                " (", pct_rtrw, "%) - ditemukan ", length(idxs), " pasangan")
      }
      
      geom_rtrw <- sf::st_geometry(rtrw_filter[i, ])
      area_rtrw <- rtrw_filter$area_ha[i]
      
      for (j in idxs) {
        # Baris RTRW – id diambil dari id_SRC sumber
        df_list[[length(df_list) + 1]] <- data.frame(
          id = rtrw_filter$id_SRC[i],
          id_pu = PU_counter,
          RTRW = safe_name(rtrw_filter[i, ], nama_field_rtrw),
          RZWP3K = NA_character_,
          area_ha = area_rtrw, 
          geometry = geom_rtrw,
          stringsAsFactors = FALSE
        )
        
        # Baris RZWP3K – id diambil dari id_SRC sumber
        df_list[[length(df_list) + 1]] <- data.frame(
          id = rzwp_filter$id_SRC[j],
          id_pu = PU_counter,
          RTRW = NA_character_,
          RZWP3K = safe_name(rzwp_filter[j, ], nama_field_rzwp),
          area_ha = rzwp_filter$area_ha[j],
          geometry = sf::st_geometry(rzwp_filter[j, ]),
          stringsAsFactors = FALSE
        )
        
        PU_counter <- PU_counter + 1
        pairs_processed <- pairs_processed + 1
        
        # Notification for pair process progress
        if (pairs_processed %% batch_progress_interval == 0) {
          pct_complete <- round(pairs_processed / total_pairs * 100, 1)
          remaining_pairs <- total_pairs - pairs_processed
          
          message("      [PROGRESS] ", pct_complete, "% (", pairs_processed, "/",
                  total_pairs, " pasangan)")
          gc() # Free memory
        }
      }
    }
  }
  
  message("\n      - Total pasangan diproses: ", pairs_processed)
  
  # Convert dataframe to sf object
  message("Menggabungkan data frames dan mengkonversi ke objek sf.")
  combined_df <- dplyr::bind_rows(df_list)
  pu_sf <- sf::st_as_sf(combined_df, crs = sf::st_crs(rtrw_filter))
  
  pu_sf <- pu_sf %>%
    dplyr::select(id, id_pu, RTRW, RZWP3K, area_ha, geometry)
  
  return(invisible(pu_sf))
}

#' Identify multipair groups and degree in an adjacency sf object
#'
#' Assigns a `id_group` to each pair (`id_pu`) using the connected
#' components of the RTRW–RZWP3K bipartite graph, and adds the true
#' per-feature degree as `n_pairs`.
#'
#' The previous implementation picked a per-pair "center" via
#' `tie_break(id1, id2) = min(id1, id2)` whenever both endpoints had
#' degree > 1. This is not transitive: a hub connected to several
#' satellites would be fragmented into one group per satellite. Using
#' connected components makes grouping invariant to numeric id ordering.
#'
#' `id` values are expected to be layer-namespaced ("R110", "Z331").
#' If the input still carries legacy integer ids, `normalize_legacy_ids()`
#' is applied first.
#'
#' @param sf_obj An `sf` object with columns `id` and `id_pu`.
#'   Each `id_pu` must appear exactly twice (one RTRW row, one RZWP3K row).
#' @param tie_break Deprecated and ignored; kept for API compatibility.
#' @return The same `sf` object with `id_group` (integer) and `n_pairs`
#'   (integer) appended.
#' @export
identify_adjacent_group <- function(sf_obj, tie_break = NULL) {
  if (!inherits(sf_obj, "sf")) stop("sf_obj must be an sf object")
  if (!all(c("id", "id_pu") %in% names(sf_obj)))
    stop("sf_obj must have 'id' and 'id_pu' columns")
  if (!all(c("RTRW", "RZWP3K") %in% names(sf_obj)))
    stop("sf_obj must have 'RTRW' and 'RZWP3K' columns")

  sf_obj <- normalize_legacy_ids(sf_obj)

  degree <- sf_obj %>%
    dplyr::group_by(id) %>%
    dplyr::summarise(n_pairs = dplyr::n_distinct(id_pu), .groups = "drop") %>%
    sf::st_drop_geometry()
  
  edges_df <- sf_obj %>%
    sf::st_drop_geometry() %>%
    dplyr::group_by(id_pu) %>%
    dplyr::summarise(
      r = dplyr::first(id[!is.na(RTRW)]),
      z = dplyr::first(id[!is.na(RZWP3K)]),
      .groups = "drop"
    )
  
  edges_df <- edges_df[!is.na(edges_df$r) & !is.na(edges_df$z), , drop = FALSE]

  if (nrow(edges_df) == 0) {
    result <- sf_obj %>%
      dplyr::left_join(degree, by = "id") %>%
      dplyr::mutate(
        id_group = 0L,
        n_pairs  = ifelse(is.na(n_pairs), 0L, n_pairs)
      )
    return(result)
  }
  
  g <- igraph::graph_from_data_frame(
    edges_df[, c("r", "z")],
    directed = FALSE
  )
  comp_membership <- igraph::components(g)$membership

  edge_group <- data.frame(
    id_pu    = edges_df$id_pu,
    id_group = as.integer(comp_membership[as.character(edges_df$r)]),
    stringsAsFactors = FALSE
  )

  result <- sf_obj %>%
    dplyr::left_join(edge_group, by = "id_pu") %>%
    dplyr::left_join(degree,     by = "id") %>%
    dplyr::mutate(
      id_group = ifelse(is.na(id_group), 0L, id_group),
      n_pairs  = ifelse(is.na(n_pairs),  0L, n_pairs)
    )
  
  trailing <- c("id_group", "n_pairs")
  result <- result[, c(setdiff(names(result), trailing), trailing)]
  
  stopifnot(nrow(result) == nrow(sf_obj))
  return(result)
}

#' Process adjacent polygons by computing shared boundary lengths and buffer areas
#'
#' This function takes a set of paired RTRW and RZWP3K polygons (as returned by
#' `identify_adjacent()`) and calculates the length of the shared boundary between
#' each pair. It then computes a buffer area by multiplying that length by a
#' user‑supplied distance. The result is appended to the original data.
#'
#' @param pu_sf An `sf` object produced by `identify_adjacent()`. It must contain
#'   at least the columns `id`, `id_pu`, `RTRW`, `RZWP3K`, `area_ha`, and the
#'   geometry. Rows with missing `RTRW` or `RZWP3K` are treated as separate groups.
#' @param buffer_m Numeric. The buffer width in metres. The buffer area (in hectares)
#'   is computed as `(length * buffer_m) / 10000`.
#' @param m_precision Numeric. Desired geometric precision in meters for
#'   `sf::st_set_precision()`. Default = 1 (one metre grid). Increase if you
#'   encounter topological errors.
#' @param snap_tolerance Numeric. Tolerance (in metres) used to snap the RZWP3K
#'   boundary to the RTRW boundary before intersection. This helps to avoid
#'   missing shared segments due to slight misalignments. Default = 0.5.
#' @param parallel Logical. If `TRUE`, the boundary length calculations for each
#'   pair are run in parallel. Default `FALSE`.
#' @param workers Number of parallel workers (default = `future::availableCores()`).
#' @param plan_strategy The `future` plan to use: `"multisession"` (all platforms)
#'   or `"multicore"` (Unix only).
#' @param progress Logical. Show a progress bar? Default `TRUE` (only used when
#'   `parallel = TRUE`; the sequential loop prints its own progress message).
#'
#' @return An `sf` object with the same geometry and CRS as the input `pu_sf`,
#'   augmented with two new columns:
#'   \item{length}{The length of the shared boundary between the RTRW and RZWP3K
#'     polygons for each `id_pu` (in metres).}
#'   \item{area_buffer_ha}{The buffer area in hectares, calculated as
#'     `(length * buffer_m) / 10000`.}
#'   The original columns (`id`, `id_pu`, `RTRW`, `RZWP3K`, `area_ha`) are preserved.
#'
#' @details The function proceeds as follows:
#'   \enumerate{
#'     \item If the input is in a geographic CRS (longlat), it is transformed to
#'       a suitable UTM zone (based on the centroid of the bounding box) for metric
#'       calculations. Otherwise the existing CRS is used.
#'     \item The geometry is made valid with `st_make_valid()` and its precision
#'       is set using `st_set_precision()` with the converted value from
#'       `st_get_precision_for_meters()`.
#'     \item The data are split into RTRW and RZWP3K subsets (ordered by `id_pu`).
#'       An error is thrown if the numbers of rows do not match.
#'     \item Boundaries are extracted with `st_boundary()`.
#'     \item For each pair, the RZWP3K boundary is snapped to the RTRW boundary
#'       using `snap_tolerance` to handle minor gaps, then the intersection is
#'       computed. The length of the intersection (or 0 if empty) is recorded.
#'       This step can be run in parallel when `parallel = TRUE`.
#'     \item The lengths are joined back to the original `pu_sf` (preserving its
#'       original CRS) and the buffer area is calculated.
#'   }
#'
#' @note The function processes pairs sequentially by default. For large datasets,
#'   set `parallel = TRUE` to speed up the boundary intersection steps.
#'
#' @seealso [identify_adjacent()] for creating the required input object.
#'
#' @examples
#' \dontrun{
#'   adj <- identify_adjacent(rtrw, rzwp, m_precision = 1)
#'   result <- process_adjacent(adj, buffer_m = 50, m_precision = 1, parallel = TRUE)
#' }
#'
#' Internal helper to compute shared length between a pair of boundaries
#' @noRd
calc_pair_adjacent_length <- function(k, r_ids, z_ids, b_r_list, b_z_list, tol) {
  r_id <- r_ids[k]
  z_id <- z_ids[k]
  r_b <- b_r_list[[r_id]]
  z_b <- b_z_list[[z_id]]
  if (is.null(r_b) || is.null(z_b) || sf::st_is_empty(r_b) || sf::st_is_empty(z_b)) {
    return(0)
  }
  
  tryCatch({
    z_snapped <- sf::st_snap(z_b, r_b, tolerance = tol)
    shared_line <- sf::st_intersection(r_b, z_snapped)
    if (length(shared_line) == 0 || sf::st_is_empty(shared_line)) {
      return(0)
    } else {
      return(as.numeric(sf::st_length(shared_line)))
    }
  }, error = function(e) {
    0
  })
}
environment(calc_pair_adjacent_length) <- baseenv()

#' @importFrom sf st_crs st_transform st_geometry st_boundary st_intersection
#'   st_length st_make_valid st_set_precision st_snap st_is_empty st_is_longlat
#'   st_bbox
#' @importFrom dplyr filter arrange left_join mutate select
#' @importFrom furrr future_map_dbl future_map2_dbl furrr_options
#' @importFrom future plan availableCores multisession multicore
#' @export
process_adjacent <- function(pu_sf,
                             buffer_m,
                             m_precision = 1,
                             snap_tolerance = 0.5,
                             parallel = FALSE,
                             workers = NULL,
                             plan_strategy = c("multisession", "multicore"),
                             progress = TRUE) {
  
  # Input validation
  if (!inherits(pu_sf, "sf")) stop("pu_sf harus berupa objek sf")
  if (!is.numeric(buffer_m) || buffer_m <= 0) stop("buffer_m harus berupa angka positif")
  if (!is.numeric(m_precision) || m_precision <= 0) stop("m_precision harus berupa angka positif")
  if (!is.numeric(snap_tolerance) || snap_tolerance < 0) stop("snap_tolerance harus berupa angka non-negatif")
  
  plan_strategy <- match.arg(plan_strategy)
  
  # CRS handling
  if (sf::st_is_longlat(pu_sf)) {
    bbox <- sf::st_bbox(pu_sf)
    mean_lon <- (bbox[["xmin"]] + bbox[["xmax"]]) / 2
    mean_lat <- (bbox[["ymin"]] + bbox[["ymax"]]) / 2
    utm_zone <- floor((mean_lon + 180) / 6) + 1
    epsg_metric <- if (mean_lat >= 0) 32600 + utm_zone else 32700 + utm_zone
    message("Transformasi dari CRS geografis ke UTM zone ", utm_zone, " (EPSG:", epsg_metric, ")")
    pu_sf_metric <- sf::st_transform(pu_sf, epsg_metric)
  } else {
    message("Menggunakan CRS yang sudah dalam satuan meter.")
    pu_sf_metric <- pu_sf
  }
  pu_sf_metric <- sf::st_make_valid(pu_sf_metric)
  
  # Convert m_precision to appropriate precision value for st_set_precision
  n_precision <- st_get_precision_for_meters(pu_sf_metric, m_precision, silent = FALSE)
  pu_sf_metric <- sf::st_set_precision(pu_sf_metric, n_precision) |> sf::st_make_valid()
  
  # Split into RTRW and RZWP3K parts (ordered by id_pu)
  rtrw_parts <- pu_sf_metric %>% dplyr::filter(!is.na(RTRW)) %>% dplyr::arrange(id_pu)
  rzwp_parts <- pu_sf_metric %>% dplyr::filter(!is.na(RZWP3K)) %>% dplyr::arrange(id_pu)
  
  if (nrow(rtrw_parts) != nrow(rzwp_parts)) {
    stop("Jumlah baris RTRW dan RZWP3K tidak sama. Pastikan data berasal dari identify_adjacent() yang benar.")
  }
  
  # Extract boundaries for UNIQUE features only to prevent exponential memory consumption.
  # (A single large marine polygon touching many land polygons would otherwise duplicate
  # its geometry thousands of times, exceeding memory limits during parallel serialization).
  # Use vector indexing !duplicated(id) to avoid sf:::distinct.sf calling st_equals pairwise.
  unique_rtrw <- rtrw_parts[!duplicated(rtrw_parts$id), ]
  unique_rtrw_b <- sf::st_boundary(sf::st_geometry(unique_rtrw))
  names(unique_rtrw_b) <- as.character(unique_rtrw$id)
  
  unique_rzwp <- rzwp_parts[!duplicated(rzwp_parts$id), ]
  unique_rzwp_b <- sf::st_boundary(sf::st_geometry(unique_rzwp))
  names(unique_rzwp_b) <- as.character(unique_rzwp$id)
  
  pair_r_ids <- as.character(rtrw_parts$id)
  pair_z_ids <- as.character(rzwp_parts$id)
  
  # Compute lengths
  if (!parallel) {
    message("Menghitung panjang garis irisan untuk setiap pasangan (sekuensial)...")
    calculated_lengths <- vapply(
      seq_along(pair_r_ids),
      function(k) {
        calc_pair_adjacent_length(
          k = k,
          r_ids = pair_r_ids,
          z_ids = pair_z_ids,
          b_r_list = unique_rtrw_b,
          b_z_list = unique_rzwp_b,
          tol = snap_tolerance
        )
      },
      FUN.VALUE = numeric(1)
    )
  } else {
    # Parallel execution
    old_plan <- future::plan("list")
    on.exit(future::plan(old_plan), add = TRUE)
    old_max_size <- getOption("future.globals.maxSize")
    on.exit(options(future.globals.maxSize = old_max_size), add = TRUE)
    options(future.globals.maxSize = 2 * 1024^3) # 2 GiB safe limit
    
    if (is.null(workers)) workers <- future::availableCores()
    if (plan_strategy == "multisession") {
      future::plan(future::multisession, workers = workers)
    } else {
      future::plan(future::multicore, workers = workers)
    }
    
    message("Menghitung panjang garis irisan untuk setiap pasangan (paralel, ", workers, " worker)...")
    calculated_lengths <- furrr::future_map_dbl(
      .x = seq_along(pair_r_ids),
      .f = calc_pair_adjacent_length,
      r_ids = pair_r_ids,
      z_ids = pair_z_ids,
      b_r_list = unique_rtrw_b,
      b_z_list = unique_rzwp_b,
      tol = snap_tolerance,
      .progress = progress,
      .options = furrr::furrr_options(packages = "sf", seed = TRUE)
    )
  }
  
  # Join lengths back to original sf
  lengths_lookup <- data.frame(
    id_pu = rtrw_parts$id_pu,
    length = calculated_lengths,
    stringsAsFactors = FALSE
  )
  
  message("Menambahkan kolom length dan menghitung area buffer...")
  pu_sf_result <- pu_sf %>%
    dplyr::left_join(lengths_lookup, by = "id_pu") %>%
    dplyr::mutate(
      area_buffer_ha = (length * buffer_m) / 10000
    )
  
  cols_order <- c("id", "id_pu", "id_group", "RTRW", "RZWP3K", "area_ha", "length", "area_buffer_ha", "n_pairs", "geometry")
  existing_cols <- intersect(cols_order, names(pu_sf_result))
  pu_sf_result <- pu_sf_result[, existing_cols, drop = FALSE]
  
  return(pu_sf_result)
}

#' Convert meter precision to scale factor for sf::st_set_precision
#'
#' In sf::st_set_precision, coordinates are rounded as round(x * precision) / precision.
#' Hence, precision is the SCALE FACTOR (1 / grid_size), not the grid size itself.
#'
#' @param x sf object (used to determine CRS and bounding box)
#' @param m_precision Numeric: desired grid size in meters. Default = 1.
#' @param silent Logical: if FALSE, print conversion details. Default = FALSE.
#' @return Numeric: scale factor for sf::st_set_precision
st_get_precision_for_meters <- function(x, m_precision = 1, silent = FALSE) {
  if (sf::st_is_longlat(x)) {
    bbox <- sf::st_bbox(x)
    mean_lat <- mean(c(bbox["ymin"], bbox["ymax"]))
    
    meters_per_deg_lat <- 111132
    meters_per_deg_lon <- 111320 * cos(mean_lat * pi / 180)
    min_meters_per_deg <- min(meters_per_deg_lat, meters_per_deg_lon)
    
    # Scale factor for st_set_precision is 1 / grid_size_deg
    precision_scale <- min_meters_per_deg / m_precision
    grid_deg <- m_precision / min_meters_per_deg
    
    if (!silent) {
      message(sprintf(
        "CRS Geografis: 1° ≈ %.0f m → scale factor = %.2f (≈ %.8f° / %.2f m grid)",
        min_meters_per_deg, precision_scale, grid_deg, m_precision
      ))
    }
    return(precision_scale)
  } else {
    # For projected CRS (satuan meter), grid size = m_precision meters
    # Scale factor for st_set_precision is 1 / m_precision
    precision_scale <- 1 / m_precision
    if (!silent) {
      message(sprintf(
        "CRS Terproyeksi: scale factor = %.3f (satuan CRS = meter, grid = %.2f m)",
        precision_scale, m_precision
      ))
    }
    return(precision_scale)
  }
}

#' Helper: build a shape with real multi-line text.
#' create_shape() only supports one paragraph/run, so this splits `lines`
#' into separate runs joined by <a:br/> (proper line breaks).
create_multiline_shape <- function(lines,
                                   shape = "rect",
                                   name = "instructions_box",
                                   fill_color = "F5F5DC",
                                   text_color = "000000",
                                   line_color = "000000",
                                   text_align = "left",
                                   from_col = 1, from_row = 1,
                                   to_col   = 8, to_row   = 12,
                                   ...) {
  
  clean_col <- function(col) {
    col_str <- gsub("^#", "", as.character(col))
    if (length(col_str) > 1) col_str <- col_str[1]
    if (nchar(col_str) == 8 && toupper(substr(col_str, 1, 2)) == "FF") {
      col_str <- substr(col_str, 3, 8)
    }
    col_str
  }
  
  fill_hex <- clean_col(fill_color)
  text_hex <- clean_col(text_color)
  line_hex <- clean_col(line_color)
  
  align_val <- switch(tolower(text_align),
                      "left"    = "l",
                      "right"   = "r",
                      "center"  = "ctr",
                      "justify" = "just",
                      "l")
  
  escape_xml <- function(txt) {
    txt <- gsub("&", "&amp;", txt, fixed = TRUE)
    txt <- gsub("<", "&lt;",  txt, fixed = TRUE)
    txt <- gsub(">", "&gt;",  txt, fixed = TRUE)
    txt
  }
  
  p_runs <- paste(
    vapply(lines, function(line) {
      if (trimws(line) == "") {
        return(sprintf('<a:p><a:pPr algn="%s"/><a:endParaRPr sz="1100"/></a:p>', align_val))
      }
      sprintf(
        '<a:p><a:pPr algn="%s"/><a:r><a:rPr sz="1100"><a:solidFill><a:srgbClr val="%s"/></a:solidFill></a:rPr><a:t xml:space="preserve">%s</a:t></a:r></a:p>',
        align_val, text_hex, escape_xml(line)
      )
    }, NA_character_),
    collapse = ""
  )
  
  sp_str <- sprintf(
    '<xdr:sp>
      <xdr:nvSpPr>
        <xdr:cNvPr id="1" name="%s"/>
        <xdr:cNvSpPr/>
      </xdr:nvSpPr>
      <xdr:spPr>
        <a:xfrm><a:off x="0" y="0"/><a:ext cx="0" cy="0"/></a:xfrm>
        <a:prstGeom prst="%s"><a:avLst/></a:prstGeom>
        <a:solidFill><a:srgbClr val="%s"/></a:solidFill>
        <a:ln><a:solidFill><a:srgbClr val="%s"/></a:solidFill></a:ln>
      </xdr:spPr>
      <xdr:txBody>
        <a:bodyPr vertOverflow="clip" horzOverflow="clip" rtlCol="0" wrap="square"/>
        <a:lstStyle/>
        %s
      </xdr:txBody>
    </xdr:sp>',
    name, shape, fill_hex, line_hex, p_runs
  )
  
  # Columns/rows in DrawingML anchors are 0-based
  xml_str <- sprintf(
    '<xdr:wsDr xmlns:xdr="http://schemas.openxmlformats.org/drawingml/2006/spreadsheetDrawing" xmlns:a="http://schemas.openxmlformats.org/drawingml/2006/main" xmlns:r="http://schemas.openxmlformats.org/officeDocument/2006/relationships">
      <xdr:twoCellAnchor editAs="oneCell">
        <xdr:from>
          <xdr:col>%d</xdr:col>
          <xdr:colOff>0</xdr:colOff>
          <xdr:row>%d</xdr:row>
          <xdr:rowOff>0</xdr:rowOff>
        </xdr:from>
        <xdr:to>
          <xdr:col>%d</xdr:col>
          <xdr:colOff>0</xdr:colOff>
          <xdr:row>%d</xdr:row>
          <xdr:rowOff>0</xdr:rowOff>
        </xdr:to>
        %s
        <xdr:clientData/>
      </xdr:twoCellAnchor>
    </xdr:wsDr>',
    from_col, from_row, to_col, to_row, sp_str
  )
  
  openxlsx2:::read_xml(xml_str, pointer = FALSE)
}

#' Generate a Compatibility Matrix (SERASI)
#'
#' @param sf_1 `sf` object; first column used for row classes
#' @param sf_2 `sf` object; first column used for column headers
#' @param fill_value Initial value for matrix cells (default NA)
#' @param file_path Optional path to write a styled Excel file. If NULL, returns the tibble.
#'
#' @return A tibble (if file_path is NULL), or invisibly returns the workbook object.
#' @export
generate_matrix_serasi <- function(sf_1, sf_2, fill_value = NA, file_path = NULL) {
  rows <- sf_1 |> sf::st_drop_geometry() |> dplyr::distinct(dplyr::across(1)) |> dplyr::pull(1)
  cols <- sf_2 |> sf::st_drop_geometry() |> dplyr::distinct(dplyr::across(1)) |> dplyr::pull(1)
  
  mat <- matrix(fill_value, nrow = length(rows), ncol = length(cols))
  colnames(mat) <- cols
  
  matrix_tibble <- tibble::as_tibble(mat) |>
    tibble::add_column(RTRW_RZWP3K = rows, .before = 1)
  
  if (is.null(file_path)) {
    return(matrix_tibble)
  }
  
  if (!requireNamespace("openxlsx2", quietly = TRUE)) {
    stop("Package 'openxlsx2' is required but not installed.")
  }
  require(openxlsx2)
  
  wb <- wb_workbook()$add_worksheet(sheet = "Matriks SERASI")
  wb$add_data(x = matrix_tibble, col_names = TRUE, row_names = FALSE)
  
  nrows <- nrow(matrix_tibble) + 1
  ncols <- ncol(matrix_tibble)
  
  header_dims    <- paste0("A1:", int2col(ncols), "1")
  first_col_dims <- paste0("A1:A", nrows)
  
  black <- wb_color(hex = "FF000000")
  white <- wb_color(hex = "FFFFFFFF")
  
  # Header row
  wb$
    add_fill(dims = header_dims, color = wb_color(hex = "FF1F4E79"))$
    add_font(dims = header_dims, color = white, size = 11, bold = TRUE)$
    add_border(dims = header_dims,
               top_border = "thin", top_color = black,
               bottom_border = "thin", bottom_color = black,
               left_border = "thin", left_color = black,
               right_border = "thin", right_color = black,
               inner_vgrid = "thin", inner_vcolor = black)$
    add_cell_style(dims = header_dims, horizontal = "center", vertical = "center", wrap_text = TRUE)
  
  # First column
  wb$
    add_fill(dims = first_col_dims, color = wb_color(hex = "FF1F4E79"))$
    add_font(dims = first_col_dims, color = white, size = 11, bold = TRUE)$
    add_border(dims = first_col_dims,
               top_border = "thin", top_color = black,
               bottom_border = "thin", bottom_color = black,
               left_border = "thin", left_color = black,
               right_border = "thin", right_color = black,
               inner_hgrid = "thin", inner_hcolor = black)$
    add_cell_style(dims = first_col_dims, horizontal = "center", vertical = "center", wrap_text = TRUE)
  
  # Matrix body 
  if (nrows >= 2 && ncols >= 2) {
    body_dims <- paste0(int2col(2), "2:", int2col(ncols), nrows)
    wb$
      add_fill(dims = body_dims, color = wb_color(hex = "FFF5F5DC"))$
      add_border(dims = body_dims,
                 top_border = "thin", top_color = black,
                 bottom_border = "thin", bottom_color = black,
                 left_border = "thin", left_color = black,
                 right_border = "thin", right_color = black,
                 inner_hgrid = "thin", inner_hcolor = black,
                 inner_vgrid = "thin", inner_vcolor = black)$
      add_cell_style(dims = body_dims, horizontal = "center", vertical = "center", wrap_text = TRUE)
  }
  
  wb$freeze_pane(first_row = TRUE, first_col = TRUE)  
  wb$set_col_widths(cols = 1, width = 30)
  if (ncols >= 2) wb$set_col_widths(cols = 2:ncols, width = 25)
  
  # instruction box
  instr_row <- nrows + 4
  
  instr_lines <- c(
    "Template matriks PADU-KE ini menyatakan tingkat keterpaduan penggunaan lahan dan lautan dalam bentang darat-laut",
    "",
    "Instruksi Pengisian:",
    "1. Matriks hanya boleh diisi dengan nilai numerik 0, 1, 2, dan 3",
    "2. Pengisian nilai disesuaikan dengan hubungan pasangan jenis penutup lahan, dengan deskripsi sebagai berikut:",
    "    3 = Konektivitas alami tinggi",
    "    2 = Bisa berdampingan dengan pengaturan",
    "    1 = Kurang cocok/risiko",
    "    0 = Tidak cocok/terlarang",
    "3. Tidak diperkenankan mengubah header kolom dan baris serta mengisi cell di luar matriks"
  )
  
  # Convert to 0-based DrawingML anchor coordinates
  shape_xml <- create_multiline_shape(
    instr_lines,
    shape      = "rect",
    name       = "instructions_box",
    fill_color = "FFF5F5DC",
    text_color = "FF000000",
    line_color = "FF000000",
    text_align = "left",
    from_col   = 1,
    from_row   = instr_row - 1,
    to_col     = max(ncols, 6) - 1,
    to_row     = instr_row + 10 - 1
  )
  
  # Position the box from column B down
  instr_dims <- paste0("B", instr_row, ":", int2col(max(ncols, 6)), instr_row + 10)
  wb$add_drawing(dims = instr_dims, xml = shape_xml)
  
  wb$save(file_path, overwrite = TRUE)
  
  invisible(wb)
}

# Perhitungan Indeks PADU-KE ----------------------------------------------

#' Merge numeric compatibility values from lookup table
#'
#' @description
#' Joins compatibility values to sf object using columns 3 and 4 as keys.
#' If an `id_pu` column exists and each group has exactly one non‑missing
#' RTRW and one non‑missing RZWP3K, the function pairs them before lookup.
#'
#' @param sf_obj `sf` object with at least 4 non-geometry columns; columns 3 and 4 used as keys
#' @param lookup_table Data frame with 3 columns: RTRW class, RZWP3K class, numeric value
#' @param default_compat Numeric value for missing combinations (default NA_real_)
#'
#' @return Original `sf` object with added `idx_serasi` column
#'
#' @examples
#' \dontrun{
#' compat_long <- load_validate_matrix_table("matrix.xlsx")
#' result <- merge_attributes_to_map(overlap_sf, compat_long)
#' }
#'
#' @export
merge_attributes_to_map <- function(sf_obj, lookup_table, default_compat = NA_real_) {
  if (!inherits(sf_obj, "sf")) stop("sf_obj must be an sf object.")
  if (ncol(sf_obj) - 1 < 4) stop("sf_obj needs at least 4 non-geometry columns.")
  if (!is.data.frame(lookup_table)) stop("lookup_table must be a data frame.")
  if (ncol(lookup_table) < 3) stop("lookup_table needs at least 3 columns.")
  if (!is.numeric(lookup_table[[3]])) stop("Third column of lookup_table must be numeric.")
  if (!is.numeric(default_compat)) stop("default_compat must be numeric.")
  sf_col_names <- names(sf_obj)
  rtrw_col <- sf_col_names[sf_col_names == "RTRW"]
  rzpw_col <- sf_col_names[sf_col_names == "RZWP3K"]
  
  if ("id_pu" %in% sf_col_names) {
    sf_non_geo <- sf::st_drop_geometry(sf_obj)
    id_vals <- unique(sf_non_geo$id_pu)
    
    # check if every id_pu group has exactly one non‑NA in RTRW and one in RZWP3K
    is_paired <- TRUE
    for (pid in id_vals) {
      sub <- sf_non_geo[sf_non_geo$id_pu == pid, ]
      n_rtrw <- sum(!is.na(sub[[rtrw_col]]))
      n_rzpw <- sum(!is.na(sub[[rzpw_col]]))
      if (n_rtrw != 1 || n_rzpw != 1) {
        is_paired <- FALSE
        break
      }
    }
    
    if (is_paired) {
      # pre‑compute lookup keys and compatibility vector
      lookup_keys <- paste(lookup_table[[1]], lookup_table[[2]], sep = "||")
      compat_vec <- lookup_table[[3]]
      names(compat_vec) <- lookup_keys
      
      # build compatibility value per id_pu
      compat_by_id <- data.frame(id_pu = id_vals, compat = NA_real_)
      for (i in seq_along(id_vals)) {
        pid <- id_vals[i]
        sub <- sf_non_geo[sf_non_geo$id_pu == pid, ]
        rtrw_val <- sub[[rtrw_col]][!is.na(sub[[rtrw_col]])][1]
        rzpw_val <- sub[[rzpw_col]][!is.na(sub[[rzpw_col]])][1]
        key <- paste(rtrw_val, rzpw_val, sep = "||")
        compat <- compat_vec[key]
        if (is.na(compat)) compat <- default_compat
        compat_by_id$compat[i] <- compat
      }
      
      # assign the compatibility to all rows with matching id_pu
      sf_obj$idx_serasi <- compat_by_id$compat[match(sf_obj$id_pu, compat_by_id$id_pu)]
      return(sf_obj)
    }
  }
  
  sf_keys <- sf::st_drop_geometry(sf_obj)[, c(rtrw_col, rzpw_col)]
  sf_keys$key <- paste(sf_keys[[1]], sf_keys[[2]], sep = "||")
  lookup_keys <- paste(lookup_table[[1]], lookup_table[[2]], sep = "||")
  compat_vec <- lookup_table[[3]]
  names(compat_vec) <- lookup_keys
  matched_compat <- compat_vec[sf_keys$key]
  matched_compat[is.na(matched_compat)] <- default_compat
  sf_obj$idx_serasi <- matched_compat
  
  return(sf_obj)
}

#' Assign Area Function Classification to Spatial Units
#'
#' @description
#' Classifies spatial planning units (`id_pu`) with a statutory area function (`fungsi`)
#' based on the priority designations of their intersecting or adjacent RTRW and
#' RZWP3K zones.
#' 
#' Priority values are defined as:
#' \itemize{
#'   \item \code{1}: Lindung (Conservation / Ecological Protection)
#'   \item \code{0}: Budidaya (Cultivation / Productive / Economic)
#' }
#'
#' The resulting classification in the \code{fungsi} column is:
#' \itemize{
#'   \item \code{"lindung"}: Both RTRW and RZWP3K have \code{Prioritas == 1}.
#'   \item \code{"budidaya"}: Both RTRW and RZWP3K have \code{Prioritas == 0}.
#'   \item \code{"campuran"}: One zone has \code{Prioritas == 1} and the other has \code{Prioritas == 0}.
#'   \item \code{NA_character_}: One or both zones cannot be matched or have missing priority.
#' }
#'
#' Handles both single-row (overlap) and paired-row (adjacent) data structures,
#' as well as plain data frames.
#'
#' @param sf_obj An \code{sf} object or \code{data.frame} containing RTRW and RZWP3K zone designations.
#' @param rtrw_prioritas A \code{data.frame} containing RTRW zone names and numeric \code{Prioritas} column.
#' @param rzwp3k_prioritas A \code{data.frame} containing RZWP3K zone names and numeric \code{Prioritas} column.
#'
#' @return The original \code{sf_obj} with an added character column \code{fungsi}.
#'
#' @examples
#' \dontrun{
#' rtrw_prio <- data.frame(RTRW = c("Hutan Lindung", "Kawasan Industri"), Prioritas = c(1, 0))
#' rzwp_prio <- data.frame(RZWP3K = c("Zona Konservasi", "Zona Pelabuhan"), Prioritas = c(1, 0))
#' result <- assign_area_function(overlap_sf, rtrw_prio, rzwp_prio)
#' }
#'
#' @export
assign_area_function <- function(sf_obj, rtrw_prioritas, rzwp3k_prioritas) {
  if (!is.data.frame(sf_obj)) {
    stop("sf_obj must be an sf object or data frame.")
  }
  if (!is.data.frame(rtrw_prioritas) || !is.data.frame(rzwp3k_prioritas)) {
    stop("rtrw_prioritas and rzwp3k_prioritas must be data frames.")
  }

  # Helper to extract zone -> priority lookup vector from a reference table
  extract_prio_map <- function(tbl, default_pat, tbl_name) {
    if (ncol(tbl) < 2) {
      stop(sprintf("%s reference table must have at least 2 columns.", tbl_name))
    }
    cols <- names(tbl)
    
    # 1. Locate priority column
    prio_col_idx <- grep("^prioritas$", cols, ignore.case = TRUE)
    if (length(prio_col_idx) == 0) {
      prio_col_idx <- grep("prioritas|priority", cols, ignore.case = TRUE)
    }
    if (length(prio_col_idx) == 0) {
      if (ncol(tbl) >= 3 && is.numeric(tbl[[3]])) {
        prio_col_idx <- 3
      } else {
        stop(sprintf("%s reference table must contain a 'Prioritas' column.", tbl_name))
      }
    } else {
      prio_col_idx <- prio_col_idx[1]
    }
    
    # 2. Locate zone name column
    zone_col_idx <- grep(paste0("^", default_pat, "$"), cols, ignore.case = TRUE)
    if (length(zone_col_idx) == 0) {
      candidates <- grep(default_pat, cols, ignore.case = TRUE)
      candidates <- setdiff(candidates, prio_col_idx)
      non_code <- candidates[!grepl("^(kode|id|no[._])", cols[candidates], ignore.case = TRUE)]
      if (length(non_code) > 0) zone_col_idx <- non_code else zone_col_idx <- candidates
    }
    if (length(zone_col_idx) == 0) {
      candidates <- grep("pola|zona|subzona|class|nama|name", cols, ignore.case = TRUE)
      candidates <- setdiff(candidates, prio_col_idx)
      non_code <- candidates[!grepl("^(kode|id|no[._])", cols[candidates], ignore.case = TRUE)]
      if (length(non_code) > 0) zone_col_idx <- non_code else zone_col_idx <- candidates
    }
    if (length(zone_col_idx) == 0) {
      zone_col_idx <- if (ncol(tbl) >= 2 && prio_col_idx != 2) 2 else 1
    } else {
      zone_col_idx <- zone_col_idx[1]
    }
    
    zones <- trimws(as.character(tbl[[zone_col_idx]]))
    raw_prio <- tbl[[prio_col_idx]]
    
    char_prio <- tolower(trimws(as.character(raw_prio)))
    num_prio <- suppressWarnings(as.numeric(char_prio))
    need_mapping <- is.na(num_prio) & !is.na(char_prio) & nzchar(char_prio)
    if (any(need_mapping)) {
      char_map <- ifelse(grepl("^lindung", char_prio), 1,
                  ifelse(grepl("^budidaya", char_prio), 0, NA_real_))
      num_prio[need_mapping] <- char_map[need_mapping]
    }
    
    invalid_prio <- !is.na(num_prio) & !(num_prio %in% c(0, 1))
    if (any(invalid_prio)) {
      warning(sprintf(
        "%s reference table contains priority values outside {0, 1}. They will be treated as NA.",
        tbl_name
      ))
      num_prio[invalid_prio] <- NA_real_
    }
    
    valid <- !is.na(zones) & nzchar(zones)
    zones <- zones[valid]
    num_prio <- num_prio[valid]
    
    dup_zones <- zones[duplicated(zones)]
    if (length(dup_zones) > 0) {
      conflicts <- vapply(unique(dup_zones), function(z) {
        z_prios <- unique(stats::na.omit(num_prio[zones == z]))
        length(z_prios) > 1
      }, logical(1))
      if (any(conflicts)) {
        conflict_names <- names(conflicts)[conflicts]
        warning(sprintf(
          "%s reference table contains duplicate entries with conflicting priorities for: %s. Using first occurrence.",
          tbl_name, paste(conflict_names, collapse = ", ")
        ))
      }
    }
    
    unique_mask <- !duplicated(zones)
    zones <- zones[unique_mask]
    num_prio <- num_prio[unique_mask]
    
    stats::setNames(num_prio, zones)
  }

  rtrw_prio_map <- extract_prio_map(rtrw_prioritas, "rtrw", "RTRW")
  rzwp_prio_map <- extract_prio_map(rzwp3k_prioritas, "rzwp3k", "RZWP3K")

  # Helper: lookup priority with case-insensitive fallback
  lookup_prio <- function(vals, prio_map) {
    if (length(vals) == 0) return(numeric(0))
    res <- unname(prio_map[vals])
    na_idx <- which(is.na(res) & !is.na(vals) & nzchar(vals))
    if (length(na_idx) > 0 && length(prio_map) > 0) {
      lower_names <- tolower(names(prio_map))
      unique_lower <- !duplicated(lower_names)
      lower_map <- stats::setNames(unname(prio_map)[unique_lower], lower_names[unique_lower])
      res[na_idx] <- unname(lower_map[tolower(vals[na_idx])])
    }
    res
  }

  # Classify pair of numeric priorities
  classify_pr_pz <- function(pr, pz) {
    res <- rep(NA_character_, length(pr))
    lindung_mask <- !is.na(pr) & !is.na(pz) & pr == 1 & pz == 1
    budidaya_mask <- !is.na(pr) & !is.na(pz) & pr == 0 & pz == 0
    campuran_mask <- !is.na(pr) & !is.na(pz) & (
      (pr == 1 & pz == 0) | (pr == 0 & pz == 1)
    )
    res[lindung_mask] <- "Lindung"
    res[budidaya_mask] <- "Budidaya"
    res[campuran_mask] <- "Campuran"
    res
  }

  # If empty input
  if (nrow(sf_obj) == 0) {
    sf_obj$fungsi <- character(0)
    return(sf_obj)
  }

  # Locate RTRW and RZWP3K columns in sf_obj
  sf_cols <- names(sf_obj)
  rtrw_idx <- which(toupper(sf_cols) == "RTRW")
  if (length(rtrw_idx) == 0) rtrw_idx <- grep("^(rtrw|pola|pola[._]ruang)$", sf_cols, ignore.case = TRUE)
  if (length(rtrw_idx) == 0) rtrw_idx <- grep("rtrw|pola", sf_cols, ignore.case = TRUE)
  
  rzwp_idx <- which(toupper(sf_cols) %in% c("RZWP3K", "RZWP"))
  if (length(rzwp_idx) == 0) rzwp_idx <- grep("^(rzwp|rzwp3k|zona|subzona)$", sf_cols, ignore.case = TRUE)
  if (length(rzwp_idx) == 0) rzwp_idx <- grep("rzwp|zona", sf_cols, ignore.case = TRUE)

  if (length(rtrw_idx) == 0 || length(rzwp_idx) == 0) {
    geom_col <- if (inherits(sf_obj, "sf")) attr(sf_obj, "sf_column") else NULL
    data_cols <- setdiff(sf_cols, geom_col)
    if (length(data_cols) >= 4) {
      if (length(rtrw_idx) == 0) rtrw_col <- data_cols[3] else rtrw_col <- sf_cols[rtrw_idx[1]]
      if (length(rzwp_idx) == 0) rzwp_col <- data_cols[4] else rzwp_col <- sf_cols[rzwp_idx[1]]
    } else {
      stop("sf_obj must contain 'RTRW' and 'RZWP3K' columns.")
    }
  } else {
    rtrw_col <- sf_cols[rtrw_idx[1]]
    rzwp_col <- sf_cols[rzwp_idx[1]]
  }

  # Check if data has paired adjacent structure:
  # Requires id_pu column, duplicate id_pu values, AND complementary NA structure
  # where RTRW is present on some rows while RZWP3K is NA, and vice versa.
  has_id_pu <- "id_pu" %in% sf_cols
  is_paired_adjacent <- FALSE
  if (has_id_pu && any(duplicated(sf_obj$id_pu[!is.na(sf_obj$id_pu)]))) {
    r_has_val <- !is.na(sf_obj[[rtrw_col]]) & nzchar(trimws(as.character(sf_obj[[rtrw_col]])))
    z_has_val <- !is.na(sf_obj[[rzwp_col]]) & nzchar(trimws(as.character(sf_obj[[rzwp_col]])))
    if (any(r_has_val & !z_has_val) && any(!r_has_val & z_has_val)) {
      is_paired_adjacent <- TRUE
    }
  }

  if (is_paired_adjacent) {
    sf_non_geo <- if (inherits(sf_obj, "sf")) sf::st_drop_geometry(sf_obj) else sf_obj
    valid_id_mask <- !is.na(sf_non_geo$id_pu)
    sub_df <- sf_non_geo[valid_id_mask, , drop = FALSE]

    r_rows <- sub_df[!is.na(sub_df[[rtrw_col]]) & nzchar(trimws(as.character(sub_df[[rtrw_col]]))), , drop = FALSE]
    z_rows <- sub_df[!is.na(sub_df[[rzwp_col]]) & nzchar(trimws(as.character(sub_df[[rzwp_col]]))), , drop = FALSE]

    # Check for conflicting zone classes within same id_pu
    dup_r_ids <- r_rows$id_pu[duplicated(r_rows$id_pu)]
    if (length(dup_r_ids) > 0) {
      conflicts_r <- vapply(unique(dup_r_ids), function(pid) {
        length(unique(r_rows[[rtrw_col]][r_rows$id_pu == pid])) > 1
      }, logical(1))
      if (any(conflicts_r)) {
        warning("assign_area_function: Conflicting RTRW zone classes detected within the same id_pu in adjacent data. Using first occurrence.")
      }
    }

    dup_z_ids <- z_rows$id_pu[duplicated(z_rows$id_pu)]
    if (length(dup_z_ids) > 0) {
      conflicts_z <- vapply(unique(dup_z_ids), function(pid) {
        length(unique(z_rows[[rzwp_col]][z_rows$id_pu == pid])) > 1
      }, logical(1))
      if (any(conflicts_z)) {
        warning("assign_area_function: Conflicting RZWP3K zone classes detected within the same id_pu in adjacent data. Using first occurrence.")
      }
    }

    # First occurrence per id_pu
    r_first <- r_rows[!duplicated(r_rows$id_pu), , drop = FALSE]
    z_first <- z_rows[!duplicated(z_rows$id_pu), , drop = FALSE]

    r_map_by_id <- stats::setNames(trimws(as.character(r_first[[rtrw_col]])), as.character(r_first$id_pu))
    z_map_by_id <- stats::setNames(trimws(as.character(z_first[[rzwp_col]])), as.character(z_first$id_pu))

    id_str <- as.character(sf_obj$id_pu)
    pu_rtrw <- unname(r_map_by_id[id_str])
    pu_rzwp <- unname(z_map_by_id[id_str])

    pr <- lookup_prio(pu_rtrw, rtrw_prio_map)
    pz <- lookup_prio(pu_rzwp, rzwp_prio_map)

    # Check unmatched among unique pairs
    all_unique_ids <- unique(sf_obj$id_pu[valid_id_mask])
    all_u_str <- as.character(all_unique_ids)
    u_rtrw <- unname(r_map_by_id[all_u_str])
    u_rzwp <- unname(z_map_by_id[all_u_str])
    u_pr <- lookup_prio(u_rtrw, rtrw_prio_map)
    u_pz <- lookup_prio(u_rzwp, rzwp_prio_map)

    unmatched_r <- sum(!is.na(u_rtrw) & nzchar(u_rtrw) & is.na(u_pr))
    unmatched_z <- sum(!is.na(u_rzwp) & nzchar(u_rzwp) & is.na(u_pz))
    if (unmatched_r > 0 || unmatched_z > 0) {
      warning(sprintf(
        "assign_area_function: %d RTRW and %d RZWP3K zone(s) could not be matched in priority tables. 'fungsi' set to NA for those units.",
        unmatched_r, unmatched_z
      ))
    }

    res_fungsi <- classify_pr_pz(pr, pz)
    res_fungsi[!valid_id_mask] <- NA_character_
    sf_obj$fungsi <- res_fungsi
  } else {
    r_vals <- trimws(as.character(sf_obj[[rtrw_col]]))
    z_vals <- trimws(as.character(sf_obj[[rzwp_col]]))

    pr <- lookup_prio(r_vals, rtrw_prio_map)
    pz <- lookup_prio(z_vals, rzwp_prio_map)

    unmatched_r <- sum(!is.na(r_vals) & nzchar(r_vals) & is.na(pr))
    unmatched_z <- sum(!is.na(z_vals) & nzchar(z_vals) & is.na(pz))
    if (unmatched_r > 0 || unmatched_z > 0) {
      warning(sprintf(
        "assign_area_function: %d RTRW and %d RZWP3K zone(s) could not be matched in priority tables. 'fungsi' set to NA for those units.",
        unmatched_r, unmatched_z
      ))
    }

    sf_obj$fungsi <- classify_pr_pz(pr, pz)
  }

  return(sf_obj)
}

#' Generate a square self-combination matrix from a class table
#'
#' @description
#' Creates a square matrix where both rows and columns are labelled with
#' unique class names from the second column of input table. If `file_path`
#' is supplied, writes a styled Excel workbook with instructions and
#' diagonal values set to 3.
#'
#' @param tbl Data frame with at least 2 columns; second column contains class names
#' @param fill_value Value to fill matrix cells (default NA)
#' @param file_path Optional path to write a styled Excel file. If NULL, returns the tibble.
#'
#' @return A tibble (if file_path is NULL), or invisibly returns the workbook object.
#'
#' @examples
#' \dontrun{
#' class_table <- tibble::tribble(
#'   ~id, ~class_name,
#'   1,   "Hutan Lindung",
#'   2,   "Kawasan Permukiman"
#' )
#' mat <- generate_matrix_padu_ke(class_table)
#' generate_matrix_padu_ke(class_table, file_path = "padu_ke.xlsx")
#' }
#'
#' @importFrom dplyr mutate
#' @importFrom tibble as_tibble
#' @importFrom openxlsx2 wb_workbook wb_color wb_add_data wb_add_fill wb_add_font
#'   wb_add_border wb_add_cell_style wb_freeze_pane wb_set_col_widths wb_add_drawing
#' @export
generate_matrix_padu_ke <- function(tbl, fill_value = NA, file_path = NULL) {
  if (!is.data.frame(tbl)) stop("Input 'tbl' must be a data frame.")
  if (ncol(tbl) < 2) stop("Input must have at least two columns.")
  
  class_col <- tbl[[2]]
  if (is.factor(class_col)) class_col <- as.character(class_col)
  classes <- unique(class_col[!is.na(class_col)])
  if (length(classes) == 0) stop("No valid class names found.")
  
  n <- length(classes)
  mat <- matrix(fill_value, nrow = n, ncol = n)
  colnames(mat) <- classes
  rownames(mat) <- classes
  
  # Set diagonal to 3
  diag(mat) <- 3
  
  result <- tibble::as_tibble(mat) |>
    dplyr::mutate(class = rownames(mat), .before = 1)
  
  if (is.null(file_path)) {
    return(result)
  }
  
  # write styled Excel 
  if (!requireNamespace("openxlsx2", quietly = TRUE)) {
    stop("Package 'openxlsx2' is required but not installed.")
  }
  require(openxlsx2)
  
  wb <- wb_workbook()$add_worksheet(sheet = "Matriks PADU-KE")
  wb$add_data(x = result, col_names = TRUE, row_names = FALSE)
  
  nrows <- nrow(result) + 1   # +1 for header
  ncols <- ncol(result)
  
  header_dims    <- paste0("A1:", int2col(ncols), "1")
  first_col_dims <- paste0("A1:A", nrows)
  
  black <- wb_color(hex = "FF000000")
  white <- wb_color(hex = "FFFFFFFF")
  
  # Header row (all columns)
  wb$
    add_fill(dims = header_dims, color = wb_color(hex = "FF1F4E79"))$
    add_font(dims = header_dims, color = white, size = 11, bold = TRUE)$
    add_border(dims = header_dims,
               top_border = "thin", top_color = black,
               bottom_border = "thin", bottom_color = black,
               left_border = "thin", left_color = black,
               right_border = "thin", right_color = black,
               inner_vgrid = "thin", inner_vcolor = black)$
    add_cell_style(dims = header_dims, horizontal = "center", vertical = "center", wrap_text = TRUE)
  
  # First column (including header cell)
  wb$
    add_fill(dims = first_col_dims, color = wb_color(hex = "FF1F4E79"))$
    add_font(dims = first_col_dims, color = white, size = 11, bold = TRUE)$
    add_border(dims = first_col_dims,
               top_border = "thin", top_color = black,
               bottom_border = "thin", bottom_color = black,
               left_border = "thin", left_color = black,
               right_border = "thin", right_color = black,
               inner_hgrid = "thin", inner_hcolor = black)$
    add_cell_style(dims = first_col_dims, horizontal = "center", vertical = "center", wrap_text = TRUE)
  
  # Matrix body (from B2 to bottom-right)
  if (nrows >= 2 && ncols >= 2) {
    
    body_dims <- paste0(int2col(2), "2:", int2col(ncols), nrows)
    
    wb$
      add_fill(dims = body_dims, color = wb_color(hex = "FFF5F5DC"))$
      add_border(
        dims = body_dims,
        top_border = "thin", top_color = black,
        bottom_border = "thin", bottom_color = black,
        left_border = "thin", left_color = black,
        right_border = "thin", right_color = black,
        inner_hgrid = "thin", inner_hcolor = black,
        inner_vgrid = "thin", inner_vcolor = black
      )$
      add_cell_style(
        dims = body_dims,
        horizontal = "center",
        vertical = "center",
        wrap_text = TRUE
      )
    
    dark_gray <- wb_color(hex = "FF595959")
    
    for (i in seq_len(n)) {
      if (i < n) {
        for (j in (i + 1):n) {
          
          # +1 because column A is the class column
          excel_col <- j + 1
          
          # +1 because row 1 is the header
          excel_row <- i + 1
          
          cell <- paste0(int2col(excel_col), excel_row)
          
          wb$
            add_fill(
              dims = cell,
              color = dark_gray
            )$
            add_font(
              dims = cell,
              color = white,
              bold = TRUE
            )
        }
      }
    }
  }
  
  wb$freeze_pane(first_row = TRUE, first_col = TRUE)  
  wb$set_col_widths(cols = 1, width = 30)
  if (ncols >= 2) wb$set_col_widths(cols = 2:ncols, width = 25)
  
  # instruction box
  instr_row <- nrows + 4
  
  instr_lines <- c(
    "Template matriks PADU-KE ini menyatakan tingkat keterpaduan penggunaan lahan dan lautan dalam bentang darat-laut",
    "",
    "Instruksi Pengisian:",
    "1. Matriks hanya boleh diisi dengan nilai numerik 0, 1, 2, dan 3",
    "2. Pengisian nilai disesuaikan dengan hubungan pasangan jenis penutup lahan, dengan deskripsi sebagai berikut:",
    "    3 = Konektivitas alami tinggi",
    "    2 = Bisa berdampingan dengan pengaturan",
    "    1 = Kurang cocok/risiko",
    "    0 = Tidak cocok/terlarang",
    "3. Tidak diperkenankan mengubah header kolom dan baris serta mengisi cell di luar matriks"
  )
  
  shape_xml <- create_multiline_shape(
    instr_lines,
    shape      = "rect",
    name       = "instructions_box",
    fill_color = "FFF5F5DC",
    text_color = "FF000000",
    line_color = "FF000000",
    text_align = "left",
    from_col   = 1,
    from_row   = instr_row - 1,
    to_col     = max(ncols, 6) - 1,
    to_row     = instr_row + 10 - 1
  )
  
  instr_dims <- paste0("B", instr_row, ":", int2col(max(ncols, 6)), instr_row + 10)
  wb$add_drawing(dims = instr_dims, xml = shape_xml)
  wb$save(file_path, overwrite = TRUE)
  
  invisible(wb)
}

#' Calculate LULC adjacency matrix by administrative unit
#'
#' @description
#' For raster LULC: pairwise edge counts between cells (4-directional rook's case).
#' For vector LULC: pairwise counts of touching polygons (queen's case).
#'
#' @details
#' **Parallel processing**  
#' Set `parallel = TRUE` to run the administrative‑unit loop in parallel.
#' The function temporarily sets a `future::multisession` plan (by default) with the
#' number of workers given by `workers` (default = all available cores). The previous
#' plan is restored on exit. If `parallel = FALSE`, the function uses whatever plan
#' is currently active (sequential if none was set).
#'
#' @param lulc Categorical `SpatRaster` or `sf` polygon object
#' @param admin_vector `sf` object with administrative boundaries
#' @param id_col Column name in `admin_vector` with unique identifiers
#' @param class_col For vector LULC only: column name with LULC class codes
#' @param parallel Logical. If `TRUE`, enable parallel processing.
#' @param workers Number of parallel workers (default = `future::availableCores()`).
#' @param plan_strategy The `future` plan to use: `"multisession"` (all platforms) or `"multicore"` (Unix only, lighter).
#' @param progress Logical. Show a progress bar? Default `TRUE`.
#'
#' @return `data.frame` with columns: `id_pu`, `Class_A`, `Class_B`, `Edge_Count`, `percentage`
#'
#' @examples
#' \dontrun{
#' # Raster LULC
#' lulc_rast <- rast("landcover.tif")
#' admin <- st_read("units.shp")
#' 
#' # Sequential (default)
#' res1 <- calculate_lulc_adjacency(lulc_rast, admin, id_col = "id")
#' 
#' # Parallel with 4 workers
#' res1 <- calculate_lulc_adjacency(lulc_rast, admin, id_col = "id",
#'                                  parallel = TRUE, workers = 4)
#'
#' # Vector LULC
#' lulc_sf <- st_read("lulc_polygons.gpkg")
#' res2 <- calculate_lulc_adjacency(lulc_sf, admin, id_col = "id",
#'                                  class_col = "PL2024_ID", parallel = TRUE)
#' }
#'
#' @importFrom furrr future_map_dfr furrr_options
#' @importFrom future plan availableCores multisession multicore
#' @export
calculate_lulc_adjacency <- function(lulc,
                                     admin_vector,
                                     id_col = "id_pu",
                                     class_col = NULL,
                                     parallel = FALSE,
                                     workers = NULL,
                                     plan_strategy = c("multisession", "multicore"),
                                     progress = TRUE) {
  UseMethod("calculate_lulc_adjacency")
}

#' @export
calculate_lulc_adjacency.SpatRaster <- function(lulc,
                                                admin_vector,
                                                id_col = "id_pu",
                                                class_col = NULL,
                                                parallel = FALSE,
                                                workers = NULL,
                                                plan_strategy = c("multisession", "multicore"),
                                                progress = TRUE) {
  plan_strategy <- match.arg(plan_strategy)
  
  if (inherits(admin_vector, "SpatVector")) {
    admin_sf <- sf::st_as_sf(admin_vector)
  } else if (inherits(admin_vector, "sf")) {
    admin_sf <- admin_vector
  } else {
    stop("admin_vector must be an sf or SpatVector object.")
  }
  
  if (!id_col %in% names(admin_sf)) stop("Column '", id_col, "' not found.")
  if (terra::crs(lulc) != sf::st_crs(admin_sf)$wkt) {
    message("CRS mismatch. Reprojecting admin_vector...")
    admin_sf <- sf::st_transform(admin_sf, terra::crs(lulc))
  }
  
  admin_vect <- terra::vect(admin_sf)
  admin_list <- split(admin_vect, f = id_col)
  
  if (parallel) {
    old_plan <- future::plan("list")
    on.exit(future::plan(old_plan), add = TRUE)
    if (is.null(workers)) workers <- future::availableCores()
    if (plan_strategy == "multisession") {
      future::plan(future::multisession, workers = workers)
    } else {
      future::plan(future::multicore, workers = workers)
    }
  }
  
  output_df <- furrr::future_map_dfr(
    admin_list,
    function(poly) {
      cropped <- terra::crop(lulc, poly, mask = TRUE, touches = FALSE)
      adj <- landscapemetrics::get_adjacencies(cropped, neighbourhood = 4, what = "triangle")
      adj_matrix <- adj[[1]]
      if (is.null(adj_matrix) || length(adj_matrix) == 0) return(NULL)
      
      adj_df <- as.data.frame(as.table(adj_matrix)) |>
        dplyr::rename(Class_A = Var1, Class_B = Var2, Edge_Count = Freq) |>
        dplyr::filter(!is.na(Edge_Count), Edge_Count > 0)
      
      if (nrow(adj_df) == 0) return(NULL)
      
      total_adj <- sum(adj_df$Edge_Count, na.rm = TRUE)
      adj_df |>
        dplyr::mutate(
          id_pu = as.character(terra::values(poly)[[id_col]][1]),
          percentage = (Edge_Count / total_adj) * 100
        )
    },
    .progress = progress,
    .options = furrr::furrr_options(
      packages = c("terra", "sf", "landscapemetrics", "dplyr")
    )
  )
  
  if (is.null(output_df) || nrow(output_df) == 0) {
    warning("No adjacency data found.")
    return(data.frame())
  }
  
  return(output_df[, c("id_pu", "Class_A", "Class_B", "Edge_Count", "percentage")])
}

#' @export
calculate_lulc_adjacency.sf <- function(lulc,
                                        admin_vector,
                                        id_col = "id_pu",
                                        class_col = NULL,
                                        parallel = FALSE,
                                        workers = NULL,
                                        plan_strategy = c("multisession", "multicore"),
                                        progress = TRUE) {
  plan_strategy <- match.arg(plan_strategy)
  
  if (is.null(class_col)) stop("For vector LULC, provide 'class_col' argument.")
  if (!inherits(lulc, "sf")) stop("lulc must be an sf object.")
  if (!class_col %in% names(lulc)) stop("Column '", class_col, "' not found in lulc.")
  
  geom_types <- sf::st_geometry_type(lulc)
  if (!any(geom_types %in% c("POLYGON", "MULTIPOLYGON"))) {
    stop("LULC must contain polygon geometries.")
  }
  
  if (inherits(admin_vector, "SpatVector")) {
    admin_sf <- sf::st_as_sf(admin_vector)
  } else if (inherits(admin_vector, "sf")) {
    admin_sf <- admin_vector
  } else {
    stop("admin_vector must be an sf or SpatVector object.")
  }
  
  if (!id_col %in% names(admin_sf)) stop("Column '", id_col, "' not found.")
  
  message("Cleaning LULC geometries...")
  if (!all(sf::st_is_valid(lulc))) {
    lulc <- sf::st_make_valid(lulc) |> sf::st_buffer(dist = 0)
    if (any(sf::st_geometry_type(lulc) == "GEOMETRYCOLLECTION")) {
      lulc <- suppressWarnings(sf::st_collection_extract(lulc, "POLYGON", warn = FALSE))
    }
  }
  
  if (sf::st_crs(lulc) != sf::st_crs(admin_sf)) {
    message("Reprojecting admin_vector to match LULC CRS...")
    admin_sf <- sf::st_transform(admin_sf, sf::st_crs(lulc))
  }
  
  admin_ids <- unique(admin_sf[[id_col]])
  
  safe_extract_polygons <- function(x) {
    if (is.null(x) || nrow(x) == 0) return(NULL)
    if (any(sf::st_geometry_type(x) == "GEOMETRYCOLLECTION")) {
      x <- suppressWarnings(sf::st_collection_extract(x, "POLYGON", warn = FALSE))
    }
    if (is.null(x) || nrow(x) == 0) return(NULL)
    x <- x[sf::st_geometry_type(x) %in% c("POLYGON", "MULTIPOLYGON"), ]
    if (nrow(x) == 0) return(NULL)
    x <- x[!sf::st_is_empty(x), ]
    if (nrow(x) == 0) return(NULL)
    x
  }
  
  if (parallel) {
    old_plan <- future::plan("list")
    on.exit(future::plan(old_plan), add = TRUE)
    if (is.null(workers)) workers <- future::availableCores()
    if (plan_strategy == "multisession") {
      future::plan(future::multisession, workers = workers)
    } else {
      future::plan(future::multicore, workers = workers)
    }
  }
  
  results <- furrr::future_map(
    admin_ids,
    function(uid) {
      poly <- admin_sf[admin_sf[[id_col]] == uid, ]
      
      zero_row <- function(uid) {
        data.frame(
          id_pu = as.character(uid),
          Class_A = NA_character_,
          Class_B = NA_character_,
          Edge_Count = 0,
          percentage = 0,
          stringsAsFactors = FALSE
        )
      }
      
      lulc_clip <- tryCatch(
        sf::st_intersection(lulc, poly),
        error = function(e) {
          warning("Admin unit ", uid, " error: ", e$message)
          return(NULL)
        }
      )
      if (is.null(lulc_clip) || nrow(lulc_clip) == 0) {
        return(list(success = zero_row(uid)))
      }
      
      # Extract polygon parts first to prevent st_make_valid on GEOMETRYCOLLECTION
      lulc_clip <- safe_extract_polygons(lulc_clip)
      if (is.null(lulc_clip) || nrow(lulc_clip) == 0) {
        return(list(success = zero_row(uid)))
      }
      
      if (!all(sf::st_is_valid(lulc_clip))) {
        lulc_clip <- sf::st_make_valid(lulc_clip) |> sf::st_buffer(dist = 0)
        lulc_clip <- safe_extract_polygons(lulc_clip)
        if (is.null(lulc_clip) || nrow(lulc_clip) == 0) {
          return(list(success = zero_row(uid)))
        }
      }
      
      lulc_clip$class_code <- as.character(lulc_clip[[class_col]])
      
      s2_was_on <- sf::sf_use_s2()
      if (s2_was_on) sf::sf_use_s2(FALSE)
      
      touches_list <- tryCatch(
        sf::st_touches(lulc_clip, lulc_clip),
        error = function(e) {
          warning("Admin unit ", uid, " touches error: ", e$message)
          return(NULL)
        }
      )
      
      if (s2_was_on) sf::sf_use_s2(TRUE)
      
      if (is.null(touches_list)) {
        return(list(success = zero_row(uid)))
      }
      
      pair_counts <- data.frame()
      n <- nrow(lulc_clip)
      for (i in seq_len(n)) {
        if (length(touches_list[[i]]) == 0) next
        class_i <- lulc_clip$class_code[i]
        for (j in touches_list[[i]]) {
          if (i >= j) next
          class_j <- lulc_clip$class_code[j]
          pair <- sort(c(class_i, class_j))
          pair_counts <- rbind(pair_counts, data.frame(
            Class_A = pair[1], Class_B = pair[2], stringsAsFactors = FALSE
          ))
        }
      }
      
      if (nrow(pair_counts) == 0) {
        return(list(success = zero_row(uid)))
      }
      
      adj_df <- pair_counts |>
        dplyr::group_by(Class_A, Class_B) |>
        dplyr::summarise(Edge_Count = dplyr::n(), .groups = "drop")
      
      total_adj <- sum(adj_df$Edge_Count)
      adj_df <- adj_df |>
        dplyr::mutate(
          id_pu = as.character(uid),
          percentage = (Edge_Count / total_adj) * 100
        )
      
      return(list(success = adj_df[, c("id_pu", "Class_A", "Class_B", "Edge_Count", "percentage")]))
    },
    .progress = progress,
    .options = furrr::furrr_options(packages = c("sf", "dplyr"))
  )
  
  success_list <- purrr::map(results, "success")
  output_df <- dplyr::bind_rows(success_list)
  
  return(output_df)
}

#' Calculate PADU-KE index and return both index table and map-ready data
#'
#' @description
#' Preprocesses LULC adjacency and index matrices, computes the PADU-KE index
#' for each administrative unit, and merges it with a base map.
#'
#' @param matriks_padu_ke Data frame with columns: `class1`, `class2`, `adj_index`.
#'   Contains raw class names/IDs and the adjacency index for each pair.
#' @param lulc_ref List or data frame with two elements: first element contains
#'   numeric class IDs, second element contains corresponding class names.
#'   Used to map class names to IDs.
#' @param lulc_adjacencies Data frame with columns: `id_pu`, `Class_A`, `Class_B`,
#'   `Edge_Count`, `percentage`. Edge counts and percentages per LULC pair.
#' @param idx_serasi_map Data frame containing at least an `id_pu` column.
#'   This is the base map (e.g., filtered overlap area) to which the index will be joined.
#' @param normalize Logical; if `TRUE`, scales the index to a 0–1 range.
#'   Default is `TRUE`.
#'
#' @return A list with two components:
#'   \item{idx_padu_ke}{Data frame with columns `id_pu`, `idx_padu_ke_abs`
#'     and (if `normalize = TRUE`) `idx_padu_ke`.}
#'   \item{idx_padu_ke_map}{Data frame formed by left-joining `idx_serasi_map`
#'     with `idx_padu_ke` on `id_pu`.}
#'
#' @examples
#' \dontrun{
#' result <- calculate_padu_ke(matriks_padu_ke, lulc_ref, lulc_adjacencies, idx_serasi_map)
#' padu_ke_table <- result$idx_padu_ke
#' padu_ke_map    <- result$idx_padu_ke_map
#' }
#'
#' @importFrom dplyr left_join mutate filter group_by summarise
#' @export
calculate_padu_ke <- function(matriks_padu_ke, lulc_ref, lulc_adjacencies,
                              idx_serasi_map, normalize = TRUE) {
  
  # Convert class names to IDs in matriks_padu_ke 
  # lulc_ref is assumed to be a list where element 1 = IDs, element 2 = names
  matriks_padu_ke_id <- matriks_padu_ke %>%
    transmute(
      class_id1 = lulc_ref[[1]][match(.data$class1, lulc_ref[[2]])],
      class_id2 = lulc_ref[[1]][match(.data$class2, lulc_ref[[2]])],
      adj_index = .data$idx_padu_ke
    )
  # names(matriks_padu_ke_id) <- c("class_id1", "class_id2", "adj_index")
  
  lulc_adjacencies <- lulc_adjacencies %>%
    mutate(
      Class_A = as.integer(as.character(Class_A)),
      Class_B = as.integer(as.character(Class_B))
    )
  
  # Compute PADU-KE index 
  required_adj <- c("id_pu", "Class_A", "Class_B", "percentage")
  required_idx <- c("class_id1", "class_id2", "adj_index")
  
  missing_adj <- setdiff(required_adj, names(lulc_adjacencies))
  missing_idx <- setdiff(required_idx, names(matriks_padu_ke_id))
  
  if (length(missing_adj) > 0) {
    stop("lulc_adjacencies missing: ", paste(missing_adj, collapse = ", "))
  }
  if (length(missing_idx) > 0) {
    stop("matriks_padu_ke missing required columns: ", paste(missing_idx, collapse = ", "))
  }
  
  df <- lulc_adjacencies %>%
    left_join(matriks_padu_ke_id,
              by = c("Class_A" = "class_id1", "Class_B" = "class_id2"))
  
  unmatched <- sum(is.na(df$adj_index))
  if (unmatched > 0) warning(unmatched, " class pair(s) missing adj_index.")
  
  idx_padu_ke <- df %>%
    filter(!is.na(adj_index)) %>%
    mutate(weighted = percentage * adj_index) %>%
    group_by(id_pu) %>%
    summarise(abs_idx_padu_ke = sum(weighted, na.rm = TRUE), .groups = "drop")
  
  if (normalize) {
    max_val <- max(matriks_padu_ke_id$adj_index, na.rm = TRUE)
    idx_padu_ke <- idx_padu_ke %>%
      mutate(idx_padu_ke = abs_idx_padu_ke / (max_val * 100))
  }
  
  # Merge with base map to create idx_padu_ke_map
  idx_padu_ke_map <- idx_serasi_map %>%
    mutate(id_pu = as.character(id_pu)) %>%
    left_join(idx_padu_ke, by = "id_pu")
  
  list(idx_padu_ke = idx_padu_ke, idx_padu_ke_map = idx_padu_ke_map)
}

# Perhitungan Indeks PADU-HS ----------------------------------------------

#' Calculate Euclidean distance from vector features to a set of planning units
#'
#' This function computes a Euclidean distance raster for a given set of source
#' vector features (`vector_obj`) within a planning unit area (`pu`). The source
#' features are first clipped to the planning unit boundary, then a distance
#' raster is generated at a specified resolution and masked to the planning units.
#'
#' @param vector_obj An `sf` object (points, lines, or polygons) representing the
#'   source features from which distances are calculated.
#' @param pu An `sf` object defining the planning unit area (polygon). The raster
#'   extent and mask are based on this object.
#' @param resolution Numeric. The resolution of the output distance raster
#'   (map units, default = 100). Higher values produce coarser rasters.
#'
#' @return A `SpatRaster` object (from the `terra` package) where each cell value
#'   is the Euclidean distance to the nearest source feature. Cells outside the
#'   planning unit area are `NA`.
#'
#' @details
#' The function performs the following steps:
#' \enumerate{
#'   \item Validates that both inputs are `sf` objects and harmonises their CRS
#'         (reprojecting `vector_obj` to the CRS of `pu` if needed).
#'   \item Clips `vector_obj` by `pu` using `sf::st_intersection()` and removes
#'         empty geometries.
#'   \item Creates a raster template from the bounding box of `pu` at the
#'         specified resolution.
#'   \item Computes Euclidean distance from each raster cell to the nearest
#'         source geometry using `terra::distance()`.
#'   \item Masks the distance raster to the exact outline of `pu`.
#' }
#'
#' @note
#' The function stops with an error if no part of `vector_obj` overlaps `pu`
#' after clipping. Both input objects are repaired with `sf::st_make_valid()`
#' to avoid geometry issues.
#'
#' @examples
#' \dontrun{
#' library(sf)
#' library(terra)
#'
#' # Example source points
#' pts <- st_as_sf(data.frame(x = c(10, 20), y = c(15, 25)), coords = c("x", "y"))
#' st_crs(pts) <- 4326
#'
#' # Example planning unit (a simple polygon)
#' pu_poly <- st_as_sf(data.frame(x = c(0, 30, 30, 0), y = c(0, 0, 30, 30)),
#'                     coords = c("x", "y"), dim = "XY", crs = 4326) |>
#'            st_bbox() |> st_as_sfc()
#'
#' # Compute distance raster at 1 unit resolution
#' dist_rast <- calculate_euclidean_dist(pts, pu_poly, resolution = 1)
#' plot(dist_rast)
#' }
#'
#' @importFrom sf st_make_valid st_crs st_transform st_intersection st_is_empty st_bbox
#' @importFrom terra rast vect distance mask
#' @export
calculate_euclidean_dist <- function(vector_obj, pu, resolution = 100, clip_to_pu = TRUE) {
  # Input validation
  if (!inherits(vector_obj, "sf")) stop("vector_obj must be an sf object")
  if (!inherits(pu, "sf")) stop("pu must be an sf object")
  
  vector_obj <- sf::st_make_valid(vector_obj)
  pu <- sf::st_make_valid(pu)
  
  # Harmonise CRS
  if (!identical(sf::st_crs(vector_obj), sf::st_crs(pu))) {
    message("Reprojecting vector_obj to CRS of pu")
    vector_obj <- sf::st_transform(vector_obj, sf::st_crs(pu))
  }
  
  # Optionally clip vector_obj to pu extent; fall back to full vector if
  # intersection yields nothing (e.g. estuaries that border but don't overlap).
  if (clip_to_pu) {
    vector_clipped <- tryCatch(
      {
        clipped <- sf::st_intersection(vector_obj, pu)
        clipped <- handle_geom_collection(clipped)
        clipped <- clipped[!sf::st_is_empty(clipped), ]
        clipped
      },
      error = function(e) sf::st_sf(geometry = sf::st_sfc(crs = sf::st_crs(pu)))
    )
    
    # Fall back to unclipped vector if intersection is empty
    if (nrow(vector_clipped) == 0) {
      message("Intersection with pu yielded no features; using full vector_obj extent for distance calculation.")
      vector_clipped <- vector_obj
    }
  } else {
    vector_clipped <- vector_obj
  }
  
  # Create raster template from pu bounding box
  bb <- sf::st_bbox(pu)
  r_template <- terra::rast(
    xmin = bb["xmin"], xmax = bb["xmax"],
    ymin = bb["ymin"], ymax = bb["ymax"],
    resolution = resolution,
    crs = sf::st_crs(pu)$wkt
  )
  
  # Calculate euclidean distance
  source_vect <- terra::vect(vector_clipped)
  dist_raster <- terra::distance(r_template, source_vect)
  
  # Mask to pu
  pu_vect <- terra::vect(pu)
  dist_raster <- terra::mask(dist_raster, pu_vect)
  
  return(dist_raster)
}

#' Extract raster values to sf polygons using exact extraction
#'
#' Extracts raster values for each polygon in an sf object using exactextractr,
#' which computes area-weighted means for polygons. The function handles CRS
#' mismatches by reprojecting the polygons to the raster's CRS and allows
#' filling missing values with a user-specified constant.
#'
#' @param pu An sf object (typically planning units or polygons) for which to extract raster values.
#' @param rast A SpatRaster object (from the \code{terra} package) or a RasterLayer.
#' @param id_col Character string naming the column in \code{pu} that uniquely identifies each feature.
#'        Currently not used in the function but reserved for future compatibility.
#' @param new_col Optional character string for the name of the new column in the output sf object.
#'        If \code{NULL} (default), the name is generated as \code{"{raster_layer_name}_weighted_mean"}.
#' @param na.rm Logical. Should missing values (NA) be removed before computing the weighted mean?
#'        Passed to \code{exactextractr::exact_extract} (default is \code{TRUE}).
#' @param fill_na Value to use for polygons where extraction results in \code{NA}. Default is \code{0}.
#'
#' @return The input sf object \code{pu} with an additional column (named \code{new_col})
#'         containing the area-weighted mean raster values for each polygon.
#'
#' @details
#' The function first checks if the CRS of \code{pu} matches that of \code{rast}. If not,
#' it reprojects the polygons to the raster's CRS. It then uses
#' \code{exactextractr::exact_extract} with \code{fun = "mean"} to compute the
#' area-weighted mean of raster values for each polygon. This method is more
#' accurate than using \code{terra::extract} because it accounts for partial
#' overlap of raster cells with polygon boundaries.
#'
#' The \code{id_col} parameter is included for API consistency with related
#' functions but is not currently used. Missing values (NAs) in the extracted
#' results are replaced with \code{fill_na}.
#'
#' @importFrom sf st_crs st_transform
#' @importFrom exactextractr exact_extract
#'
#' @examples
#' \dontrun{
#' library(sf)
#' library(terra)
#' library(exactextractr)
#'
#' # Create example raster
#' r <- rast(nrows = 10, ncols = 10, xmin = 0, xmax = 10, ymin = 0, ymax = 10)
#' values(r) <- runif(100)
#'
#' # Create example polygon
#' pol <- st_sfc(st_polygon(list(cbind(c(2,5,5,2,2), c(2,2,5,5,2)))))
#' pu <- st_sf(id = 1, geometry = pol)
#'
#' # Extract weighted mean
#' result <- extract_raster_to_sf(pu, r, id_col = "id", new_col = "mean_val")
#' print(result)
#' }
#'
#' @export
extract_raster_to_sf <- function(pu, rast, id_col, new_col = NULL, na.rm = TRUE, fill_na = 0) {
  
  # Input validation
  if (is.null(new_col)) {
    new_col <- paste0(names(rast)[1], "_weighted_mean")
  }
  
  if (sf::st_crs(pu) != sf::st_crs(rast)) {
    message("Reprojecting polygons to match raster CRS...")
    pu <- sf::st_transform(pu, sf::st_crs(rast))
  }
  
  # Extraction using weighted mean
  results <- exactextractr::exact_extract(
    rast, 
    pu, 
    fun = "mean", 
    progress = TRUE
  )
  
  # Assign and Fill NAs
  pu[[new_col]] <- results
  pu[[new_col]][is.na(pu[[new_col]])] <- fill_na
  
  return(pu)
}

#' Calculate PADU-HS Index from River Buffer Qualification and Qualified TSS
#'
#' @description
#' Computes the PADU-HS (Hydrology and Sedimentation) index for each Planning Unit
#' in three sequential steps:
#' \enumerate{
#'   \item \strong{River Buffer Qualification (`river_index`)}: Buffers `river_vect`
#'     by `buffer_radius` meters in a metric CRS. Planning Units intersecting the
#'     buffer receive `river_index = 1`; non-overlapping units receive `NA_real_`.
#'   \item \strong{Qualified-Only TSS Extraction & Normalization (`tss_mean`, `tss_index`)}:
#'     Extracts area-weighted mean TSS (`tss_mean`, `fill_na = NA_real_`) exclusively
#'     for Planning Units with `river_index == 1`. Computes `min_tss` and `max_tss`
#'     strictly from Qualified Planning Units (non-`NA` `tss_mean`) and applies
#'     inverted min-max normalization `(max_tss - tss_mean) / (max_tss - min_tss)`
#'     clamped to `[0, 1]`. When `max_tss == min_tss`, evaluates `tss_mean` against
#'     `tss_good_threshold` via `clamp(1 - tss_mean / (2 * tss_good_threshold), 0, 1)`.
#'   \item \strong{Final Index (`idx_padu_hs`)}: Computes `(river_index + tss_index) / 2`
#'     in `[0.5, 1.0]` for Qualified Planning Units and propagates `NA_real_` otherwise.
#' }
#'
#' @param idx_serasi_map `sf` polygon data frame containing Planning Units with an
#'   identifier column and defined CRS.
#' @param river_vect `sf` object containing linear (`LINESTRING`/`MULTILINESTRING`)
#'   or polygonal (`POLYGON`/`MULTIPOLYGON`) river geometries with a defined CRS.
#' @param tss_rast `SpatRaster` or `RasterLayer` of Total Suspended Solids (TSS, mg/L)
#'   values with a defined CRS.
#' @param id_col Character. Name of the unique identifier column in `idx_serasi_map`.
#'   Default is `"id_pu"`.
#' @param buffer_radius Numeric. River buffer distance in meters. Must be finite and
#'   positive. Default is `5000`.
#' @param tss_good_threshold Numeric. Water-clarity benchmark in mg/L used when all
#'   Qualified Planning Units share the same `tss_mean`. Must be finite and positive.
#'   Default is `20`.
#'
#' @return A list with two components:
#'   \item{idx_padu_hs_map}{An `sf` object preserving `idx_serasi_map`'s original
#'     geometry, CRS, and row order, with `river_index`, `tss_mean`, `tss_index`,
#'     and `idx_padu_hs` columns.}
#'   \item{idx_padu_hs}{A tibble without geometry containing the same attribute columns.}
#'
#' @examples
#' \dontrun{
#' result <- calculate_padu_hs(idx_serasi_map, river_vect, tss_rast, buffer_radius = 5000)
#' hs_map <- result$idx_padu_hs_map
#' hs_tbl <- result$idx_padu_hs
#' }
#'
#' @importFrom sf st_crs st_transform st_zm st_is_empty st_geometry_type st_is_valid
#'   st_make_valid st_buffer st_intersects st_geometry st_union st_centroid
#'   st_coordinates st_is_longlat st_drop_geometry
#' @importFrom terra rast crs
#' @importFrom tibble as_tibble
#' @export
calculate_padu_hs <- function(idx_serasi_map,
                              river_vect,
                              tss_rast,
                              id_col = "id_pu",
                              buffer_radius = 5000,
                              tss_good_threshold = 20) {
  .validate_padu_pu_sf(idx_serasi_map, id_col = id_col)
  pu_geom_types <- unique(as.character(sf::st_geometry_type(idx_serasi_map, by_geometry = TRUE)))
  if (!all(pu_geom_types %in% c("POLYGON", "MULTIPOLYGON"))) {
    stop("idx_serasi_map must contain POLYGON or MULTIPOLYGON geometries")
  }

  if (missing(river_vect) || is.null(river_vect) || !inherits(river_vect, "sf")) {
    stop("river_vect must be an sf object")
  }
  if (nrow(river_vect) == 0) {
    stop("river_vect must contain at least one feature")
  }
  if (is.na(sf::st_crs(river_vect))) {
    stop("river_vect must have a defined CRS")
  }

  .validate_raster_input(tss_rast, "tss_rast")
  .validate_positive_scalar(buffer_radius, "buffer_radius")
  .validate_positive_scalar(tss_good_threshold, "tss_good_threshold")

  tss_rast <- .ensure_single_layer_raster(tss_rast)
  if (!inherits(tss_rast, "SpatRaster")) {
    tss_rast <- terra::rast(tss_rast)
  }
  tss_crs <- terra::crs(tss_rast)
  if (is.na(tss_crs) || !nzchar(trimws(tss_crs))) {
    stop("tss_rast must have a defined CRS")
  }

  river_work <- sf::st_zm(river_vect, drop = TRUE, what = "ZM")
  river_work <- river_work[!sf::st_is_empty(river_work), , drop = FALSE]
  if (nrow(river_work) == 0) {
    stop("river_vect contains only empty geometries")
  }

  geom_types <- unique(as.character(sf::st_geometry_type(river_work, by_geometry = TRUE)))
  allowed_river_types <- c("LINESTRING", "MULTILINESTRING", "POLYGON", "MULTIPOLYGON")
  if (!all(geom_types %in% allowed_river_types)) {
    stop("river_vect must contain linear (LINESTRING/MULTILINESTRING) or polygonal (POLYGON/MULTIPOLYGON) geometries")
  }

  invalid_river <- !sf::st_is_valid(river_work)
  if (any(invalid_river, na.rm = TRUE)) {
    river_work <- sf::st_make_valid(river_work)
  }

  pu_work <- idx_serasi_map[, id_col, drop = FALSE]
  invalid_pu <- !sf::st_is_valid(pu_work)
  if (any(invalid_pu, na.rm = TRUE)) {
    pu_work <- sf::st_make_valid(pu_work)
  }

  # Harmonize river_vect to Planning Units CRS, then ensure metric CRS for meter buffering
  if (sf::st_crs(river_work) != sf::st_crs(pu_work)) {
    river_work <- sf::st_transform(river_work, sf::st_crs(pu_work))
  }

  if (isTRUE(sf::st_is_longlat(pu_work))) {
    union_geom <- suppressWarnings(sf::st_union(sf::st_geometry(pu_work)))
    centroid <- suppressWarnings(sf::st_centroid(union_geom))
    coords <- sf::st_coordinates(centroid)
    lon <- coords[1, "X"]
    lat <- coords[1, "Y"]
    utm_zone <- ((floor((lon + 180) / 6)) %% 60) + 1
    epsg_metric <- as.integer(if (lat >= 0) 32600 + utm_zone else 32700 + utm_zone)
    pu_metric <- sf::st_transform(pu_work, epsg_metric)
    river_metric <- sf::st_transform(river_work, epsg_metric)
  } else {
    pu_metric <- pu_work
    river_metric <- river_work
  }

  # Step 1: River Buffer Qualification (always interpret buffer_radius in meters)
  buf_dist <- if (!is.null(sf::st_crs(river_metric)$ud_unit)) {
    units::set_units(as.numeric(buffer_radius), "m")
  } else {
    as.numeric(buffer_radius)
  }
  river_buf <- sf::st_buffer(sf::st_geometry(river_metric), dist = buf_dist)
  hits <- lengths(sf::st_intersects(pu_metric, river_buf)) > 0

  n_pu <- nrow(idx_serasi_map)
  river_index <- ifelse(hits, 1.0, NA_real_)
  tss_mean    <- rep(NA_real_, n_pu)
  tss_index   <- rep(NA_real_, n_pu)
  idx_padu_hs <- rep(NA_real_, n_pu)

  qualified_idx <- which(hits)
  if (length(qualified_idx) == 0) {
    warning("No planning units intersect the river buffer; returning NA for all PADU-HS outputs.")
  } else {
    # Step 2: Qualified-only TSS extraction & inverted normalization
    pu_qualified <- pu_work[qualified_idx, , drop = FALSE]
    tss_extracted <- extract_raster_to_sf(
      pu      = pu_qualified,
      rast    = tss_rast,
      id_col  = id_col,
      new_col = "tss_mean",
      na.rm   = TRUE,
      fill_na = NA_real_
    )
    tss_mean[qualified_idx] <- as.numeric(tss_extracted$tss_mean)

    valid_mask <- hits & is.finite(tss_mean)
    if (!any(valid_mask)) {
      warning("All TSS values among river-qualified planning units are NA; tss_index and idx_padu_hs will be NA.")
    } else {
      min_tss <- min(tss_mean[valid_mask])
      max_tss <- max(tss_mean[valid_mask])

      if (max_tss == min_tss) {
        tss_index[valid_mask] <- pmax(
          0,
          pmin(1, 1 - tss_mean[valid_mask] / (2 * as.numeric(tss_good_threshold)))
        )
      } else {
        tss_index[valid_mask] <- pmax(
          0,
          pmin(1, (max_tss - tss_mean[valid_mask]) / (max_tss - min_tss))
        )
      }

      # Step 3: Final PADU-HS index
      idx_padu_hs[valid_mask] <- (river_index[valid_mask] + tss_index[valid_mask]) / 2
    }
  }

  idx_padu_hs_map <- idx_serasi_map
  idx_padu_hs_map$river_index <- as.numeric(river_index)
  idx_padu_hs_map$tss_mean    <- as.numeric(tss_mean)
  idx_padu_hs_map$tss_index   <- as.numeric(tss_index)
  idx_padu_hs_map$idx_padu_hs <- as.numeric(idx_padu_hs)

  idx_padu_hs_tbl <- tibble::as_tibble(
    idx_padu_hs_map %>% sf::st_drop_geometry()
  )

  list(
    idx_padu_hs_map = idx_padu_hs_map,
    idx_padu_hs     = idx_padu_hs_tbl
  )
}

# Shared PADU Validation & Normalization Helpers --------------------------

.validate_padu_pu_sf <- function(idx_serasi_map, id_col = "id_pu") {
  if (!inherits(idx_serasi_map, "sf")) {
    stop("idx_serasi_map must be an sf object")
  }
  if (nrow(idx_serasi_map) == 0) {
    stop("idx_serasi_map must contain at least one feature")
  }
  if (!id_col %in% names(idx_serasi_map)) {
    stop(sprintf("Column '%s' not found in idx_serasi_map", id_col))
  }
  if (any(duplicated(idx_serasi_map[[id_col]]))) {
    stop(sprintf("Column '%s' in idx_serasi_map contains duplicate values", id_col))
  }
  if (is.na(sf::st_crs(idx_serasi_map))) {
    stop("idx_serasi_map must have a defined CRS")
  }
  if (any(sf::st_is_empty(idx_serasi_map))) {
    stop("idx_serasi_map contains empty geometries")
  }
  invisible(TRUE)
}

.validate_raster_input <- function(rast, arg_name) {
  if (missing(rast) || is.null(rast) ||
      !inherits(rast, c("SpatRaster", "RasterLayer", "RasterBrick", "RasterStack"))) {
    stop(sprintf("%s must be a SpatRaster or RasterLayer object", arg_name))
  }
  invisible(TRUE)
}

.validate_positive_scalar <- function(val, arg_name) {
  if (!is.numeric(val) || length(val) != 1 || is.na(val) || !is.finite(val) || val <= 0) {
    stop(sprintf("%s must be a positive number", arg_name))
  }
  invisible(TRUE)
}

.ensure_single_layer_raster <- function(r) {
  if (inherits(r, "SpatRaster") && terra::nlyr(r) > 1) {
    return(r[[1]])
  } else if (inherits(r, c("RasterStack", "RasterBrick"))) {
    return(r[[1]])
  }
  r
}

.calc_min_max_norm <- function(x, constant_val = 0) {
  valid <- x[is.finite(x)]
  if (length(valid) == 0) {
    return(rep(NA_real_, length(x)))
  }
  min_val <- min(valid)
  max_val <- max(valid)
  if (max_val == min_val) {
    out <- rep(constant_val, length(x))
    out[!is.finite(x)] <- NA_real_
    return(out)
  }
  norm_val <- (x - min_val) / (max_val - min_val)
  norm_val <- pmax(0, pmin(1, norm_val))
  norm_val[!is.finite(x)] <- NA_real_
  norm_val
}

.clean_nonneg_zero <- function(x) {
  dplyr::if_else(is.na(x), 0, pmax(x, 0))
}

# Perhitungan Indeks PADU-AKS ---------------------------------------------

#' Calculate PADU-AKS Index from Supporting Infrastructure Accessibility
#'
#' @description
#' Computes the PADU-AKS (Aksesibilitas Sosial-Ekonomi) index for planning units
#' from bounded linear accessibility scores across one or more supporting
#' socio-economic infrastructure distance layers.
#'
#' @param idx_serasi_map `sf` data frame containing planning units with an identifier column.
#' @param facilities Non-empty list of facility definitions. Each element must be a list with:
#'   \itemize{
#'     \item \code{name}: Character identifier for the facility.
#'     \item \code{dist_rast}: \code{SpatRaster} or `RasterLayer` of Euclidean distances in meters.
#'     \item \code{max_dist}: Numeric maximum threshold in meters (default `5000` if omitted).
#'   }
#' @param id_col Character. Identifier column name in \code{idx_serasi_map}. Default is \code{"id_pu"}.
#' @param fill_na Numeric or NA. Value used to fill NA cells during raster extraction. Default is \code{NA}.
#' @param keep_intermediates Logical. If \code{TRUE} (default), normalized facility
#'   accessibility scores (\code{acc_*}) are retained alongside raw mean distances
#'   (\code{dist_*}) and \code{idx_padu_aks}. If \code{FALSE}, \code{acc_*} columns are removed.
#'
#' @return A list containing:
#'   \item{idx_padu_aks_map}{\code{sf} object containing spatial geometry and all calculated indicators.}
#'   \item{idx_padu_aks_table}{\code{tibble} containing the attribute table without spatial geometry.}
#'   \item{idx_padu_aks}{\code{tibble} alias identical to \code{idx_padu_aks_table}.}
#'
#' @importFrom dplyr select mutate left_join case_when
#' @importFrom sf st_drop_geometry st_crs st_transform
#' @importFrom tibble as_tibble
#' @export
calculate_padu_aks <- function(idx_serasi_map,
                              facilities,
                              id_col = "id_pu",
                              fill_na = NA,
                              keep_intermediates = TRUE) {
  .validate_padu_pu_sf(idx_serasi_map, id_col = id_col)

  if (missing(facilities) || is.null(facilities)) {
    stop("facilities must contain at least one facility definition")
  }
  if (!is.list(facilities)) {
    stop("facilities must be a list")
  }
  if (length(facilities) == 0) {
    stop("facilities must contain at least one facility definition")
  }

  # Helper for facility name sanitization with collision deduplication
  sanitize_fac_name <- function(name, idx = 1, existing_names = character(0)) {
    if (is.null(name) || length(name) != 1 || is.na(name) || !nzchar(trimws(as.character(name)))) {
      base <- paste0("facility_", idx)
    } else {
      s <- tolower(trimws(as.character(name)))
      s <- gsub("[^a-z0-9]+", "_", s)
      s <- gsub("^_+|_+$", "", s)
      base <- if (nzchar(s)) s else paste0("facility_", idx)
    }
    candidate <- base
    k <- 2
    while (candidate %in% existing_names) {
      candidate <- paste0(base, "_", k)
      k <- k + 1
    }
    candidate
  }

  res_sf <- idx_serasi_map
  acc_cols <- character(0)
  seen_names <- character(0)

  for (i in seq_along(facilities)) {
    fac <- facilities[[i]]
    if (!is.list(fac)) {
      stop(sprintf("Facility at index %d must be a list", i))
    }
    raw_name <- if (!is.null(fac$name) && length(fac$name) == 1 && !is.na(fac$name) && nzchar(trimws(as.character(fac$name)))) {
      trimws(as.character(fac$name))
    } else if (!is.null(names(facilities)) && length(names(facilities)) >= i && !is.na(names(facilities)[i]) && nzchar(trimws(names(facilities)[i]))) {
      trimws(names(facilities)[i])
    } else {
      paste0("facility_", i)
    }

    clean_name <- sanitize_fac_name(raw_name, idx = i, existing_names = seen_names)
    seen_names <- c(seen_names, clean_name)
    dist_col <- paste0("dist_", clean_name)
    acc_col <- paste0("acc_", clean_name)

    .validate_raster_input(fac$dist_rast, sprintf("dist_rast for facility '%s'", raw_name))
    fac_dist_rast <- .ensure_single_layer_raster(fac$dist_rast)

    max_d <- 5000
    if (!is.null(fac$max_dist)) {
      .validate_positive_scalar(fac$max_dist, sprintf("max_dist for facility '%s'", raw_name))
      max_d <- as.numeric(fac$max_dist)
    }

    fac_extracted <- extract_raster_to_sf(
      pu      = idx_serasi_map,
      rast    = fac_dist_rast,
      id_col  = id_col,
      new_col = dist_col,
      fill_na = fill_na
    )
    res_sf[[dist_col]] <- fac_extracted[[dist_col]]

    d_val <- res_sf[[dist_col]]
    # Negative nodata (beyond numerical precision tolerance) evaluates to NA
    acc_val <- ifelse(is.na(d_val) | d_val < -1e-6, NA_real_, pmax(0, pmin(1, 1 - pmin(pmax(0, d_val) / max_d, 1))))
    res_sf[[acc_col]] <- acc_val
    acc_cols <- c(acc_cols, acc_col)
  }

  acc_mat <- as.matrix(sf::st_drop_geometry(res_sf)[, acc_cols, drop = FALSE])
  res_sf$idx_padu_aks <- as.numeric(rowMeans(acc_mat, na.rm = FALSE))

  if (!isTRUE(keep_intermediates)) {
    res_sf <- res_sf[, setdiff(names(res_sf), acc_cols), drop = FALSE]
  }

  res_table <- tibble::as_tibble(sf::st_drop_geometry(res_sf))

  list(
    idx_padu_aks_map   = res_sf,
    idx_padu_aks_table = res_table,
    idx_padu_aks       = res_table
  )
}

#' Build Facility Layer for PADU-AKS Hybrid Spatial Pipeline
#'
#' Ingests either vector facility features (points/lines in GeoPackage or Shapefile)
#' or pre-computed distance rasters (GeoTIFF), harmonizing them into a standard
#' facility structure containing a Euclidean distance raster in meters aligned to
#' the planning units.
#'
#' @param name Character string facility label/identifier (e.g. "Puskesmas", "Sekolah").
#' @param file_input Path to file, an sf object, a SpatRaster, or a Shiny fileInput data frame.
#' @param fac_type Character string, either \code{"vector"} or \code{"raster"}. Default is \code{"vector"}.
#' @param pu An \code{sf} polygon object representing planning units.
#' @param max_dist Numeric maximum distance threshold in meters ($d_{\max}$). Default is 5000.
#' @param resolution Numeric resolution in meters for Euclidean distance rasterization. Default is 100.
#'
#' @return A list with elements:
#' \describe{
#'   \item{name}{Clean character string identifier.}
#'   \item{dist_rast}{A \code{SpatRaster} representing Euclidean distance in meters.}
#'   \item{max_dist}{Numeric maximum catchment distance threshold in meters.}
#' }
#'
#' @importFrom sf st_crs st_read st_geometry st_zm st_is_valid st_make_valid st_is_empty st_transform st_bbox st_as_sfc st_intersects
#' @importFrom terra rast nlyr
#' @importFrom tools file_ext file_path_sans_ext
#' @export
build_facility_layer <- function(name,
                                 file_input,
                                 fac_type = c("vector", "raster"),
                                 pu,
                                 max_dist = 5000,
                                 resolution = 100) {
  fac_type <- match.arg(fac_type)
  
  if (missing(name) || is.null(name) || length(name) != 1 || is.na(name) || !nzchar(trimws(as.character(name)))) {
    name <- "facility"
  } else {
    name <- trimws(as.character(name))
  }
  
  if (missing(max_dist) || is.null(max_dist) || !is.numeric(max_dist) || length(max_dist) != 1 || is.na(max_dist) || !is.finite(max_dist) || max_dist <= 0) {
    max_dist <- 5000
  } else {
    max_dist <- as.numeric(max_dist)
  }
  
  if (missing(pu) || !inherits(pu, "sf")) {
    stop("pu must be an sf object")
  }
  if (nrow(pu) == 0) {
    stop("pu must contain at least one feature")
  }
  if (is.na(sf::st_crs(pu))) {
    stop("pu must have a defined CRS")
  }
  
  dist_rast <- NULL
  
  if (fac_type == "vector") {
    vec_obj <- NULL
    
    if (inherits(file_input, "sf")) {
      vec_obj <- file_input
    } else if (is.character(file_input) && length(file_input) == 1 && file.exists(file_input)) {
      ext <- tolower(tools::file_ext(file_input))
      if (ext == "gpkg") {
        vec_obj <- sf::st_read(file_input, quiet = TRUE)
      } else if (ext == "shp") {
        if (exists("load_and_validate_shapefile", mode = "function")) {
          vec_obj <- load_and_validate_shapefile(file_input)
        } else {
          vec_obj <- sf::st_read(file_input, quiet = TRUE)
        }
      } else {
        stop(sprintf("Format file vektor tidak didukung untuk fasilitas '%s': .%s", name, ext))
      }
    } else if (is.data.frame(file_input) && "name" %in% names(file_input) && "datapath" %in% names(file_input)) {
      gpkg_idx <- grep("\\.gpkg$", file_input$name, ignore.case = TRUE)
      if (length(gpkg_idx) > 0) {
        vec_obj <- sf::st_read(file_input$datapath[gpkg_idx[1]], quiet = TRUE)
      } else {
        shp_idx <- grep("\\.shp$", file_input$name, ignore.case = TRUE)
        if (length(shp_idx) == 0) {
          stop(sprintf("Komponen shapefile (.shp) atau file .gpkg tidak ditemukan untuk fasilitas '%s'", name))
        }
        # Stage shapefile into an isolated temporary folder to prevent copying onto itself
        stage_dir <- tempfile(pattern = "fac_shp_stage_")
        dir.create(stage_dir, recursive = TRUE, showWarnings = FALSE)
        stem_name <- tools::file_path_sans_ext(file_input$name[shp_idx[1]])
        for (i in seq_len(nrow(file_input))) {
          ext <- tools::file_ext(file_input$name[i])
          dest_file <- file.path(stage_dir, paste0(stem_name, ".", ext))
          if (normalizePath(file_input$datapath[i], mustWork = FALSE) != normalizePath(dest_file, mustWork = FALSE)) {
            file.copy(file_input$datapath[i], dest_file, overwrite = TRUE)
          }
        }
        target_shp <- file.path(stage_dir, paste0(stem_name, ".shp"))
        if (exists("load_and_validate_shapefile", mode = "function")) {
          vec_obj <- load_and_validate_shapefile(target_shp)
        } else {
          vec_obj <- sf::st_read(target_shp, quiet = TRUE)
        }
      }
    } else {
      stop(sprintf("file_input tidak valid untuk fasilitas vektor '%s'", name))
    }
    
    if (is.null(sf::st_geometry(vec_obj)) || nrow(vec_obj) == 0) {
      stop(sprintf("Data vektor fasilitas '%s' tidak memiliki fitur atau geometri valid", name))
    }
    if (is.na(sf::st_crs(vec_obj))) {
      stop(sprintf("Data vektor fasilitas '%s' tidak memiliki sistem koordinat (CRS) terdefinisi", name))
    }
    
    vec_obj <- sf::st_zm(vec_obj, drop = TRUE, what = "ZM")
    empty_idx <- sf::st_is_empty(vec_obj)
    if (any(empty_idx)) {
      vec_obj <- vec_obj[!empty_idx, ]
      if (nrow(vec_obj) == 0) {
        stop(sprintf("Seluruh geometri pada data fasilitas '%s' berupa empty geometry", name))
      }
    }
    
    invalid_mask <- !sf::st_is_valid(vec_obj)
    if (any(invalid_mask, na.rm = TRUE)) {
      vec_obj <- sf::st_make_valid(vec_obj)
    }
    
    geom_types <- unique(as.character(sf::st_geometry_type(vec_obj)))
    if (any(grepl("GEOMETRYCOLLECTION", geom_types))) {
      for (st in c("POINT", "LINESTRING", "POLYGON")) {
        extracted <- tryCatch(sf::st_collection_extract(vec_obj, st), error = function(e) NULL)
        if (!is.null(extracted) && nrow(extracted) > 0) {
          vec_obj <- extracted
          break
        }
      }
    }
    
    # Calculate Euclidean distance raster
    dist_rast <- calculate_euclidean_dist(
      vector_obj = vec_obj,
      pu         = pu,
      resolution = resolution,
      clip_to_pu = FALSE
    )
    
  } else {
    # fac_type == "raster"
    if (inherits(file_input, c("SpatRaster", "RasterLayer", "RasterBrick", "RasterStack"))) {
      if (inherits(file_input, "SpatRaster")) {
        dist_rast <- file_input
      } else {
        dist_rast <- terra::rast(file_input)
      }
    } else {
      path <- NULL
      if (is.character(file_input) && length(file_input) == 1 && file.exists(file_input)) {
        path <- file_input
      } else if (is.data.frame(file_input) && "name" %in% names(file_input) && "datapath" %in% names(file_input)) {
        tif_idx <- grep("\\.(tif|tiff|geotiff)$", file_input$name, ignore.case = TRUE)
        if (length(tif_idx) == 0) {
          stop(sprintf("Raster jarak untuk fasilitas '%s' harus berupa file GeoTIFF (.tif)", name))
        }
        path <- file_input$datapath[tif_idx[1]]
        # Stage to temporary .tif if temporary upload file lacks extension
        ext <- tolower(tools::file_ext(path))
        if (!ext %in% c("tif", "tiff", "geotiff")) {
          stage_tif <- tempfile(pattern = "fac_rast_stage_", fileext = ".tif")
          file.copy(path, stage_tif, overwrite = TRUE)
          path <- stage_tif
        }
      } else {
        stop(sprintf("file_input tidak valid untuk fasilitas raster '%s'", name))
      }
      
      if (exists("load_and_validate_raster", mode = "function")) {
        dist_rast <- load_and_validate_raster(path)
      } else {
        dist_rast <- terra::rast(path)
      }
    }
    
    if (inherits(dist_rast, "SpatRaster") && terra::nlyr(dist_rast) > 1) {
      dist_rast <- dist_rast[[1]]
    }
  }
  
  list(
    name      = name,
    dist_rast = dist_rast,
    max_dist  = max_dist
  )
}

# Perhitungan Indeks PADU-KL ----------------------------------------------

#' Calculate area percentage within planning units
#'
#' This function calculates the area and percentage of overlapping areas
#' with each planning unit (PU) in a spatial dataset. It handles coordinate reference
#' system transformations and efficiently processes only intersecting features.
#'
#' @param pu sf object. Planning unit polygons with an `area_ha` column containing
#'   the area of each unit in hectares.
#' @param overlay_area sf object or list of sf objects. Area polygons to be overlapped with
#'   the planning units. If a list is provided, all sf objects in the list will be 
#'   combined into a single sf object before processing.
#' @param title character string. Prefix for the output column names. 
#'   For example, if title = "protected_area", columns will be named 
#'   "protected_area_ha" and "protected_area_pct". Default is "overlay_area".
#' @param parallel Logical. If `TRUE`, the overlapping calculations for intersecting
#'   planning units are run in parallel. Default `FALSE`.
#' @param workers Number of parallel workers (default = `future::availableCores()`).
#' @param plan_strategy The `future` plan to use: `"multisession"` (all platforms)
#'   or `"multicore"` (Unix only).
#' @param progress Logical. Show a progress bar? Default `TRUE` (only used when
#'   `parallel = TRUE`; the sequential loop prints its own progress message).
#'
#' @return The input `pu` sf object with two additional columns:
#'   \item{<title>_ha}{Area of overlay area within each planning unit (hectares)}
#'   \item{<title>_pct}{Percentage of the planning unit covered by overlay areas}
#'
#' @details
#' The function first checks if `overlay_area` is a list. If so, it combines all
#' sf objects in the list using `rbind` into a single sf object. It then ensures 
#' both spatial objects share the same CRS, transforming `overlay_area` to match 
#' `pu` if necessary. The function then identifies planning units that intersect 
#' with any overlay area and calculates overlaps only for those units, improving 
#' efficiency for large datasets.
#'
#' Area calculations are performed in square meters and converted to hectares
#' (1 hectare = 10,000 m²). Results are rounded to two decimal places (but only
#' in the output columns; raw values may be unrounded).
#'
#' **Parallel processing**  
#' When `parallel = TRUE`, the loop over intersecting planning units is executed
#' in parallel. The `overlay_area` object is sent to each worker – be mindful
#' of memory usage if it is very large. The original sequential message
#' (`cat(...)`) is still printed once before the parallel loop begins.
#'
#' @note
#' The `pu` object must contain an `area_ha` numeric column with pre-calculated
#' areas for each planning unit. This function does not recalculate PU areas.
#'
#' @examples
#' \dontrun{
#' # Load example data
#' pu <- st_read("planning_units.shp")
#' 
#' # Single overlay area
#' protected <- st_read("protected_areas.shp")
#' pu_with_protected <- calculate_overlay_pct(pu, protected, title = "protected_area")
#'
#' # Parallel computation
#' pu_with_protected <- calculate_overlay_pct(pu, protected,
#'                                            title = "protected_area",
#'                                            parallel = TRUE, workers = 4)
#'
#' # Multiple overlay areas as a list
#' forest <- st_read("forest.shp")
#' wetland <- st_read("wetland.shp")
#' grassland <- st_read("grassland.shp")
#' 
#' all_habitats <- list(forest, wetland, grassland)
#' pu_with_habitats <- calculate_overlay_pct(pu, all_habitats, title = "habitat")
#'
#' # View results
#' head(pu_with_protected[, c("protected_area_ha", "protected_area_pct")])
#' head(pu_with_habitats[, c("habitat_ha", "habitat_pct")])
#' }
#'
#' @importFrom sf st_crs st_transform st_intersects st_intersection st_area
#' @importFrom furrr future_map_dbl furrr_options
#' @importFrom future plan availableCores multisession multicore
#' @export
calculate_overlay_pct <- function(pu,
                                  overlay_area,
                                  title = "overlay_area",
                                  parallel = FALSE,
                                  workers = NULL,
                                  plan_strategy = c("multisession", "multicore"),
                                  progress = TRUE) {
  plan_strategy <- match.arg(plan_strategy)
  
  # Check if overlay_area is a list and combine if necessary
  if (is.list(overlay_area) && !inherits(overlay_area, "sf")) {
    cat("Combining", length(overlay_area), "sf objects from list\n")
    overlay_area <- do.call(rbind, overlay_area)
  }
  
  # Transform overlay_area to match pu CRS
  if (st_crs(pu) != st_crs(overlay_area)) {
    overlay_area <- st_transform(overlay_area, st_crs(pu))
  }
  
  # Create column names based on title
  ha_col <- paste0(title, "_ha")
  pct_col <- paste0(title, "_pct")
  
  # Initialize columns
  pu[[ha_col]] <- 0
  pu[[pct_col]] <- 0
  
  # Find which PU intersect with overlay_area
  intersects_idx <- st_intersects(pu, overlay_area)
  intersecting_pu <- which(lengths(intersects_idx) > 0)
  
  cat("Processing", length(intersecting_pu), "planning units that intersect with", title, "areas\n")
  
  if (length(intersecting_pu) == 0) {
    return(pu)
  }
  
  # Sequential
  if (!parallel) {
    for (i in intersecting_pu) {
      intersection <- st_intersection(pu[i, ], overlay_area)
      if (nrow(intersection) > 0) {
        overlap_area_ha <- sum(as.numeric(st_area(intersection))) / 10000
        pu[[ha_col]][i] <- overlap_area_ha
        pu[[pct_col]][i] <- (overlap_area_ha / pu$area_ha[i]) * 100
      }
    }
    return(pu)
  }
  
  # Parallel execution
  old_plan <- future::plan("list")
  on.exit(future::plan(old_plan), add = TRUE)
  if (is.null(workers)) workers <- future::availableCores()
  if (plan_strategy == "multisession") {
    future::plan(future::multisession, workers = workers)
  } else {
    future::plan(future::multicore, workers = workers)
  }
  
  # Compute overlap area for each intersecting PU in parallel
  overlap_areas <- furrr::future_map_dbl(
    .x = intersecting_pu,
    .f = function(i) {
      intersection <- sf::st_intersection(pu[i, ], overlay_area)
      if (nrow(intersection) > 0) {
        sum(as.numeric(sf::st_area(intersection))) / 10000
      } else {
        0
      }
    },
    .progress = progress,
    .options = furrr::furrr_options(packages = "sf")
  )
  
  # Assign results back to pu
  pu[[ha_col]][intersecting_pu] <- overlap_areas
  pu[[pct_col]][intersecting_pu] <- (overlap_areas / pu$area_ha[intersecting_pu]) * 100
  
  return(pu)
}

# Perhitungan Indeks PADU-RTm ---------------------------------------------

#' Handle geometry collections and multisurfaces in an sf object
#'
#' Converts geometry collections and multisurfaces to multipolygons by extracting
#' polygon components. Rows without any polygon data are dropped, and a warning
#' is issued if rows are removed.
#'
#' @param sf_obj An sf object containing simple feature geometries.
#'
#' @return An sf object with all geometries converted to `MULTIPOLYGON` type.
#'   Rows that contained no polygon data after extraction are removed.
#'
#' @details
#' The function first checks if any geometry type in `sf_obj` is either
#' `"GEOMETRYCOLLECTION"` or `"MULTISURFACE"`. If such types are present, it:
#' \enumerate{
#'   \item Applies `st_make_valid()` to repair invalid geometries.
#'   \item Extracts `"POLYGON"` components using `st_collection_extract()`.
#'   \item Casts the result to `"MULTIPOLYGON"` for consistency.
#' }
#' If the number of rows decreases after processing, a warning reports how many
#' rows were dropped (those without any polygon geometry).
#'
#' @examples
#' \dontrun{
#' library(sf)
#' # Create an sf object with a geometry collection
#' gc <- st_sfc(st_geometrycollection(list(st_point(c(0,0)), st_linestring(cbind(0:1,0:1)))))
#' poly <- st_sfc(st_polygon(list(cbind(c(0,1,1,0,0), c(0,0,1,1,0)))))
#' sf_mixed <- st_sf(geom = c(gc, poly), id = 1:2)
#' result <- handle_geom_collection(sf_mixed)
#' }
#' @export
#'
#' @importFrom sf st_geometry_type st_make_valid st_collection_extract st_cast
#' @importFrom magrittr %>%
handle_geom_collection <- function(sf_obj) {
  
  geom_types <- as.character(st_geometry_type(sf_obj))
  # Detect if any row is a collection type
  is_collection <- any(geom_types %in% c("GEOMETRYCOLLECTION", "MULTISURFACE"))
  
  if (is_collection) {
    n_before <- nrow(sf_obj)
    
    sf_obj <- sf_obj %>%
      st_make_valid() %>%
      st_collection_extract("POLYGON") %>%
      st_cast("MULTIPOLYGON")
    
    n_after <- nrow(sf_obj)
    
    if (n_before != n_after) {
      warning(paste("Dropped", n_before - n_after, "rows with no polygon data."))
    }
  }
  return(sf_obj)
}

#' Calculate PADU-RTm Index from Industry Distance, Shipping Lane Distance, and Population Density
#'
#' @description
#' Computes the PADU-RTm (Risiko dan Tekanan Kegiatan) index for each Planning Unit by combining normalized
#' distances to industrial areas and shipping lanes (pelayaran) with min-max
#' normalized population density (people/ha).
#'
#' @param idx_serasi_map `sf` data frame containing the Planning Units
#'   (e.g., overlap or adjacent area polygons) with an identifier column.
#' @param industry_euc_dist `SpatRaster` or `RasterLayer` of Euclidean distances
#'   to industrial areas.
#' @param pelayaran_euc_dist `SpatRaster` or `RasterLayer` of Euclidean distances
#'   to shipping lanes (pelayaran).
#' @param popdens_rast `SpatRaster` or `RasterLayer` representing population
#'   density (people/ha).
#' @param id_col Character. Name of the identifier column in `idx_serasi_map`.
#'   Default is `"id_pu"`.
#' @param industry_max_dist Numeric. Maximum distance (in map units) for normalising
#'   industry distance. Distances beyond this value are clamped to 1.
#'   Default is `8000`.
#' @param pelayaran_max_dist Numeric. Maximum distance for normalising shipping lane
#'   distance. Default is `5000`.
#'
#' @return A list with two components:
#'   \item{idx_padu_rtm_map}{An `sf` object containing the original geometry,
#'     raw extracted variables (`industry_dist_mean`, `pelayaran_dist_mean`,
#'     `popdens`), pressure intermediates (`filter_industry`,
#'     `filter_pelayaran`, `dist_pressure_mean`, `popdens_norm`), and `idx_padu_rtm`.}
#'   \item{idx_padu_rtm}{A tibble (data frame) matching `idx_padu_rtm_map`
#'     without geometry.}
#'
#' @details
#' Mean values per polygon are extracted via `extract_raster_to_sf(..., fill_na = 0)`.
#' Missing/NoData values (such as offshore marine units in population rasters) are
#' treated as `0`. Then:
#' \deqn{filter\_industry = 1 - \min(industry\_clean / industry\_max\_dist, 1)}
#' \deqn{filter\_pelayaran = 1 - \min(pelayaran\_clean / pelayaran\_max\_dist, 1)}
#' \deqn{dist\_pressure\_mean = (filter\_industry + filter\_pelayaran) / 2}
#' \deqn{popdens\_norm = \text{min-max}(popdens) \in [0, 1]}
#' \deqn{idx\_padu\_rtm = \max(0, 1 - (dist\_pressure\_mean + popdens\_norm) / 2)}
#'
#' If all planning units share identical population density, `popdens_norm` is `0`.
#' The final index ranges from `0` (highest pressure) to `1` (lowest pressure / highest coherence).
#'
#' @examples
#' \dontrun{
#' result <- calculate_padu_rtm(idx_serasi_map, industry_euc_dist, pelayaran_euc_dist, popdens_rast)
#' rtm_map <- result$idx_padu_rtm_map
#' rtm_tbl <- result$idx_padu_rtm
#' }
#'
#' @importFrom dplyr left_join select mutate if_else
#' @importFrom sf st_drop_geometry
#' @importFrom tibble as_tibble
#' @export
calculate_padu_rtm <- function(idx_serasi_map,
                               industry_euc_dist,
                               pelayaran_euc_dist,
                               popdens_rast,
                               id_col = "id_pu",
                               industry_max_dist = 8000,
                               pelayaran_max_dist = 5000) {
  .validate_padu_pu_sf(idx_serasi_map, id_col = id_col)
  .validate_raster_input(industry_euc_dist, "industry_euc_dist")
  .validate_raster_input(pelayaran_euc_dist, "pelayaran_euc_dist")
  .validate_raster_input(popdens_rast, "popdens_rast")
  .validate_positive_scalar(industry_max_dist, "industry_max_dist")
  .validate_positive_scalar(pelayaran_max_dist, "pelayaran_max_dist")

  industry_euc_dist  <- .ensure_single_layer_raster(industry_euc_dist)
  pelayaran_euc_dist <- .ensure_single_layer_raster(pelayaran_euc_dist)
  popdens_rast       <- .ensure_single_layer_raster(popdens_rast)

  # Extract industry distance
  industry_dist_extracted <- extract_raster_to_sf(
    idx_serasi_map,
    industry_euc_dist,
    id_col = id_col,
    new_col = "industry_dist_mean",
    fill_na = 0
  )

  # Extract shipping lane distance
  pelayaran_dist_extracted <- extract_raster_to_sf(
    idx_serasi_map,
    pelayaran_euc_dist,
    id_col = id_col,
    new_col = "pelayaran_dist_mean",
    fill_na = 0
  )

  # Extract population density (people/ha); offshore NA cells become 0
  popdens_extracted <- extract_raster_to_sf(
    idx_serasi_map,
    popdens_rast,
    id_col = id_col,
    new_col = "popdens",
    fill_na = 0
  )

  # Join extracted layers onto base Planning Units (preserving original CRS & row order)
  idx_padu_rtm_map <- idx_serasi_map
  idx_padu_rtm_map$pelayaran_dist_mean <- pelayaran_dist_extracted$pelayaran_dist_mean
  idx_padu_rtm_map$industry_dist_mean  <- industry_dist_extracted$industry_dist_mean
  idx_padu_rtm_map$popdens             <- .clean_nonneg_zero(popdens_extracted$popdens)

  industry_clean  <- .clean_nonneg_zero(idx_padu_rtm_map$industry_dist_mean)
  pelayaran_clean <- .clean_nonneg_zero(idx_padu_rtm_map$pelayaran_dist_mean)

  idx_padu_rtm_map$filter_industry    <- as.numeric(1 - pmin(industry_clean / industry_max_dist, 1))
  idx_padu_rtm_map$filter_pelayaran   <- as.numeric(1 - pmin(pelayaran_clean / pelayaran_max_dist, 1))
  idx_padu_rtm_map$dist_pressure_mean <- as.numeric((idx_padu_rtm_map$filter_industry +
                                                       idx_padu_rtm_map$filter_pelayaran) / 2)
  idx_padu_rtm_map$popdens_norm       <- as.numeric(.calc_min_max_norm(idx_padu_rtm_map$popdens, constant_val = 0))
  idx_padu_rtm_map$idx_padu_rtm       <- as.numeric(pmax(0, 1 - (idx_padu_rtm_map$dist_pressure_mean +
                                                                   idx_padu_rtm_map$popdens_norm) / 2))

  # Create geometry-free tibble
  idx_padu_rtm <- tibble::as_tibble(
    idx_padu_rtm_map %>% sf::st_drop_geometry()
  )

  # Return as a list
  list(
    idx_padu_rtm_map = idx_padu_rtm_map,
    idx_padu_rtm     = idx_padu_rtm
  )
}

# Perhitungan Indeks PADU-KB ----------------------------------------------

#' Extract area-weighted mean from a spatial layer to planning units
#'
#' Intersects a set of planning units (polygons) with a source spatial layer
#' containing a value column, computes the overlap area for each intersection,
#' and calculates the area-weighted mean of the value within each planning unit.
#' Optionally reprojects the source layer to match the CRS of the planning units.
#'
#' @param pu          An `sf` polygon object representing planning units.
#' @param value_sf    An `sf` object (typically polygons or multi-polygons) that
#'                    contains a numeric attribute to be transferred. The function
#'                    assumes that the geometries have area (polygons).
#' @param value_col   Character string. Name of the column in `value_sf` holding
#'                    the numeric values to be averaged.
#' @param pu_id       Character string. Name of a unique identifier column in `pu`.
#'                    If `NULL` (default), a temporary ID column is created and
#'                    removed before returning.
#' @param new_col     Character string. Name of the new column to be added to `pu`
#'                    containing the weighted mean. Default is `"weighted_mean"`.
#' @param fill_na     Numeric value. Used to fill planning units that have no
#'                    overlap with `value_sf` (default = 0).
#' @param parallel    Logical. If `TRUE`, the computation is split into parallel
#'                    chunks. Default `FALSE`.
#' @param workers     Number of parallel workers (default = `future::availableCores()`).
#' @param plan_strategy The `future` plan to use: `"multisession"` (all platforms)
#'                    or `"multicore"` (Unix only).
#' @param progress    Logical. Show a progress bar? Default `TRUE` (only in
#'                    parallel mode; the sequential path has its own output).
#'
#' @return The input `pu` object with an additional column named `new_col`
#'         containing the area-weighted mean of `value_col` for each planning unit.
#'
#' @details
#' The weighted mean for a planning unit \eqn{i} is computed as:
#' \deqn{\bar{v}_i = \frac{\sum_j v_j \cdot a_{ij}}{\sum_j a_{ij}}}
#' where \eqn{v_j} is the value from `value_sf` polygon \eqn{j}, and \eqn{a_{ij}} is
#' the area of intersection between planning unit \eqn{i} and polygon \eqn{j}.
#'
#' If the CRS of `pu` and `value_sf` differ, `value_sf` is reprojected to the CRS
#' of `pu` (a message is printed). The function uses `sf::st_area()` to compute
#' overlap areas; therefore, the CRS should be a projected (Cartesian) coordinate
#' system to obtain meaningful areas. If no overlap exists between a planning unit
#' and the source layer, the `fill_na` value is assigned.
#'
#' **Parallel processing**  
#' When `parallel = TRUE`, the planning units are split into chunks and processed
#' in parallel. The full `value_sf` is sent to each worker – if `value_sf` is very
#' large, you may need to increase the future globals size limit via
#' `options(future.globals.maxSize = +Inf)`. Alternatively, the function could
#' be extended to pre-filter `value_sf` to only features that intersect the
#' planning units, but that is not implemented yet.
#'
#' @examples
#' \dontrun{
#' library(sf)
#'
#' # Create two overlapping square polygons as planning units
#' pu <- st_sf(id = 1:2,
#'             geometry = st_sfc(
#'               st_polygon(list(rbind(c(0,0), c(1,0), c(1,1), c(0,1), c(0,0)))),
#'               st_polygon(list(rbind(c(0.5,0.5), c(1.5,0.5), c(1.5,1.5),
#'                                     c(0.5,1.5), c(0.5,0.5))))
#'             ))
#'
#' # Source layer: two rectangles with different values
#' vals <- st_sf(value = c(10, 20),
#'               geometry = st_sfc(
#'                 st_polygon(list(rbind(c(0,0), c(0.8,0), c(0.8,0.8),
#'                                       c(0,0.8), c(0,0)))),
#'                 st_polygon(list(rbind(c(0.7,0.7), c(1.7,0.7),
#'                                       c(1.7,1.7), c(0.7,1.7), c(0.7,0.7))))
#'               ))
#'
#' # Sequential extraction
#' pu_result <- extract_sf_to_sf(pu, vals, value_col = "value",
#'                               pu_id = "id", new_col = "wmean")
#'
#' # Parallel extraction
#' pu_result <- extract_sf_to_sf(pu, vals, value_col = "value",
#'                               pu_id = "id", new_col = "wmean",
#'                               parallel = TRUE, workers = 2)
#' }
#'
#' @importFrom sf st_crs st_transform st_intersection st_area
#' @importFrom furrr future_map_dfr furrr_options
#' @importFrom future plan availableCores multisession multicore
#' @export
extract_sf_to_sf <- function(pu,
                             value_sf,
                             value_col,
                             pu_id = NULL,
                             new_col = "weighted_mean",
                             fill_na = 0,
                             parallel = FALSE,
                             workers = NULL,
                             plan_strategy = c("multisession", "multicore"),
                             progress = TRUE) {
  plan_strategy <- match.arg(plan_strategy)
  
  # Handle projection
  if (!sf::st_crs(pu) == sf::st_crs(value_sf)) {
    message("Reprojecting value_sf to match pu CRS...")
    value_sf <- sf::st_transform(value_sf, sf::st_crs(pu))
  }
  
  added_tmp_id <- FALSE
  if (is.null(pu_id)) {
    pu$.tmp_id <- seq_len(nrow(pu))
    pu_id <- ".tmp_id"
    added_tmp_id <- TRUE
  }
  
  # Sequential path
  if (!parallel) {
    inter <- sf::st_intersection(pu[, pu_id, drop = FALSE],
                                 value_sf[, value_col, drop = FALSE])
    if (nrow(inter) == 0) {
      warning("No overlap between pu and value_sf. Returning fill_na for all units.")
      pu[[new_col]] <- fill_na
      if (added_tmp_id) pu$.tmp_id <- NULL
      return(pu)
    }
    inter$area_overlap <- as.numeric(sf::st_area(inter))
    inter$weighted <- inter[[value_col]] * inter$area_overlap
    
    agg <- aggregate(cbind(weighted, area_overlap) ~ inter[[pu_id]],
                     data = inter, FUN = sum)
    names(agg)[1] <- pu_id
    agg$mean <- agg$weighted / agg$area_overlap
    
    pu <- merge(pu, agg[, c(pu_id, "mean")], by = pu_id, all.x = TRUE)
    pu[[new_col]] <- pu$mean
    pu$mean <- NULL
    pu[[new_col]][is.na(pu[[new_col]])] <- fill_na
    if (added_tmp_id) pu$.tmp_id <- NULL
    return(pu)
  }
  
  # Parallel execution 
  old_plan <- future::plan("list")
  on.exit(future::plan(old_plan), add = TRUE)
  if (is.null(workers)) workers <- future::availableCores()
  if (plan_strategy == "multisession") {
    future::plan(future::multisession, workers = workers)
  } else {
    future::plan(future::multicore, workers = workers)
  }
  
  # Split pu into chunks (list of sf objects)
  n <- nrow(pu)
  idx_chunks <- split(seq_len(n), cut(seq_len(n), breaks = workers, labels = FALSE))
  pu_chunks <- lapply(idx_chunks, function(idx) pu[idx, ])
  
  # Worker function: process one chunk
  process_chunk <- function(chunk, value_sf, value_col, pu_id) {
    inter <- sf::st_intersection(
      chunk[, pu_id, drop = FALSE],
      value_sf[, value_col, drop = FALSE]
    )
    if (nrow(inter) == 0) {
      out_empty <- data.frame(numeric(0), numeric(0), stringsAsFactors = FALSE)
      names(out_empty) <- c(pu_id, "mean")
      return(out_empty)
    }
    inter$area_overlap <- as.numeric(sf::st_area(inter))
    inter$weighted <- inter[[value_col]] * inter$area_overlap
    
    agg <- aggregate(cbind(weighted, area_overlap) ~ inter[[pu_id]],
                     data = inter, FUN = sum)
    names(agg)[1] <- pu_id
    agg$mean <- agg$weighted / agg$area_overlap
    # Return only the essential columns for merging
    agg[, c(pu_id, "mean"), drop = FALSE]
  }
  
  # Run in parallel
  agg_list <- furrr::future_map(
    .x = pu_chunks,
    .f = process_chunk,
    value_sf = value_sf,
    value_col = value_col,
    pu_id = pu_id,
    .progress = progress,
    .options = furrr::furrr_options(packages = "sf", seed = TRUE)
  )
  
  all_agg <- do.call(rbind, agg_list)
  
  # Merge back to pu
  if (nrow(all_agg) == 0) {
    warning("No overlap between pu and value_sf. Returning fill_na for all units.")
    pu[[new_col]] <- fill_na
  } else {
    pu <- merge(pu, all_agg, by = pu_id, all.x = TRUE)
    pu[[new_col]] <- pu$mean
    pu$mean <- NULL
    pu[[new_col]][is.na(pu[[new_col]])] <- fill_na
  }
  
  if (added_tmp_id) pu$.tmp_id <- NULL
  return(pu)
}

#' Calculate PADU-KB Index from Disaster Risk Values
#'
#' @description
#' Computes the PADU-KB (Ketahanan Bencana) index for each spatial unit by extracting mean disaster
#' risk values from a vector layer and transforming them to a 0–1 scale where
#' 1 represents lowest risk and 0 highest risk.
#'
#' @param idx_serasi_map `sf` data frame containing the spatial units
#'   (e.g., overlap area polygons) with an identifier column.
#' @param disaster_risk_vect `sf` object containing disaster risk polygons
#'   with a risk value column.
#' @param value_col Character. Name of the column in `disaster_risk_vect`
#'   containing the risk values (e.g., "Kerawanan").
#' @param pu_id Character. Name of the identifier column in `idx_serasi_map`.
#'   Default is `"id_pu"`.
#' @param new_col Character. Name of the column to store extracted mean risk
#'   values. Default is `"disaster_risk_mean"`.
#'
#' @return A list with two components:
#'   \item{idx_padu_kb_map}{An `sf` object containing the original geometry
#'     and the calculated `idx_padu_kb` column.}
#'   \item{idx_padu_kb}{A tibble (data frame) with columns `id_pu` and `idx_padu_kb`,
#'     without geometry.}
#'
#' @details
#' The function uses `extract_sf_to_sf()` to compute the mean of `value_col`
#' from `disaster_risk_vect` overlapping each polygon in `idx_serasi_map`.
#' The PADU-KB index is then defined as:
#' \deqn{idx\_padu\_kb = 1 - disaster\_risk\_mean}
#' with the assumption that disaster_risk_mean is on a 0–1 scale
#' (0 = low risk, 1 = high risk). Missing values are propagated as `NA`.
#'
#' @examples
#' \dontrun{
#' result <- calculate_padu_kb(idx_serasi_map, disaster_risk_vect,
#'                             value_col = "Kerawanan")
#' kb_map <- result$idx_padu_kb_map
#' kb_tbl <- result$idx_padu_kb
#' }
#'
#' @importFrom dplyr mutate select if_else
#' @importFrom sf st_drop_geometry
#' @importFrom tibble as_tibble
#' @export
calculate_padu_kb <- function(idx_serasi_map,
                              disaster_risk_vect,
                              value_col,
                              pu_id = "id_pu",
                              new_col = "disaster_risk_mean",
                              parallel = FALSE,
                              workers = NA) {
  
  # Extract disaster risk values
  disaster_risk_extracted <- extract_sf_to_sf(
    pu = idx_serasi_map,
    value_sf = disaster_risk_vect,
    value_col = value_col,
    new_col = new_col,
    pu_id = pu_id,
    parallel = parallel,
    workers = workers
  )
  
  # Get min and max of extracted values
  min_val <- min(disaster_risk_extracted[[new_col]], na.rm = TRUE)
  max_val <- max(disaster_risk_extracted[[new_col]], na.rm = TRUE)
  
  # Compute normalized risk (0–1)
  normalized <- (disaster_risk_extracted[[new_col]] - min_val) / (max_val - min_val)
  if (max_val == min_val) {
    normalized <- 0
  }
  
  # Build final index
  idx_padu_kb_map <- disaster_risk_extracted %>%
    dplyr::mutate(
      idx_padu_kb = dplyr::if_else(
        is.na(.data[[new_col]]),
        NA_real_,
        1 - normalized
      )
    ) %>%
    dplyr::select(-dplyr::all_of(new_col))
  
  idx_padu_kb <- tibble::as_tibble(
    idx_padu_kb_map %>% sf::st_drop_geometry()
  )
  
  list(
    idx_padu_kb_map = idx_padu_kb_map,
    idx_padu_kb     = idx_padu_kb
  )
}

# Perhitungan Indeks PADU Final -------------------------------------------

#' Calculate composite PADU index from multiple indicators
#'
#' @description
#' Joins multiple PADU index vectors into a single spatial object and computes a composite index.
#' Each input vector must contain an `id_pu` column and one `idx_padu_*` column.
#' The function dynamically detects available indices and applies:
#' \itemize{
#'   \item Weighted sum if all expected indices (7) are available
#'   \item Simple average if fewer than 7 indices are available
#' }
#' Weights are matched to index suffixes (e.g., `idx_padu_ke` → `"ke"`) using a lookup table.
#'
#' **Important:** If a column named `idx_padu_ke_abs` is present, it is silently ignored
#' (not used in the composite calculation and no weight is required for it).
#'
#' @param padu_list A list of `sf` objects containing individual PADU indices.
#'   Each object must include `id_pu` and one column matching pattern `idx_padu_*`.
#' @param idx_padu_map An `sf` object serving as the base spatial layer (e.g., planning units),
#'   containing at least the `id_pu` column.
#' @param padu_idx_weight A `data.frame` or tibble with at least two columns:
#'   the first column representing index codes (e.g., "KE", "HS") and the second column
#'   representing corresponding weights.
#'
#' @return An `sf` object with all joined `idx_padu_*` columns (except `idx_padu_ke_abs`)
#'   and an additional column:
#' \describe{
#'   \item{idx_padu_final}{Composite PADU index calculated per feature}
#' }
#'
#' @examples
#' \dontrun{
#' # Prepare list of PADU index layers
#' padu_list <- list(
#'   idx_padu_ke,
#'   idx_padu_hs,
#'   idx_padu_kl
#' )
#'
#' # Base spatial layer
#' idx_padu_map <- idx_serasi_map
#'
#' # Weight table
#' padu_idx_weight <- tibble::tibble(
#'   Kode = c("KE", "HS", "KL"),
#'   Bobot = c(0.2, 0.2, 0.15)
#' )
#'
#' # Calculate composite index
#' result <- calculate_padu_index(
#'   padu_list = padu_list,
#'   idx_padu_map = idx_padu_map,
#'   padu_idx_weight = padu_idx_weight
#' )
#' }
#' Validate SERASI spatial layer for PADU combine analysis
#'
#' Verifies that the input SERASI layer exists and contains the required
#' statutory area function column ('fungsi').
#'
#' @param idx_serasi_map An sf or data frame object representing the SERASI layer.
#'
#' @return A list with fields:
#'   \item{valid}{Logical indicating whether the layer satisfies preconditions.}
#'   \item{message}{Character string explaining any validation failure or "OK".}
#'
#' @export
validate_padu_combine_serasi <- function(idx_serasi_map) {
  if (is.null(idx_serasi_map)) {
    return(list(
      valid = FALSE,
      message = "Peta SERASI belum tersedia. Jalankan modul 1.1/1.2 terlebih dahulu atau unggah berkas."
    ))
  }
  if (!"fungsi" %in% names(idx_serasi_map)) {
    return(list(
      valid = FALSE,
      message = "Peta SERASI tidak memiliki kolom 'fungsi'. Silakan jalankan ulang SERASI dengan tabel acuan prioritas."
    ))
  }
  list(valid = TRUE, message = "OK")
}

#'
#' @export
calculate_padu_index <- function(padu_list, idx_padu_map, padu_idx_weight = NULL) {
  # Merge all PADU files onto idx_padu_map
  idx_padu_map <- purrr::reduce(
    padu_list,
    .init = idx_padu_map,
    .f = function(x, y) {
      idx_col <- names(y)[grepl("^idx_padu_", names(y))][1]
      y_clean <- y %>%
        sf::st_drop_geometry() %>%
        dplyr::mutate(id_pu = as.integer(id_pu)) %>%
        dplyr::select(id_pu, dplyr::all_of(idx_col))
      dplyr::left_join(x, y_clean, by = "id_pu")
    }
  )

  # Identify available individual PADU index columns (preserving NA values)
  idx_cols <- names(idx_padu_map)[grepl("^idx_padu_", names(idx_padu_map))]
  if ("idx_padu_ke_abs" %in% idx_cols) {
    message("Removing 'idx_padu_ke_abs' from composite calculation (ignored).")
    idx_cols <- setdiff(idx_cols, "idx_padu_ke_abs")
  }
  idx_cols <- setdiff(idx_cols, c("idx_padu_all", "idx_padu_lindung", "idx_padu_budidaya", "idx_padu_final"))

  if (length(idx_cols) == 0) {
    stop("No valid 'idx_padu_*' indicator columns found in padu_list.")
  }

  idx_codes <- tolower(stringr::str_remove(idx_cols, "^idx_padu_"))

  # Parse weight table if supplied
  weights_df <- .parse_padu_weights_df(padu_idx_weight)

  # Indicator pillar groupings:
  # MFL (Mendukung Fungsi Lindung): ke, hs, kl, kh, kb
  # MFB (Mendukung Fungsi Budidaya): rtm, aks, kb
  mfl_keys <- c("ke", "hs", "kl", "kh", "kb")
  mfb_keys <- c("rtm", "aks", "kb")

  # Helper to compute composite vector with per-row NA exclusion and dynamic weight rescaling
  compute_composite <- function(df, target_keys) {
    matched_idx <- which(idx_codes %in% target_keys)
    if (length(matched_idx) == 0) {
      return(rep(NA_real_, nrow(df)))
    }

    cols_to_use  <- idx_cols[matched_idx]
    codes_to_use <- idx_codes[matched_idx]
    k <- length(cols_to_use)

    base_w <- rep(1 / k, k)
    if (!is.null(weights_df)) {
      matched_weights <- weights_df$value[match(codes_to_use, weights_df$code)]
      if (all(!is.na(matched_weights)) && sum(matched_weights, na.rm = TRUE) > 0) {
        base_w <- matched_weights
      }
    }

    mat <- as.matrix(sf::st_drop_geometry(df[, cols_to_use, drop = FALSE]))
    storage.mode(mat) <- "double"

    valid_mask <- is.finite(mat)
    row_valid_counts <- rowSums(valid_mask)
    out <- rep(NA_real_, nrow(mat))

    has_any <- row_valid_counts > 0
    if (any(has_any)) {
      w_mat <- matrix(base_w, nrow = nrow(mat), ncol = k, byrow = TRUE)
      w_mat[!valid_mask] <- 0
      w_sums <- rowSums(w_mat)

      zero_w <- has_any & (w_sums <= 0)
      if (any(zero_w)) {
        w_mat[zero_w, ] <- ifelse(valid_mask[zero_w, , drop = FALSE], 1, 0)
        w_sums[zero_w] <- row_valid_counts[zero_w]
      }

      mat_clean <- mat
      mat_clean[!valid_mask] <- 0
      out[has_any] <- rowSums(mat_clean[has_any, , drop = FALSE] * w_mat[has_any, , drop = FALSE]) / w_sums[has_any]
    }

    out
  }

  # Calculate the 3 composite indices
  comp_all      <- compute_composite(idx_padu_map, idx_codes)
  comp_lindung  <- compute_composite(idx_padu_map, mfl_keys)
  comp_budidaya <- compute_composite(idx_padu_map, mfb_keys)

  # Assign active idx_padu_final based on fungsi
  if ("fungsi" %in% names(idx_padu_map)) {
    f_clean <- tolower(trimws(as.character(idx_padu_map$fungsi)))
    comp_final <- ifelse(
      f_clean == "lindung" & !is.na(comp_lindung),
      comp_lindung,
      ifelse(
        f_clean == "budidaya" & !is.na(comp_budidaya),
        comp_budidaya,
        comp_all
      )
    )
  } else {
    comp_final <- comp_all
  }

  # Emit diagnostic warnings for partial-NA and all-NA Planning Units
  all_mat <- as.matrix(sf::st_drop_geometry(idx_padu_map[, idx_cols, drop = FALSE]))
  storage.mode(all_mat) <- "double"
  finite_counts <- rowSums(is.finite(all_mat))
  n_partial_na <- sum(finite_counts > 0 & finite_counts < length(idx_cols))
  n_all_na     <- sum(finite_counts == 0)
  if (n_partial_na > 0) {
    warning(sprintf(
      "PADU-Combine: %d planning unit(s) have partial NA indicators; weights were rescaled across available indicators.",
      n_partial_na
    ))
  }
  if (n_all_na > 0) {
    warning(sprintf(
      "PADU-Combine: %d planning unit(s) have all indicators NA; idx_padu_final set to NA.",
      n_all_na
    ))
  }

  idx_padu_map$idx_padu_all      <- comp_all
  idx_padu_map$idx_padu_lindung  <- comp_lindung
  idx_padu_map$idx_padu_budidaya <- comp_budidaya
  idx_padu_map$idx_padu_final    <- comp_final

  return(idx_padu_map)
}

.parse_padu_weights_df <- function(padu_idx_weight) {
  if (is.null(padu_idx_weight) || !is.data.frame(padu_idx_weight) ||
      nrow(padu_idx_weight) == 0 || ncol(padu_idx_weight) < 2) {
    return(NULL)
  }
  w_code <- tolower(trimws(as.character(padu_idx_weight[[1]])))
  w_val  <- suppressWarnings(as.numeric(padu_idx_weight[[2]]))
  valid_w <- !is.na(w_code) & is.finite(w_val) & nzchar(w_code)
  if (!any(valid_w)) return(NULL)
  data.frame(
    code  = w_code[valid_w],
    value = w_val[valid_w],
    stringsAsFactors = FALSE
  )
}

# Perhitungan Ekonomi ------------------------------------------------

#' Calculate land cover proportions within planning units
#'
#' This function either intersects land use/land cover (LULC) polygons with planning unit (PU) polygons
#' (original method) or uses a predefined allocation matrix (new method) to compute, for each planning unit,
#' the proportion of area covered by each LULC class.
#'
#' @param pu An `sf` object representing planning units. Must contain a unique identifier column
#'   and, when using the matrix method, a column specifying the planning unit type.
#' @param lulc Optional. An `sf` object representing land use/land cover classes.
#'   Required only when `calculate_from_matrix = FALSE`. Ignored otherwise.
#' @param id_pu Character string specifying the name of the column in `pu` that contains
#'   unique identifiers. Default `"id_pu"`.
#' @param lulc_class Character string specifying the name of the column in `lulc`
#'   that contains land cover class labels. Default `"class"`. Not used in matrix mode.
#' @param use_parallel Logical. If `TRUE` and the `furrr` package is available,
#'   the intersection and area calculation are performed in parallel. Default `FALSE`.
#'   (Only relevant in original LULC mode.)
#' @param workers Integer. Number of parallel workers. Default `4`.
#' @param calculate_from_matrix Logical. If `TRUE`, use the predefined allocation matrix
#'   instead of the actual LULC map. Default `FALSE`.
#' @param matrix_tbl Data frame. Required when `calculate_from_matrix = TRUE`.
#'   A data frame in **long format** with exactly three columns, in this order:
#'   \enumerate{
#'     \item Planning unit type (character or factor) – must match values in `selected_zone` column of `pu`.
#'     \item Land cover class (character or factor) – class names.
#'     \item Proportion (numeric) – values between 0 and 1. For each type, proportions must sum to 1.
#'   }
#' @param selected_zone Character string. Required when `calculate_from_matrix = TRUE`.
#'   Name of the column in `pu` that contains the planning unit type (matching the first column of `matrix_tbl`).
#'
#' @return A data frame with three columns:
#'   * The planning unit identifier column (name given by `id_pu`)
#'   * The land cover class column (name given by `lulc_class` – in matrix mode, taken from second column of `matrix_tbl`)
#'   * `proportion`: the proportion of the planning unit's total area covered by that land cover class.
#'
#' @details
#' When `calculate_from_matrix = FALSE`, the function behaves exactly as the original:
#'   - Intersects LULC polygons with planning units,
#'   - Computes areas in square meters,
#'   - Returns proportions per PU and class.
#'
#' When `calculate_from_matrix = TRUE`:
#'   - No spatial operations are performed.
#'   - For each planning unit, the value in `selected_zone` is used to look up the corresponding rows in
#'     `matrix_tbl` (first column = type, second = class, third = proportion).
#'   - The output is in long format with proportions taken directly from the matrix.
#'   - If a planning unit's `selected_zone` value does not exist in the first column of `matrix_tbl`, it is silently skipped.
#'   - Proportions for each type are checked to sum to 1 (tolerance 1e-6).
#'
#' @examples
#' \dontrun{
#' # Original mode (using actual LULC map)
#' result <- calculate_land_distribution(pu, lulc, id_pu = "id_pu")
#'
#' # Matrix mode
#' mat <- read.csv("allocation_matrix.csv")  # must have 3 columns: type, class, proportion
#' result <- calculate_land_distribution(pu,
#'   calculate_from_matrix = TRUE,
#'   matrix_tbl = mat,
#'   selected_zone = "alt_RTRW"
#' )
#' }
#'
#' @export
calculate_land_distribution <- function(pu, lulc = NULL,
                                        id_pu = "id_pu",
                                        lulc_class = "class",
                                        use_parallel = FALSE,
                                        workers = 4,
                                        calculate_from_matrix = FALSE,
                                        matrix_tbl = NULL,
                                        selected_zone = NULL) {
  
  # Input validation
  if (!inherits(pu, "sf")) stop("pu must be an sf object")
  
  if (calculate_from_matrix) {
    # Matrix mode
    if (is.null(matrix_tbl))
      stop("calculate_from_matrix = TRUE but matrix_tbl is NULL")
    if (!is.data.frame(matrix_tbl))
      stop("matrix_tbl must be a data frame")
    if (ncol(matrix_tbl) < 3)
      stop("matrix_tbl must have at least three columns: type, class, proportion (in that order)")
    if (is.null(selected_zone) || !is.character(selected_zone))
      stop("selected_zone must be a character string specifying the column in pu that contains planning unit types")
    if (!selected_zone %in% names(pu))
      stop(paste("Column", selected_zone, "not found in pu"))
    
    # Use first three columns as (type, class, proportion)
    long_mat <- matrix_tbl[, 1:3]
    colnames(long_mat) <- c("type", "class", "proportion")
    long_mat$proportion <- as.numeric(long_mat$proportion)
    
    # Check that proportions sum to 1 per type
    type_sums <- tapply(long_mat$proportion, long_mat$type, sum, na.rm = TRUE)
    if (any(abs(type_sums - 1) > 1e-6)) {
      bad_types <- names(type_sums)[abs(type_sums - 1) > 1e-6]
      stop(paste("For types", paste(bad_types, collapse = ", "),
                 "proportions do not sum to 1 (tolerance 1e-6)"))
    }
    
    result_list <- vector("list", length = nrow(pu))
    for (i in seq_len(nrow(pu))) {
      pu_type <- as.character(pu[[selected_zone]][i])
      if (is.na(pu_type)) next
      type_rows <- long_mat[long_mat$type == pu_type, ]
      if (nrow(type_rows) == 0) next
      pu_result <- data.frame(
        pu_id      = rep(pu[[id_pu]][i], nrow(type_rows)),
        class      = type_rows$class,
        proportion = type_rows$proportion,
        stringsAsFactors = FALSE
      )
      colnames(pu_result)[1] <- id_pu
      colnames(pu_result)[2] <- lulc_class
      result_list[[i]] <- pu_result
    }
    result <- do.call(rbind, Filter(Negate(is.null), result_list))
    rownames(result) <- NULL
    return(as.data.frame(result))
  }
  
  # LULC intersection
  if (is.null(lulc)) stop("When calculate_from_matrix = FALSE, lulc must be provided")
  if (!inherits(lulc, "sf")) stop("lulc must be an sf object")
  
  current_crs <- sf::st_crs(pu)
  if (current_crs$IsGeographic) {
    bbox        <- sf::st_bbox(pu)
    mean_lon    <- (bbox[["xmin"]] + bbox[["xmax"]]) / 2
    mean_lat    <- (bbox[["ymin"]] + bbox[["ymax"]]) / 2
    utm_zone    <- floor((mean_lon + 180) / 6) + 1
    epsg_metric <- if (mean_lat >= 0) 32600 + utm_zone else 32700 + utm_zone
    target_crs  <- sf::st_crs(epsg_metric)
    message("Geographic CRS detected. Transforming to UTM zone ", utm_zone,
            " (EPSG:", epsg_metric, ") for area calculation.")
    pu   <- sf::st_transform(pu, target_crs)
    lulc <- sf::st_transform(lulc, target_crs)
  } else {
    if (!sf::st_crs(lulc) == current_crs) {
      message("CRS mismatch: transforming LULC to match planning unit CRS.")
      lulc <- sf::st_transform(lulc, current_crs)
    }
  }
  
  if (use_parallel && requireNamespace("furrr", quietly = TRUE)) {
    future::plan(future::multisession, workers = workers)
    plan_list   <- split(pu, seq_len(nrow(pu)))
    result_list <- furrr::future_map_dfr(plan_list, function(pu_sub) {
      idx <- sf::st_intersects(pu_sub, lulc, sparse = FALSE)[1, ]
      if (!any(idx)) return(NULL)
      lulc_sub <- lulc[idx, ]
      inter    <- sf::st_intersection(pu_sub[, id_pu, drop = FALSE],
                                      lulc_sub[, lulc_class, drop = FALSE])
      if (nrow(inter) == 0) return(NULL)
      inter$area_m2 <- as.numeric(sf::st_area(inter))
      inter %>%
        as.data.frame() %>%
        dplyr::group_by(!!sym(id_pu), !!sym(lulc_class)) %>%
        dplyr::summarise(class_m2 = sum(area_m2, na.rm = TRUE), .groups = "drop")
    }, .progress = TRUE)
    all_areas <- dplyr::bind_rows(result_list)
    
    if (nrow(all_areas) == 0) stop("No intersections found")
    total_area <- all_areas %>%
      dplyr::group_by(!!sym(id_pu)) %>%
      dplyr::summarise(total_m2 = sum(class_m2), .groups = "drop")
    result <- all_areas %>%
      dplyr::left_join(total_area, by = id_pu) %>%
      dplyr::mutate(proportion = class_m2 / total_m2) %>%
      dplyr::select(!!sym(id_pu), !!sym(lulc_class), proportion)
    
    # Reset parallel backend to sequential processing
    future::plan(future::sequential)
    
    return(as.data.frame(result))
    
  } else {
    # Sequential (non-parallel) mode
    intersection <- sf::st_intersection(pu[, id_pu, drop = FALSE],
                                        lulc[, lulc_class, drop = FALSE])
    dt         <- data.table::as.data.table(intersection)
    dt[, area_m2 := as.numeric(sf::st_area(intersection))]
    class_area <- dt[, .(class_m2 = sum(area_m2)), by = c(id_pu, lulc_class)]
    total_area <- dt[, .(total_m2 = sum(area_m2)), by = id_pu]
    all_areas  <- merge(class_area, total_area, by = id_pu)
    all_areas[, proportion := class_m2 / total_m2]
    result     <- all_areas[, .(proportion), by = c(id_pu, lulc_class)]
    return(as.data.frame(result))
  }
}

#' Calculate Net Present Value per hectare per unit
#'
#' This function computes the area-weighted Net Present Value (NPV) per hectare
#' for each spatial unit (e.g., raster cell or polygon) based on land use/land
#' cover (LULC) proportions and corresponding NPV values. It validates inputs,
#' identifies the proportion columns from a land distribution table, and
#' replaces them with a single `npv_ha` column.
#'
#' @param land_distribution A data frame containing land use/land cover
#'   proportion columns. It must include a column named `alt_RZWP3K` which marks
#'   the start of the proportion columns. All columns after that position are
#'   assumed to represent LULC class proportions (typically summing to 1).
#' @param npv_lulc A data frame with at least three columns:
#'   \itemize{
#'     \item Column 1: (optional ID, not used directly)
#'     \item Column 2: LULC class names (character or factor)
#'     \item Column 3: NPV per hectare values (numeric)
#'   }
#'   This table provides the lookup of NPV for each LULC class.
#'
#' @return A data frame derived from `land_distribution` with the following
#'   changes:
#'   \itemize{
#'     \item A new numeric column `npv_ha` is added, calculated as the sum over
#'       proportion columns multiplied by the corresponding NPV from `npv_lulc`.
#'       Missing proportions (`NA`) are treated as zero.
#'     \item All proportion columns (those after `alt_RZWP3K`) are removed.
#'   }
#'   The remaining columns (including `alt_RZWP3K`) are kept unchanged.
#'
#' @details The function performs the following steps:
#'   1. Checks that `npv_lulc` has at least three columns and creates a named
#'      lookup vector from the second (class) and third (NPV) columns.
#'   2. Locates the column `alt_RZWP3K` in `land_distribution`; fails if
#'      missing.
#'   3. Treats all columns after `alt_RZWP3K` as proportion columns.
#'   4. Verifies that every proportion column name exists as a class name in the
#'      NPV lookup; stops with an error if any class is missing.
#'   5. For each row, computes the weighted sum of NPV using the proportions
#'      (with `NA` replaced by 0) and the lookup values.
#'   6. Returns the input data frame with the proportion columns removed and the
#'      new `npv_ha` column added.
#'
#' @examples
#' \dontrun{
#' # Example land distribution data
#' land_data <- data.frame(
#'   cell_id = 1:3,
#'   alt_RZWP3K = c(0.2, 0.5, 0.3),
#'   forest = c(0.1, 0.4, NA),
#'   agriculture = c(0.9, 0.6, 1.0),
#'   urban = c(0.0, 0.0, 0.0)
#' )
#'
#' # Example NPV lookup table
#' npv_table <- data.frame(
#'   id = 1:3,
#'   lulc_class = c("forest", "agriculture", "urban"),
#'   npv_ha = c(1000, 500, 2000)
#' )
#'
#' # Calculate NPV per hectare
#' result <- calculate_npv_ha_per_unit(land_data, npv_table)
#' print(result)
#' # Should contain cell_id, alt_RZWP3K, and npv_ha only
#' }
#'
#' @importFrom dplyr mutate select all_of
#' @importFrom purrr pmap_dbl
#' @export
calculate_npv_ha_per_unit <- function(land_distribution, npv_lulc) {
  if (ncol(npv_lulc) < 3) {
    stop("npv_lulc must have at least 3 columns (ID, LC, npv_ha)")
  }
  lc_vector  <- npv_lulc[[2]]
  npv_vector <- npv_lulc[[3]]
  npv_lookup <- setNames(npv_vector, lc_vector)
  
  # Identify proportion columns: only columns whose names match LULC
  # classes in `npv_lookup`. This excludes columns like `recommendation`,
  # `idx_*`, `econ_*`, etc. that may sit between `alt_RZWP3K` and the
  # actual LULC proportion columns.
  npv_idx <- grep("^npv_ha_actual", names(land_distribution))
  if (length(npv_idx) > 0) {
    start_idx <- max(npv_idx)
  } else {
    start_idx <- match("alt_RZWP3K", names(land_distribution))
  }
  candidate_cols <- names(land_distribution)[(start_idx + 1):ncol(land_distribution)]
  prop_cols <- intersect(candidate_cols, names(npv_lookup))
  
  result <- land_distribution %>%
    mutate(
      npv_ha = pmap_dbl(
        select(., all_of(prop_cols)),
        function(...) {
          props <- c(...)
          props[is.na(props)] <- 0
          sum(props * npv_lookup[prop_cols])
        }
      )
    ) %>%
    select(-all_of(prop_cols))
  
  return(result)
}

# Perhitungan Rekomendasi -------------------------------------------------

# calculate_alternative_zone

#' Determine alternative zones using compatibility matrix
#'
#' @description
#' Given a pair zone (e.g., RZWP3K or RTRW) and a current zone value, this function
#' returns all candidate zones from the opposite classification system that have a
#' higher SERASI index than the current zone. If none are higher, it returns all
#' candidates with the same index (excluding the current zone itself). Ties are
#' included in full.
#'
#' @param pair_zone Character: the zone value used as the filter criterion.
#'   For `return_type = "RTRW"`, this should be an RZWP3K value.
#'   For `return_type = "RZWP3K"`, this should be an RTRW value.
#' @param current_zone Character: the current value of the zone type we are
#'   trying to replace. Used to determine its SERASI index from the matrix.
#' @param return_type Character: either `"RTRW"` or `"RZWP3K"`.
#'   - `"RTRW"`: filter by `class2` (RZWP3K), return a `class1` (RTRW) zone.
#'   - `"RZWP3K"`: filter by `class1` (RTRW), return a `class2` (RZWP3K) zone.
#' @param df A data frame (or tibble) containing the compatibility matrix with
#'   exactly three columns:
#'   \enumerate{
#'     \item `class1` – RTRW zone names
#'     \item `class2` – RZWP3K zone names
#'     \item `idx_serasi` – numeric compatibility scores
#'   }
#' @param n_alt Integer or `NULL`. Maximum number of alternatives to return.
#'   If `NULL` (default), all qualifying alternatives are returned.
#'   If a positive integer, returns at most that many (after sorting by
#'   descending score and then alphabetically).
#'
#' @return A character vector of alternative zone names (length 0 if none).
#'
#' @examples
#' \dontrun{
#' # Example compatibility matrix
#' mat <- tibble::tribble(
#'   ~class1,                          ~class2,                  ~idx_serasi,
#'   "Kawasan Lindung",                "Suaka",                  1.0,
#'   "Kawasan Perikanan",              "Suaka",                  0.5,
#'   "Kawasan Lindung",                "Taman",                  0.8,
#'   "Kawasan Perikanan",              "Taman",                  1.0,
#'   "Kawasan Budidaya",               "Suaka",                  1.0
#' )
#'
#' # Return at most 2 alternatives for RZWP3K = "Suaka", current RTRW = "Kawasan Lindung"
#' get_alternative_zone("Suaka", "Kawasan Lindung", "RTRW", mat, n_alt = 2)
#' # Returns "Kawasan Budidaya" (score 1.0) – only one qualifies, so returns one.
#' }
#'
#' @export
get_alternative_zone <- function(pair_zone, current_zone, return_type, df, n_alt = NULL) {
  
  # Validate n_alt if provided
  if (!is.null(n_alt)) {
    if (!is.numeric(n_alt) || length(n_alt) != 1 || n_alt < 1) {
      stop("n_alt must be NULL or a positive integer")
    }
    n_alt <- as.integer(n_alt)
  }
  
  # Early exit if pair_zone is missing
  if (is.na(pair_zone) || pair_zone == "") return(character(0))
  
  # Determine filter column and return column based on return_type
  if (return_type == "RTRW") {
    filter_col <- 2   # class2 (RZWP3K)
    return_col <- 1   # class1 (RTRW)
  } else if (return_type == "RZWP3K") {
    filter_col <- 1   # class1 (RTRW)
    return_col <- 2   # class2 (RZWP3K)
  } else {
    stop("return_type must be 'RTRW' or 'RZWP3K'")
  }
  
  # Filter rows where the filter column equals pair_zone
  filtered <- df[df[[filter_col]] == pair_zone, ]
  if (nrow(filtered) == 0) return(character(0))
  
  # Extract candidates and scores
  candidates <- filtered[[return_col]]
  scores <- filtered[[3]]  # idx_serasi
  
  # Find the score of the current zone
  current_idx <- which(candidates == current_zone)
  if (length(current_idx) == 0) {
    # If current_zone is not in the matrix for this pair, we cannot compare.
    # Return all candidates as a fallback (with warning).
    warning("current_zone not found in the filtered data for pair_zone = ", pair_zone,
            ". Returning all candidates.")
    selected <- candidates
  } else {
    current_score <- scores[current_idx[1]]  
    
    # Find candidates with a higher score than current
    higher_mask <- scores > current_score
    if (any(higher_mask)) {
      selected <- candidates[higher_mask]
    } else {
      # If none higher, select candidates with equal score but not the current zone itself
      equal_mask <- scores == current_score & candidates != current_zone
      selected <- candidates[equal_mask]
    }
  }
  
  # Sort selected by descending score and then alphabetically for ties
  if (length(selected) > 0) {
    # Get scores for selected
    sel_scores <- scores[candidates %in% selected]
    ord <- order(-sel_scores, selected)
    selected <- selected[ord]
    
    # Apply limit if n_alt is provided
    if (!is.null(n_alt)) {
      selected <- head(selected, n_alt)
    }
  }
  
  return(selected)
}

#' Compute system recommendation for adjacent cases
#'
#' Uses the top-1 alternatives (`alt_RTRW_1`, `alt_RZWP3K_1`) produced by
#' `get_alternative_zone()` to derive the projected PADAN deltas `dR`/`dZ`,
#' then applies the priority-based recommendation rule. Falls back to the
#' other side (or "Tetap/Koordinasi") when the recommended side has no
#' alternative.
#'
#' @param df Data frame with one row per `id_pu`. Must contain `RTRW`,
#'   `RZWP3K`; optionally `idx_padan`, `idx_padu_final`, `alt_RTRW_1`,
#'   `alt_RZWP3K_1`.
#' @param priority_rtrw Character vector of priority RTRW zones.
#' @param priority_rzwp3k Character vector of priority RZWP3K zones.
#' @param matriks_serasi Long-form SERASI matrix (`class1`, `class2`,
#'   `idx_serasi`).
#' @param alpha Numeric weight in `[0,1]` (default `0.5`).
#' @return Character vector of recommendations, one per row of `df`.
#' @export
compute_adjacent_recommendation <- function(df, priority_rtrw, priority_rzwp3k,
                                            matriks_serasi, alpha = 0.5) {
  if (!all(c("RTRW", "RZWP3K") %in% names(df))) {
    stop("compute_adjacent_recommendation: df must contain 'RTRW' and 'RZWP3K'.")
  }
  
  n <- nrow(df)
  if (n == 0) return(character(0))
  
  rtrw_v <- as.character(df$RTRW)
  rz_v   <- as.character(df$RZWP3K)
  idx_padan_v <- if ("idx_padan"      %in% names(df)) as.numeric(df$idx_padan)      else rep(NA_real_, n)
  idx_padu_v  <- if ("idx_padu_final" %in% names(df)) as.numeric(df$idx_padu_final) else rep(NA_real_, n)
  alt_r <- if ("alt_RTRW_1"   %in% names(df)) as.character(df$alt_RTRW_1)   else rep(NA_character_, n)
  alt_z <- if ("alt_RZWP3K_1" %in% names(df)) as.character(df$alt_RZWP3K_1) else rep(NA_character_, n)
  
  alt_r[alt_r %in% c("", "No alternative")] <- NA_character_
  alt_z[alt_z %in% c("", "No alternative")] <- NA_character_
  
  # Vectorised SERASI lookup
  lookup_keys <- paste(matriks_serasi$class1, matriks_serasi$class2, sep = "||")
  lookup_vals <- matriks_serasi$idx_serasi
  lookup <- function(x, y) {
    lookup_vals[match(paste(x, y, sep = "||"), lookup_keys)]
  }
  
  comp_if_rtrw <- ifelse(!is.na(alt_r) & !is.na(rz_v),   lookup(alt_r, rz_v),   NA_real_)
  comp_if_rz   <- ifelse(!is.na(alt_z) & !is.na(rtrw_v), lookup(rtrw_v, alt_z), NA_real_)
  
  N_if_rtrw <- alpha * comp_if_rtrw + (1 - alpha) * idx_padu_v
  N_if_rz   <- alpha * comp_if_rz   + (1 - alpha) * idx_padu_v
  
  dR <- N_if_rtrw - idx_padan_v
  dZ <- N_if_rz   - idx_padan_v
  
  # Treat missing deltas as "no improvement"
  dR_v <- ifelse(is.na(dR), 0, dR)
  dZ_v <- ifelse(is.na(dZ), 0, dZ)
  
  rtrw_pri <- rtrw_v %in% priority_rtrw
  rz_pri   <- rz_v   %in% priority_rzwp3k
  rtrw_pri[is.na(rtrw_v)] <- FALSE
  rz_pri[is.na(rz_v)]     <- FALSE
  
  rec <- dplyr::case_when(
    rtrw_pri & rz_pri ~ dplyr::case_when(
      dZ_v > dR_v ~ "Ubah RZ",
      dR_v > dZ_v ~ "Ubah RTRW",
      TRUE        ~ "Tetap/Koordinasi"
    ),
    rtrw_pri & dZ_v > 0 ~ "Ubah RZ",
    rz_pri   & dR_v > 0 ~ "Ubah RTRW",
    dR_v > 0 | dZ_v > 0 ~ dplyr::if_else(dR_v >= dZ_v, "Ubah RTRW", "Ubah RZ"),
    TRUE ~ "Tetap/Koordinasi"
  )
  
  no_alt_r <- is.na(alt_r)
  no_alt_z <- is.na(alt_z)
  
  # Fallback if the recommended side has no alternative
  rec <- dplyr::case_when(
    rec == "Ubah RTRW" & no_alt_r & !no_alt_z & dZ_v > 0 ~ "Ubah RZ",
    rec == "Ubah RTRW" & no_alt_r ~ "Tetap/Koordinasi",
    rec == "Ubah RZ"   & no_alt_z & !no_alt_r & dR_v > 0 ~ "Ubah RTRW",
    rec == "Ubah RZ"   & no_alt_z ~ "Tetap/Koordinasi",
    TRUE ~ rec
  )
  
  rec
}

# determine serasi index for the alternative zones

#' Look up idx_serasi value from a compatibility matrix, trying both class orders
#'
#' @description
#' Searches for a matching pair `(class_a, class_b)` in the reference matrix
#' `serasi_df`. If no exact match is found, it tries the reversed order
#' `(class_b, class_a)`. Returns `NA` if neither order yields a match or if
#' any input is `NA`.
#'
#' @param class_a Character string: first class name
#' @param class_b Character string: second class name
#' @param serasi_df Data frame with columns `class1`, `class2`, `idx_serasi`
#'                  (the compatibility matrix)
#'
#' @return A numeric value (the `idx_serasi`) or `NA_real_` if not found.
#'
#' @examples
#' \dontrun{
#' # Sample matrix
#' mat <- data.frame(
#'   class1 = c("A", "B"),
#'   class2 = c("B", "C"),
#'   idx_serasi = c(0.5, 1)
#' )
#'
#' get_alternative_serasi("A", "B", mat)  # returns 0.5 (original order)
#' get_alternative_serasi("B", "A", mat)  # returns 0.5 (reversed order)
#' get_alternative_serasi("X", "Y", mat)  # returns NA
#' }
#'
#' @export
get_alternative_serasi <- function(class_a, class_b, serasi_df) {
  if (is.na(class_a) || is.na(class_b)) return(NA_real_)
  
  # Try original order
  match_row <- serasi_df[serasi_df$class1 == class_a & serasi_df$class2 == class_b, ]
  if (nrow(match_row) == 1) return(match_row$idx_serasi)
  
  # Try reversed order
  match_row <- serasi_df[serasi_df$class1 == class_b & serasi_df$class2 == class_a, ]
  if (nrow(match_row) == 1) return(match_row$idx_serasi)
  
  return(NA_real_)
}

#' Compute top-N alternative zone candidates per row (shared across modules)
#'
#' @description
#' Central helper used by every "Penyusunan Alternatif" module and by the
#' Rekonsiliasi module so the option pools offered to the user are computed
#' exactly the same way. For each row, asks \code{\link{get_alternative_zone}}
#' for better RTRW classes (given the current RZWP3K) and better RZWP3K classes
#' (given the current RTRW), capped at \code{n_alt} per side. Results are
#' widened into \code{alt_RTRW_1..N} and \code{alt_RZWP3K_1..N}.
#'
#' @param df data.frame / tibble / sf with at least columns \code{RTRW},
#'   \code{RZWP3K}. sf input is dropped to geometry internally and the result
#'   is re-attached as sf so downstream \code{st_drop_geometry()} calls still
#'   work.
#' @param matriks_serasi Long-form SERASI matrix: data.frame with
#'   \code{class1}, \code{class2}, \code{idx_serasi}.
#' @param n_alt Integer, max candidates per side (default 5).
#' @return \code{df} augmented with \code{alt_RTRW_1..n_alt},
#'   \code{alt_RZWP3K_1..n_alt}. Short rows are NA-padded.
#' @export
compute_alternative_options <- function(df, matriks_serasi, n_alt = 5L) {
  if (!is.data.frame(df))
    stop("compute_alternative_options: df must be a data.frame.")
  if (!all(c("RTRW", "RZWP3K") %in% names(df)))
    stop("compute_alternative_options: df must contain 'RTRW' and 'RZWP3K'.")
  if (!is.data.frame(matriks_serasi) ||
      !all(c("class1", "class2", "idx_serasi") %in% names(matriks_serasi)))
    stop("compute_alternative_options: matriks_serasi must have class1, class2, idx_serasi.")
  n_alt <- as.integer(n_alt)
  if (is.na(n_alt) || n_alt < 1L)
    stop("compute_alternative_options: n_alt must be a positive integer.")
  
  was_sf   <- inherits(df, "sf")
  geom_col <- if (was_sf) attr(df, "sf_column") else NULL
  
  df_work <- if (was_sf) sf::st_drop_geometry(df) else df
  df_work <- tibble::as_tibble(df_work)
  
  out <- df_work %>%
    dplyr::rowwise() %>%
    dplyr::mutate(
      alt_RTRW_list   = list(get_alternative_zone(
        RZWP3K, RTRW, "RTRW", matriks_serasi, n_alt = n_alt)),
      alt_RZWP3K_list = list(get_alternative_zone(
        RTRW, RZWP3K, "RZWP3K", matriks_serasi, n_alt = n_alt))
    ) %>%
    dplyr::ungroup() %>%
    tidyr::unnest_wider(alt_RTRW_list,   names_sep = "_", names_repair = "unique") %>%
    tidyr::unnest_wider(alt_RZWP3K_list, names_sep = "_", names_repair = "unique") %>%
    dplyr::rename_with(~ gsub("alt_RTRW_list_",   "alt_RTRW_",   .x),
                       dplyr::starts_with("alt_RTRW_list_")) %>%
    dplyr::rename_with(~ gsub("alt_RZWP3K_list_", "alt_RZWP3K_", .x),
                       dplyr::starts_with("alt_RZWP3K_list_"))
  
  if (was_sf && !is.null(geom_col)) {
    out[[geom_col]] <- df[[geom_col]]
    out <- sf::st_as_sf(out, sf_column_name = geom_col)
  }
  out
}

#' Dissolve adjacent feature pairs to one row per `id_pu`
#'
#' @description
#' Takes an sf/data.frame with 2 rows per `id_pu` (one RTRW feature row and
#' one RZWP3K feature row, as produced by `identify_adjacent()`) and returns a
#' 1-row-per-`id_pu` data.frame with side-by-side attributes.
#'
#' Column mapping:
#' \itemize{
#'   \item `id`      → `id_rtrw` + `id_rzwp3k`
#'   \item `RTRW`    → filled from the RTRW side; `RZWP3K` from the RZWP3K side
#'   \item `area_ha` → `area_ha_rtrw` + `area_ha_rzwp3k`
#'   \item everything else → first non-NA value across the two sides
#' }
#'
#' @param sf_obj An `sf` or data.frame in feature form (2 rows per `id_pu`).
#'
#' @return A `tibble` with one row per `id_pu`.
#' @export
dissolve_adjacent_pairs <- function(sf_obj) {
  if (inherits(sf_obj, "sf")) {
    df <- sf::st_drop_geometry(sf_obj)
  } else if (is.data.frame(sf_obj)) {
    df <- as.data.frame(sf_obj, stringsAsFactors = FALSE)
  } else {
    stop("dissolve_adjacent_pairs: 'sf_obj' must be an sf object or data.frame.")
  }
  
  required <- c("id_pu", "RTRW", "RZWP3K")
  missing <- setdiff(required, names(df))
  if (length(missing) > 0) {
    stop("dissolve_adjacent_pairs: missing columns: ",
         paste(missing, collapse = ", "))
  }
  
  rtrw_df <- df[!is.na(df$RTRW), , drop = FALSE]
  rz_df   <- df[!is.na(df$RZWP3K), , drop = FALSE]
  
  if (nrow(rtrw_df) != nrow(rz_df)) {
    stop("dissolve_adjacent_pairs: unequal number of RTRW and RZWP3K rows (",
         nrow(rtrw_df), " vs ", nrow(rz_df), ").")
  }
  if (nrow(rtrw_df) == 0) return(tibble::tibble())
  if (!all(rtrw_df$id_pu == rz_df$id_pu)) {
    stop("dissolve_adjacent_pairs: id_pu mismatch between RTRW and RZWP3K rows.")
  }
  
  out <- tibble::tibble(id_pu = rtrw_df$id_pu)
  if ("id" %in% names(df)) {
    out$id_rtrw   <- rtrw_df$id
    out$id_rzwp3k <- rz_df$id
  }
  out$RTRW   <- as.character(rtrw_df$RTRW)
  out$RZWP3K <- as.character(rz_df$RZWP3K)
  if ("area_ha" %in% names(df)) {
    out$area_ha_rtrw   <- rtrw_df$area_ha
    out$area_ha_rzwp3k <- rz_df$area_ha
  }
  
  handled    <- c("id", "id_pu", "RTRW", "RZWP3K", "area_ha")
  other_cols <- setdiff(intersect(names(rtrw_df), names(rz_df)), handled)
  for (col in other_cols) {
    out[[col]] <- dplyr::coalesce(rtrw_df[[col]], rz_df[[col]])
  }
  
  special <- c("id_pu", "id_rtrw", "id_rzwp3k", "RTRW", "RZWP3K",
               "area_ha_rtrw", "area_ha_rzwp3k")
  front <- intersect(special, names(out))
  rest  <- setdiff(names(out), front)
  out[, c(front, rest), drop = FALSE]
}

#' Expand a dissolved adjacent table back to feature form
#'
#' @description
#' Reverse of `dissolve_adjacent_pairs()`. Takes a 1-row-per-`id_pu` table
#' and returns a 2-rows-per-`id_pu` data.frame (one row per side).
#'
#' @param dissolved_df A data.frame with columns `id_pu`, `RTRW`, `RZWP3K`
#'   (optionally `id_rtrw`/`id_rzwp3k` and `area_ha_rtrw`/`area_ha_rzwp3k`).
#' @param decisions_rtrw_col   Optional column name; if present, its value is
#'   kept only on the RTRW row and set to `NA` on the RZWP3K row.
#' @param decisions_rzwp3k_col Optional column name; if present, its value is
#'   kept only on the RZWP3K row and set to `NA` on the RTRW row.
#'
#' @return A `tibble` with 2 rows per `id_pu` (`id`, `id_pu`, `RTRW`, `RZWP3K`,
#'   `area_ha` restored).
#' @export
undissolve_adjacent_pairs <- function(dissolved_df,
                                      decisions_rtrw_col   = NULL,
                                      decisions_rzwp3k_col = NULL) {
  df <- as.data.frame(dissolved_df, stringsAsFactors = FALSE)
  
  if (!"id_pu"  %in% names(df)) stop("undissolve_adjacent_pairs: 'id_pu' missing.")
  if (!"RTRW"   %in% names(df)) stop("undissolve_adjacent_pairs: 'RTRW' missing.")
  if (!"RZWP3K" %in% names(df)) stop("undissolve_adjacent_pairs: 'RZWP3K' missing.")
  
  has_ids        <- all(c("id_rtrw", "id_rzwp3k") %in% names(df))
  has_area_split <- all(c("area_ha_rtrw", "area_ha_rzwp3k") %in% names(df))
  n <- nrow(df)
  if (n == 0) return(tibble::tibble())
  
  ids_rtrw   <- if (has_ids) df$id_rtrw   else seq_len(n)
  ids_rzwp3k <- if (has_ids) df$id_rzwp3k else seq_len(n)
  
  special <- c("id_rtrw", "id_rzwp3k", "RTRW", "RZWP3K",
               "area_ha_rtrw", "area_ha_rzwp3k")
  common_cols <- setdiff(names(df), special)
  
  row_rtrw <- df[, common_cols, drop = FALSE]
  row_rtrw$id     <- ids_rtrw
  row_rtrw$RTRW   <- as.character(df$RTRW)
  row_rtrw$RZWP3K <- NA_character_
  if (has_area_split) row_rtrw$area_ha <- df$area_ha_rtrw
  
  row_rz <- df[, common_cols, drop = FALSE]
  row_rz$id     <- ids_rzwp3k
  row_rz$RTRW   <- NA_character_
  row_rz$RZWP3K <- as.character(df$RZWP3K)
  if (has_area_split) row_rz$area_ha <- df$area_ha_rzwp3k
  
  if (!is.null(decisions_rtrw_col) && decisions_rtrw_col %in% names(row_rz)) {
    row_rz[[decisions_rtrw_col]] <- NA
  }
  if (!is.null(decisions_rzwp3k_col) && decisions_rzwp3k_col %in% names(row_rtrw)) {
    row_rtrw[[decisions_rzwp3k_col]] <- NA
  }
  
  # Ensure identical column ordering before interleaving
  all_cols <- union(names(row_rtrw), names(row_rz))
  for (c_ in setdiff(all_cols, names(row_rtrw))) row_rtrw[[c_]] <- NA
  for (c_ in setdiff(all_cols, names(row_rz)))   row_rz[[c_]]   <- NA
  row_rtrw <- row_rtrw[, all_cols, drop = FALSE]
  row_rz   <- row_rz[,   all_cols, drop = FALSE]
  
  out_list <- vector("list", 2 * n)
  for (i in seq_len(n)) {
    out_list[[2 * i - 1]] <- row_rtrw[i, , drop = FALSE]
    out_list[[2 * i]]     <- row_rz[i,   , drop = FALSE]
  }
  dplyr::bind_rows(out_list)
}

#' Determine alternative zones and create an Excel workbook with dropdowns
#'
#' @param idx_padan_map_filter sf object. For step = "step2", must contain
#'   columns: id, id_pu, RTRW, RZWP3K, admin, area_ha, length, idx_serasi. For
#'   step = "step1", must contain columns: id_pu, id_rtrw, id_rzwp3k, RTRW,
#'   RZWP3K, area_ha, idx_serasi. The row order matters for step2's
#'   lead/lag operations.
#' @param serasi_matrix data.frame or tibble. Compatibility matrix used by
#'   `get_alternative_zone()`.
#' @param step character. Either "step2" (default, uses lead/lag on
#'   neighboring rows' RTRW/RZWP3K to derive alternatives) or "step1" (uses
#'   each row's own RTRW/RZWP3K directly, no lead/lag).
#' @param n_alt integer. Number of alternatives to consider (passed to
#'   `get_alternative_zone`). Default = 5.
#' @param output_dir character. Directory where the output Excel file will be
#'   saved. The file will be named "adjacent_alternative_zones_selections.xlsx"
#'   for step2, or "overlaps_alternative_zones_selections.xlsx" for step1.
#'   Default = "." (current working directory).
#' @param dissolve_step2 logical. If TRUE, dissolve paired rows before
#'   generating alternatives for step2.
#' @param compute_recommendation logical. If TRUE, compute the system
#'   recommendation before writing the template and lock the non-changing
#'   side. Only supported for step = "step2".
#' @param priority_rtrw character vector. RTRW zones marked as priority.
#'   Required when `compute_recommendation = TRUE`.
#' @param priority_rzwp3k character vector. RZWP3K zones marked as priority.
#'   Required when `compute_recommendation = TRUE`.
#' @param alpha numeric in `[0,1]`. Weight used in the PADAN formula.
#'   Required when `compute_recommendation = TRUE`.
#'
#' @return A list with two components:
#'   \item{workbook}{The openxlsx workbook object.}
#'   \item{data}{The final cleaned data frame.}
determine_alternative_zones <- function(idx_padan_map_filter,
                                        serasi_matrix,
                                        step = c("step2", "step1"),
                                        n_alt = 5,
                                        output_dir = ".",
                                        dissolve_step2 = TRUE,
                                        compute_recommendation = FALSE,
                                        priority_rtrw    = NULL,
                                        priority_rzwp3k  = NULL,
                                        alpha = 0.5,
                                        file_name = NULL) {
  
  step <- match.arg(step)
  
  if (!require(openxlsx)) stop("Package 'openxlsx' is required but not installed.")
  if (!require(dplyr))    stop("Package 'dplyr' is required but not installed.")
  if (!require(tidyr))    stop("Package 'tidyr' is required but not installed.")
  if (!require(sf))       stop("Package 'sf' is required but not installed.")
  
  if (!inherits(idx_padan_map_filter, "sf")) {
    stop("'idx_padan_map_filter' must be an sf object.")
  }
  if (nrow(idx_padan_map_filter) == 0) {
    warning("Input idx_padan_map_filter has 0 rows. Returning empty workbook.")
    wb <- createWorkbook()
    addWorksheet(wb, "Data")
    addWorksheet(wb, "Validation_Lists")
    return(list(workbook = wb, data = data.frame()))
  }
  if (!is.data.frame(serasi_matrix)) {
    stop("'serasi_matrix' must be a data.frame or tibble.")
  }
  matriks_serasi <- serasi_matrix
  input_cols <- names(idx_padan_map_filter)
  
  if (compute_recommendation && step != "step2") {
    stop("compute_recommendation = TRUE is only supported for step = 'step2'.")
  }

  if (step == "step2") {
    input_is_dissolved <- all(c("id_rtrw", "id_rzwp3k") %in% input_cols) &&
      !"id" %in% input_cols
    
    if (dissolve_step2) {
      if (input_is_dissolved) {
        work <- sf::st_drop_geometry(idx_padan_map_filter)
      } else {
        required_cols <- c("id", "id_pu", "id_group", "RTRW", "RZWP3K",
                           "admin", "area_ha", "length", "idx_serasi")
        missing <- setdiff(required_cols, input_cols)
        if (length(missing) > 0)
          stop("Input data missing required columns: ",
               paste(missing, collapse = ", "))
        work <- dissolve_adjacent_pairs(idx_padan_map_filter)
      }
      
      base_cols <- c("id_pu", "id_group", "id_rtrw", "id_rzwp3k",
                     "RTRW", "RZWP3K", "admin",
                     "area_ha_rtrw", "area_ha_rzwp3k",
                     "length", "idx_serasi")
      base_cols <- intersect(base_cols, names(work))
      
      idx_padan_map_alt <- compute_alternative_options(
        work, matriks_serasi, n_alt = n_alt)
      
      if (compute_recommendation) {
        if (is.null(priority_rtrw) || is.null(priority_rzwp3k)) {
          stop("compute_recommendation = TRUE requires non-NULL ",
               "priority_rtrw and priority_rzwp3k.")
        }
        rec_vec <- compute_adjacent_recommendation(
          df              = idx_padan_map_alt,
          priority_rtrw   = priority_rtrw,
          priority_rzwp3k = priority_rzwp3k,
          matriks_serasi  = matriks_serasi,
          alpha           = alpha
        )
        idx_padan_map_alt$recommendation <- rec_vec
        idx_padan_map_alt <- idx_padan_map_alt %>%
          mutate(
            alt_RTRW   = dplyr::if_else(recommendation == "Ubah RTRW",
                                        NA_character_, as.character(RTRW)),
            alt_RZWP3K = dplyr::if_else(recommendation == "Ubah RZ",
                                        NA_character_, as.character(RZWP3K))
          )
        
        df_export <- idx_padan_map_alt %>%
          filter(!is.na(id_pu) & id_pu != "") %>%
          select(all_of(base_cols), recommendation, alt_RTRW, alt_RZWP3K,
                 starts_with("alt_RTRW_"), starts_with("alt_RZWP3K_"))
      } else {
        df_export <- idx_padan_map_alt %>%
          filter(!is.na(id_pu) & id_pu != "") %>%
          select(all_of(base_cols),
                 starts_with("alt_RTRW_"), starts_with("alt_RZWP3K_")) %>%
          mutate(alt_RTRW = NA_character_, alt_RZWP3K = NA_character_) %>%
          select(all_of(base_cols), alt_RTRW, alt_RZWP3K, everything())
      }
      
    } else {
      required_cols <- c("id", "id_pu", "id_group", "RTRW", "RZWP3K",
                         "admin", "area_ha", "length", "idx_serasi")
      missing <- setdiff(required_cols, input_cols)
      if (length(missing) > 0)
        stop("Input data missing required columns: ",
             paste(missing, collapse = ", "))
      base_cols <- required_cols
      
      idx_padan_map_alt <- idx_padan_map_filter %>%
        mutate(RZWP3K_plus1 = lead(RZWP3K), RTRW_minus1 = lag(RTRW)) %>%
        rowwise() %>%
        mutate(
          alt_RTRW_list   = list(get_alternative_zone(RZWP3K_plus1, RTRW, "RTRW",
                                                      matriks_serasi, n_alt = n_alt)),
          alt_RZWP3K_list = list(get_alternative_zone(RTRW_minus1, RZWP3K, "RZWP3K",
                                                      matriks_serasi, n_alt = n_alt))
        ) %>%
        ungroup() %>%
        unnest_wider(alt_RTRW_list,   names_sep = "_", names_repair = "unique") %>%
        unnest_wider(alt_RZWP3K_list, names_sep = "_", names_repair = "unique") %>%
        select(-RZWP3K_plus1, -RTRW_minus1) %>%
        rename_with(~ gsub("alt_RTRW_list_",   "alt_RTRW_",   .x),
                    starts_with("alt_RTRW_list_")) %>%
        rename_with(~ gsub("alt_RZWP3K_list_", "alt_RZWP3K_", .x),
                    starts_with("alt_RZWP3K_list_"))
      
      df_export <- idx_padan_map_alt %>%
        st_drop_geometry() %>%
        filter(!is.na(id_pu) & id_pu != "") %>%
        select(all_of(base_cols),
               starts_with("alt_RTRW_"), starts_with("alt_RZWP3K_")) %>%
        mutate(alt_RTRW = NA_character_, alt_RZWP3K = NA_character_) %>%
        select(all_of(base_cols), alt_RTRW, alt_RZWP3K, everything())
    }
    
  } else {
    # step == "step1"
    required_cols <- c("id_pu", "id_rtrw", "id_rzwp3k", "RTRW", "RZWP3K",
                       "admin", "area_ha", "idx_serasi")
    base_cols     <- required_cols
    missing <- setdiff(required_cols, input_cols)
    if (length(missing) > 0)
      stop("Input data missing required columns: ",
           paste(missing, collapse = ", "))
    
    idx_padan_map_alt <- compute_alternative_options(
      idx_padan_map_filter, matriks_serasi, n_alt = n_alt)
    
    df_export <- idx_padan_map_alt %>%
      st_drop_geometry() %>%
      filter(!is.na(id_pu) & id_pu != "") %>%
      select(all_of(base_cols),
             starts_with("alt_RTRW_"), starts_with("alt_RZWP3K_")) %>%
      mutate(alt_RTRW = NA_character_, alt_RZWP3K = NA_character_) %>%
      select(all_of(base_cols), alt_RTRW, alt_RZWP3K, everything())
  }
  
  rtrw_cols   <- grep("^alt_RTRW_",   names(df_export), value = TRUE)
  rzwp3k_cols <- grep("^alt_RZWP3K_", names(df_export), value = TRUE)
  
  clean_alternatives <- function(df, cols, actual_col) {
    mat    <- as.matrix(df[, cols, drop = FALSE])
    actual <- as.character(df[[actual_col]])
    
    cleaned <- t(apply(cbind(mat, actual), 1, function(x) {
      act  <- x[length(x)]
      cand <- x[-length(x)]
      u <- unique(cand[!is.na(cand) & cand != "" & cand != "No alternative"])
      if (length(u) == 0) u <- "No alternative"
      if (!is.na(act) && nzchar(act) && !act %in% u) {
        u <- c(u, act)
      }
      c(u, rep(NA_character_, length(cols) + 1L - length(u)))
    }))
    
    out <- as.data.frame(cleaned, stringsAsFactors = FALSE)
    names(out) <- c(cols, paste0(actual_col, "_actual"))
    out
  }
  
  df_lists_rtrw   <- clean_alternatives(df_export, rtrw_cols,   "RTRW")
  df_lists_rzwp3k <- clean_alternatives(df_export, rzwp3k_cols, "RZWP3K")
  df_validation_lists <- cbind(df_lists_rtrw, df_lists_rzwp3k)
  names(df_validation_lists) <- c(
    paste0("RTRW_",   seq_len(ncol(df_lists_rtrw))),
    paste0("RZWP3K_", seq_len(ncol(df_lists_rzwp3k)))
  )

  df_export_clean <- df_export %>% select(-all_of(c(rtrw_cols, rzwp3k_cols)))
  
  df_export_clean <- df_export_clean %>%
    dplyr::mutate(use_recommendation = "Ya") %>%
    dplyr::relocate(use_recommendation, .after = alt_RZWP3K)

  wb <- createWorkbook()
  addWorksheet(wb, "Data")
  addWorksheet(wb, "Validation_Lists")
  writeData(wb, "Data", df_export_clean, startRow = 1, startCol = 1)
  writeData(wb, "Validation_Lists", df_validation_lists, startRow = 1, startCol = 1)
  
  # Alternating group colouring
  unique_pu <- unique(df_export_clean$id_pu)
  if (length(unique_pu) > 0) {
    style_group1 <- createStyle(fgFill = "#DCE6F1")
    style_group2 <- createStyle(fgFill = "#FFFFFF")
    for (i in seq_along(unique_pu)) {
      rows_excel <- which(df_export_clean$id_pu == unique_pu[i]) + 1
      style <- if (i %% 2 == 1) style_group1 else style_group2
      addStyle(wb, "Data", style = style, rows = rows_excel,
               cols = 1:ncol(df_export_clean), gridExpand = TRUE)
    }
  }
  
  alt_rtrw_col_idx   <- which(names(df_export_clean) == "alt_RTRW")
  alt_rzwp3k_col_idx <- which(names(df_export_clean) == "alt_RZWP3K")
  rtrw_start   <- int2col(1)
  rtrw_end     <- int2col(length(rtrw_cols) + 1)
  rzwp3k_start <- int2col(length(rtrw_cols) + 2)
  rzwp3k_end   <- int2col(length(rtrw_cols) + 1 + length(rzwp3k_cols) + 1)
  
  get_contiguous_blocks <- function(indices) {
    if (length(indices) == 0) return(list())
    split(indices, cumsum(c(1, diff(indices) != 1)))
  }
  
  has_alt_rtrw   <- df_lists_rtrw[, 1]   != "No alternative"
  has_alt_rzwp3k <- df_lists_rzwp3k[, 1] != "No alternative"
  
  if (compute_recommendation && "recommendation" %in% names(df_export_clean)) {
    rec <- df_export_clean$recommendation
    
    rtrw_editable   <- rec == "Ubah RTRW" & has_alt_rtrw
    rz_editable     <- rec == "Ubah RZ"   & has_alt_rzwp3k
    valid_rows_rtrw   <- which(rtrw_editable) + 1
    valid_rows_rzwp3k <- which(rz_editable)   + 1
    
    for (block in get_contiguous_blocks(valid_rows_rtrw)) {
      start_r <- min(block); end_r <- max(block)
      dataValidation(wb, "Data", cols = alt_rtrw_col_idx, rows = start_r:end_r,
                     type = "list",
                     value = sprintf("'Validation_Lists'!$%s%d:$%s%d",
                                     rtrw_start, start_r, rtrw_end, start_r))
    }
    for (block in get_contiguous_blocks(valid_rows_rzwp3k)) {
      start_r <- min(block); end_r <- max(block)
      dataValidation(wb, "Data", cols = alt_rzwp3k_col_idx, rows = start_r:end_r,
                     type = "list",
                     value = sprintf("'Validation_Lists'!$%s%d:$%s%d",
                                     rzwp3k_start, start_r, rzwp3k_end, start_r))
    }
    
    gray_style  <- createStyle(fgFill = "#E0E0E0")
    black_style <- createStyle(fgFill = "#000000", fontColour = "#000000")
    
    locked_rtrw <- which(rec != "Ubah RTRW") + 1
    locked_rz   <- which(rec != "Ubah RZ")   + 1
    if (length(locked_rtrw) > 0)
      addStyle(wb, "Data", style = gray_style,
               cols = alt_rtrw_col_idx, rows = locked_rtrw, gridExpand = FALSE)
    if (length(locked_rz) > 0)
      addStyle(wb, "Data", style = gray_style,
               cols = alt_rzwp3k_col_idx, rows = locked_rz, gridExpand = FALSE)
    
    for (r in which(rec == "Ubah RTRW" & !has_alt_rtrw) + 1)
      addStyle(wb, "Data", style = black_style, cols = alt_rtrw_col_idx, rows = r)
    for (r in which(rec == "Ubah RZ" & !has_alt_rzwp3k) + 1)
      addStyle(wb, "Data", style = black_style, cols = alt_rzwp3k_col_idx, rows = r)
    
  } else {
    valid_rows_rtrw   <- which(has_alt_rtrw)   + 1
    valid_rows_rzwp3k <- which(has_alt_rzwp3k) + 1
    for (block in get_contiguous_blocks(valid_rows_rtrw)) {
      start_r <- min(block); end_r <- max(block)
      dataValidation(wb, "Data", cols = alt_rtrw_col_idx, rows = start_r:end_r,
                     type = "list",
                     value = sprintf("'Validation_Lists'!$%s%d:$%s%d",
                                     rtrw_start, start_r, rtrw_end, start_r))
    }
    for (block in get_contiguous_blocks(valid_rows_rzwp3k)) {
      start_r <- min(block); end_r <- max(block)
      dataValidation(wb, "Data", cols = alt_rzwp3k_col_idx, rows = start_r:end_r,
                     type = "list",
                     value = sprintf("'Validation_Lists'!$%s%d:$%s%d",
                                     rzwp3k_start, start_r, rzwp3k_end, start_r))
    }
    
    black_style <- createStyle(fgFill = "#000000", fontColour = "#000000")
    for (r in which(!has_alt_rtrw) + 1)
      addStyle(wb, "Data", style = black_style, cols = alt_rtrw_col_idx, rows = r)
    for (r in which(!has_alt_rzwp3k) + 1)
      addStyle(wb, "Data", style = black_style, cols = alt_rzwp3k_col_idx, rows = r)
  }
  
  use_rec_col_idx <- which(names(df_export_clean) == "use_recommendation")
  if (length(use_rec_col_idx) == 1) {
    dataValidation(
      wb, "Data",
      cols = use_rec_col_idx,
      rows = 2:(nrow(df_export_clean) + 1),
      type = "list",
      value = '"Ya,Tidak"',
      allowBlank = FALSE,
      showErrorMsg = TRUE
    )
  }
  
  freezePane(wb, "Data", firstRow = TRUE)
  if (!dir.exists(output_dir)) dir.create(output_dir, recursive = TRUE)
  output_filename <- if (!is.null(file_name) && nzchar(trimws(file_name))) {
    file_name
  } else if (step == "step2") {
    "adjacent_alternative_zones_selections.xlsx"
  } else {
    "overlaps_alternative_zones_selections.xlsx"
  }
  saveWorkbook(wb, file.path(output_dir, output_filename), overwrite = TRUE)
  
  return_data <- df_export_clean
  alt_cols <- c(grep("^alt_RTRW_[0-9]+$",   names(df_export), value = TRUE),
                grep("^alt_RZWP3K_[0-9]+$", names(df_export), value = TRUE))
  if (length(alt_cols) > 0 &&
      "id_pu" %in% names(df_export) &&
      "id_pu" %in% names(return_data)) {
    idx <- match(as.character(return_data$id_pu),
                 as.character(df_export$id_pu))
    for (col in alt_cols) {
      return_data[[col]] <- df_export[[col]][idx]
    }
  }
  
  invisible(list(workbook = wb, data = return_data))
}

#' Calculate economic values (NPV) from land use/cover distributions
#'
#' This function performs the full economic assessment (Stages 7.1–7.3) for
#' RTRW and RZWP3K zones. It computes actual and recommended land cover
#' distributions, NPV per hectare, and total economic values, then joins
#' the results back to the input spatial feature set.
#'
#' @param alt_map_with_decision An `sf` object containing planning units,
#'   with columns: `id`, `id_pu`, `RTRW`, `RZWP3K`, and `area_ha` (or as
#'   specified). The geometry is preserved.
#' @param npv_lulc A data frame with LULC classes and their NPV per hectare
#'   (columns as expected by `calculate_npv_ha_per_unit()`).
#' @param matriks_land_distribution_rtrw A matrix or data frame of land
#'   distribution rules for RTRW zones.
#' @param matriks_land_distribution_rzwp3k A matrix or data frame of land
#'   distribution rules for RZWP3K zones.
#' @param class_name Character. Name of the LULC class column (used in pivoting).
#'   Default `"LC"`. This must match the class names in the matrix tables.
#' @param id_pu Character. Name of the planning unit ID column. Default `"id_pu"`.
#' @param area_col Character. Name of the area column (in hectares). Default
#'   `"area_ha"`.
#' @param id_col Character. Name of the unique feature ID column (for merging).
#'   Default `"id"`.
#'
#' @return An `sf` object identical to `alt_map_with_decision` but augmented
#'   with additional columns:
#'   - `npv_ha_actual_rtrw`, `npv_ha_actual_rzwp3k`
#'   - `npv_ha_recom_rtrw`, `npv_ha_recom_rzwp3k`
#'   - `econ_rtrw_actual`, `econ_rtrw_recom`, `econ_rtrw_delta`
#'   - `econ_rzwp3k_actual`, `econ_rzwp3k_recom`, `econ_rzwp3k_delta`
#'
#' @importFrom dplyr filter select left_join mutate rename all_of
#' @importFrom tidyr pivot_wider
#' @importFrom sf st_drop_geometry
#' @export
calculate_economic_npv <- function(
    alt_map_with_decision,
    npv_lulc,
    matriks_land_distribution_rtrw,
    matriks_land_distribution_rzwp3k,
    class_name = "LC",
    id_pu = "id_pu",
    area_col = "area_ha",
    id_col = "id"
) {
  # Input validation 
  required_cols <- c(id_col, id_pu, "RTRW", "RZWP3K", area_col)
  missing <- setdiff(required_cols, names(alt_map_with_decision))
  if (length(missing) > 0) {
    stop("alt_map_with_decision missing columns: ", paste(missing, collapse = ", "))
  }
  
  # Filter planning units with non-NA zone assignments
  pu_rtrw <- alt_map_with_decision %>%
    dplyr::filter(!is.na(RTRW)) %>%
    dplyr::select(-RZWP3K)
  
  pu_rzwp3k <- alt_map_with_decision %>%
    dplyr::filter(!is.na(RZWP3K)) %>%
    dplyr::select(-RTRW)
  
  # Helper to get distribution (long format)
  get_distribution <- function(pu, matrix_tbl, zone_type) {
    calculate_land_distribution(
      pu = pu,
      id_pu = id_pu,
      lulc_class = class_name,
      calculate_from_matrix = TRUE,
      matrix_tbl = matrix_tbl,
      selected_zone = zone_type
    )
  }
  
  # RTRW actual
  land_dist_rtrw_long <- get_distribution(pu_rtrw, matriks_land_distribution_rtrw, "RTRW")
  land_dist_rtrw_wide <- land_dist_rtrw_long %>%
    tidyr::pivot_wider(
      names_from = all_of(class_name),
      values_from = proportion,
      values_fill = 0
    )
  land_dist_rtrw <- sf::st_drop_geometry(pu_rtrw) %>%
    dplyr::left_join(land_dist_rtrw_wide, by = id_pu)
  
  # RZWP3K actual
  land_dist_rzwp3k_long <- get_distribution(pu_rzwp3k, matriks_land_distribution_rzwp3k, "RZWP3K")
  land_dist_rzwp3k_wide <- land_dist_rzwp3k_long %>%
    tidyr::pivot_wider(
      names_from = all_of(class_name),
      values_from = proportion,
      values_fill = 0
    )
  land_dist_rzwp3k <- sf::st_drop_geometry(pu_rzwp3k) %>%
    dplyr::left_join(land_dist_rzwp3k_wide, by = id_pu)
  
  # Actual NPV/ha
  npv_actual_rtrw <- calculate_npv_ha_per_unit(land_dist_rtrw, npv_lulc) %>%
    dplyr::rename(npv_ha_actual_rtrw = npv_ha)
  
  npv_actual_rzwp3k <- calculate_npv_ha_per_unit(land_dist_rzwp3k, npv_lulc) %>%
    dplyr::rename(npv_ha_actual_rzwp3k = npv_ha)
  
  # Recommended LULC distribution and NPV/ha
  # RTRW recommended
  land_dist_rtrw_recom_only <- calculate_land_distribution(
    pu = pu_rtrw,
    id_pu = id_pu,
    lulc_class = class_name,
    calculate_from_matrix = TRUE,
    matrix_tbl = matriks_land_distribution_rtrw,
    selected_zone = "alt_RTRW"
  ) %>%
    tidyr::pivot_wider(
      names_from = all_of(class_name),
      values_from = proportion,
      values_fill = 0
    ) %>%
    sf::st_drop_geometry()
  
  land_dist_rtrw_recom <- npv_actual_rtrw %>%
    dplyr::left_join(land_dist_rtrw_recom_only, by = id_pu)
  
  # RZWP3K recommended
  land_dist_rzwp3k_recom_only <- calculate_land_distribution(
    pu = pu_rzwp3k,
    id_pu = id_pu,
    lulc_class = class_name,
    calculate_from_matrix = TRUE,
    matrix_tbl = matriks_land_distribution_rzwp3k,
    selected_zone = "alt_RZWP3K"
  ) %>%
    tidyr::pivot_wider(
      names_from = all_of(class_name),
      values_from = proportion,
      values_fill = 0
    ) %>%
    sf::st_drop_geometry()
  
  land_dist_rzwp3k_recom <- npv_actual_rzwp3k %>%
    dplyr::left_join(land_dist_rzwp3k_recom_only, by = id_pu)
  
  # Recommended NPV/ha
  npv_recom_rtrw <- calculate_npv_ha_per_unit(land_dist_rtrw_recom, npv_lulc) %>%
    dplyr::rename(npv_ha_recom_rtrw = npv_ha)
  
  npv_recom_rzwp3k <- calculate_npv_ha_per_unit(land_dist_rzwp3k_recom, npv_lulc) %>%
    dplyr::rename(npv_ha_recom_rzwp3k = npv_ha)
  
  # Total economic values
  # RTRW
  npv_rtrw <- npv_recom_rtrw %>%
    dplyr::mutate(
      econ_rtrw_actual = .data[[area_col]] * npv_ha_actual_rtrw,
      econ_rtrw_recom  = .data[[area_col]] * npv_ha_recom_rtrw,
      econ_rtrw_delta  = econ_rtrw_recom - econ_rtrw_actual
    )
  
  # RZWP3K
  npv_rzwp3k <- npv_recom_rzwp3k %>%
    dplyr::mutate(
      econ_rzwp3k_actual = .data[[area_col]] * npv_ha_actual_rzwp3k,
      econ_rzwp3k_recom  = .data[[area_col]] * npv_ha_recom_rzwp3k,
      econ_rzwp3k_delta  = econ_rzwp3k_recom - econ_rzwp3k_actual
    )
  
  # Merge into final map
  # Identify new columns not already in alt_map_with_decision
  new_cols_rtrw <- setdiff(names(npv_rtrw), names(alt_map_with_decision))
  new_cols_rzwp3k <- setdiff(names(npv_rzwp3k), names(alt_map_with_decision))
  
  adjacent_economy_map <- alt_map_with_decision %>%
    dplyr::left_join(
      npv_rtrw %>% dplyr::select(dplyr::all_of(c(id_col, id_pu, new_cols_rtrw))),
      by = c(id_col, id_pu)
    ) %>%
    dplyr::left_join(
      npv_rzwp3k %>% dplyr::select(dplyr::all_of(c(id_col, id_pu, new_cols_rzwp3k))),
      by = c(id_col, id_pu)
    )
  
  return(adjacent_economy_map)
}

#' Generate an Excel file for reconciliation with dropdown validation
#'
#' This function creates an Excel workbook containing spatial reconciliation data
#' and provides dropdown lists for manual decision entries. It takes an `sf`
#' object, extracts its attribute table, adds decision columns, and sets up
#' data validation using predefined priority options. 
#'
#' @param recon_map An `sf` object (spatial data frame) containing the
#'   reconciliation map. Its geometry column is dropped before writing to Excel.
#' @param rtrw_prioritas A data frame with a column named `"RTRW"` containing
#'   the valid priority options for the RTRW decision dropdown. Non-`NA` values
#'   are used as the list of choices.
#' @param rzwp3k_prioritas A data frame with a column named `"RZWP3K"` containing
#'   the valid priority options for the RZWP3K decision dropdown. Non-`NA` values
#'   are used as the list of choices.
#' @param step Integer, must be `1` or `2`. If `2`, the workbook contains two
#'   decision columns (`decision_rtrw` and `decision_rzwp3k`) with separate
#'   dropdown lists. If `1`, only one column (`user_decision`) is added, with a
#'   dropdown combining both lists (simple concatenation, no deduplication).
#' @param output_dir Character string specifying the directory where the Excel
#'   file will be saved. The directory is created recursively if it does not exist.
#' @param file_name Character string giving the name of the output Excel file.
#'   Defaults to `"recon_map.xlsx"`.
#' @param group_col Character string naming a column in `recon_map` to group rows
#'   for alternating background colors. If `NULL` (default), the function looks
#'   for a column named `"id_pu"`; if found, it is used. If no suitable column
#'   exists, no row coloring is applied.
#'
#' @return The function is called for its side effect of creating an Excel file.
#'   It returns `NULL` invisibly.
#'
#' @details The workbook now contains three sheets:
#' \itemize{
#'   \item **Data**: Main data with dropdown validations.
#'   \item **Lists**: Option lists for dropdowns.
#'   \item **Glossary**: Column descriptions extracted from the documentation.
#' }
#' Additionally, the header row and the first four columns of the **Data** sheet
#' are frozen for easier navigation.
#'
#' @examples
#' \dontrun{
#' # Step 2 with grouping and glossary
#' generate_reconciliation_excel(recon_sf, rtrw_prior, rzp3k_prior, 
#'                               step = 2, output_dir = "out",
#'                               group_col = "id_pu")
#' }
#'
#' @importFrom openxlsx createWorkbook addWorksheet writeData dataValidation
#'   saveWorkbook createStyle addStyle freezePane
#' @importFrom sf st_drop_geometry
#' @export
generate_reconciliation_excel <- function(recon_map, 
                                          rtrw_prioritas, 
                                          rzwp3k_prioritas, 
                                          output_dir, 
                                          step, 
                                          file_name = "recon_map.xlsx",
                                          group_col = NULL,
                                          dissolve_adjacent = TRUE,
                                          matriks_serasi = NULL,
                                          narrow_options = FALSE,
                                          n_alt = 5L) {
  
  if (missing(step) || !(step %in% c(1, 2))) {
    stop("'step' must be explicitly provided and must be either 1 or 2.")
  }
  
  if (!requireNamespace("openxlsx", quietly = TRUE)) stop("package 'openxlsx' is required.")
  if (!requireNamespace("sf", quietly = TRUE)) stop("package 'sf' is required.")
  
  if (step == 2 && isTRUE(dissolve_adjacent)) {
    df_flat <- dissolve_adjacent_pairs(recon_map)
  } else {
    df_flat <- sf::st_drop_geometry(recon_map)
  }
  
  if (step == 2) {
    df_flat$user_decision_rtrw   <- NA_character_
    df_flat$user_decision_rzwp3k <- NA_character_
  } else { 
    df_flat$user_decision <- NA_character_
  }
  
  # ---- Narrowed per-row option pools -------------------------------------
  narrow_options <- isTRUE(narrow_options) &&
    !is.null(matriks_serasi) &&
    all(c("RTRW", "RZWP3K") %in% names(df_flat)) &&
    nrow(df_flat) > 0
  
  option_matrix <- NULL
  combined_opts <- character(0)  
  
  if (narrow_options) {
    df_alt <- tryCatch(
      compute_alternative_options(df_flat, matriks_serasi, n_alt = n_alt),
      error = function(e) {
        message("compute_alternative_options failed in template: ", e$message)
        NULL
      }
    )
    if (is.null(df_alt)) narrow_options <- FALSE
  }
  
  if (narrow_options) {
    alt_cols_r <- grep("^alt_RTRW_[0-9]+$",   names(df_alt), value = TRUE)
    alt_cols_z <- grep("^alt_RZWP3K_[0-9]+$", names(df_alt), value = TRUE)
    
    collect <- function(row_df, alt_cols, actual_col) {
      pool <- as.character(row_df[[actual_col]])
      for (col in alt_cols) {
        v <- as.character(row_df[[col]])
        if (!is.na(v) && nzchar(v) && v != "No alternative") pool <- c(pool, v)
      }
      unique(pool[!is.na(pool) & nzchar(pool)])
    }
    
    if (identical(step, 2L)) {
      rtrw_pool <- lapply(seq_len(nrow(df_alt)), function(i) {
        collect(df_alt[i, , drop = FALSE], alt_cols_r, "RTRW")
      })
      rz_pool <- lapply(seq_len(nrow(df_alt)), function(i) {
        collect(df_alt[i, , drop = FALSE], alt_cols_z, "RZWP3K")
      })
      
      if (all(c("id_rtrw", "id_rzwp3k") %in% names(df_alt))) {
        id_r <- as.character(df_alt$id_rtrw)
        id_z <- as.character(df_alt$id_rzwp3k)
        for (f in unique(id_r)) {
          idx <- which(id_r == f)
          if (length(idx) > 1) {
            common <- Reduce(intersect, rtrw_pool[idx])
            for (j in idx) rtrw_pool[[j]] <- common
          }
        }
        for (f in unique(id_z)) {
          idx <- which(id_z == f)
          if (length(idx) > 1) {
            common <- Reduce(intersect, rz_pool[idx])
            for (j in idx) rz_pool[[j]] <- common
          }
        }
      }
      
      max_r <- max(1L, max(vapply(rtrw_pool, length, integer(1))))
      max_z <- max(1L, max(vapply(rz_pool,   length, integer(1))))
      rtrw_mat <- matrix(NA_character_, nrow(df_alt), max_r)
      rz_mat   <- matrix(NA_character_, nrow(df_alt), max_z)
      for (i in seq_len(nrow(df_alt))) {
        v <- rtrw_pool[[i]]; if (length(v) > 0) rtrw_mat[i, seq_along(v)] <- v
        v <- rz_pool[[i]];   if (length(v) > 0) rz_mat[i,   seq_along(v)] <- v
      }
      option_matrix <- cbind(
        as.data.frame(rtrw_mat, stringsAsFactors = FALSE),
        as.data.frame(rz_mat,   stringsAsFactors = FALSE)
      )
      names(option_matrix) <- c(paste0("RTRW_",   seq_len(max_r)),
                                paste0("RZWP3K_", seq_len(max_z)))
    } else {
      pool_list <- lapply(seq_len(nrow(df_alt)), function(i) {
        pool <- c(as.character(df_alt$RTRW[i]), as.character(df_alt$RZWP3K[i]))
        for (col in c(alt_cols_r, alt_cols_z)) {
          v <- as.character(df_alt[[col]][i])
          if (!is.na(v) && nzchar(v) && v != "No alternative") pool <- c(pool, v)
        }
        unique(pool[!is.na(pool) & nzchar(pool)])
      })
      max_len <- max(1L, max(vapply(pool_list, length, integer(1))))
      mat <- matrix(NA_character_, nrow(df_alt), max_len)
      for (i in seq_len(nrow(df_alt))) {
        v <- pool_list[[i]]; if (length(v) > 0) mat[i, seq_along(v)] <- v
      }
      option_matrix <- as.data.frame(mat, stringsAsFactors = FALSE)
      names(option_matrix) <- paste0("Options_", seq_len(max_len))
    }
  }
  
  # ---- Workbook and sheets ----------------------------------------------
  rtrw_opts   <- as.character(rtrw_prioritas$RTRW)
  rzwp3k_opts <- as.character(rzwp3k_prioritas$RZWP3K)
  rtrw_opts   <- rtrw_opts[!is.na(rtrw_opts)]
  rzwp3k_opts <- rzwp3k_opts[!is.na(rzwp3k_opts)]
  
  wb <- openxlsx::createWorkbook()
  openxlsx::addWorksheet(wb, "Data")
  openxlsx::writeData(wb, "Data", df_flat)
  
  # Alternating group colouring (unchanged)
  use_col <- NULL
  if (!is.null(group_col) && group_col %in% names(df_flat)) {
    use_col <- group_col
  } else if ("id_pu" %in% names(df_flat)) {
    use_col <- "id_pu"
    message("Using column 'id_pu' for alternating row colors.")
  } else {
    message("No suitable grouping column found; skipping row coloring.")
  }
  
  if (!is.null(use_col)) {
    unique_vals <- unique(df_flat[[use_col]])
    if (length(unique_vals) > 0) {
      color1 <- "#DCE6F1"
      color2 <- "#FFFFFF"
      style_group1 <- openxlsx::createStyle(fgFill = color1)
      style_group2 <- openxlsx::createStyle(fgFill = color2)
      for (i in seq_along(unique_vals)) {
        val <- unique_vals[i]
        rows_excel <- which(df_flat[[use_col]] == val) + 1
        style <- if (i %% 2 == 1) style_group1 else style_group2
        openxlsx::addStyle(wb, "Data", style = style,
                           rows = rows_excel,
                           cols = 1:ncol(df_flat),
                           gridExpand = TRUE)
      }
    }
  }
  
  if (narrow_options) {
    openxlsx::addWorksheet(wb, "Validation_Lists")
    openxlsx::writeData(wb, "Validation_Lists", option_matrix)
  } else {
    openxlsx::addWorksheet(wb, "Lists")
    openxlsx::writeData(wb, "Lists", x = "RTRW Options", startCol = 1, startRow = 1)
    if (length(rtrw_opts) > 0)
      openxlsx::writeData(wb, "Lists", x = rtrw_opts, startCol = 1, startRow = 2, colNames = FALSE)
    openxlsx::writeData(wb, "Lists", x = "RZWP3K Options", startCol = 2, startRow = 1)
    if (length(rzwp3k_opts) > 0)
      openxlsx::writeData(wb, "Lists", x = rzwp3k_opts, startCol = 2, startRow = 2, colNames = FALSE)
    if (identical(step, 1L)) {
      combined_opts <- c(rtrw_opts, rzwp3k_opts)
      openxlsx::writeData(wb, "Lists", x = "Combined Options", startCol = 3, startRow = 1)
      if (length(combined_opts) > 0)
        openxlsx::writeData(wb, "Lists", x = combined_opts, startCol = 3, startRow = 2, colNames = FALSE)
    }
  }
  
  # ---- Data validation ---------------------------------------------------
  rows <- 2:(nrow(df_flat) + 1)
  
  if (narrow_options) {
    if (identical(step, 1L)) {
      col_decision <- which(names(df_flat) == "user_decision")
      if (length(col_decision) == 0) stop("Column 'user_decision' not found.")
      ncol_opt <- ncol(option_matrix)
      for (i in seq_len(nrow(df_flat))) {
        openxlsx::dataValidation(
          wb, "Data",
          col = col_decision, rows = i + 1,
          type = "list",
          value = sprintf("'Validation_Lists'!$A$%d:$%s$%d",
                          i + 1, openxlsx::int2col(ncol_opt), i + 1))
      }
    } else {
      col_rtrw   <- which(names(df_flat) == "user_decision_rtrw")
      col_rzwp3k <- which(names(df_flat) == "user_decision_rzwp3k")
      if (length(col_rtrw) == 0 || length(col_rzwp3k) == 0)
        stop("Required decision columns not found.")
      n_r <- sum(grepl("^RTRW_",   names(option_matrix)))
      n_z <- sum(grepl("^RZWP3K_", names(option_matrix)))
      for (i in seq_len(nrow(df_flat))) {
        openxlsx::dataValidation(
          wb, "Data", col = col_rtrw, rows = i + 1, type = "list",
          value = sprintf("'Validation_Lists'!$A$%d:$%s$%d",
                          i + 1, openxlsx::int2col(n_r), i + 1))
        openxlsx::dataValidation(
          wb, "Data", col = col_rzwp3k, rows = i + 1, type = "list",
          value = sprintf("'Validation_Lists'!$%s$%d:$%s$%d",
                          openxlsx::int2col(n_r + 1), i + 1,
                          openxlsx::int2col(n_r + n_z), i + 1))
      }
    }
  } else if (identical(step, 1L)) {
    col_decision <- which(names(df_flat) == "user_decision")
    if (length(col_decision) == 0) stop("Column 'user_decision' not found in data frame.")
    last_row_combined <- length(combined_opts) + 1
    openxlsx::dataValidation(wb, "Data",
                             col = col_decision, rows = rows,
                             type = "list",
                             value = paste0("=Lists!$C$2:$C$", last_row_combined))
  } else {
    col_rtrw   <- which(names(df_flat) == "user_decision_rtrw")
    col_rzwp3k <- which(names(df_flat) == "user_decision_rzwp3k")
    if (length(col_rtrw) == 0 || length(col_rzwp3k) == 0)
      stop("Required decision columns not found in data frame.")
    last_row_rtrw   <- length(rtrw_opts) + 1
    last_row_rzwp3k <- length(rzwp3k_opts) + 1
    openxlsx::dataValidation(wb, "Data",
                             col = col_rtrw, rows = rows,
                             type = "list",
                             value = paste0("=Lists!$A$2:$A$", last_row_rtrw))
    openxlsx::dataValidation(wb, "Data",
                             col = col_rzwp3k, rows = rows,
                             type = "list",
                             value = paste0("=Lists!$B$2:$B$", last_row_rzwp3k))
  }
  
  glossary_data <- data.frame(
    Kelompok = c(
      rep("Kolom Identitas", 4),
      rep("Kolom Zona", 3),
      rep("Kolom Indeks SERASI & PADU", 9),
      rep("Kolom Indeks PADAN", 1),
      rep("Kolom Alternatif Zona", 2),
      rep("Kolom Indeks Alternatif", 4),
      rep("Kolom Rekomendasi & Keputusan Sistem", 3),
      rep("Kolom Keputusan Pengguna", 1)
    ),
    Kolom = c(
      "id_pu", "stat_pu", "id_rtrw", "id_rzwp3k",
      "RTRW", "RZWP3K", "area_ha",
      "idx_serasi", "idx_padu_hs", "idx_padu_ke", "idx_padu_kh",
      "idx_padu_kb", "idx_padu_kl", "idx_padu_aks", "idx_padu_rtm", "idx_padu_final",
      "idx_padan",
      "alt_RTRW", "alt_RZWP3K",
      "idx_serasi_rtrw_alt", "idx_serasi_rzwp3k_alt",
      "idx_padan_rtrw_alt", "idx_padan_rzwp3k_alt",
      "recommendation", "decision", "idx_padan_final",
      "user_decision"
    ),
    Deskripsi = c(
      "ID unik unit perencanaan (Planning Unit). Merupakan penomoran tiap area konflik tumpang tindih yang diidentifikasi.",
      "Status geometri unit perencanaan. Nilai tipikal: `intersection` (area tumpang tindih antara RTRW dan RZWP3K).",
      "ID fitur RTRW asal yang membentuk unit perencanaan ini.",
      "ID fitur RZWP3K asal yang membentuk unit perencanaan ini.",
      "Nama kelas/zona kawasan RTRW yang berlaku pada unit perencanaan ini (kondisi eksisting).",
      "Nama kelas/zona RZWP3K yang berlaku pada unit perencanaan ini (kondisi eksisting).",
      "Luas unit perencanaan dalam satuan hektar (ha).",
      "Indeks SERASI — mengukur tingkat kesesuaian/kompatibilitas antara kelas RTRW dan RZWP3K berdasarkan matriks serasi. Rentang 0–1, semakin tinggi semakin serasi.",
      "Indeks PADU-HS (Hidrologi dan Sedimentasi) — menilai kepaduan lingkungan berdasarkan kualifikasi koridor buffer sungai dan konsentrasi Total Suspended Solids (TSS) pada unit perencanaan terkualifikasi.",
      "Indeks PADU-KE (Keterpaduan Penggunaan Lahan dan Perairan) — menilai kepaduan berdasarkan ketetanggaan kelas tutupan/penggunaan lahan dan perairan.",
      "Indeks PADU-KH (Komposisi Habitat) — menilai kepaduan berdasarkan persentase tutupan habitat pesisir (mangrove, terumbu karang, lamun).",
      "Indeks PADU-KB (Ketahanan Bencana) — menilai kepaduan berdasarkan tingkat risiko bencana pada unit perencanaan.",
      "Indeks PADU-KL (Kawasan Lindung) — menilai kepaduan berdasarkan kondisi kualitas lingkungan perairan.",
      "Indeks PADU-AKS (Aksesibilitas Sosial-Ekonomi) — menilai kepaduan berdasarkan keterjangkauan jarak terhadap infrastruktur dan fasilitas pendukung kegiatan sosial-ekonomi.",
      "Indeks PADU-RTm (Risiko dan Tekanan Kegiatan) — menilai kepaduan berdasarkan jarak ke sumber tekanan (industri dan alur pelayaran) serta kepadatan populasi penduduk (jiwa/ha).",
      "Indeks PADU gabungan — hasil pembobotan dari seluruh komponen PADU (KE, HS, KL, KH, RTm, AKS, KB). Rentang 0–1.",
      "Indeks PADAN eksisting — nilai integrasi tata ruang darat-laut saat ini, dihitung dari kombinasi indeks SERASI dan PADU: `(α × idx_serasi) + ((1−α) × idx_padu_final)`.",
      "Kawasan/Zona RTRW alternatif yang direkomendasikan untuk menggantikan kawasan/zona RTRW eksisting guna meningkatkan integrasi (Indeks SERASI).",
      "Kawasan/Zona RZWP3K alternatif yang direkomendasikan untuk menggantikan kawasan/zona RZWP3K eksisting guna meningkatkan integrasi (Indeks SERASI).",
      "Indeks SERASI yang dihitung jika zona RTRW diganti dengan `alt_RTRW` (berpasangan dengan RZWP3K eksisting).",
      "Indeks SERASI yang dihitung jika zona RZWP3K diganti dengan `alt_RZWP3K` (berpasangan dengan RTRW eksisting).",
      "Indeks PADAN proyeksi jika zona RTRW diganti dengan `alt_RTRW`.",
      "Indeks PADAN proyeksi jika zona RZWP3K diganti dengan `alt_RZWP3K`.",
      "Rekomendasi awal dari sistem berdasarkan logika prioritas zona dan perbandingan indeks PADAN alternatif.",
      "Keputusan akhir sistem — hasil evaluasi apakah penggantian zona benar-benar meningkatkan indeks PADAN.",
      "Indeks PADAN setelah keputusan diterapkan. Jika keputusan adalah `Tetap/Koordinasi`, nilai ini sama dengan `idx_padan` eksisting.",
      "Kolom yang diisi oleh pengguna. Keputusan rekonsiliasi akhir yang dipilih berdasarkan keputusan pengguna untuk setiap unit perencanaan. Nilai yang valid adalah salah satu dari: zona RTRW baru, zona RZWP3K baru, atau `Tetap/Koordinasi`. Kolom ini menjadi input utama untuk proses rekonsiliasi spasial di modul berikutnya."
    ),
    stringsAsFactors = FALSE
  )
  
  openxlsx::addWorksheet(wb, "Glossary")
  openxlsx::writeData(wb, "Glossary", glossary_data, startRow = 1, startCol = 1)
  openxlsx::freezePane(wb, "Glossary", firstRow = TRUE)
  openxlsx::freezePane(wb, "Data", firstActiveRow = 2, firstActiveCol = 5)
  
  if (!dir.exists(output_dir)) {
    dir.create(output_dir, recursive = TRUE)
  }
  
  full_path <- file.path(output_dir, file_name)
  openxlsx::saveWorkbook(wb, full_path, overwrite = TRUE)
  
  message(paste("Workbook successfully saved to:", full_path))
  invisible(NULL)
}

#' Dissolve paired RTRW and RZWP3K polygons by `id_pu`
#'
#' This function takes an `sf` object where each `id_pu` groups exactly two 
#' features: one with a non-`NA` value in the `RTRW` column and one with a 
#' non-`NA` value in the `RZWP3K` column. It dissolves (unions) the geometries 
#' for each `id_pu`, creates a new identifier by concatenating the original 
#' `id` values from the RTRW and RZWP3K rows (separated by an underscore), 
#' sums the `area_ha` fields, concatenates the `admin` values, and retains 
#' the other attributes (assuming they are identical within the pair).
#'
#' @param sf_obj An `sf` object (simple feature collection) that must contain 
#'   the following columns: `id`, `id_pu`, `RTRW`, `RZWP3K`, `area_ha`, 
#'   `length`, `area_buffer_ha`, `idx_serasi`, and `admin`. Each `id_pu` should 
#'   have exactly two rows: one with a non-`NA` `RTRW` and the other with a 
#'   non-`NA` `RZWP3K`.
#'
#' @return An `sf` object with one feature per unique `id_pu`. The output 
#'   includes the following columns:
#'   \itemize{
#'     \item `id`: new identifier in the format `"<RTRW_id>_<RZWP3K_id>"`.
#'     \item `id_pu`: original grouping identifier.
#'     \item `RTRW`: the non-`NA` value from the RTRW row.
#'     \item `RZWP3K`: the non-`NA` value from the RZWP3K row.
#'     \item `area_ha`: numeric sum of the two areas.
#'     \item `admin`: concatenated admin values in the format 
#'       `"<RTRW_admin>_<RZWP3K_admin>"`.
#'     \item `length`: first value (assumed identical).
#'     \item `area_buffer_ha`: first value (assumed identical).
#'     \item `idx_serasi`: first value (assumed identical).
#'     \item `geometry`: unioned (dissolved) geometry.
#'   }
#'   The CRS is preserved from the input object.
#'
#' @details The function performs the following steps:
#' \enumerate{
#'   \item Splits the data into RTRW and RZWP3K subsets.
#'   \item Validates that the number of rows and `id_pu` values match between 
#'         the two subsets.
#'   \item Joins the attribute tables to combine `id`, `area_ha`, and `admin` 
#'         from both rows, then computes the new `id`, sums `area_ha`, and 
#'         concatenates `admin`.
#'   \item Unions the geometries for each `id_pu`.
#'   \item Merges the attributes with the unioned geometries and restores the CRS.
#' }
#'
#' @importFrom dplyr filter st_drop_geometry select inner_join mutate 
#'   group_by summarise rename st_as_sf
#' @importFrom sf st_union st_crs
#' @importFrom rlang .data
#'
#' @examples
#' \dontrun{
#' # Assuming `idx_serasi_map` is your sf object with the required columns
#' dissolved <- dissolve_id_pu(idx_serasi_map)
#' plot(dissolved["area_ha"])
#' }
#'
#' @export
dissolve_id_pu <- function(sf_obj) {
  
  base_required <- c("id", "id_pu", "RTRW", "RZWP3K", "area_ha", "admin")
  stopifnot(all(base_required %in% colnames(sf_obj)))
  
  geom_col <- attr(sf_obj, "sf_column")
  
  rtrw   <- sf_obj %>% filter(!is.na(RTRW))
  rzwp3k <- sf_obj %>% filter(!is.na(RZWP3K))
  
  if (nrow(rtrw) != nrow(rzwp3k)) stop("Unequal number of RTRW and RZWP3K rows.")
  if (!all(rtrw$id_pu == rzwp3k$id_pu)) stop("Mismatched id_pu between RTRW and RZWP3K rows.")
  
  special_cols <- c("id", "id_pu", "RTRW", "RZWP3K", "area_ha", "admin", geom_col)
  generic_cols <- setdiff(colnames(sf_obj), special_cols)
  
  rtrw_df <- rtrw %>% st_drop_geometry() %>%
    select(id_pu, id_rtrw = id, RTRW, area_ha_rtrw = area_ha, admin_rtrw = admin,
           dplyr::all_of(generic_cols))
  
  rzwp3k_df <- rzwp3k %>% st_drop_geometry() %>%
    select(id_pu, id_rzwp3k = id, RZWP3K, area_ha_rzwp3k = area_ha, admin_rzwp3k = admin,
           dplyr::all_of(generic_cols)) %>%
    rename_with(~ paste0(.x, "_alt"), dplyr::all_of(generic_cols))
  
  combined <- rtrw_df %>%
    inner_join(rzwp3k_df, by = "id_pu") %>%
    mutate(
      new_id  = paste0(id_rtrw, "_", id_rzwp3k),
      area_ha = area_ha_rtrw + area_ha_rzwp3k,
      admin   = paste0(admin_rtrw, "_", admin_rzwp3k)
    )
  
  for (col in generic_cols) {
    combined[[col]] <- dplyr::coalesce(combined[[col]], combined[[paste0(col, "_alt")]])
  }
  
  combined <- combined %>%
    select(id_pu, new_id, RTRW, RZWP3K, area_ha, admin, dplyr::all_of(generic_cols))
  
  geom_union <- sf_obj %>%
    group_by(id_pu) %>%
    summarise(geometry = st_union(.data[[geom_col]]), .groups = "drop") %>%
    sf::st_make_valid()
  
  result <- geom_union %>%
    inner_join(combined, by = "id_pu") %>%
    rename(id = new_id) %>%
    select(id, id_pu, RTRW, RZWP3K, area_ha, admin, dplyr::all_of(generic_cols), geometry) %>%
    st_as_sf()
  
  st_crs(result) <- st_crs(sf_obj)
  result
}

# Look up compatibility
get_compat <- function(x, y) {
  if (is.na(x) || is.na(y)) return(NA_real_)
  val <- matriks_serasi %>%
    filter(class1 == x, class2 == y) %>%
    pull(idx_serasi)
  if (length(val) == 0) NA_real_ else val
}

#' Reconcile spatial layer with update and exclusion mask (Step 2)
#'
#' This function integrates an updated spatial layer into a base map, using an exclusion mask
#' to prevent updates from extending into protected areas. It trims the updates, removes the
#' updated footprint from the base map, and combines the unchanged base areas with the updated
#' polygons. The result includes attributes indicating whether each polygon was reconciled,
#' whether it originated from the update layer (adjacent), and carries forward relevant identifiers.
#'
#' @param base_map An `sf` object representing the base map. Must contain an `id` column and a column
#'   named after `layer_name` (the original class column). If any of the required additional columns
#'   (`id_pu`, `idx_serasi`, `idx_padu_final`, `idx_padan`) are missing, they will be added as `NA`.
#' @param exclusion_mask An `sf` object containing polygons that define areas where updates should
#'   be excluded (e.g., protected areas). These areas are subtracted from the update polygons.
#' @param update_layer An `sf` object containing the updated polygons. Must contain columns named
#'   `layer_name` (original class) and `paste0("user_decision_", layer_name)` (new class).
#'   It may also contain `id`, `id_pu`, and the index columns; if missing, `NA` will be used.
#' @param layer_name A character string naming the thematic layer being processed (e.g., `"rtrw"`).
#'   This is used to construct column names.
#'
#' @return An `sf` object with `MULTIPOLYGON` geometry. The output includes the following columns:
#'   \item{id_pu}{Original polygon identifier.}
#'   \item{\{layer_name\}_old}{Original class values.}
#'   \item{\{layer_name\}_new}{New class values (named as `user_decision_{layer_name}`).}
#'   \item{Reconcile}{Character flag: `"Yes"` if the polygon was updated (class change), otherwise `"No"`.}
#'   \item{adjacent}{Character flag: `"Yes"` if the polygon originated from the update layer, `"No"` if it originated from the base map.}
#'   \item{idx_serasi}{Index value from base map (unchanged) or update layer (updated).}
#'   \item{idx_padu_final}{Likewise.}
#'   \item{idx_padan}{Likewise.}
#'   \item{geometry}{`MULTIPOLYGON` geometry.}
#'
#' @details The function performs several steps:
#' \enumerate{
#'   \item Ensures the required columns exist in both `base_map` and `update_layer`.
#'   \item Prepares the update layer, assigning `adjacent = "Yes"`.
#'   \item Trims the update polygons using [sf::st_difference()] against the exclusion mask.
#'   \item Subtracts the update footprint from the base map, assigning `adjacent = "No"` to the preserved base areas.
#'   \item Binds the layers and determines `Reconcile` status.
#' }
#'
#' @import sf dplyr rlang
#' @export
reconcile_map_step2 <- function(base_map, exclusion_mask, update_layer, layer_name) {
  col_orig       <- layer_name
  col_new        <- tolower(paste0("user_decision_", layer_name))
  col_old_output <- paste0(layer_name, "_old")
  
  id_cols  <- "id_pu"
  idx_cols <- c("idx_serasi", "idx_padu_final", "idx_padan")
  
  for (col in c(id_cols, idx_cols)) {
    if (!col %in% names(base_map))      base_map[[col]]      <- NA
    if (!col %in% names(update_layer))  update_layer[[col]]  <- NA
  }
  if (!"id" %in% names(base_map)) base_map$id <- seq_len(nrow(base_map))

  normalize_geom <- function(x) {
    gcol <- attr(x, "sf_column")
    if (!is.null(gcol) && gcol != "geometry") {
      names(x)[names(x) == gcol] <- "geometry"
      sf::st_geometry(x) <- "geometry"
    }
    x
  }
  base_map       <- normalize_geom(base_map)
  update_layer   <- normalize_geom(update_layer)
  exclusion_mask <- normalize_geom(exclusion_mask)
  
  message("Processing integration for: ", layer_name, " ...")
  
  max_base_id <- suppressWarnings(max(base_map$id, na.rm = TRUE))
  if (!is.finite(max_base_id)) max_base_id <- 0L

  update_prep <- update_layer %>%
    dplyr::filter(!sf::st_is_empty(.data$geometry)) %>%
    dplyr::filter(!is.na(!!rlang::sym(col_new))) %>%
    dplyr::select(
      Old = !!rlang::sym(col_orig),
      New = !!rlang::sym(col_new),
      dplyr::all_of(id_cols),
      dplyr::all_of(idx_cols),
      dplyr::all_of("geometry")
    ) %>%
    dplyr::mutate(
      id       = as.integer(max_base_id + dplyr::row_number()),
      Adjacent = "Yes"
    ) %>%
    sf::st_make_valid()

  mask_geom <- sf::st_combine(sf::st_geometry(sf::st_make_valid(exclusion_mask)))
  
  update_trimmed <- sf::st_difference(update_prep, mask_geom) %>%
    sf::st_collection_extract("POLYGON")
  
  update_footprint <- sf::st_union(update_trimmed)

  base_cutout <- sf::st_difference(sf::st_make_valid(base_map), update_footprint) %>%
    dplyr::rename(Old = !!rlang::sym(col_orig)) %>%
    dplyr::mutate(New = Old, Adjacent = "No")

  final_map <- dplyr::bind_rows(base_cutout, update_trimmed) %>%
    dplyr::mutate(
      Reconcile = dplyr::if_else(
        dplyr::coalesce(as.character(Old), "") ==
          dplyr::coalesce(as.character(New), ""),
        "No", "Yes"
      )
    ) %>%
    dplyr::rename(
      !!rlang::sym(col_old_output) := Old,
      !!rlang::sym(col_new)        := New
    ) %>%
    dplyr::select(
      dplyr::all_of(id_cols),
      dplyr::all_of(col_old_output),
      dplyr::all_of(col_new),
      "Reconcile", "Adjacent",
      dplyr::all_of(idx_cols),
      "geometry"
    ) %>%
    sf::st_make_valid() %>%
    sf::st_cast("MULTIPOLYGON")
  
  message("Success! Integrated map for ", layer_name, " generated.")
  return(final_map)
}

#' Step 2 of reconciliation: process and integrate RTRW/RZWP3K with compatibility
#'
#' This function reads a reconciliation table, computes majority decisions,
#' joins them to a spatial layer, reconciles two base maps using a custom
#' reconciliation function, standardizes and merges the results, then computes
#' compatibility indices and updates the spatial data frame.
#'
#' @param recon_table_path Path to the Excel reconciliation table.
#' @param adjacent_recom_map An sf object containing the adjacent reconciliation polygons.
#'   Must have columns `id`, `id_pu`, and geometry.
#' @param rtrw_vect RTRW base map (spatial object) accepted by `reconcile_map_step2`.
#' @param rzwp3k_vect RZWP3K base map (spatial object) accepted by `reconcile_map_step2`.
#' @param matriks_serasi A pre-loaded compatibility matrix (as returned by
#'   `load_validate_matrix_table`). This matrix is used by `get_compat`.
#' @param alpha Numeric weight for the new compatibility index (default 0.5).
#'
#' @return An sf object `integrated_map_idx` with columns including
#'   `id_pu`, `Source`, `Zoning_Old`, `Zoning_New`, `Adjacent`, `Reconcile`,
#'   `idx_serasi`, `idx_padu_final`, `idx_padan`, `idx_serasi_new`,
#'   `idx_padan_new`, `delta_idx_padan`, and geometry.
#'
#' @details This function depends on the following external functions that must
#'   be defined in the calling environment:
#'   - `reconcile_map_step2(base_map, exclusion_mask, update_layer, layer_name)`
#'   - `get_compat(z_a, z_b)` – uses the loaded compatibility matrix (`matriks_serasi`).
#'
#'   The compatibility matrix is expected to be loaded externally (e.g., via
#'   `load_validate_matrix_table`) and passed as an argument to avoid reloading.
#'
#'   It also requires the following packages: `dplyr`, `tidyr`, `sf`, `readxl`, `purrr`.
#'
#' @examples
#' \dontrun{
#' matriks <- load_validate_matrix_table("path/to/matriks_serasi.xlsx", title = "serasi")
#' result <- reconcilliation_step2(
#'   recon_table_path = "D:/step2_sulteng/adjacent_reconcilliation_table_filled.xlsx",
#'   adjacent_recom_map = my_adjacent_map,
#'   rtrw_vect = rtrw_spatial,
#'   rzwp3k_vect = rzwp3k_spatial,
#'   matriks_serasi = matriks,
#'   alpha = 0.5
#' )
#' }
reconcilliation_step2 <- function(recon_table_path,
                                  adjacent_recom_map,
                                  rtrw_vect,
                                  rzwp3k_vect,
                                  matriks_serasi,
                                  alpha = 0.5) {
  
  get_compat <- function(x, y) {
    if (is.na(x) || is.na(y)) return(NA_real_)
    val <- matriks_serasi %>%
      dplyr::filter(class1 == x, class2 == y) %>%
      dplyr::pull(idx_serasi)
    if (length(val) == 0) NA_real_ else val[1]
  }
  
  # Read reconciliation table
  if (is.data.frame(recon_table_path)) {
    recon_table <- recon_table_path
  } else {
    recon_table <- read_xlsx(recon_table_path)
  }
  
  # Most common RTRW decision per (id, id_pu)
  decision_rtrw <- recon_table %>%
    filter(!is.na(user_decision_rtrw), user_decision_rtrw != "") %>%
    group_by(id, id_pu) %>%
    summarise(
      user_decision_rtrw = names(sort(table(user_decision_rtrw), decreasing = TRUE))[1],
      .groups = "drop"
    )
  
  # Most common RZWP3K decision per (id, id_pu)
  decision_rzwp3k <- recon_table %>%
    filter(!is.na(user_decision_rzwp3k), user_decision_rzwp3k != "") %>%
    group_by(id, id_pu) %>%
    summarise(
      user_decision_rzwp3k = names(sort(table(user_decision_rzwp3k), decreasing = TRUE))[1],
      .groups = "drop"
    )
  
  # Merge decisions into a clean table (one row per pair)
  recon_table_clean <- recon_table %>%
    distinct(id, id_pu, .keep_all = TRUE) %>%
    select(id, id_pu) %>%
    left_join(decision_rtrw, by = c("id", "id_pu")) %>%
    left_join(decision_rzwp3k, by = c("id", "id_pu"))
  
  # Join decisions to the spatial adjacent reconciliation layer
  adjacent_reconcile_map <- adjacent_recom_map %>%
    left_join(recon_table_clean, by = c("id", "id_pu"))
  
  # Reconcile RTRW and RZWP3K using the custom reconciliation function
  rtrw_reconciled <- reconcile_map_step2(
    base_map = rtrw_vect,
    exclusion_mask = rzwp3k_vect,
    update_layer = adjacent_reconcile_map,
    layer_name = "RTRW"
  )
  
  rzwp3k_reconciled <- reconcile_map_step2(
    base_map = rzwp3k_vect,
    exclusion_mask = rtrw_vect,
    update_layer = adjacent_reconcile_map,
    layer_name = "RZWP3K"
  )
  
  # Standardise column names and select relevant columns
  rtrw_clean <- rtrw_reconciled %>%
    rename(Zoning_Old = RTRW_old,
           Zoning_New = user_decision_rtrw) %>%
    mutate(Source = "RTRW") %>%
    select(id_pu, Source, Zoning_Old, Zoning_New, Adjacent, Reconcile,
           idx_serasi, idx_padu_final, idx_padan, geometry)
  
  rzwp3k_clean <- rzwp3k_reconciled %>%
    rename(Zoning_Old = RZWP3K_old,
           Zoning_New = user_decision_rzwp3k) %>%
    mutate(Source = "RZWP3K") %>%
    select(id_pu, Source, Zoning_Old, Zoning_New, Adjacent, Reconcile,
           idx_serasi, idx_padu_final, idx_padan, geometry)
  
  # Merge both layers into one integrated map
  integrated_map <- bind_rows(rtrw_clean, rzwp3k_clean) %>%
    st_make_valid()
  
  # Compute new compatibility indices for adjacent polygons
  compatibility_lookup <- integrated_map %>%
    filter(Adjacent == "Yes") %>%
    group_by(id_pu) %>%
    summarize(z_a = first(Zoning_New), z_b = last(Zoning_New), .groups = "drop") %>%
    st_drop_geometry() %>%
    mutate(idx_serasi_new = map2_dbl(z_a, z_b, get_compat)) %>%
    select(id_pu, idx_serasi_new)
  
  # Add new indices to the integrated map
  integrated_map_idx <- integrated_map %>%
    left_join(compatibility_lookup, by = "id_pu") %>%
    mutate(
      idx_serasi_new = as.numeric(idx_serasi_new),
      idx_padu_final = as.numeric(idx_padu_final),
      idx_padan      = as.numeric(idx_padan),
      idx_padan_new  = if_else(Adjacent == "Yes",
                               (alpha * idx_serasi_new) + ((1 - alpha) * idx_padu_final),
                               NA_real_),
      delta_idx_padan = if_else(Adjacent == "Yes",
                                idx_padan_new - idx_padan,
                                NA_real_)
    )
  
  return(integrated_map_idx)
}

#' Step 1 of reconciliation: process overlaps with priority-based decisions
#'
#' This function reconciles overlapping RTRW and RZWP3K polygons using priority
#' lists, computes compatibility indices for the chosen decisions, and returns
#' the two reconciled layers separately (not merged).
#'
#' @param rtrw_base   sf object of the original RTRW layer (must have columns
#'                    `id_pu`, `RTRW`, `idx_serasi`, `idx_padu_final`, `idx_padan`)
#' @param rzwp3k_base sf object of the original RZWP3K layer (similar columns)
#' @param overlaps_map sf object of overlapping polygons, with columns
#'                     `id_pu`, `RTRW`, `RZWP3K`, `user_decision`
#' @param rtrw_priority    data frame of RTRW priority classes (column `RTRW`)
#' @param rzwp3k_priority  data frame of RZWP3K priority classes (column `RZWP3K`)
#' @param alpha       numeric weight for new compatibility (default 0.5)
#'
#' @return A list with two `sf` objects:
#'   - `rtrw`: reconciled RTRW layer with new indices
#'   - `rzwp3k`: reconciled RZWP3K layer with new indices
#'
#'   Each has columns: `id_pu`, `Zoning_Old`, `Zoning_New`, `Overlap`, `Reconcile`,
#'   `idx_serasi`, `idx_padu_final`, `idx_padan`,
#'   `Overlap_Pair`, `idx_serasi_new`, `idx_padan_new`, `delta_idx_padan`,
#'   and `geometry`.
#'
#' @details Requires `get_compat` to be defined in the calling environment.
#'
#' @examples
#' \dontrun{
#' result <- reconciliation_step1(
#'   rtrw_base   = rtrw_vect,
#'   rzwp3k_base = rzwp3k_vect,
#'   overlaps_map = overlaps_reconcilliation_map,
#'   rtrw_priority    = rtrw_priority_table,
#'   rzwp3k_priority  = rzwp3k_priority_table,
#'   alpha       = 0.5
#' )
#' rtrw_final_idx   <- result$rtrw
#' rzwp3k_final_idx <- result$rzwp3k
#' }
reconciliation_step1 <- function(rtrw_base, rzwp3k_base, overlaps_map,
                                 rtrw_priority, rzwp3k_priority, matriks_serasi, alpha = 0.5) {
  
  if (missing(matriks_serasi) || is.null(matriks_serasi)) {
    stop("'matriks_serasi' must be provided (the loaded compatibility matrix).")
  }
  
  get_compat <- function(x, y) {
    if (is.na(x) || is.na(y)) return(NA_real_)
    val <- matriks_serasi %>%
      dplyr::filter(class1 == x, class2 == y) %>%
      dplyr::pull(idx_serasi)
    if (length(val) == 0) NA_real_ else val[1]
  }
  
  init_cols <- function(df) {
    df %>%
      mutate(
        id_pu = if ("id_pu" %in% names(.)) id_pu else NA_real_,
        idx_serasi = if ("idx_serasi" %in% names(.)) idx_serasi else NA_real_,
        idx_padu_final = if ("idx_padu_final" %in% names(.)) idx_padu_final else NA_real_,
        idx_padan = if ("idx_padan" %in% names(.)) idx_padan else NA_real_
      )
  }
  
  normalize_geometry <- function(x) {
    geom_col <- attr(x, "sf_column")
    
    if (!is.null(geom_col) && geom_col != "geometry") {
      names(x)[names(x) == geom_col] <- "geometry"
      st_geometry(x) <- "geometry"
    }
    
    x
  }
  
  # Clean geometries
  rtrw_base <- st_zm(rtrw_base, drop = TRUE) %>%
    init_cols() %>%
    normalize_geometry()
  
  rzwp3k_base <- st_zm(rzwp3k_base, drop = TRUE) %>%
    init_cols() %>%
    normalize_geometry()
  
  overlaps_map <- st_zm(overlaps_map, drop = TRUE) %>%
    normalize_geometry()
  
  # Standardize geometry column name
  geom_col <- attr(overlaps_map, "sf_column")
  if (geom_col != "geometry") {
    names(overlaps_map)[names(overlaps_map) == geom_col] <- "geometry"
    st_geometry(overlaps_map) <- "geometry"
  }
  
  # Determine winners
  overlaps_map <- overlaps_map %>%
    mutate(
      winner = case_when(
        user_decision %in% rtrw_priority$RTRW ~ "RTRW",
        user_decision %in% rzwp3k_priority$RZWP3K ~ "RZWP3K",
        TRUE ~ "None"
      )
    )
  
  # Remove overlap from base maps
  overlap_union <- st_union(st_make_valid(overlaps_map))
  
  rtrw_cutout <- st_difference(rtrw_base, overlap_union) %>%
    mutate(
      Zoning_Old = RTRW,
      Zoning_New = RTRW,
      Overlap = "No",
      Reconcile = "No"
    ) %>%
    select(
      id_pu, Zoning_Old, Zoning_New,
      Overlap, Reconcile,
      idx_serasi, idx_padu_final, idx_padan
    )
  
  rzwp3k_cutout <- st_difference(rzwp3k_base, overlap_union) %>%
    mutate(
      Zoning_Old = RZWP3K,
      Zoning_New = RZWP3K,
      Overlap = "No",
      Reconcile = "No"
    ) %>%
    select(
      id_pu, Zoning_Old, Zoning_New,
      Overlap, Reconcile,
      idx_serasi, idx_padu_final, idx_padan
    )
  
  # Winning polygons
  rtrw_wins <- overlaps_map %>%
    filter(winner == "RTRW") %>%
    mutate(
      Zoning_Old = RTRW,
      Zoning_New = user_decision,
      Overlap = "Yes",
      Reconcile = if_else(Zoning_Old == Zoning_New, "No", "Yes")
    ) %>%
    select(
      id_pu, Zoning_Old, Zoning_New,
      Overlap, Reconcile,
      idx_serasi, idx_padu_final, idx_padan
    )
  
  rzwp3k_wins <- overlaps_map %>%
    filter(winner == "RZWP3K") %>%
    mutate(
      Zoning_Old = RZWP3K,
      Zoning_New = user_decision,
      Overlap = "Yes",
      Reconcile = if_else(Zoning_Old == Zoning_New, "No", "Yes")
    ) %>%
    select(
      id_pu, Zoning_Old, Zoning_New,
      Overlap, Reconcile,
      idx_serasi, idx_padu_final, idx_padan
    )
  
  rtrw_final <- rbind(rtrw_cutout, rtrw_wins) %>%
    st_make_valid()
  
  rzwp3k_final <- rbind(rzwp3k_cutout, rzwp3k_wins) %>%
    st_make_valid()
  
  lookup <- overlaps_map %>%
    st_drop_geometry() %>%
    select(id_pu, RTRW, RZWP3K) %>%
    distinct(id_pu, .keep_all = TRUE)
  
  # RTRW output
  rtrw_idx <- rtrw_final %>%
    left_join(
      lookup %>% select(id_pu, RZWP3K),
      by = "id_pu"
    ) %>%
    mutate(
      Overlap_Pair = if_else(
        Overlap == "Yes",
        RZWP3K,
        NA_character_
      ),
      idx_serasi_new = if_else(
        Overlap == "Yes",
        map2_dbl(Zoning_New, RZWP3K, get_compat),
        NA_real_
      ),
      idx_padan_new = if_else(
        Overlap == "Yes",
        alpha * idx_serasi_new + (1 - alpha) * idx_padu_final,
        NA_real_
      ),
      delta_idx_padan = if_else(
        Overlap == "Yes",
        idx_padan_new - idx_padan,
        NA_real_
      )
    ) %>%
    select(-RZWP3K)
  
  # RZWP3K output
  rzwp3k_idx <- rzwp3k_final %>%
    left_join(
      lookup %>% select(id_pu, RTRW),
      by = "id_pu"
    ) %>%
    mutate(
      Overlap_Pair = if_else(
        Overlap == "Yes",
        RTRW,
        NA_character_
      ),
      idx_serasi_new = if_else(
        Overlap == "Yes",
        map2_dbl(RTRW, Zoning_New, get_compat),
        NA_real_
      ),
      idx_padan_new = if_else(
        Overlap == "Yes",
        alpha * idx_serasi_new + (1 - alpha) * idx_padu_final,
        NA_real_
      ),
      delta_idx_padan = if_else(
        Overlap == "Yes",
        idx_padan_new - idx_padan,
        NA_real_
      )
    ) %>%
    select(-RTRW)
  
  common_cols <- c(
    "id_pu", "Zoning_Old", "Zoning_New", "Overlap_Pair",
    "Overlap", "Reconcile",
    "idx_serasi", "idx_padu_final", "idx_padan",
    "idx_serasi_new", "idx_padan_new",
    "delta_idx_padan", "geometry"
  )
  
  rtrw_clean <- rtrw_idx %>%
    select(all_of(common_cols))
  
  rzwp3k_clean <- rzwp3k_idx %>%
    select(all_of(common_cols))
  
  list(
    rtrw = rtrw_clean,
    rzwp3k = rzwp3k_clean
  )
}


# Penafisan Area Bertetangga (Post-SERASI Spatial Filter) ------------------

#' Prepare and validate polygon filter layers for post-SERASI penafisan
#'
#' @keywords internal
.prepare_filter_layers <- function(filter_layers, target_crs) {
  if (is.null(filter_layers) || length(filter_layers) == 0L) {
    return(list())
  }

  if (is.character(filter_layers)) {
    filter_layers <- as.list(filter_layers)
  }
  if (!is.list(filter_layers)) {
    stop("filter_layers harus berupa list (atau NULL) berisi objek sf atau path file vektor.")
  }

  layer_names <- names(filter_layers)
  if (is.null(layer_names)) {
    layer_names <- rep("", length(filter_layers))
  }

  prepared <- list()
  for (i in seq_along(filter_layers)) {
    item <- filter_layers[[i]]
    nm <- trimws(as.character(layer_names[i]))
    if (is.na(nm) || !nzchar(nm)) {
      nm <- paste0("filter_", i)
    }

    if (is.null(item)) {
      warning(sprintf("Layer filter '%s' bernilai NULL dan dilewati.", nm))
      next
    }

    class_col_item  <- NULL
    class_name_item <- NULL
    if (is.list(item) && !inherits(item, "sf")) {
      class_col_item  <- item$class_col
      class_name_item <- item$class_name
      if (!is.null(item$sf)) {
        item <- item$sf
      } else if (!is.null(item$path)) {
        item <- item$path
      } else if (!is.null(item$layer)) {
        item <- item$layer
      } else {
        stop(sprintf("Layer filter '%s' berbentuk list harus memiliki elemen 'path', 'sf', atau 'layer'.", nm))
      }
    }

    if (is.character(item)) {
      if (length(item) != 1L || is.na(item) || !nzchar(trimws(item))) {
        warning(sprintf("Path layer filter '%s' kosong dan dilewati.", nm))
        next
      }
      if (!file.exists(item)) {
        warning(sprintf("File layer filter '%s' tidak ditemukan (%s) dan dilewati.", nm, item))
        next
      }
      layer_sf <- load_and_validate_shapefile(item)
    } else if (inherits(item, "sf")) {
      layer_sf <- item
    } else {
      stop(sprintf("Layer filter '%s' harus berupa objek sf, path file (.shp/.gpkg), atau list(path/sf, class_col/class_name).", nm))
    }

    layer_sf <- sf::st_zm(layer_sf, drop = TRUE, what = "ZM")
    layer_sf <- layer_sf[!sf::st_is_empty(layer_sf), , drop = FALSE]

    if (nrow(layer_sf) > 0L) {
      gtypes <- as.character(sf::st_geometry_type(layer_sf))
      if (any(gtypes %in% c("GEOMETRYCOLLECTION", "GEOMETRY"))) {
        layer_sf <- suppressWarnings(sf::st_collection_extract(layer_sf, "POLYGON", warn = FALSE))
        layer_sf <- layer_sf[!sf::st_is_empty(layer_sf), , drop = FALSE]
        gtypes <- as.character(sf::st_geometry_type(layer_sf))
      }
      is_poly <- gtypes %in% c("POLYGON", "MULTIPOLYGON")
      if (!all(is_poly)) {
        if (!any(is_poly)) {
          stop(sprintf("Layer filter '%s' harus berisi geometri POLYGON atau MULTIPOLYGON.", nm))
        }
        warning(sprintf("Layer filter '%s' mengandung geometri non-poligon; fitur non-poligon disaring.", nm))
        layer_sf <- layer_sf[is_poly, , drop = FALSE]
      }
      invalid <- !sf::st_is_valid(layer_sf)
      if (any(invalid, na.rm = TRUE)) {
        layer_sf[invalid, ] <- sf::st_make_valid(layer_sf[invalid, ])
      }
      layer_sf <- layer_sf[!sf::st_is_empty(layer_sf), , drop = FALSE]
    }

    if (!is.na(target_crs)) {
      layer_crs <- sf::st_crs(layer_sf)
      if (is.na(layer_crs)) {
        stop(sprintf("Layer filter '%s' tidak memiliki definisi CRS.", nm))
      }
      if (layer_crs != target_crs) {
        layer_sf <- sf::st_transform(layer_sf, target_crs) |> sf::st_make_valid()
      }
    }

    legal_vals <- if (!is.null(class_name_item) && length(class_name_item) == 1L &&
                      !is.na(class_name_item) && nzchar(trimws(class_name_item))) {
      rep(as.character(class_name_item), nrow(layer_sf))
    } else if (!is.null(class_col_item) && length(class_col_item) == 1L &&
               class_col_item %in% names(layer_sf)) {
      as.character(layer_sf[[class_col_item]])
    } else {
      rep(nm, nrow(layer_sf))
    }

    prepared[[nm]] <- sf::st_sf(
      legal_class = legal_vals,
      geometry    = sf::st_geometry(layer_sf)
    )
  }

  prepared
}

#' Compute per-feature overlap percentage against each prepared filter layer
#'
#' @keywords internal
.compute_feature_filter_pct <- function(feat_sf, active_layers) {
  n_feat <- nrow(feat_sf)
  n_layers <- length(active_layers)
  layer_names <- names(active_layers)

  pct_mat <- matrix(0, nrow = n_feat, ncol = n_layers,
                    dimnames = list(NULL, layer_names))
  class_mat <- matrix(NA_character_, nrow = n_feat, ncol = n_layers,
                      dimnames = list(NULL, layer_names))
  if (n_feat == 0L || n_layers == 0L) {
    attr(pct_mat, "class_mat") <- class_mat
    return(pct_mat)
  }

  feat_geom <- sf::st_geometry(feat_sf)
  feat_areas <- as.numeric(sf::st_area(feat_geom))

  for (k in seq_len(n_layers)) {
    layer_sf <- active_layers[[k]]
    if (nrow(layer_sf) == 0L) next

    hits <- sf::st_intersects(feat_geom, sf::st_geometry(layer_sf))
    hit_idx <- which(lengths(hits) > 0L)
    if (length(hit_idx) == 0L) next

    layer_geom <- sf::st_geometry(layer_sf)
    layer_cls  <- if ("legal_class" %in% names(layer_sf)) as.character(layer_sf$legal_class) else rep(layer_names[k], nrow(layer_sf))
    for (i in hit_idx) {
      f_area <- feat_areas[i]
      if (!is.finite(f_area) || f_area <= 0) next

      h_ids <- hits[[i]]
      cand <- layer_geom[h_ids]
      cand_u <- if (length(cand) == 1L) cand else suppressWarnings(sf::st_union(cand))
      inter <- suppressWarnings(sf::st_intersection(feat_geom[i], cand_u))
      if (length(inter) == 0L || all(sf::st_is_empty(inter))) next

      inter_area <- sum(as.numeric(sf::st_area(inter)), na.rm = TRUE)
      if (is.finite(inter_area) && inter_area > 0) {
        pct_mat[i, k] <- min(100, (inter_area / f_area) * 100)
        uniq_cls <- unique(stats::na.omit(layer_cls[h_ids]))
        if (length(uniq_cls) == 1L) {
          class_mat[i, k] <- uniq_cls[1]
        } else if (length(uniq_cls) > 1L) {
          cls_areas <- vapply(h_ids, function(j) {
            ij <- suppressWarnings(sf::st_intersection(feat_geom[i], layer_geom[j]))
            if (length(ij) == 0L || all(sf::st_is_empty(ij))) 0 else sum(as.numeric(sf::st_area(ij)), na.rm = TRUE)
          }, numeric(1))
          agg <- tapply(cls_areas, layer_cls[h_ids], sum, na.rm = TRUE)
          class_mat[i, k] <- names(agg)[which.max(agg)]
        }
      }
    }
  }

  attr(pct_mat, "class_mat") <- class_mat
  pct_mat
}

#' Evaluate per-id_pu AND exclusion status and provenance across filter layers
#'
#' @keywords internal
.evaluate_pu_penafisan <- function(id_pu_vec,
                                   pct_rtrw,
                                   pct_rzwp3k = NULL,
                                   layer_names,
                                   min_overlap_pct = 0,
                                   rtrw_label = "RTRW",
                                   rzwp_label = "RZWP3K",
                                   logic = c("all", "any"),
                                   strict_gt = FALSE,
                                   status_labels = c(excluded = "Tidak dilibatkan", included = "Dilibatkan"),
                                   class_rtrw = NULL,
                                   class_rzwp3k = NULL) {
  logic <- match.arg(logic)
  n_pu <- length(id_pu_vec)
  n_layers <- length(layer_names)

  if (n_pu == 0L || n_layers == 0L) {
    return(tibble::tibble(
      id_pu              = id_pu_vec,
      status_penafisan   = rep(unname(status_labels["included"]), n_pu),
      penafisan_layer    = rep(NA_character_, n_pu),
      n_penafisan_layers = rep(0L, n_pu),
      legal_class_rtrw   = rep(NA_character_, n_pu),
      legal_class_rzwp3k = rep(NA_character_, n_pu),
      legal_conflict     = rep(FALSE, n_pu)
    ))
  }

  is_hit <- function(pct) {
    if (min_overlap_pct == 0 || isTRUE(strict_gt)) pct > min_overlap_pct else pct >= min_overlap_pct
  }

  hit_r <- is_hit(pct_rtrw)
  has_two_sides <- !is.null(pct_rzwp3k)
  hit_z <- if (has_two_sides) is_hit(pct_rzwp3k) else matrix(FALSE, nrow = n_pu, ncol = n_layers)
  hit_any <- hit_r | hit_z

  overlap_r <- pct_rtrw > 0
  overlap_z <- if (has_two_sides) pct_rzwp3k > 0 else matrix(FALSE, nrow = n_pu, ncol = n_layers)
  overlap_any <- overlap_r | overlap_z
  n_layers_vec <- as.integer(rowSums(overlap_any))

  is_excluded <- if (logic == "any") rowSums(hit_any) >= 1L else rowSums(hit_any) == n_layers
  status_vec <- ifelse(is_excluded, unname(status_labels["excluded"]), unname(status_labels["included"]))

  resolve_side_legal <- function(hit_mat, cls_mat) {
    out_cls <- rep(NA_character_, n_pu)
    out_conf <- rep(FALSE, n_pu)
    if (is.null(cls_mat)) return(list(cls = out_cls, conf = out_conf))
    for (i in seq_len(n_pu)) {
      mk <- which(hit_mat[i, ])
      if (length(mk) == 0L) next
      vals <- unique(stats::na.omit(as.character(cls_mat[i, mk])))
      if (length(vals) == 1L) {
        out_cls[i] <- vals[1]
      } else if (length(vals) > 1L) {
        out_cls[i] <- paste0("Konflik Kebijakan: ", paste(vals, collapse = " | "))
        out_conf[i] <- TRUE
      }
    }
    list(cls = out_cls, conf = out_conf)
  }

  leg_r <- resolve_side_legal(hit_r, class_rtrw)
  leg_z <- if (has_two_sides) resolve_side_legal(hit_z, class_rzwp3k) else list(cls = rep(NA_character_, n_pu), conf = rep(FALSE, n_pu))

  prov_vec <- vapply(seq_len(n_pu), function(i) {
    matched_k <- which(overlap_any[i, ])
    if (length(matched_k) == 0L) return(NA_character_)

    parts <- vapply(matched_k, function(k) {
      if (!has_two_sides) {
        sprintf("%s (%.1f%%)", layer_names[k], pct_rtrw[i, k])
      } else {
        side_parts <- character(0)
        if (overlap_r[i, k]) side_parts <- c(side_parts, sprintf("%s: %.1f%%", rtrw_label, pct_rtrw[i, k]))
        if (overlap_z[i, k]) side_parts <- c(side_parts, sprintf("%s: %.1f%%", rzwp_label, pct_rzwp3k[i, k]))
        sprintf("%s (%s)", layer_names[k], paste(side_parts, collapse = ", "))
      }
    }, character(1))
    paste(parts, collapse = "; ")
  }, character(1))

  tibble::tibble(
    id_pu              = id_pu_vec,
    status_penafisan   = status_vec,
    penafisan_layer    = prov_vec,
    n_penafisan_layers = n_layers_vec,
    legal_class_rtrw   = leg_r$cls,
    legal_class_rzwp3k = leg_z$cls,
    legal_conflict     = leg_r$conf | leg_z$conf
  )
}

#' Flag Adjacent Planning Units (`id_pu`) Against Spatial Filter Layers
#'
#' @description
#' Evaluates post-SERASI adjacent planning units (`id_pu`) against one or more
#' polygon vector filter layers (*penafisan*). Each `id_pu` is checked on its
#' full original `RTRW` and `RZWP3K` geometries independently; boundary-only
#' touches (`intersection area == 0`) are ignored. Using strict `AND` semantics
#' across all active filter layers, an `id_pu` is flagged `"Tidak dilibatkan"`
#' only when it overlaps every configured filter layer (meeting `min_overlap_pct`
#' on at least one side per layer), and `"Dilibatkan"` otherwise.
#'
#' @param x Either an `sf` object (`idx_serasi_map` from classic Step 2 workflow)
#'   or a multilayer `list` (`adj_enriched` containing `features`, `pairs`, and
#'   `shared_lines`).
#' @param filter_layers Named `list` (or `NULL`/empty) of polygon `sf` objects or
#'   `.shp`/`.gpkg` file paths acting as filter layers. Missing or empty paths
#'   are skipped with a warning; if no valid layers remain, all `id_pu` are
#'   marked `"Dilibatkan"`.
#' @param min_overlap_pct Numeric scalar in `[0, 100)`. Minimum overlap
#'   percentage relative to an individual polygon's area required to trigger a
#'   match. Default `0` (requires strictly positive intersection area `> 0`).
#' @param paired_sf Optional pre-dissolved `sf` object (with separate `RTRW` and
#'   `RZWP3K` rows per `id_pu`) when `x` is already dissolved into 1 row per
#'   `id_pu`.
#' @param id_col Character. Name of the planning unit ID column. Default `"id_pu"`.
#'
#' @return Input `x` augmented with `status_penafisan` (`"Dilibatkan"` /
#'   `"Tidak dilibatkan"`) and `penafisan_layer` (semicolon-separated provenance
#'   of overlapping filter layers, or `NA_character_`).
#'
#' @export
flag_adjacent_pu_filters <- function(x,
                                     filter_layers = NULL,
                                     min_overlap_pct = 0,
                                     paired_sf = NULL,
                                     id_col = "id_pu",
                                     logic = c("all", "any"),
                                     strict_gt = FALSE,
                                     status_labels = c(excluded = "Tidak dilibatkan", included = "Dilibatkan")) {
  logic <- match.arg(logic)
  if (!is.numeric(min_overlap_pct) || length(min_overlap_pct) != 1L ||
      is.na(min_overlap_pct) || min_overlap_pct < 0 || min_overlap_pct >= 100) {
    stop("min_overlap_pct harus berupa angka tunggal dalam rentang [0, 100).")
  }

  penafisan_cols <- c("status_penafisan", "penafisan_layer", "n_penafisan_layers",
                      "legal_class_rtrw", "legal_class_rzwp3k", "legal_conflict")

  is_multilayer <- is.list(x) && !inherits(x, "sf") &&
    all(c("features", "pairs") %in% names(x))

  if (is_multilayer) {
    features_sf <- x$features
    pairs_df <- x$pairs
    if (!inherits(features_sf, "sf")) stop("x$features harus berupa objek sf.")
    if (!id_col %in% names(pairs_df)) stop(sprintf("Kolom '%s' tidak ditemukan pada x$pairs.", id_col))

    active_layers <- .prepare_filter_layers(filter_layers, sf::st_crs(features_sf))
    if (length(active_layers) == 0L || nrow(pairs_df) == 0L) {
      eval_tbl <- .evaluate_pu_penafisan(
        pairs_df[[id_col]], NULL, NULL, character(0), min_overlap_pct,
        logic = logic, strict_gt = strict_gt, status_labels = status_labels
      )
    } else {
      pct_feat <- .compute_feature_filter_pct(features_sf, active_layers)
      cls_feat <- attr(pct_feat, "class_mat")
      r_idx <- match(pairs_df$id_rtrw, features_sf$id)
      z_idx <- match(pairs_df$id_rzwp3k, features_sf$id)
      if (anyNA(r_idx) || anyNA(z_idx)) {
        stop("Sebagian id_rtrw / id_rzwp3k pada x$pairs tidak ditemukan di x$features.")
      }
      eval_tbl <- .evaluate_pu_penafisan(
        id_pu_vec       = pairs_df[[id_col]],
        pct_rtrw        = pct_feat[r_idx, , drop = FALSE],
        pct_rzwp3k      = pct_feat[z_idx, , drop = FALSE],
        layer_names     = names(active_layers),
        min_overlap_pct = min_overlap_pct,
        logic           = logic,
        strict_gt       = strict_gt,
        status_labels   = status_labels,
        class_rtrw      = if (!is.null(cls_feat)) cls_feat[r_idx, , drop = FALSE] else NULL,
        class_rzwp3k    = if (!is.null(cls_feat)) cls_feat[z_idx, , drop = FALSE] else NULL
      )
    }

    pairs_out <- pairs_df[, setdiff(names(pairs_df), penafisan_cols), drop = FALSE]
    for (col_nm in setdiff(names(eval_tbl), "id_pu")) {
      pairs_out[[col_nm]] <- eval_tbl[[col_nm]]
    }
    x$pairs <- pairs_out
    return(x)
  }

  if (!inherits(x, "sf")) {
    stop("x harus berupa objek sf atau list multilayer (features + pairs).")
  }
  if (!id_col %in% names(x)) {
    stop(sprintf("Kolom '%s' tidak ditemukan pada x.", id_col))
  }

  active_layers <- .prepare_filter_layers(filter_layers, sf::st_crs(x))
  pu_ids <- unique(x[[id_col]])

  if (length(active_layers) == 0L || nrow(x) == 0L) {
    eval_tbl <- .evaluate_pu_penafisan(
      pu_ids, NULL, NULL, character(0), min_overlap_pct,
      logic = logic, strict_gt = strict_gt, status_labels = status_labels
    )
  } else {
    geom_source <- if (!is.null(paired_sf)) paired_sf else x
    if (!inherits(geom_source, "sf")) stop("paired_sf harus berupa objek sf.")
    if (!id_col %in% names(geom_source)) stop(sprintf("Kolom '%s' tidak ditemukan pada paired_sf.", id_col))

    geom_sub <- geom_source[geom_source[[id_col]] %in% pu_ids, , drop = FALSE]
    has_paired_cols <- all(c("RTRW", "RZWP3K") %in% names(geom_sub))
    is_paired_shape <- has_paired_cols &&
      any(is.na(geom_sub$RTRW) != is.na(geom_sub$RZWP3K))

    if (is_paired_shape) {
      r_rows <- geom_sub[!is.na(geom_sub$RTRW) & is.na(geom_sub$RZWP3K), , drop = FALSE]
      z_rows <- geom_sub[!is.na(geom_sub$RZWP3K) & is.na(geom_sub$RTRW), , drop = FALSE]

      if ("id" %in% names(geom_sub)) {
        uniq_idx <- !duplicated(geom_sub$id)
        uniq_sf <- geom_sub[uniq_idx, , drop = FALSE]
        pct_uniq <- .compute_feature_filter_pct(uniq_sf, active_layers)
        cls_uniq <- attr(pct_uniq, "class_mat")
        r_m <- match(r_rows$id, uniq_sf$id)
        z_m <- match(z_rows$id, uniq_sf$id)
        pct_r <- pct_uniq[r_m, , drop = FALSE]
        pct_z <- pct_uniq[z_m, , drop = FALSE]
        cls_r <- if (!is.null(cls_uniq)) cls_uniq[r_m, , drop = FALSE] else NULL
        cls_z <- if (!is.null(cls_uniq)) cls_uniq[z_m, , drop = FALSE] else NULL
      } else {
        pct_r <- .compute_feature_filter_pct(r_rows, active_layers)
        pct_z <- .compute_feature_filter_pct(z_rows, active_layers)
        cls_r <- attr(pct_r, "class_mat")
        cls_z <- attr(pct_z, "class_mat")
      }

      r_match <- match(pu_ids, r_rows[[id_col]])
      z_match <- match(pu_ids, z_rows[[id_col]])
      n_l <- length(active_layers)
      pct_r_pu <- matrix(0, nrow = length(pu_ids), ncol = n_l, dimnames = list(NULL, names(active_layers)))
      pct_z_pu <- matrix(0, nrow = length(pu_ids), ncol = n_l, dimnames = list(NULL, names(active_layers)))
      cls_r_pu <- matrix(NA_character_, nrow = length(pu_ids), ncol = n_l, dimnames = list(NULL, names(active_layers)))
      cls_z_pu <- matrix(NA_character_, nrow = length(pu_ids), ncol = n_l, dimnames = list(NULL, names(active_layers)))
      if (any(!is.na(r_match))) {
        pct_r_pu[!is.na(r_match), ] <- pct_r[r_match[!is.na(r_match)], , drop = FALSE]
        if (!is.null(cls_r)) cls_r_pu[!is.na(r_match), ] <- cls_r[r_match[!is.na(r_match)], , drop = FALSE]
      }
      if (any(!is.na(z_match))) {
        pct_z_pu[!is.na(z_match), ] <- pct_z[z_match[!is.na(z_match)], , drop = FALSE]
        if (!is.null(cls_z)) cls_z_pu[!is.na(z_match), ] <- cls_z[z_match[!is.na(z_match)], , drop = FALSE]
      }

      eval_tbl <- .evaluate_pu_penafisan(
        id_pu_vec       = pu_ids,
        pct_rtrw        = pct_r_pu,
        pct_rzwp3k      = pct_z_pu,
        layer_names     = names(active_layers),
        min_overlap_pct = min_overlap_pct,
        logic           = logic,
        strict_gt       = strict_gt,
        status_labels   = status_labels,
        class_rtrw      = cls_r_pu,
        class_rzwp3k    = cls_z_pu
      )
    } else {
      pct_single <- .compute_feature_filter_pct(geom_sub, active_layers)
      cls_single <- attr(pct_single, "class_mat")
      row_match <- match(pu_ids, geom_sub[[id_col]])
      pct_pu <- pct_single[row_match, , drop = FALSE]
      cls_pu <- if (!is.null(cls_single)) cls_single[row_match, , drop = FALSE] else NULL
      eval_tbl <- .evaluate_pu_penafisan(
        id_pu_vec       = pu_ids,
        pct_rtrw        = pct_pu,
        pct_rzwp3k      = NULL,
        layer_names     = names(active_layers),
        min_overlap_pct = min_overlap_pct,
        logic           = logic,
        strict_gt       = strict_gt,
        status_labels   = status_labels,
        class_rtrw      = cls_pu
      )
    }
  }

  x_clean <- x[, setdiff(names(x), penafisan_cols), drop = FALSE]
  idx_join <- match(x_clean[[id_col]], eval_tbl$id_pu)
  for (col_nm in setdiff(names(eval_tbl), "id_pu")) {
    x_clean[[col_nm]] <- eval_tbl[[col_nm]][idx_join]
  }
  x_clean
}

#' Remove Excluded (`"Tidak dilibatkan"`) Planning Units After Penafisan
#'
#' @description
#' Filters a flagged SERASI result (from `flag_adjacent_pu_filters()`) to retain
#' only `"Dilibatkan"` planning units (`id_pu`) before downstream `eval_units`
#' construction or PADU evaluation. Synchronizes `features`, `pairs`,
#' `shared_lines`, and `eval_units` when given a multilayer object.
#'
#' @param flagged_obj Flagged `sf` object or multilayer `list` containing
#'   `status_penafisan`.
#' @param keep_status Character value to retain. Default `"Dilibatkan"`.
#' @param id_col Character. Name of the planning unit ID column. Default `"id_pu"`.
#'
#' @return Filtered object of the same type as `flagged_obj`. Errors if zero
#'   planning units remain.
#'
#' @export
filter_serasi_penafisan <- function(flagged_obj,
                                    keep_status = "Dilibatkan",
                                    id_col = "id_pu") {
  is_multilayer <- is.list(flagged_obj) && !inherits(flagged_obj, "sf") &&
    all(c("features", "pairs") %in% names(flagged_obj))

  if (is_multilayer) {
    pairs_df <- flagged_obj$pairs
    if (!"status_penafisan" %in% names(pairs_df)) {
      stop("Kolom 'status_penafisan' belum tersedia pada pairs. Jalankan flag_adjacent_pu_filters() terlebih dahulu.")
    }
    pairs_kept <- pairs_df[pairs_df$status_penafisan == keep_status, , drop = FALSE]
    if (nrow(pairs_kept) == 0L) {
      stop("Semua id_pu berstatus 'Tidak dilibatkan' setelah penafisan; tidak ada unit yang tersisa untuk dilanjutkan ke tahap PADU.")
    }
    kept_pu <- pairs_kept[[id_col]]
    used_ids <- unique(c(pairs_kept$id_rtrw, pairs_kept$id_rzwp3k))

    flagged_obj$pairs <- pairs_kept
    flagged_obj$features <- flagged_obj$features[flagged_obj$features$id %in% used_ids, , drop = FALSE]
    if ("shared_lines" %in% names(flagged_obj) && !is.null(flagged_obj$shared_lines)) {
      flagged_obj$shared_lines <- flagged_obj$shared_lines[
        flagged_obj$shared_lines[[id_col]] %in% kept_pu, , drop = FALSE
      ]
    }
    if ("eval_units" %in% names(flagged_obj) && !is.null(flagged_obj$eval_units)) {
      flagged_obj$eval_units <- flagged_obj$eval_units[
        flagged_obj$eval_units[[id_col]] %in% kept_pu, , drop = FALSE
      ]
    }
    return(flagged_obj)
  }

  if (!inherits(flagged_obj, "sf")) {
    stop("flagged_obj harus berupa objek sf atau list multilayer.")
  }
  if (!"status_penafisan" %in% names(flagged_obj)) {
    stop("Kolom 'status_penafisan' belum tersedia. Jalankan flag_adjacent_pu_filters() terlebih dahulu.")
  }
  out <- flagged_obj[flagged_obj$status_penafisan == keep_status, , drop = FALSE]
  if (nrow(out) == 0L) {
    stop("Semua id_pu berstatus 'Tidak dilibatkan' setelah penafisan; tidak ada unit yang tersisa untuk dilanjutkan ke tahap PADU.")
  }
  out
}
