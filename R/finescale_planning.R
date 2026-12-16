#' Estimate the Number of Receivers Needed for a Search Ring
#'
#' Estimates the number of acoustic receivers required for an acoustic
#' fine-scale positioning study within a specified area.
#' For now, the function is written for the case of circular setups around a
#' fixed structure.
#'
#' The function calculates the area of the search ring, estimates the
#' theoretical minimum number of receivers based on the detection area
#' of individual receivers, and applies an additional overhead factor
#' to account approximately for geometric edge effects.
#'
#' It also calculates an approximate upper bound on the number of
#' receivers based on their minimum separation distance. This is an
#' area-based approximation and does not constitute a geometric
#' packing solution.
#'
#' @param distance_setup_center Numeric. Inner radius of the search ring
#'   (distance from the setup center), in metres. Defaults to 75.
#' @param max_radius_setup_center Numeric. Outer radius of the search
#'   ring, in metres. Defaults to 450.
#' @param detection_radius Numeric. Assumed detection radius of an
#'   individual receiver, in metres. Defaults to 200.
#' @param min_distance_receivers Numeric. Minimum separation distance
#'   between receivers, in metres. Defaults to 150.
#' @param min_coverage Numeric. Desired theoretical coverage factor.
#'   For example, a value of 4 represents fourfold coverage.
#'   Defaults to 4.
#' @param practical_overhead Numeric. Multiplicative overhead applied
#'   to the theoretical receiver estimate to account approximately
#'   for geometric edge effects. Must be at least 1. Defaults to 1.3.
#' @param verbose Logical. If TRUE, prints a summary of the calculated
#'   areas and receiver estimates. Defaults to TRUE.
#'
#' @return A named list containing:
#' \describe{
#'   \item{ring_area}{Area of the search ring, in square metres.}
#'   \item{detection_area}{Assumed detection area per receiver,
#''     in square metres.}
#'   \item{exclusion_area}{Area of the exclusion circle associated
#'     with the minimum receiver separation, in square metres.}
#'   \item{n_theoretical}{Theoretical minimum number of receivers.}
#'   \item{n_practical}{Practical receiver estimate after applying
#'     the overhead factor.}
#'   \item{n_max_separation}{Approximate area-based upper bound on
#'     the number of receivers given the minimum separation distance.}
#'   \item{practical_overhead}{Overhead factor used in the calculation.}
#' }
#'
#' @examples
#' estimate_receivers_needed()
#'
#' estimate_receivers_needed(
#'   distance_setup_center = 100,
#'   max_radius_setup_center = 500,
#'   detection_radius = 250,
#'   min_distance_receivers = 150,
#'   min_coverage = 4,
#'   verbose = FALSE
#' )
#'
#' @export

estimate_receivers_needed <- function(
    distance_setup_center = 75,
    max_radius_setup_center = 450,
    detection_radius = 200,
    min_distance_receivers = 150,
    min_coverage = 4,
    practical_overhead = 1.3,
    verbose = FALSE
) {

  # Validate numerical inputs
  numeric_inputs <- list(
    distance_setup_center = distance_setup_center,
    max_radius_setup_center = max_radius_setup_center,
    detection_radius = detection_radius,
    min_distance_receivers = min_distance_receivers,
    min_coverage = min_coverage,
    practical_overhead = practical_overhead
  )

  valid_inputs <- vapply(
    numeric_inputs,
    function(x) {
      is.numeric(x) &&
        length(x) == 1L &&
        !is.na(x) &&
        is.finite(x)
    },
    logical(1)
  )

  if (!all(valid_inputs)) {
    stop(
      "All numerical inputs must be finite numeric scalars.",
      call. = FALSE
    )
  }

  if (distance_setup_center < 0 ||
      max_radius_setup_center <= distance_setup_center) {
    stop(
      "'max_radius_setup_center' must exceed ",
      "'distance_setup_center', which must be non-negative.",
      call. = FALSE
    )
  }

  if (detection_radius <= 0 ||
      min_distance_receivers <= 0) {
    stop(
      "'detection_radius' and 'min_distance_receivers' ",
      "must be positive.",
      call. = FALSE
    )
  }

  if (min_coverage <= 0 ||
      min_coverage != floor(min_coverage)) {
    stop(
      "'min_coverage' must be a positive integer.",
      call. = FALSE
    )
  }

  if (practical_overhead < 1) {
    stop(
      "'practical_overhead' must be at least 1.",
      call. = FALSE
    )
  }

  if (!is.logical(verbose) ||
      length(verbose) != 1L ||
      is.na(verbose)) {
    stop(
      "'verbose' must be TRUE or FALSE.",
      call. = FALSE
    )
  }

  # Calculate search ring area
  ring_area <- pi * (
    max_radius_setup_center^2 -
      distance_setup_center^2
  )

  # Calculate detection area per receiver
  recv_area <- pi * detection_radius^2

  # Calculate theoretical minimum receiver number
  n_theoretical <- ceiling(
    min_coverage * ring_area / recv_area
  )

  # Apply practical overhead
  n_practical <- ceiling(
    n_theoretical * practical_overhead
  )

  # Approximate receiver separation capacity
  exclusion_area <- pi * (min_distance_receivers / 2)^2

  n_max_separation <- floor(
    ring_area / exclusion_area
  )

  # Optional console output
  if (verbose) {

    cat(
      "Search ring area:          ",
      round(ring_area / 1e6, 4), " km^2\n"
    )

    cat(
      "Detection area per recv:   ",
      round(recv_area / 1e6, 4), " km^2\n"
    )

    cat(
      "Theoretical min (",
      min_coverage, "x): ",
      n_theoretical, " receivers\n",
      sep = ""
    )

    cat(
      "Practical estimate:        ",
      n_practical, " receivers\n"
    )

    cat(
      "Approx. separation capacity (",
      min_distance_receivers, " m): ",
      n_max_separation, " receivers\n",
      sep = ""
    )

    cat("\n")
  }

  # Check approximate feasibility
  if (n_practical > n_max_separation) {
    warning(
      "The practical receiver estimate exceeds the ",
      "approximate area-based separation capacity. ",
      "Consider increasing max_radius_setup_center or ",
      "decreasing min_distance_receivers.",
      call. = FALSE
    )
  }

  # Return results
  list(
    ring_area = ring_area,
    detection_area = recv_area,
    exclusion_area = exclusion_area,
    n_theoretical = n_theoretical,
    n_practical = n_practical,
    n_max_separation = n_max_separation,
    practical_overhead = practical_overhead
  )
}



#' Optimise Acoustic Receiver Placement Around an Offshore Substation
#'
#' Optimises the spatial placement of a specified number of acoustic
#' receivers within an annular area surrounding an offshore substation.
#'
#' The function uses a regular spatial grid to define feasible receiver
#' locations and target locations for evaluating acoustic coverage.
#' Receiver placement is optimised using a simulated annealing algorithm.
#'
#' The optimisation considers five objectives:
#' \itemize{
#'   \item Coverage: maximise the proportion of the target area receiving
#'     at least the specified number of overlapping detection ranges.
#'   \item Spatial distribution: encourage receivers to occupy different
#'     spatial grid cells.
#'   \item Receiver separation: encourage a maximum distance between
#'     each receiver and its nearest neighbour.
#'   \item Cable distance: favour receiver locations at or beyond the
#'     preferred distance from submarine cables.
#'   \item Substation distance: favour receiver locations closer to the
#'     inner boundary of the deployment area.
#' }
#'
#' Minimum receiver separation, minimum cable distance, and inner-zone
#' placement are treated as hard spatial constraints. Preferred cable
#' distance and maximum nearest-neighbour distance are treated as
#' soft optimisation objectives.
#'
#' An appropriate projected coordinate reference system (CRS) in metres
#' is required for spatial calculations. If no CRS is supplied, the
#' function automatically selects a UTM CRS when the input substation
#' geometry is in geographic coordinates. Otherwise, the substation
#' CRS is used.
#'
#' @param substations An sf object containing the substation geometry.
#'   Must contain exactly one feature.
#' @param infield_cables An sf object containing the infield cable
#'   geometries.
#' @param export_cables An sf object containing the export cable
#'   geometries.
#' @param n_receivers Integer. Number of acoustic receivers to place.
#'   Defaults to 8.
#' @param distance_cables Numeric. Preferred minimum distance between
#'   receivers and submarine cables, in metres. Distances below this
#'   value are penalised in the optimisation. Defaults to 50.
#' @param absolute_min_cable_distance Numeric. Absolute minimum
#'   permitted distance between receiver locations and submarine
#'   cables, in metres. Candidate locations closer than this distance
#'   are excluded. Defaults to 25.
#' @param distance_substation Numeric. Inner radius of the permitted
#'   receiver deployment area around the substation, in metres.
#'   Defaults to 100.
#' @param max_radius_substation Numeric. Outer radius of the receiver
#'   deployment area and target coverage area, in metres.
#'   Defaults to 450.
#' @param detection_radius Numeric. Assumed detection radius of an
#'   individual acoustic receiver, in metres. Used to evaluate
#'   overlapping receiver coverage. Defaults to 200.
#' @param min_distance_receivers Numeric. Absolute minimum permitted
#'   distance between any two receivers, in metres. Defaults to 150.
#' @param max_distance_receivers Numeric. Preferred maximum distance
#'   between each receiver and its nearest neighbour, in metres.
#'   Exceeding this distance incurs an optimisation penalty but is
#'   not prohibited. Defaults to 500.
#' @param grid_cell_size Numeric. Spatial cell size, in metres, used
#'   to encourage a spatially distributed receiver configuration.
#'   Defaults to 150.
#' @param min_coverage Integer. Minimum number of overlapping receiver
#'   detection ranges desired at each target location. Defaults to 4.
#' @param n_inner Integer. Number of receivers that must be placed
#'   within the inner zone surrounding the substation. These receivers
#'   must be located between \code{distance_substation} and
#'   \code{inner_radius}. Defaults to 0.
#' @param inner_radius Numeric. Outer radius of the inner deployment
#'   zone, in metres. Applies when \code{n_inner} is greater than zero.
#'   Defaults to 200.
#' @param coverage_inner_radius Numeric. Inner radius of the target
#'   coverage area, in metres. Coverage is evaluated from this distance
#'   outwards to \code{max_radius_substation}. This can differ from
#'   the minimum permitted receiver deployment distance. Defaults to 0.
#' @param grid_spacing Numeric. Spacing between candidate receiver
#'   locations and target coverage locations, in metres.
#'   Smaller values provide finer spatial resolution at the cost of
#'   increased computational and memory requirements. Defaults to 20.
#' @param crs Optional coordinate reference system for spatial
#'   calculations. Can be supplied as an EPSG code or CRS definition
#'   accepted by \code{sf::st_crs()}. Must use projected coordinates
#'   in metres. If NULL, a suitable UTM CRS is selected automatically
#'   for geographic input geometries. Defaults to NULL.
#' @param n_iter Integer. Number of simulated annealing iterations.
#'   Larger values allow more extensive exploration of candidate
#'   receiver configurations but increase computation time.
#'   Defaults to 20000.
#' @param weights Named numeric vector defining the relative importance
#'   of the five optimisation objectives:
#'   \describe{
#'     \item{cover}{Weight assigned to insufficient coverage.}
#'     \item{cell}{Weight assigned to spatial distribution across cells.}
#'     \item{max}{Weight assigned to excessive nearest-neighbour distances.}
#'     \item{cable}{Weight assigned to distances below the preferred
#'       cable distance.}
#'     \item{sub}{Weight assigned to distance from the substation.}
#'   }
#'   Defaults to \code{c(cover = 10, cell = 15, max = 5,
#'   cable = 1, sub = 0.5)}.
#' @param seed Integer. Random seed used to initialise the simulated
#'   annealing procedure, allowing reproducibility of the optimisation.
#'   Defaults to 42.
#'
#' @return A named list containing:
#' \describe{
#'   \item{receivers}{An sf object containing the optimised receiver
#'     locations, with receiver IDs and associated distance attributes.}
#'   \item{objective_value}{Final objective function value of the
#'     best receiver configuration.}
#'   \item{initial_objective}{Objective function value of the initial
#'     receiver configuration.}
#'   \item{coverage}{Named numeric vector containing the proportion
#'     of target locations covered by at least each specified number
#'     of receivers.}
#'   \item{coverage_by_band}{Matrix containing coverage proportions
#'     within successive 100 m radial distance bands.}
#'   \item{work_crs}{CRS used for spatial calculations.}
#'   \item{n_iterations}{Number of simulated annealing iterations.}
#'   \item{n_candidates}{Number of feasible candidate receiver locations.}
#'   \item{n_cells}{Total number of spatial cells containing candidate
#'     receiver locations.}
#'   \item{cells_occupied}{Number of spatial cells occupied by the
#'     optimised receiver configuration.}
#'   \item{params}{List containing the principal spatial and
#'     optimisation parameters used in the analysis.}
#' }
#'
#' @examples
#' \dontrun{
#' result <- optimize_receiver_placement(
#'   substations = substations,
#'   infield_cables = infield_cables,
#'   export_cables = export_cables,
#'   n_receivers = 8,
#'   min_coverage = 4,
#'   seed = 42
#' )
#'
#' result$receivers
#' result$coverage
#' result$coverage_by_band
#' }
#'
#' @seealso \code{\link{estimate_receivers_needed}}
#'
#' @importFrom sf st_crs st_is_longlat st_coordinates st_centroid
#'   st_geometry st_transform st_buffer st_intersects st_union
#'   st_as_sf st_distance
#' @importFrom stats dist runif
#'
#' @export

optimize_receiver_placement <- function(
    substations,
    infield_cables,
    export_cables,
    n_receivers = 8L,
    distance_cables = 50,
    absolute_min_cable_distance = 25,
    distance_substation = 100,
    max_radius_substation = 450,
    detection_radius = 200,
    min_distance_receivers = 150,
    max_distance_receivers = 500,
    grid_cell_size = 150,
    min_coverage = 4,
    n_inner = 0L,
    inner_radius = 200,
    coverage_inner_radius = 0,
    grid_spacing = 20,
    crs = NULL,
    n_iter = 20000L,
    weights = c(
      cover = 10,
      cell = 15,
      max = 5,
      cable = 1,
      sub = 0.5
    ),
    seed = 42L
) {

  # 1. Input validation ####

  if (!inherits(substations, "sf") ||
      !inherits(infield_cables, "sf") ||
      !inherits(export_cables, "sf")) {
    stop(
      "'substations', 'infield_cables' and 'export_cables' ",
      "must be sf objects.",
      call. = FALSE
    )
  }

  if (nrow(substations) != 1L) {
    stop(
      "'substations' must contain exactly one feature.",
      call. = FALSE
    )
  }

  spatial_inputs <- list(
    substations = substations,
    infield_cables = infield_cables,
    export_cables = export_cables
  )

  for (nm in names(spatial_inputs)) {

    x <- spatial_inputs[[nm]]

    if (is.na(sf::st_crs(x))) {
      stop(
        "'", nm, "' must have a defined CRS.",
        call. = FALSE
      )
    }

    if (any(sf::st_is_empty(x))) {
      stop(
        "'", nm, "' contains empty geometries.",
        call. = FALSE
      )
    }
  }

  numeric_inputs <- list(
    distance_cables = distance_cables,
    absolute_min_cable_distance = absolute_min_cable_distance,
    distance_substation = distance_substation,
    max_radius_substation = max_radius_substation,
    detection_radius = detection_radius,
    min_distance_receivers = min_distance_receivers,
    max_distance_receivers = max_distance_receivers,
    grid_cell_size = grid_cell_size,
    min_coverage = min_coverage,
    inner_radius = inner_radius,
    coverage_inner_radius = coverage_inner_radius,
    grid_spacing = grid_spacing
  )

  for (nm in names(numeric_inputs)) {

    x <- numeric_inputs[[nm]]

    if (!is.numeric(x) ||
        length(x) != 1L ||
        is.na(x) ||
        !is.finite(x)) {
      stop(
        "'", nm, "' must be a finite numeric scalar.",
        call. = FALSE
      )
    }
  }

  integer_inputs <- list(
    n_receivers = n_receivers,
    n_inner = n_inner,
    n_iter = n_iter,
    seed = seed
  )

  for (nm in names(integer_inputs)) {

    x <- integer_inputs[[nm]]

    if (!is.numeric(x) ||
        length(x) != 1L ||
        is.na(x) ||
        !is.finite(x) ||
        x != floor(x)) {
      stop(
        "'", nm, "' must be a finite integer scalar.",
        call. = FALSE
      )
    }
  }

  if (n_receivers < 2 ||
      n_inner < 0 ||
      n_inner > n_receivers ||
      n_iter < 1 ||
      seed < 0) {
    stop(
      "'n_receivers' must be at least 2, ",
      "'n_inner' must be between 0 and n_receivers, ",
      "'n_iter' must be positive, and 'seed' must be non-negative.",
      call. = FALSE
    )
  }

  if (distance_substation < 0 ||
      max_radius_substation <= distance_substation) {
    stop(
      "'max_radius_substation' must exceed ",
      "'distance_substation', which must be non-negative.",
      call. = FALSE
    )
  }

  if (absolute_min_cable_distance < 0 ||
      distance_cables < absolute_min_cable_distance) {
    stop(
      "'distance_cables' must be at least ",
      "'absolute_min_cable_distance'.",
      call. = FALSE
    )
  }

  if (detection_radius <= 0 ||
      min_distance_receivers <= 0 ||
      max_distance_receivers <= 0 ||
      grid_cell_size <= 0 ||
      grid_spacing <= 0) {
    stop(
      "Detection radius, receiver distances, ",
      "grid cell size and grid spacing must be positive.",
      call. = FALSE
    )
  }

  if (min_coverage <= 0 ||
      min_coverage != floor(min_coverage)) {
    stop(
      "'min_coverage' must be a positive integer.",
      call. = FALSE
    )
  }

  if (coverage_inner_radius < 0 ||
      coverage_inner_radius >= max_radius_substation) {
    stop(
      "'coverage_inner_radius' must be non-negative ",
      "and smaller than 'max_radius_substation'.",
      call. = FALSE
    )
  }

  if (n_inner > 0 &&
      (inner_radius <= distance_substation ||
       inner_radius > max_radius_substation)) {
    stop(
      "When n_inner > 0, 'inner_radius' must be greater ",
      "than 'distance_substation' and no greater than ",
      "'max_radius_substation'.",
      call. = FALSE
    )
  }

  if (!is.numeric(weights) ||
      is.null(names(weights)) ||
      anyDuplicated(names(weights)) ||
      !setequal(
        names(weights),
        c("cover", "cell", "max", "cable", "sub")
      ) ||
      any(!is.finite(weights)) ||
      any(weights < 0) ||
      !any(weights > 0)) {
    stop(
      "'weights' must contain exactly five named, ",
      "finite, non-negative values: cover, cell, max, ",
      "cable and sub. At least one must be positive.",
      call. = FALSE
    )
  }

  weights <- weights[
    c("cover", "cell", "max", "cable", "sub")
  ]

  # 2. Select working CRS ####

  if (!is.null(crs)) {

    work_crs <- sf::st_crs(crs)

    if (is.na(work_crs)) {
      stop("'crs' is not a valid CRS.", call. = FALSE)
    }

  } else if (isTRUE(sf::st_is_longlat(substations))) {

    ll <- sf::st_coordinates(
      suppressWarnings(
        sf::st_centroid(
          sf::st_transform(substations, 4326)
        )
      )
    )

    longitude <- ll[1, 1]
    latitude <- ll[1, 2]

    if (longitude < -180 ||
        longitude > 180 ||
        latitude < -80 ||
        latitude > 84) {
      stop(
        "Automatic UTM selection is not supported ",
        "at this latitude or longitude. Supply 'crs'.",
        call. = FALSE
      )
    }

    utm_zone <- max(
      1L,
      min(60L, floor((longitude + 180) / 6) + 1L)
    )

    epsg <- (if (latitude >= 0) 32600L else 32700L) +
      utm_zone

    work_crs <- sf::st_crs(epsg)

  } else {

    work_crs <- sf::st_crs(substations)
  }

  if (isTRUE(sf::st_is_longlat(work_crs))) {
    stop(
      "The working CRS must be projected.",
      call. = FALSE
    )
  }

  crs_units <- tolower(work_crs$units_gdal)

  if (length(crs_units) != 1L ||
      is.na(crs_units) ||
      !crs_units %in% c(
        "metre", "meter", "metres", "meters", "m"
      )) {
    stop(
      "The working CRS must use metres as its units. ",
      "Supply a suitable projected CRS.",
      call. = FALSE
    )
  }

  # 3. Prepare spatial data ####

  sub_pt <- sf::st_centroid(
    sf::st_geometry(
      sf::st_transform(substations, work_crs)
    )
  )

  sub_xy <- sf::st_coordinates(sub_pt)[1, ]

  cables <- c(
    sf::st_transform(
      sf::st_geometry(infield_cables),
      work_crs
    ),
    sf::st_transform(
      sf::st_geometry(export_cables),
      work_crs
    )
  )

  if (length(cables) == 0L) {
    stop(
      "No cable geometries supplied.",
      call. = FALSE
    )
  }

  # Keep cables within the relevant search area
  search_area <- sf::st_buffer(
    sub_pt,
    2 * max_radius_substation + distance_cables
  )

  cables <- cables[
    lengths(
      sf::st_intersects(cables, search_area)
    ) > 0
  ]

  if (length(cables) == 0L) {
    stop(
      "No cables near the substation. Check the spatial inputs and CRS.",
      call. = FALSE
    )
  }

  cables <- sf::st_union(cables)

  # 4. Generate candidate and target grids ####

  offsets <- seq(
    -max_radius_substation,
    max_radius_substation,
    by = grid_spacing
  )

  all_points <- expand.grid(
    dx = offsets,
    dy = offsets
  )

  r <- sqrt(
    all_points$dx^2 +
      all_points$dy^2
  )

  target <- all_points[
    r >= coverage_inner_radius &
      r <= max_radius_substation,
    ,
    drop = FALSE
  ]

  grid <- all_points[
    r >= distance_substation &
      r <= max_radius_substation,
    ,
    drop = FALSE
  ]

  if (nrow(target) == 0L) {
    stop(
      "The target coverage grid is empty. ",
      "Check grid_spacing and coverage_inner_radius.",
      call. = FALSE
    )
  }

  grid_sf <- sf::st_as_sf(
    data.frame(
      x = sub_xy[1] + grid$dx,
      y = sub_xy[2] + grid$dy
    ),
    coords = c("x", "y"),
    crs = work_crs
  )

  # 5. Apply hard cable-distance constraint ####

  cable_dist <- as.numeric(
    sf::st_distance(grid_sf, cables)
  )

  keep <- cable_dist >= absolute_min_cable_distance

  grid_sf <- grid_sf[keep, ]
  grid_to_cable <- cable_dist[keep]

  grid_to_sub <- as.numeric(
    sf::st_distance(grid_sf, sub_pt)
  )

  grid_coords <- sf::st_coordinates(grid_sf)

  n_candidates <- nrow(grid_sf)

  if (n_candidates < n_receivers) {
    stop(
      "Insufficient feasible candidate locations: ",
      n_candidates, " candidates for ",
      n_receivers, " receivers.",
      call. = FALSE
    )
  }

  # 6. Pre-compute distance and coverage matrices ####

  grid_to_grid <- unname(
    as.matrix(stats::dist(grid_coords))
  )

  target_x <- sub_xy[1] + target$dx
  target_y <- sub_xy[2] + target$dy

  covers <- sqrt(
    outer(target_x, grid_coords[, 1], "-")^2 +
      outer(target_y, grid_coords[, 2], "-")^2
  ) <= detection_radius

  too_near <- grid_to_grid < min_distance_receivers

  # 7. Assign candidate locations to spatial cells ####

  cell_id <- paste(
    floor(grid_coords[, 1] / grid_cell_size),
    floor(grid_coords[, 2] / grid_cell_size),
    sep = ":"
  )

  grid_cell_idx <- match(
    cell_id,
    unique(cell_id)
  )

  n_total_cells <- length(
    unique(grid_cell_idx)
  )

  # 8. Objective function ####

  objective <- function(idx) {

    count <- rowSums(
      covers[, idx, drop = FALSE]
    )

    pair <- grid_to_grid[idx, idx, drop = FALSE]

    diag(pair) <- Inf

    nn <- apply(pair, 1, min)

    terms <- c(
      cover = mean(
        pmax(0, min_coverage - count)
      ) / min_coverage,

      cell = 1 -
        length(unique(grid_cell_idx[idx])) /
        min(n_total_cells, length(idx)),

      max = mean(
        pmin(
          1,
          pmax(0, nn - max_distance_receivers) /
            max_distance_receivers
        )
      ),

      cable = mean(
        pmax(0, distance_cables - grid_to_cable[idx])
      ) /
        max(
          1,
          distance_cables - absolute_min_cable_distance
        ),

      sub = mean(
        grid_to_sub[idx] - distance_substation
      ) /
        (max_radius_substation - distance_substation)
    )

    sum(weights[names(terms)] * terms)
  }

  # 9. Generate initial feasible configuration ####

  inner <- which(
    grid_to_sub <= inner_radius
  )

  if (n_inner > 0L &&
      length(inner) == 0L) {
    stop(
      "No feasible candidate locations in the inner zone.",
      call. = FALSE
    )
  }

  everywhere <- seq_len(n_candidates)

  allowed <- function(i) {
    if (i <= n_inner) inner else everywhere
  }

  current_idx <- integer(n_receivers)

  d_to_placed <- rep(
    Inf,
    n_candidates
  )

  for (i in seq_len(n_receivers)) {

    pool <- allowed(i)

    # Retain only candidates satisfying minimum separation
    feasible <- pool[
      d_to_placed[pool] >= min_distance_receivers
    ]

    if (length(feasible) == 0L) {
      stop(
        "Could not generate a feasible initial configuration ",
        "for receiver ", i, ". ",
        "Reduce n_receivers or min_distance_receivers, ",
        "or adjust the inner-zone constraints.",
        call. = FALSE
      )
    }

    # First receiver: outer edge of its permitted zone
    # Subsequent receivers: maximise distance from existing receivers
    score <- if (i == 1L) {
      grid_to_sub[feasible]
    } else {
      d_to_placed[feasible]
    }

    nxt <- feasible[which.max(score)]

    current_idx[i] <- nxt

    d_to_placed <- pmin(
      d_to_placed,
      grid_to_grid[, nxt]
    )
  }

  current_obj <- objective(current_idx)

  initial_obj <- current_obj

  best_idx <- current_idx
  best_obj <- current_obj

  # 10. Simulated annealing ####

  # Preserve the caller's random-number state
  run_annealing <- function() {

    had_seed <- exists(
      ".Random.seed",
      envir = .GlobalEnv,
      inherits = FALSE
    )

    if (had_seed) {
      old_seed <- get(
        ".Random.seed",
        envir = .GlobalEnv
      )
    }

    on.exit({

      if (had_seed) {

        assign(
          ".Random.seed",
          old_seed,
          envir = .GlobalEnv
        )

      } else if (exists(
        ".Random.seed",
        envir = .GlobalEnv,
        inherits = FALSE
      )) {

        rm(
          ".Random.seed",
          envir = .GlobalEnv
        )
      }

    }, add = TRUE)

    set.seed(seed)

    temp <- 0.5
    temp_min <- 0.001

    alpha <- (temp_min / temp)^(1 / n_iter)

    blocked <- rowSums(
      too_near[, current_idx, drop = FALSE]
    )

    for (iter in seq_len(n_iter)) {

      temp <- temp * alpha

      i <- sample.int(n_receivers, 1)

      old <- current_idx[i]

      # Only positions respecting minimum separation
      valid <- which(
        blocked - too_near[, old] == 0
      )

      valid <- valid[
        valid != old
      ]

      # Preserve inner-zone constraint
      if (i <= n_inner) {
        valid <- valid[
          grid_to_sub[valid] <= inner_radius
        ]
      }

      # Half of the moves are local
      if (runif(1) < 0.5) {

        valid <- valid[
          grid_to_grid[valid, old] <=
            3 * grid_spacing
        ]
      }

      if (length(valid) == 0L) {
        next
      }

      candidate_idx <- current_idx

      candidate_idx[i] <- valid[
        sample.int(length(valid), 1)
      ]

      cand_obj <- objective(candidate_idx)

      delta <- cand_obj - current_obj

      if (delta < 0 ||
          runif(1) < exp(-delta / temp)) {

        blocked <- blocked -
          too_near[, old] +
          too_near[, candidate_idx[i]]

        current_idx <<- candidate_idx
        current_obj <<- cand_obj

        if (current_obj < best_obj) {
          best_idx <<- current_idx
          best_obj <<- current_obj
        }
      }
    }

    invisible(NULL)
  }

  run_annealing()

  # 11. Prepare results ####

  result_sf <- grid_sf[best_idx, ]

  result_sf$id <- seq_len(n_receivers)

  result_sf$dist_to_nearest_cable <-
    grid_to_cable[best_idx]

  result_sf$dist_to_substation <-
    grid_to_sub[best_idx]

  result_sf$satisfies_distance_cables <-
    result_sf$dist_to_nearest_cable >= distance_cables

  # Calculate coverage
  count <- rowSums(
    covers[, best_idx, drop = FALSE]
  )

  levels_k <- setNames(
    seq_len(min_coverage),
    paste0(">=", seq_len(min_coverage))
  )

  coverage <- sapply(
    levels_k,
    function(k) mean(count >= k)
  )

  # Coverage by radial distance band
  target_r <- sqrt(
    target$dx^2 + target$dy^2
  )

  band_breaks <- unique(
    c(
      seq(
        coverage_inner_radius,
        max_radius_substation,
        by = 100
      ),
      max_radius_substation
    )
  )

  if (length(band_breaks) < 2L) {
    band_breaks <- c(
      coverage_inner_radius,
      max_radius_substation
    )
  }

  band <- cut(
    target_r,
    breaks = band_breaks,
    include.lowest = TRUE,
    dig.lab = 4
  )

  coverage_by_band <- do.call(
    rbind,
    lapply(
      split(count, band),
      function(n) {
        sapply(
          levels_k,
          function(k) mean(n >= k)
        )
      }
    )
  )

  # 12. Return results ####

  list(
    receivers = result_sf,
    objective_value = best_obj,
    initial_objective = initial_obj,
    coverage = coverage,
    coverage_by_band = coverage_by_band,
    work_crs = work_crs,
    n_iterations = n_iter,
    n_candidates = n_candidates,
    n_cells = n_total_cells,
    cells_occupied = length(
      unique(grid_cell_idx[best_idx])
    ),
    params = list(
      n_receivers = n_receivers,
      distance_cables = distance_cables,
      absolute_min_cable_distance = absolute_min_cable_distance,
      distance_substation = distance_substation,
      max_radius_substation = max_radius_substation,
      detection_radius = detection_radius,
      min_distance_receivers = min_distance_receivers,
      max_distance_receivers = max_distance_receivers,
      grid_cell_size = grid_cell_size,
      min_coverage = min_coverage,
      n_inner = n_inner,
      inner_radius = inner_radius,
      coverage_inner_radius = coverage_inner_radius,
      grid_spacing = grid_spacing,
      weights = weights,
      seed = seed
    )
  )
}

#' Plot a Finescale Offshore Wind Farm Acoustic Receiver Setup
#'
#' Visualises an acoustic receiver deployment in an offshore wind farm,
#' optionally including substations, infield cables, export cables and
#' wind turbines. Receiver locations can be supplied as an `sf` object
#' containing point geometries or as a data frame with coordinate columns.
#'
#' The function does not require the output of
#' `optimize_receiver_placement()`. Instead, individual spatial layers
#' and plotting parameters are supplied directly.
#'
#' If no plotting CRS is provided, the function derives it from the
#' receiver data. Geographic receiver coordinates are automatically
#' projected to an appropriate UTM CRS. The plotting CRS must use metres.
#'
#' @param receivers Required. Receiver locations, supplied either as:
#'   \describe{
#'     \item{`sf` object}{An `sf` object with POINT geometries.}
#'     \item{`data.frame`}{A data frame containing coordinate columns
#'     specified by `receiver_x` and `receiver_y`.}
#'   }
#' @param receiver_crs Coordinate reference system of `receivers` when
#'   supplied as a data frame, or when the `sf` object has no CRS defined.
#'   Can be an EPSG code or another CRS definition recognised by
#'   [sf::st_crs()].
#' @param receiver_x Character string specifying the name of the column
#'   containing receiver x-coordinates. Only used when `receivers` is
#'   supplied as a data frame. Defaults to `"x"`.
#' @param receiver_y Character string specifying the name of the column
#'   containing receiver y-coordinates. Only used when `receivers` is
#'   supplied as a data frame. Defaults to `"y"`.
#' @param receiver_id Optional character string specifying the name of the
#'   column containing receiver identifiers when `receivers` is supplied
#'   as a data frame. If `NULL`, sequential receiver identifiers are
#'   generated. For `sf` inputs, an existing `id` column is used when
#'   available; otherwise, sequential identifiers are generated.
#' @param substations Optional `sf` object containing substation locations.
#'   Used to display substations and, optionally, concentric distance
#'   circles around them.
#' @param infield_cables Optional `sf` object containing infield cable
#'   geometries.
#' @param export_cables Optional `sf` object containing export cable
#'   geometries.
#' @param turbines Optional `sf` object containing wind turbine locations
#'   or geometries.
#' @param detection_radius Optional numeric value specifying the acoustic
#'   detection radius in metres. Used to generate receiver detection
#'   buffers when `show_detection_buffers = TRUE`.
#' @param distance_cables Optional numeric value specifying the cable
#'   exclusion or buffer distance in metres. Used to generate cable
#'   buffers when `show_cable_buffers = TRUE`.
#' @param substation_circles Numeric vector specifying the radii, in metres,
#'   of concentric circles to display around substations. Defaults to
#'   `c(100, 200, 300)`.
#' @param show_detection_buffers Logical. If `TRUE`, detection buffers are
#'   displayed around receivers when `detection_radius` is provided.
#'   Defaults to `TRUE`.
#' @param show_cable_buffers Logical. If `TRUE`, cable buffers are
#'   displayed when cable geometries and `distance_cables` are provided.
#'   Defaults to `TRUE`.
#' @param padding Numeric value specifying the additional plot margin
#'   around the spatial features, in metres. Defaults to `200`.
#' @param crs Optional target coordinate reference system for the plot.
#'   If `NULL`, the CRS is derived from the receiver data. The resulting
#'   CRS must be projected and use metres.
#' @param subtitle Optional character string specifying a subtitle for
#'   the plot.
#'
#' @return A `ggplot` object displaying the acoustic receiver deployment
#'   and any supplied offshore wind farm infrastructure.
#'
#' @examples
#' \dontrun{
#' # Receiver coordinates supplied as a data frame
#' receiver_coords <- data.frame(
#'   receiver_id = c("R01", "R02", "R03", "R04"),
#'   x = c(500000, 500150, 500300, 500150),
#'   y = c(5700000, 5700150, 5700000, 5699850)
#' )
#'
#' # Plot receiver locations and detection buffers
#' p <- plot_finescale_owf_setup(
#'   receivers = receiver_coords,
#'   receiver_crs = 32631,
#'   receiver_id = "receiver_id",
#'   detection_radius = 200
#' )
#'
#' # Plot receivers together with offshore wind farm infrastructure
#' p <- plot_finescale_owf_setup(
#'   receivers = receiver_coords,
#'   receiver_crs = 32631,
#'   receiver_id = "receiver_id",
#'   substations = substations,
#'   infield_cables = infield_cables,
#'   export_cables = export_cables,
#'   turbines = turbines,
#'   detection_radius = 200,
#'   distance_cables = 50,
#'   substation_circles = c(100, 200, 300),
#'   padding = 200,
#'   subtitle = "Finescale acoustic receiver deployment"
#' )
#'
#' # Plot the receiver output of the placement optimisation directly
#' p <- plot_finescale_owf_setup(
#'   receivers = placement_result$receivers,
#'   detection_radius = 200,
#'   substations = substations,
#'   infield_cables = infield_cables,
#'   export_cables = export_cables,
#'   turbines = turbines
#' )
#' }
#'
#' @export
plot_finescale_owf_setup <- function(
    receivers,
    receiver_crs = NULL,
    receiver_x = "x",
    receiver_y = "y",
    receiver_id = NULL,
    substations = NULL,
    infield_cables = NULL,
    export_cables = NULL,
    turbines = NULL,
    detection_radius = NULL,
    distance_cables = NULL,
    substation_circles = c(100, 200, 300),
    show_detection_buffers = TRUE,
    show_cable_buffers = TRUE,
    padding = 200,
    crs = NULL,
    subtitle = NULL
) {

  # 0. check R packages
  required_packages <- c(
    "ggspatial",
    "ggplot2"
  )

  missing_packages <- required_packages[
    !vapply(
      required_packages,
      requireNamespace,
      logical(1),
      quietly = TRUE
    )
  ]

  if (length(missing_packages) > 0) {
    stop(
      "The following packages are required to use this function: ",
      paste(missing_packages, collapse = ", "),
      ". Please install them before running the function",
      call. = FALSE
    )
  }


  # 1. Validate receiver input ####

  if (inherits(receivers, "sf")) {

    if (nrow(receivers) == 0L) {
      stop(
        "'receivers' must contain at least one feature.",
        call. = FALSE
      )
    }

    if (is.na(sf::st_crs(receivers))) {
      if (is.null(receiver_crs)) {
        stop(
          "'receivers' must have a defined CRS, ",
          "or 'receiver_crs' must be supplied.",
          call. = FALSE
        )
      }

      sf::st_crs(receivers) <- sf::st_crs(receiver_crs)
    }

    if (any(sf::st_is_empty(receivers))) {
      stop(
        "'receivers' contains empty geometries.",
        call. = FALSE
      )
    }

    geom_type <- as.character(
      sf::st_geometry_type(receivers)
    )

    if (!all(geom_type == "POINT")) {
      stop(
        "'receivers' must contain POINT geometries.",
        call. = FALSE
      )
    }

  } else if (is.data.frame(receivers)) {

    required_columns <- c(receiver_x, receiver_y)

    if (!all(required_columns %in% names(receivers))) {
      stop(
        "'receivers' must contain the coordinate columns: ",
        paste(required_columns, collapse = ", "),
        ".",
        call. = FALSE
      )
    }

    if (!is.numeric(receivers[[receiver_x]]) ||
        !is.numeric(receivers[[receiver_y]]) ||
        any(!is.finite(receivers[[receiver_x]])) ||
        any(!is.finite(receivers[[receiver_y]]))) {
      stop(
        "Receiver coordinates must be finite numeric values.",
        call. = FALSE
      )
    }

    if (nrow(receivers) == 0L) {
      stop(
        "'receivers' must contain at least one row.",
        call. = FALSE
      )
    }

    if (is.null(receiver_crs)) {
      stop(
        "'receiver_crs' must be supplied when ",
        "'receivers' is a data frame.",
        call. = FALSE
      )
    }

    if (!is.null(receiver_id) &&
        !receiver_id %in% names(receivers)) {
      stop(
        "'receiver_id' must identify a column in 'receivers'.",
        call. = FALSE
      )
    }

    receiver_data <- receivers

    if (!is.null(receiver_id)) {
      receiver_ids <- receiver_data[[receiver_id]]
    } else {
      receiver_ids <- seq_len(nrow(receiver_data))
    }

    receivers <- sf::st_as_sf(
      data.frame(
        id = receiver_ids,
        x = receiver_data[[receiver_x]],
        y = receiver_data[[receiver_y]]
      ),
      coords = c("x", "y"),
      crs = receiver_crs
    )

  } else {

    stop(
      "'receivers' must be an sf object or a data frame.",
      call. = FALSE
    )
  }

  # Add receiver IDs if absent
  if (!"id" %in% names(receivers)) {
    receivers$id <- seq_len(nrow(receivers))
  }

  # 2. Validate optional spatial inputs ####

  optional_layers <- list(
    substations = substations,
    infield_cables = infield_cables,
    export_cables = export_cables,
    turbines = turbines
  )

  for (nm in names(optional_layers)) {

    x <- optional_layers[[nm]]

    if (is.null(x)) {
      next
    }

    if (!inherits(x, "sf")) {
      stop(
        "'", nm, "' must be an sf object or NULL.",
        call. = FALSE
      )
    }

    if (is.na(sf::st_crs(x))) {
      stop(
        "'", nm, "' must have a defined CRS.",
        call. = FALSE
      )
    }

    if (any(sf::st_is_empty(x))) {
      stop(
        "'", nm, "' contains empty geometries.",
        call. = FALSE
      )
    }
  }

  # 3. Validate numerical and logical parameters ####

  numeric_inputs <- list(
    detection_radius = detection_radius,
    distance_cables = distance_cables,
    padding = padding
  )

  for (nm in names(numeric_inputs)) {

    x <- numeric_inputs[[nm]]

    if (is.null(x)) {
      next
    }

    if (!is.numeric(x) ||
        length(x) != 1L ||
        !is.finite(x) ||
        x < 0) {
      stop(
        "'", nm, "' must be NULL or a non-negative ",
        "finite numeric scalar.",
        call. = FALSE
      )
    }
  }

  if (!is.null(detection_radius) &&
      detection_radius == 0) {
    stop(
      "'detection_radius' must be positive.",
      call. = FALSE
    )
  }

  if (!is.null(distance_cables) &&
      distance_cables == 0) {
    stop(
      "'distance_cables' must be positive.",
      call. = FALSE
    )
  }

  logical_inputs <- list(
    show_detection_buffers = show_detection_buffers,
    show_cable_buffers = show_cable_buffers
  )

  for (nm in names(logical_inputs)) {

    x <- logical_inputs[[nm]]

    if (!is.logical(x) ||
        length(x) != 1L ||
        is.na(x)) {
      stop(
        "'", nm, "' must be TRUE or FALSE.",
        call. = FALSE
      )
    }
  }

  if (!is.numeric(substation_circles) ||
      any(!is.finite(substation_circles)) ||
      any(substation_circles <= 0) ||
      anyDuplicated(substation_circles)) {
    stop(
      "'substation_circles' must contain unique ",
      "positive finite distances.",
      call. = FALSE
    )
  }

  # 4. Select working CRS ####

  if (!is.null(crs)) {

    work_crs <- sf::st_crs(crs)

    if (is.na(work_crs)) {
      stop(
        "'crs' is not a valid CRS.",
        call. = FALSE
      )
    }

  } else if (isTRUE(sf::st_is_longlat(receivers))) {

    ll <- sf::st_coordinates(
      sf::st_centroid(
        sf::st_transform(receivers, 4326)
      )
    )

    longitude <- mean(ll[, 1])
    latitude <- mean(ll[, 2])

    if (longitude < -180 ||
        longitude > 180 ||
        latitude < -80 ||
        latitude > 84) {
      stop(
        "Automatic UTM selection is not supported ",
        "at this latitude or longitude. Supply 'crs'.",
        call. = FALSE
      )
    }

    utm_zone <- max(
      1L,
      min(60L, floor((longitude + 180) / 6) + 1L)
    )

    epsg <- (if (latitude >= 0) 32600L else 32700L) +
      utm_zone

    work_crs <- sf::st_crs(epsg)

  } else {

    work_crs <- sf::st_crs(receivers)
  }

  if (isTRUE(sf::st_is_longlat(work_crs))) {
    stop(
      "The working CRS must be projected.",
      call. = FALSE
    )
  }

  crs_units <- tolower(work_crs$units_gdal)

  if (length(crs_units) != 1L ||
      is.na(crs_units) ||
      !crs_units %in% c(
        "metre", "meter", "metres", "meters", "m"
      )) {
    stop(
      "The working CRS must use metres as its units.",
      call. = FALSE
    )
  }

  # 5. Transform spatial layers ####

  to_work <- function(x) {

    if (is.null(x)) {
      return(NULL)
    }

    sf::st_transform(x, work_crs)
  }

  receivers <- to_work(receivers)
  substations <- to_work(substations)
  infield_cables <- to_work(infield_cables)
  export_cables <- to_work(export_cables)
  turbines <- to_work(turbines)

  # 6. Generate cable buffers ####

  cable_geometries <- c(
    if (!is.null(infield_cables)) {
      sf::st_geometry(infield_cables)
    },
    if (!is.null(export_cables)) {
      sf::st_geometry(export_cables)
    }
  )

  cable_buffer <- NULL

  if (show_cable_buffers &&
      !is.null(distance_cables) &&
      length(cable_geometries) > 0L) {

    cable_buffer <- sf::st_buffer(
      cable_geometries,
      dist = distance_cables
    )
  }

  # 7. Generate receiver detection buffers ####

  receiver_buffer <- NULL

  if (show_detection_buffers &&
      !is.null(detection_radius)) {

    receiver_buffer <- sf::st_buffer(
      receivers,
      dist = detection_radius
    )
  }

  # 8. Generate substation reference circles ####

  circles <- NULL
  circle_labels <- NULL

  if (!is.null(substations) &&
      nrow(substations) > 0L &&
      length(substation_circles) > 0L) {

    centres <- sf::st_centroid(
      sf::st_geometry(substations)
    )

    circles <- do.call(
      c,
      lapply(
        substation_circles,
        function(r) {
          sf::st_buffer(centres, dist = r)
        }
      )
    )

    xy <- sf::st_coordinates(centres)

    circle_labels <- sf::st_as_sf(
      do.call(
        rbind,
        lapply(
          seq_len(nrow(xy)),
          function(i) {

            data.frame(
              label = paste0(
                rep(substation_circles, each = 1),
                " m"
              ),
              x = xy[i, 1] +
                substation_circles * sin(135 * pi / 180),
              y = xy[i, 2] +
                substation_circles * cos(135 * pi / 180),
              substation_id = i
            )
          }
        )
      ),
      coords = c("x", "y"),
      crs = work_crs
    )
  }

  # 9. Calculate plotting extent ####

  plot_geometries <- list(
    sf::st_geometry(receivers)
  )

  if (!is.null(substations)) {
    plot_geometries <- c(
      plot_geometries,
      list(sf::st_geometry(substations))
    )
  }

  if (!is.null(infield_cables)) {
    plot_geometries <- c(
      plot_geometries,
      list(sf::st_geometry(infield_cables))
    )
  }

  if (!is.null(export_cables)) {
    plot_geometries <- c(
      plot_geometries,
      list(sf::st_geometry(export_cables))
    )
  }

  if (!is.null(turbines)) {
    plot_geometries <- c(
      plot_geometries,
      list(sf::st_geometry(turbines))
    )
  }

  if (!is.null(receiver_buffer)) {
    plot_geometries <- c(
      plot_geometries,
      list(receiver_buffer)
    )
  }

  if (!is.null(cable_buffer)) {
    plot_geometries <- c(
      plot_geometries,
      list(cable_buffer)
    )
  }

  if (!is.null(circles)) {
    plot_geometries <- c(
      plot_geometries,
      list(circles)
    )
  }

  if (!is.null(circle_labels)) {
    plot_geometries <- c(
      plot_geometries,
      list(sf::st_geometry(circle_labels))
    )
  }

  bb <- sf::st_bbox(
    do.call(c, plot_geometries)
  )

  xlim <- unname(
    c(
      bb["xmin"] - padding,
      bb["xmax"] + padding
    )
  )

  ylim <- unname(
    c(
      bb["ymin"] - padding,
      bb["ymax"] + padding
    )
  )

  # 10. Construct plot ####

  plot <- ggplot2::ggplot()

  # Cable buffers
  if (!is.null(cable_buffer)) {
    plot <- plot +
      ggplot2::geom_sf(
        data = cable_buffer,
        fill = "grey",
        alpha = 0.35,
        color = NA
      )
  }

  # Export cables
  if (!is.null(export_cables) &&
      nrow(export_cables) > 0L) {

    plot <- plot +
      ggplot2::geom_sf(
        data = export_cables,
        ggplot2::aes(color = "Cable"),
        linewidth = 2,
        key_glyph = "path"
      )
  }

  # Infield cables
  if (!is.null(infield_cables) &&
      nrow(infield_cables) > 0L) {

    plot <- plot +
      ggplot2::geom_sf(
        data = infield_cables,
        ggplot2::aes(color = "Cable"),
        key_glyph = "path"
      )
  }

  # Substation reference circles
  if (!is.null(circles)) {
    plot <- plot +
      ggplot2::geom_sf(
        data = circles,
        color = "black",
        fill = NA,
        linetype = "dashed"
      )
  }

  # Receiver detection buffers
  if (!is.null(receiver_buffer)) {
    plot <- plot +
      ggplot2::geom_sf(
        data = receiver_buffer,
        fill = "red",
        alpha = 0.08,
        color = "red",
        linewidth = 0
      )
  }

  # Substations
  if (!is.null(substations) &&
      nrow(substations) > 0L) {

    plot <- plot +
      ggplot2::geom_sf(
        data = substations,
        ggplot2::aes(
          color = "Substation",
          shape = "Substation"
        ),
        size = 3.5,
        key_glyph = "point"
      )
  }

  # Wind turbines
  if (!is.null(turbines) &&
      nrow(turbines) > 0L) {

    plot <- plot +
      ggplot2::geom_sf(
        data = turbines,
        ggplot2::aes(
          color = "Wind turbine",
          shape = "Wind turbine"
        ),
        size = 2,
        key_glyph = "point"
      )
  }

  # Acoustic receivers
  plot <- plot +
    ggplot2::geom_sf(
      data = receivers,
      ggplot2::aes(
        color = "Acoustic receiver deployment",
        shape = "Acoustic receiver deployment"
      ),
      size = 5.5,
      key_glyph = "point"
    ) +

    ggplot2::geom_sf_text(
      data = receivers,
      ggplot2::aes(label = id),
      color = "white",
      fontface = "bold",
      size = 2.5
    )

  # Substation circle labels
  if (!is.null(circle_labels)) {
    plot <- plot +
      ggplot2::geom_sf_text(
        data = circle_labels,
        ggplot2::aes(label = label),
        vjust = 0.75,
        size = 2
      )
  }

  # 11. Dynamic legend ####

  legend_levels <- c(
    if (!is.null(infield_cables) ||
        !is.null(export_cables)) "Cable",
    if (!is.null(turbines)) "Wind turbine",
    if (!is.null(substations)) "Substation",
    "Acoustic receiver deployment"
  )

  legend_colours <- c(
    "Cable" = "darkgrey",
    "Wind turbine" = "black",
    "Substation" = "black",
    "Acoustic receiver deployment" = "red"
  )

  legend_shapes <- c(
    "Cable" = NA,
    "Wind turbine" = 17,
    "Substation" = 15,
    "Acoustic receiver deployment" = 16
  )

  plot <- plot +

    ggplot2::scale_color_manual(
      name = NULL,
      breaks = legend_levels,
      values = legend_colours[legend_levels],
      drop = FALSE
    ) +

    ggplot2::scale_shape_manual(
      name = NULL,
      breaks = legend_levels,
      values = legend_shapes[legend_levels],
      drop = FALSE
    ) +

    ggplot2::guides(
      color = ggplot2::guide_legend(
        nrow = 2,
        override.aes = list(
          linetype = ifelse(
            legend_levels == "Cable", 1, 0
          ),
          linewidth = ifelse(
            legend_levels == "Cable", 1.5, 0
          ),
          shape = unname(
            legend_shapes[legend_levels]
          ),
          size = 3
        )
      ),
      shape = "none"
    )

  # 12. Map annotations ####

  plot <- plot +

    ggspatial::annotation_north_arrow(
      location = "tr",
      which_north = "true",
      height = grid::unit(1, "cm"),
      width = grid::unit(1, "cm")
    ) +

    ggspatial::annotation_scale(
      location = "bl"
    ) +

    ggplot2::coord_sf(
      xlim = xlim,
      ylim = ylim,
      expand = FALSE,
      crs = work_crs,
      datum = sf::st_crs(4326)
    ) +

    ggplot2::labs(
      title = "Finescale offshore wind farm acoustic receiver setup",
      subtitle = subtitle
    ) +

    ggplot2::theme_bw() +

    ggplot2::theme(
      panel.grid.major = ggplot2::element_line(
        color = "grey80"
      ),
      panel.grid.minor = ggplot2::element_line(
        color = "grey90"
      ),
      legend.position = "bottom",
      panel.background = ggplot2::element_rect(
        fill = "transparent",
        colour = NA
      ),
      plot.background = ggplot2::element_rect(
        fill = "transparent",
        colour = NA
      ),
      legend.background = ggplot2::element_rect(
        fill = "transparent",
        colour = NA
      ),
      legend.key = ggplot2::element_rect(
        fill = "transparent",
        colour = NA
      ),
      axis.title = ggplot2::element_blank()
    )

  return(plot)
}
