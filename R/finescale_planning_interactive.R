#' Define a map layer for the receiver placement app
#'
#' Bundles a geospatial dataset with its display options. Only needed when you
#' want to control colours, buffers, etc. A plain `sf` object or a file path can
#' be passed to [run_interactive_receiver_placement()] directly.
#'
#' @param data An `sf` or `sfc` object, or a path to a file readable by
#'   [sf::st_read()] (GeoPackage, shapefile, GeoJSON, KML, ...), or a path to an
#'   `.rds` file containing an `sf`/`sfc` object.
#' @param color Colour of the layer. If `NULL`, one is picked automatically.
#' @param buffer Numeric vector of buffer distances, in the units of the
#'   receiver CRS (usually metres). Each distance becomes its own layer that
#'   can be switched on and off. `NULL` (default) uses the `buffer` argument of
#'   [run_interactive_receiver_placement()]; `numeric(0)` means no buffer for
#'   this layer, whatever that argument says.
#' @param buffer_color Colour(s) of the buffers, recycled along `buffer`.
#'   Defaults to `color`.
#' @param weight Line or border width in pixels.
#' @param radius Radius in pixels for point features.
#' @param fill_opacity Fill opacity (0-1) for points and polygons.
#' @param buffer_opacity Fill opacity (0-1) for buffers.
#' @param visible Should the layer be switched on when the app opens?
#' @param popup_cols Names of the columns shown in the popup when a feature is
#'   clicked. `NULL` (default) shows the first three columns; `character(0)`
#'   disables the popup.
#'
#' @return An object of class `receiver_map_layer`.
#' @examples
#' \dontrun{
#' map_layer("data/substations.gpkg", color = "blue", buffer = c(50, 100, 200))
#' }
#' @export
map_layer <- function(data,
                      color = NULL,
                      buffer = NULL,
                      buffer_color = color,
                      weight = 2,
                      radius = 5,
                      fill_opacity = 0.3,
                      buffer_opacity = 0.1,
                      visible = TRUE,
                      popup_cols = NULL) {
  if (!is.null(buffer) &&
      (!is.numeric(buffer) || any(!is.finite(buffer)) || any(buffer <= 0))) {
    stop("`buffer` must be a vector of positive numbers.", call. = FALSE)
  }
  structure(
    list(data = data, color = color, buffer = buffer,
         buffer_color = buffer_color, weight = weight, radius = radius,
         fill_opacity = fill_opacity, buffer_opacity = buffer_opacity,
         visible = visible, popup_cols = popup_cols),
    class = "receiver_map_layer"
  )
}


#' Interactively place, move and rename receivers on a map
#'
#' Launches a Shiny app in which receiver stations can be added, moved, renamed
#' and deleted on a Leaflet map, with any number of geospatial layers shown as
#' background information.
#'
#' @param receivers The receivers to edit. One of: an `sf` object with POINT
#'   geometries; a list with an `sf` element called `receivers`; or a path to a
#'   spatial file or `.rds` file containing either.
#' @param layers Background layers to display. One of:
#'   \itemize{
#'     \item `NULL` for no layers;
#'     \item a path to a spatial file (all layers in a GeoPackage are loaded);
#'     \item a path to a folder (all .gpkg, .shp, .geojson and .kml files in it
#'       are loaded);
#'     \item an `sf`/`sfc` object;
#'     \item a named list mixing any of the above and/or map_layer() objects.
#'       The names are used in the layer control.
#'   }
#' @param buffer Optional numeric vector of buffer distances, in the units of
#'   the receiver CRS (usually metres), drawn around every layer in `layers`.
#'   Can be overridden per layer with `map_layer(buffer = ...)`.
#' @param center Centre of the circles defined by `center_radii`. One of:
#'   `"receivers"` (default; centroid of the input receivers), coordinates
#'   `c(x, y)` in the receiver CRS, or an `sf`/`sfc` object in any CRS (the
#'   centroid of all its features combined is used).
#' @param center_radii Optional numeric vector of radii, in the units of the
#'   receiver CRS, of circles drawn around `center`. Each radius can be switched
#'   on and off.
#' @param detection_radius Radius in metres of the detection range drawn around
#'   each receiver, as a layer that can be switched on and off. By default it is
#'   taken from `receivers$params$detection_radius` if that exists. Use `NULL`
#'   for no detection layer.
#' @param id_col Name of the column holding the receiver id/name. It is created
#'   (as 1, 2, 3, ...) if it does not exist.
#' @param save_name Name of the object created by the "Save to R workspace"
#'   button.
#' @param envir Environment in which the "Save to R workspace" button creates
#'   the object. Defaults to the environment the function is called from.
#' @param launch If `TRUE` (default) the app is run. If `FALSE` the
#'   [shiny::shinyApp()] object is returned without running it.
#'
#' @return When the app is closed with "Done", the edited receivers in the same
#'   form as the input (an `sf` object, or the full list with `$receivers`
#'   replaced). With `launch = FALSE`, a Shiny app object.
#'
#' @examples
#' \dontrun{
#' result <- run_interactive_receiver_placement(
#'   receivers = receiver_placement,
#'   layers = list(
#'     "Export cables" = map_layer(export_cables, color = "red", buffer = 50),
#'     "Substations"   = map_layer(substations, color = "blue",
#'                                 buffer = c(50, 100, 200)),
#'     "Wind farms"    = "data/windfarms.gpkg"
#'   )
#' )
#' }
#' @export
run_interactive_receiver_placement <- function(receivers,
                                               layers = NULL,
                                               buffer = NULL,
                                               center = "receivers",
                                               center_radii = NULL,
                                               detection_radius,
                                               id_col = "id",
                                               save_name = "receivers_edited",
                                               envir = parent.frame(),
                                               launch = TRUE) {

  # check for packages
  required_packages <- c(
    "shiny",
    "leaflet",
    "htmltools"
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
      "The following packages are required to use this application: ",
      paste(missing_packages, collapse = ", "),
      ". Please install them before running the application.",
      call. = FALSE
    )
  }


  force(envir)
  input_obj <- .rp_read_receivers(receivers)
  is_list <- !inherits(input_obj, "sf")
  rec <- if (is_list) input_obj$receivers else input_obj

  if (missing(detection_radius)) {
    detection_radius <- if (is_list) input_obj$params$detection_radius
  }
  if (!is.null(detection_radius) &&
      (!is.numeric(detection_radius) || length(detection_radius) != 1 ||
       !is.finite(detection_radius) || detection_radius <= 0)) {
    stop("`detection_radius` must be a single positive number or NULL.",
         call. = FALSE)
  }

  if (is.na(sf::st_crs(rec))) {
    stop("`receivers` has no CRS. Set one with sf::st_set_crs().", call. = FALSE)
  }
  if (nrow(rec) > 0 && !all(sf::st_geometry_type(rec) == "POINT")) {
    stop("`receivers` must contain only POINT geometries.", call. = FALSE)
  }
  rec <- sf::st_zm(rec)
  if (!id_col %in% names(rec)) rec[[id_col]] <- seq_len(nrow(rec))

  ids <- as.character(rec[[id_col]])
  if (anyNA(ids) || any(!nzchar(ids)) || anyDuplicated(ids)) {
    stop("Column '", id_col, "' must contain unique, non-empty values.",
         call. = FALSE)
  }
  numeric_ids <- is.numeric(rec[[id_col]])
  integer_ids <- is.integer(rec[[id_col]])
  rec[[id_col]] <- ids
  rec$.key <- seq_len(nrow(rec))

  .rp_check_distances(buffer, "buffer")
  .rp_check_distances(center_radii, "center_radii")
  prepared <- c(
    .rp_prepare_layers(layers, sf::st_crs(rec), buffer),
    .rp_center_rings(center, center_radii, rec)
  )

  # Convert internal representation back to what the user gave us
  finalise <- function(x) {
    x$.key <- NULL
    if (numeric_ids) {
      num <- suppressWarnings(as.numeric(x[[id_col]]))
      # Only go back to numbers if no name would be altered (e.g. "007")
      if (!anyNA(num) && identical(as.character(num), x[[id_col]])) {
        x[[id_col]] <- if (integer_ids && all(num == round(num)) &&
                           all(abs(num) <= .Machine$integer.max)) {
          as.integer(num)
        } else {
          num
        }
      }
    }
    rownames(x) <- NULL
    if (!is_list) return(x)
    out <- input_obj
    out$receivers <- x
    out
  }

  app <- shiny::shinyApp(
    ui = .rp_ui(),
    server = .rp_server(rec, prepared, detection_radius, id_col, finalise,
                        save_name, envir)
  )
  if (!launch) return(app)
  shiny::runApp(app)
}


# Internal helpers ---------------------------------------------------------

.rp_check_distances <- function(x, arg) {
  if (!is.null(x) &&
      (!is.numeric(x) || any(!is.finite(x)) || any(x <= 0))) {
    stop("`", arg, "` must be a vector of positive numbers.", call. = FALSE)
  }
}

.rp_center_rings <- function(center, radii, rec) {
  if (!length(radii)) return(list())
  crs <- sf::st_crs(rec)
  if (isTRUE(sf::st_is_longlat(rec))) {
    stop("`center_radii` requires receivers in a projected CRS (e.g. EPSG:32631).",
         call. = FALSE)
  }
  g <- if (identical(center, "receivers")) {
    if (!nrow(rec)) {
      stop("There are no receivers to compute a centre from. Supply `center`.",
           call. = FALSE)
    }
    sf::st_geometry(rec)
  } else if (is.numeric(center) && length(center) == 2 && all(is.finite(center))) {
    sf::st_sfc(sf::st_point(as.numeric(center)), crs = crs)
  } else if (inherits(center, c("sf", "sfc"))) {
    x <- sf::st_zm(sf::st_geometry(center))
    if (is.na(sf::st_crs(x))) stop("`center` has no CRS.", call. = FALSE)
    sf::st_transform(x, crs)
  } else {
    stop('`center` must be "receivers", c(x, y), or an sf/sfc object.',
         call. = FALSE)
  }
  pt <- sf::st_centroid(sf::st_union(g))

  entry <- function(group, geom) {
    list(group = group, geom = sf::st_transform(geom, 4326), color = "#333333",
         weight = 1.5, radius = 4, opacity = 1, visible = TRUE, dash = "6 4")
  }
  c(
    lapply(sort(unique(radii)), function(r) {
      ring <- sf::st_cast(sf::st_buffer(pt, r, nQuadSegs = 90), "LINESTRING")
      entry(paste0("Center circle (", r, ")"), ring)
    }),
    list(entry("Center point", pt))
  )
}

.rp_read_receivers <- function(x) {
  if (is.character(x) && length(x) == 1) {
    if (!file.exists(x)) stop("File not found: ", x, call. = FALSE)
    x <- if (tolower(tools::file_ext(x)) == "rds") {
      readRDS(x)
    } else {
      sf::st_read(x, quiet = TRUE)
    }
  }
  if (inherits(x, "sf")) return(x)
  if (is.list(x) && inherits(x$receivers, "sf")) return(x)
  stop("`receivers` must be an sf object, a list with an sf element ",
       "`receivers`, or a path to one of those.", call. = FALSE)
}

# Turn any accepted `layers` input into a flat list of
# list(name, data (sf/sfc), opts (receiver_map_layer))
.rp_expand_layer <- function(x, name = NULL) {
  opts <- if (inherits(x, "receiver_map_layer")) x else map_layer(x)
  d <- opts$data
  has_name <- !is.null(name) && !is.na(name) && nzchar(name)

  if (inherits(d, c("sf", "sfc"))) {
    return(list(list(name = if (has_name) name else "Layer",
                     data = d, opts = opts)))
  }
  if (!is.character(d) || length(d) != 1) {
    stop("A layer must be an sf/sfc object or a single file/folder path.",
         call. = FALSE)
  }
  if (!file.exists(d)) stop("Layer path not found: ", d, call. = FALSE)

  if (dir.exists(d)) {
    files <- list.files(d, pattern = "\\.(gpkg|shp|geojson|kml)$",
                        full.names = TRUE, ignore.case = TRUE)
    if (!length(files)) stop("No spatial files found in: ", d, call. = FALSE)
    out <- lapply(files, function(f) {
      o <- opts
      o$data <- f
      nm <- tools::file_path_sans_ext(basename(f))
      .rp_expand_layer(o, if (has_name) paste0(name, ": ", nm) else nm)
    })
    return(unlist(out, recursive = FALSE))
  }

  base <- if (has_name) name else tools::file_path_sans_ext(basename(d))
  if (tolower(tools::file_ext(d)) == "rds") {
    obj <- readRDS(d)
    if (!inherits(obj, c("sf", "sfc"))) {
      stop("This .rds file does not contain an sf/sfc object: ", d,
           call. = FALSE)
    }
    return(list(list(name = base, data = obj, opts = opts)))
  }

  lyrs <- sf::st_layers(d)$name
  lapply(lyrs, function(l) {
    list(name = if (length(lyrs) > 1) paste0(base, ": ", l) else base,
         data = sf::st_read(d, layer = l, quiet = TRUE), opts = opts)
  })
}

.rp_prepare_layers <- function(layers, work_crs, default_buffer = NULL) {
  if (is.null(layers)) return(list())
  if (!is.list(layers) || inherits(layers, c("sf", "sfc", "receiver_map_layer"))) {
    layers <- list(layers)
  }
  nms <- names(layers)
  if (is.null(nms)) nms <- rep("", length(layers))
  flat <- unlist(Map(.rp_expand_layer, layers, nms),
                 recursive = FALSE, use.names = FALSE)

  palette <- c("#E31A1C", "#1F78B4", "#33A02C", "#6A3D9A",
               "#B15928", "#FB9A99", "#A6CEE3", "#B2DF8A")
  out <- list()
  for (i in seq_along(flat)) {
    l <- flat[[i]]
    o <- l$opts
    color <- if (is.null(o$color)) palette[(i - 1) %% length(palette) + 1] else o$color

    g <- sf::st_zm(sf::st_geometry(l$data))
    keep <- !sf::st_is_empty(g)
    popup <- .rp_popups(l$data, o$popup_cols, l$name)[keep]
    g <- g[keep]
    if (!length(g)) {
      warning("Layer '", l$name, "' has no features and is skipped.")
      next
    }
    if (is.na(sf::st_crs(g))) {
      stop("Layer '", l$name, "' has no CRS. Set one with sf::st_set_crs().",
           call. = FALSE)
    }
    g <- sf::st_transform(g, work_crs)

    out[[length(out) + 1]] <- list(
      group = l$name, geom = sf::st_transform(g, 4326), color = color,
      weight = o$weight, radius = o$radius, opacity = o$fill_opacity,
      visible = o$visible, popup = popup, id = paste0("feature_", i)
    )

    buffer <- if (is.null(o$buffer)) default_buffer else o$buffer
    if (length(buffer)) {
      if (isTRUE(sf::st_is_longlat(g))) {
        stop("Buffers require receivers in a projected CRS (e.g. EPSG:32631).",
             call. = FALSE)
      }
      bcol <- if (is.null(o$buffer_color)) color else o$buffer_color
      bcol <- rep_len(bcol, length(buffer))
      # Largest first, so smaller buffers are drawn on top
      for (j in order(buffer, decreasing = TRUE)) {
        out[[length(out) + 1]] <- list(
          group = paste0(l$name, " buffer (", buffer[j], ")"),
          geom = sf::st_transform(sf::st_buffer(g, buffer[j]), 4326),
          color = bcol[j], weight = 1, radius = o$radius,
          opacity = o$buffer_opacity, visible = o$visible
        )
      }
    }
  }
  # Buffers underneath, then polygons, lines and points
  rank <- vapply(out, function(l) {
    if (grepl(" buffer \\(", l$group)) 0 else 1 + .rp_geom_rank(l$geom)
  }, numeric(1))
  out[order(rank)]
}

.rp_popups <- function(data, cols, layer_name) {
  if (!inherits(data, "sf")) return(NULL)
  attrs <- sf::st_drop_geometry(data)
  if (is.null(cols)) {
    cols <- utils::head(names(attrs), 3)
  } else if (length(bad <- setdiff(cols, names(attrs)))) {
    stop("Layer '", layer_name, "' has no column named: ",
         paste(bad, collapse = ", "), call. = FALSE)
  }
  if (!length(cols) || !nrow(attrs)) return(NULL)
  rows <- lapply(cols, function(col) {
    paste0("<b>", htmltools::htmlEscape(col), ":</b> ",
           htmltools::htmlEscape(as.character(attrs[[col]])))
  })
  do.call(paste, c(rows, sep = "<br>"))
}

.rp_geom_rank <- function(g) {
  t <- as.character(sf::st_geometry_type(g))
  if (any(grepl("POINT", t))) 2 else if (any(grepl("LINE", t))) 1 else 0
}

.rp_add_layer <- function(map, l) {
  g <- l$geom
  type <- as.character(sf::st_geometry_type(g))

  # Split geometry collections, keeping each part linked to its popup
  for (i in which(type == "GEOMETRYCOLLECTION")) {
    for (t in c("POINT", "LINESTRING", "POLYGON")) {
      p <- suppressWarnings(tryCatch(sf::st_collection_extract(g[i], t),
                                     error = function(e) NULL))
      if (!length(p)) next
      part <- l
      part$geom <- p
      part$popup <- if (!is.null(l$popup)) rep(l$popup[i], length(p))
      part$id <- paste(l$id, i, t, sep = "_")
      map <- .rp_add_layer(map, part)
    }
  }

  # Only features with a popup get an id; the server uses it to pass their
  # clicks on when a receiver is being moved or added
  ids <- function(kind, n) {
    if (!is.null(l$popup)) paste(l$id, kind, seq_len(n), sep = "_")
  }

  poly <- which(type %in% c("POLYGON", "MULTIPOLYGON"))
  line <- which(type %in% c("LINESTRING", "MULTILINESTRING"))
  pts <- which(type %in% c("POINT", "MULTIPOINT"))

  if (length(poly)) {
    map <- leaflet::addPolygons(
      map, data = sf::st_cast(g[poly], "MULTIPOLYGON"), color = l$color,
      fillColor = l$color, fillOpacity = l$opacity, weight = l$weight,
      group = l$group, popup = l$popup[poly],
      layerId = ids("polygon", length(poly))
    )
  }
  if (length(line)) {
    map <- leaflet::addPolylines(
      map, data = sf::st_cast(g[line], "MULTILINESTRING"), color = l$color,
      weight = l$weight, dashArray = l$dash, group = l$group,
      popup = l$popup[line], layerId = ids("line", length(line))
    )
  }
  if (length(pts)) {
    xy <- sf::st_coordinates(sf::st_cast(g[pts], "MULTIPOINT"))
    feature <- pts[xy[, ncol(xy)]]
    map <- leaflet::addCircleMarkers(
      map, lng = xy[, 1], lat = xy[, 2], color = l$color,
      fillColor = l$color, fillOpacity = l$opacity, weight = l$weight,
      radius = l$radius, group = l$group, popup = l$popup[feature],
      layerId = ids("point", nrow(xy))
    )
  }
  map
}

.rp_status_colors <- c(
  "Original" = "#FF8C00", "Moved" = "#E7298A", "Renamed" = "#FFD92F",
  "Moved + renamed" = "#984EA3", "Added" = "#00C853"
)

.rp_status <- function(current, original, id_col) {
  m <- match(current$.key, original$.key)
  status <- rep("Added", nrow(current))
  old <- which(!is.na(m))
  if (length(old)) {
    a <- sf::st_coordinates(current)[old, , drop = FALSE]
    b <- sf::st_coordinates(original)[m[old], , drop = FALSE]
    moved <- rowSums(abs(a - b) > 1e-9) > 0
    renamed <- current[[id_col]][old] != original[[id_col]][m[old]]
    status[old] <- ifelse(
      moved & renamed, "Moved + renamed",
      ifelse(moved, "Moved", ifelse(renamed, "Renamed", "Original"))
    )
  }
  status
}

.rp_ui <- function() {
  shiny::fluidPage(
    shiny::tags$head(
      shiny::tags$style("body.rp-editing .leaflet-popup-pane { display: none; }"),
      shiny::tags$script(shiny::HTML(
        "$(document).on('change', 'input[name=mode]', function() {
           $('body').toggleClass('rp-editing', this.value !== 'browse');
         });"
      ))
    ),
    shiny::titlePanel("Receiver placement"),
    shiny::sidebarLayout(
      shiny::sidebarPanel(
        shiny::radioButtons(
          "mode", "When I click on the map:",
          choices = c("Do nothing" = "browse",
                      "Move the selected receiver there" = "move",
                      "Add a new receiver there" = "add")
        ),
        shiny::conditionalPanel(
          "input.mode == 'add'",
          shiny::textInput("add_name", "Name of the new receiver",
                           placeholder = "Leave empty for automatic number")
        ),
        shiny::hr(),

        shiny::h4("Selected receiver"),
        shiny::selectInput("selected", NULL, choices = NULL),
        shiny::helpText("Pick from the list, or click a receiver on the map."),
        shiny::textInput("new_name", "Name / ID"),
        shiny::actionButton("rename", "Rename"),
        shiny::br(), shiny::br(),
        shiny::actionButton("restore", "Restore original"),
        shiny::actionButton("delete", "Delete"),
        shiny::hr(),

        shiny::h4("All changes"),
        shiny::textOutput("summary"),
        shiny::br(),
        shiny::actionButton("reset_all", "Reset everything"),
        shiny::hr(),

        shiny::h4("Export"),
        shiny::actionButton("save", "Save to R workspace"),
        shiny::br(), shiny::br(),
        shiny::downloadButton("download_gpkg", "Download GPKG"),
        shiny::downloadButton("download_rds", "Download RDS"),
        shiny::br(), shiny::br(),
        shiny::actionButton("done", "Done (close and return to R)",
                            class = "btn-primary")
      ),
      shiny::mainPanel(
        leaflet::leafletOutput("map", height = "700px"),
        shiny::br(),
        shiny::h4(shiny::textOutput("table_title")),
        shiny::tableOutput("coordinates")
      )
    )
  )
}

.rp_server <- function(original, layers, detection_radius, id_col, finalise,
                       save_name, envir) {
  force(original); force(layers); force(detection_radius); force(id_col)
  force(finalise); force(save_name); force(envir)
  crs <- sf::st_crs(original)
  geom_col <- attr(original, "sf_column")
  detection_group <- if (!is.null(detection_radius)) {
    paste0("Detection radius (", detection_radius, " m)")
  }

  function(input, output, session) {
    current <- shiny::reactiveVal(original)
    selected <- shiny::reactiveVal(
      if (nrow(original)) original$.key[1] else NA_integer_
    )
    # Never reused, so a new point can't be confused with a deleted one
    next_key <- nrow(original) + 1L

    notify <- function(msg, type = "message") {
      shiny::showNotification(msg, type = type)
    }
    selected_row <- function() which(current()$.key == selected())
    name_problem <- function(name, except_key = -1L) {
      x <- current()
      if (!nzchar(name)) return("The name cannot be empty.")
      if (name %in% x[[id_col]][x$.key != except_key]) {
        return(paste0("The name '", name, "' is already used."))
      }
      NULL
    }

    # Keep dropdown and name box in sync with the data and selection
    shiny::observe({
      x <- current()
      choices <- stats::setNames(as.character(x$.key), x[[id_col]])
      sel <- selected()
      shiny::updateSelectInput(
        session, "selected", choices = choices,
        selected = if (is.na(sel)) character() else as.character(sel)
      )
      i <- which(x$.key == sel)
      shiny::updateTextInput(
        session, "new_name", value = if (length(i)) x[[id_col]][i] else ""
      )
    })

    shiny::observeEvent(input$selected, {
      key <- as.integer(input$selected)
      if (key %in% current()$.key) selected(key)
    })

    shiny::observeEvent(input$map_marker_click, {
      id <- input$map_marker_click$id
      if (!is.null(id) && startsWith(id, "receiver_")) {
        selected(as.integer(sub("receiver_", "", id)))
      }
    })

    output$map <- leaflet::renderLeaflet({
      map <- leaflet::addTiles(leaflet::leaflet())
      for (l in layers) map <- .rp_add_layer(map, l)

      groups <- unique(vapply(layers, `[[`, character(1), "group"))
      map <- leaflet::addLayersControl(
        map, overlayGroups = c("Receivers", detection_group, groups),
        options = leaflet::layersControlOptions(collapsed = FALSE)
      )
      hidden <- unique(unlist(lapply(layers, function(l) {
        if (!l$visible) l$group
      })))
      if (length(hidden)) map <- leaflet::hideGroup(map, hidden)

      geoms <- lapply(layers, `[[`, "geom")
      if (nrow(original)) {
        geoms <- c(geoms, list(sf::st_transform(sf::st_geometry(original), 4326)))
      }
      if (length(geoms)) {
        bb <- do.call(rbind, lapply(geoms, function(g) as.numeric(sf::st_bbox(g))))
        leaflet::fitBounds(map, min(bb[, 1]), min(bb[, 2]),
                           max(bb[, 3]), max(bb[, 4]))
      } else {
        leaflet::setView(map, 0, 0, zoom = 2)
      }
    })

    # Redraw receivers whenever the data or the selection changes
    shiny::observe({
      x <- current()
      proxy <- leaflet::clearGroup(leaflet::leafletProxy("map"),
                                   c("Receivers", detection_group))
      if (!nrow(x)) return()
      xy <- sf::st_coordinates(sf::st_transform(x, 4326))
      if (!is.null(detection_group)) {
        proxy <- leaflet::addCircles(
          proxy, lng = xy[, 1], lat = xy[, 2], radius = detection_radius,
          color = "#00A6A6", fillColor = "#00A6A6", weight = 1,
          fillOpacity = 0.12, group = detection_group,
          options = leaflet::pathOptions(interactive = FALSE)
        )
      }
      fill <- unname(.rp_status_colors[.rp_status(x, original, id_col)])
      is_sel <- x$.key %in% selected()
      labels <- htmltools::htmlEscape(x[[id_col]])

      proxy <- leaflet::addCircleMarkers(
        proxy, lng = xy[, 1], lat = xy[, 2],
        layerId = paste0("receiver_", x$.key),
        color = ifelse(is_sel, "black", fill), fillColor = fill,
        weight = ifelse(is_sel, 3, 1), radius = 7, fillOpacity = 0.95,
        group = "Receivers",
        # a click on a receiver selects it, and is not passed on to the map
        options = leaflet::pathOptions(bubblingMouseEvents = FALSE)
      )
      leaflet::addLabelOnlyMarkers(
        proxy, lng = xy[, 1], lat = xy[, 2], label = labels,
        group = "Receivers",
        options = leaflet::markerOptions(interactive = FALSE),
        labelOptions = leaflet::labelOptions(
          noHide = TRUE, direction = "right", textOnly = TRUE,
          offset = c(8, 0),
          style = list(color = "black", "font-size" = "12px")
        )
      )
    })

    on_feature <- function(click) {
      if (isTRUE(startsWith(as.character(click$id), "feature_"))) {
        place_receiver(click)
      }
    }
    shiny::observeEvent(input$map_click, place_receiver(input$map_click))
    shiny::observeEvent(input$map_shape_click, on_feature(input$map_shape_click))
    shiny::observeEvent(input$map_marker_click, on_feature(input$map_marker_click))

    place_receiver <- function(click) {
      if (identical(input$mode, "browse")) return()

      point <- sf::st_transform(
        sf::st_sfc(sf::st_point(c(click$lng, click$lat)), crs = 4326), crs
      )[[1]]
      x <- current()

      if (identical(input$mode, "move")) {
        i <- selected_row()
        if (!length(i)) return(notify("Select a receiver first.", "warning"))
        g <- lapply(seq_len(nrow(x)), function(k) sf::st_geometry(x)[[k]])
        g[[i]] <- point
        sf::st_geometry(x) <- sf::st_sfc(g, crs = crs)
        current(x)
        notify(paste0("Moved '", x[[id_col]][i], "'."))

      } else if (identical(input$mode, "add")) {
        name <- trimws(input$add_name)
        if (!nzchar(name)) {
          n <- suppressWarnings(as.numeric(x[[id_col]]))
          k <- floor(max(c(0, n[is.finite(n)]))) + 1
          name <- as.character(k)
        }
        problem <- name_problem(name)
        if (!is.null(problem)) return(notify(problem, "error"))

        attrs <- sf::st_drop_geometry(x)[NA_integer_, , drop = FALSE]
        attrs[[id_col]] <- name
        attrs$.key <- next_key
        attrs[[geom_col]] <- sf::st_sfc(point, crs = crs)
        new <- sf::st_as_sf(attrs, sf_column_name = geom_col)
        x <- rbind(x, new[, names(x)])

        selected(next_key)
        next_key <<- next_key + 1L
        current(x)
        shiny::updateTextInput(session, "add_name", value = "")
        notify(paste0("Added '", name, "'."))
      }
    }

    shiny::observeEvent(input$rename, {
      i <- selected_row()
      if (!length(i)) return(notify("Select a receiver first.", "warning"))
      name <- trimws(input$new_name)
      problem <- name_problem(name, except_key = selected())
      if (!is.null(problem)) return(notify(problem, "error"))
      x <- current()
      old <- x[[id_col]][i]
      x[[id_col]][i] <- name
      current(x)
      notify(paste0("Renamed '", old, "' to '", name, "'."))
    })

    shiny::observeEvent(input$restore, {
      i <- selected_row()
      if (!length(i)) return(notify("Select a receiver first.", "warning"))
      j <- match(selected(), original$.key)
      if (is.na(j)) {
        return(notify("This receiver was added here, so there is nothing to restore. Use Delete.",
                      "warning"))
      }
      problem <- name_problem(original[[id_col]][j], except_key = selected())
      if (!is.null(problem)) return(notify(problem, "error"))
      x <- current()
      x[[id_col]][i] <- original[[id_col]][j]
      g <- lapply(seq_len(nrow(x)), function(k) sf::st_geometry(x)[[k]])
      g[[i]] <- sf::st_geometry(original)[[j]]
      sf::st_geometry(x) <- sf::st_sfc(g, crs = crs)
      current(x)
      notify(paste0("Restored '", original[[id_col]][j], "'."))
    })

    shiny::observeEvent(input$delete, {
      i <- selected_row()
      if (!length(i)) return(notify("Select a receiver first.", "warning"))
      shiny::showModal(shiny::modalDialog(
        paste0("Delete receiver '", current()[[id_col]][i], "'?"),
        footer = shiny::tagList(
          shiny::modalButton("Cancel"),
          shiny::actionButton("confirm_delete", "Delete", class = "btn-danger")
        )
      ))
    })

    shiny::observeEvent(input$confirm_delete, {
      shiny::removeModal()
      i <- selected_row()
      if (!length(i)) return()
      x <- current()[-i, ]
      selected(if (nrow(x)) x$.key[min(i, nrow(x))] else NA_integer_)
      current(x)
    })

    shiny::observeEvent(input$reset_all, {
      shiny::showModal(shiny::modalDialog(
        "Discard all moves, renames, additions and deletions?",
        footer = shiny::tagList(
          shiny::modalButton("Cancel"),
          shiny::actionButton("confirm_reset", "Reset", class = "btn-danger")
        )
      ))
    })

    shiny::observeEvent(input$confirm_reset, {
      shiny::removeModal()
      selected(if (nrow(original)) original$.key[1] else NA_integer_)
      current(original)
    })

    output$summary <- shiny::renderText({
      s <- .rp_status(current(), original, id_col)
      paste0(
        sum(grepl("Moved", s)), " moved, ",
        sum(grepl("renamed", s, ignore.case = TRUE)), " renamed, ",
        sum(s == "Added"), " added, ",
        sum(!original$.key %in% current()$.key), " deleted"
      )
    })

    output$table_title <- shiny::renderText({
      paste0("Receiver coordinates (", crs$input, ")")
    })

    output$coordinates <- shiny::renderTable({
      x <- current()
      if (!nrow(x)) return(NULL)
      xy <- sf::st_coordinates(x)
      data.frame(
        ID = x[[id_col]], X = xy[, 1], Y = xy[, 2],
        Status = .rp_status(x, original, id_col)
      )
    }, digits = if (isTRUE(sf::st_is_longlat(original))) 6 else 2)

    shiny::observeEvent(input$save, {
      assign(save_name, finalise(current()), envir = envir)
      notify(paste0("Saved as '", save_name, "'."))
    })

    output$download_gpkg <- shiny::downloadHandler(
      filename = function() paste0(save_name, ".gpkg"),
      content = function(file) {
        x <- current()
        x$.key <- NULL
        sf::st_write(x, file, driver = "GPKG", delete_dsn = TRUE, quiet = TRUE)
      }
    )

    output$download_rds <- shiny::downloadHandler(
      filename = function() paste0(save_name, ".rds"),
      content = function(file) saveRDS(finalise(current()), file)
    )

    shiny::observeEvent(input$done, {
      shiny::stopApp(finalise(current()))
    })
  }
}
