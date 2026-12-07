#' Automatically determine an optimal receiver synchronisation order
#'
#' @param sync_conn Synchronisation connectivity model.
#' @param n Number of control receivers.
#' @param mode Optimisation strategy: "connectivity", "temporal",
#'   "spatial", or "all".
#' @param clock_windows Named list of connectivity matrices, one per
#'   temporal window.
#' @param coords Receiver coordinates (data.frame or matrix).
#'   Supports projected x/y coordinates or longitude/latitude.
#' @param d0 Spatial distance scaling parameter, in metres.
#' @param min_detections Minimum bidirectional detections for a usable receiver.
#' @param min_window_count Minimum bidirectional detections per window.
#' @param exclude Receivers to exclude.
#' @param max_exhaustive Maximum number of controller combinations
#'   evaluated exhaustively.
#'
#' @return A kaltoa sync_order object with additional diagnostic attributes.
#'   For mode = "all", returns a named list of three sync_order objects.
#'
#' @export
kaltoa_auto_sync_order2 <- function(
    sync_conn,
    n = 1,
    mode = c("connectivity", "temporal", "spatial", "all"),
    clock_windows = NULL,
    coords = NULL,
    d0 = 500,
    min_detections = 1000,
    min_window_count = 5,
    exclude = NULL,
    max_exhaustive = 20000
) {

  mode <- match.arg(mode)


  # 1. Validate inputs


  if (length(n) != 1 || is.na(n) || n < 1 ||
      n != as.integer(n)) {
    stop("`n` must be a positive integer.")
  }

  if (min_detections < 0 || min_window_count < 0 ||
      d0 <= 0 || max_exhaustive < 1) {
    stop("Invalid threshold or optimisation parameter.")
  }

  M <- sync_conn$connectivity_matrix

  M <- as.matrix(M)
  storage.mode(M) <- "numeric"

  rec <- rownames(M)

  if (is.null(rec) || is.null(colnames(M)) ||
      anyDuplicated(rec) ||
      !setequal(rec, colnames(M))) {
    stop("Connectivity matrix must have unique, matching receiver names in rows and columns.")
  }

  M <- M[rec, rec, drop = FALSE]

  # Check matrix dimensions
  if (nrow(M) != ncol(M)) {
    stop("Connectivity matrix must be square.")
  }

  # Check off-diagonal values only
  off_diagonal <- row(M) != col(M)

  if (
    any(!is.finite(M[off_diagonal])) ||
    any(M[off_diagonal] < 0)
  ) {
    stop(
      "Connectivity matrix must contain finite, non-negative off-diagonal counts."
    )
  }

  # Self-connectivity is not relevant
  diag(M) <- 0

  # Bidirectional connectivity
  S <- pmin(M, t(M))
  diag(S) <- 0

  W_base <- log1p(S)

  exclude <- unique(exclude)
  unknown <- setdiff(exclude, rec)

  if (length(unknown) > 0) {
    warning("Unknown receivers in `exclude`: ",
            paste(unknown, collapse = ", "))
  }


  # 2. Mode = all: run all three strategies


  if (mode == "all") {

    modes <- c("connectivity", "temporal", "spatial")

    res <- lapply(modes, function(m) {

      kaltoa_auto_sync_order2(
        sync_conn = sync_conn,
        n = n,
        mode = m,
        clock_windows = clock_windows,
        coords = coords,
        d0 = d0,
        min_detections = min_detections,
        min_window_count = min_window_count,
        exclude = exclude,
        max_exhaustive = max_exhaustive
      )

    })

    names(res) <- modes

    return(res)
  }


  # 3. Initialise diagnostic matrices


  temporal_coverage <- matrix(
    NA_real_, length(rec), length(rec),
    dimnames = list(rec, rec)
  )

  distance_matrix <- matrix(
    NA_real_, length(rec), length(rec),
    dimnames = list(rec, rec)
  )


  # 4. Calculate temporal coverage


  if (mode == "temporal") {

    if (is.null(clock_windows) || length(clock_windows) == 0) {
      stop("`clock_windows` must be supplied for temporal mode.")
    }

    if (!is.list(clock_windows) ||
        !all(vapply(clock_windows, is.matrix, logical(1)))) {
      stop("`clock_windows` must be a list of connectivity matrices.")
    }

    active_counts <- matrix(
      0, length(rec), length(rec),
      dimnames = list(rec, rec)
    )

    for (w_mat in clock_windows) {

      if (is.null(rownames(w_mat)) ||
          is.null(colnames(w_mat)) ||
          !setequal(rownames(w_mat), colnames(w_mat))) {
        stop("Every temporal matrix must have matching receiver names.")
      }

      w_rec <- intersect(rec, rownames(w_mat))

      if (length(w_rec) == 0) next

      wm <- w_mat[w_rec, w_rec, drop = FALSE]
      wm[is.na(wm)] <- 0

      ws <- pmin(wm, t(wm))
      diag(ws) <- 0

      active_counts[w_rec, w_rec] <-
        active_counts[w_rec, w_rec] +
        (ws >= min_window_count)
    }

    # Missing receiver pairs in a window count as unavailable.
    temporal_coverage <- active_counts / length(clock_windows)

    diag(temporal_coverage) <- 0

    # Log connectivity weighted by temporal coverage
    W <- W_base * temporal_coverage

  } else {

    W <- W_base

  }


  # 5. Calculate spatial distances


  if (mode == "spatial") {

    if (is.null(coords)) {
      coords <- sync_conn$positions
    }

    if (is.null(coords)) {
      stop("Coordinates must be supplied for spatial mode.")
    }

    coords <- as.data.frame(coords)

    if ("receiver" %in% names(coords)) {
      rownames(coords) <- as.character(coords$receiver)
    }

    if (is.null(rownames(coords)) ||
        !all(rec %in% rownames(coords))) {
      stop("Coordinates must contain all receiver names as rownames.")
    }

    coords <- coords[rec, , drop = FALSE]

    # Identify coordinate columns
    if (all(c("longitude", "latitude") %in% names(coords))) {

      lon <- coords$longitude
      lat <- coords$latitude

      if (any(!is.finite(lon)) || any(!is.finite(lat)) ||
          any(abs(lon) > 180) || any(abs(lat) > 90)) {
        stop("Invalid longitude/latitude coordinates.")
      }

      # Haversine distance in metres
      R <- 6371000

      lon <- lon * pi / 180
      lat <- lat * pi / 180

      dlat <- outer(lat, lat, "-")
      dlon <- outer(lon, lon, "-")

      a <- outer(sin(lat / 2)^2, rep(1, length(lat))) +
        0

      # Pairwise haversine calculation
      a <- sin(dlat / 2)^2 +
        outer(cos(lat), cos(lat)) * sin(dlon / 2)^2

      a <- pmin(1, pmax(0, a))

      D <- 2 * R * asin(sqrt(a))

    } else {

      coord_options <- list(
        c("x", "y"),
        c("Easting", "Northing")
      )

      coord_cols <- NULL

      for (cc in coord_options) {
        if (all(cc %in% names(coords))) {
          coord_cols <- cc
          break
        }
      }

      if (is.null(coord_cols)) {
        stop(
          "Provide projected x/y or Easting/Northing coordinates, ",
          "or longitude/latitude."
        )
      }

      xy <- as.matrix(coords[, coord_cols, drop = FALSE])

      if (any(!is.finite(xy))) {
        stop("Coordinates must be finite.")
      }

      D <- as.matrix(dist(xy))
    }

    dimnames(D) <- list(rec, rec)

    distance_matrix <- D

    # Penalise distant connections
    penalty <- 1 + D / d0

    W <- W_base / penalty

    diag(W) <- 0
  }


  # 6. Filter usable receivers


  usable <- setdiff(
    rec[apply(S, 1, max) >= min_detections],
    exclude
  )

  unconnected <- setdiff(rec, usable)

  if (length(unconnected) > 0) {
    warning(
      "Left out receivers with no link >= ",
      min_detections, " detections: ",
      paste(unconnected, collapse = ", ")
    )
  }

  if (n > length(usable)) {
    stop("`n` is larger than the number of usable receivers.")
  }

  if (length(usable) == 0) {
    stop("No usable receivers.")
  }


  # 7. Maximum spanning tree for controllers (Prim's algorithm)


  backbone <- function(ctrl) {

    if (length(ctrl) <= 1) {
      return(list(
        root = ctrl,
        edges = NULL,
        score = 0
      ))
    }

    root <- ctrl[
      which.max(rowSums(W[ctrl, usable, drop = FALSE]))
    ]

    tree <- root
    from <- to <- character(0)
    weights <- numeric(0)

    while (length(tree) < length(ctrl)) {

      rest <- setdiff(ctrl, tree)

      sub <- W[tree, rest, drop = FALSE]

      k <- which(sub == max(sub), arr.ind = TRUE)[1, ]

      from <- c(from, tree[k[1]])
      to <- c(to, rest[k[2]])

      weights <- c(weights, sub[k[1], k[2]])

      tree <- c(tree, rest[k[2]])
    }

    list(
      root = root,
      edges = data.frame(
        controller = from,
        target = to,
        stringsAsFactors = FALSE
      ),
      score = sum(weights)
    )
  }


  # 8. Objective function


  objective <- function(ctrl) {

    others <- setdiff(usable, ctrl)

    target_score <- if (length(others) > 0) {
      sum(apply(W[ctrl, others, drop = FALSE], 2, max))
    } else {
      0
    }

    target_score + backbone(ctrl)$score
  }


  # 9. Select optimal controllers


  n_combinations <- choose(length(usable), n)

  if (n_combinations <= max_exhaustive) {

    combos <- utils::combn(usable, n, simplify = FALSE)

    scores <- vapply(combos, objective, numeric(1))

    best <- combos[[which.max(scores)]]

    search_method <- "exhaustive"

  } else {

    best <- character(0)

    for (i in seq_len(n)) {

      candidates <- setdiff(usable, best)

      scores <- vapply(
        candidates,
        function(x) objective(c(best, x)),
        numeric(1)
      )

      best <- c(best, candidates[which.max(scores)])
    }

    search_method <- "greedy"
  }

  best_score <- objective(best)


  # 10. Assign targets to controllers


  bb <- backbone(best)

  others <- setdiff(usable, best)

  assigned <- if (length(others) > 0) {

    vapply(
      others,
      function(o) best[which.max(W[best, o])],
      character(1)
    )

  } else {
    character(0)
  }


  # 11. Build synchronisation pairs


  pairs <- list()

  # Controller backbone first
  if (!is.null(bb$edges)) {

    for (i in seq_len(nrow(bb$edges))) {

      pairs[[length(pairs) + 1]] <- list(
        controller = bb$edges$controller[i],
        target = bb$edges$target[i]
      )
    }
  }

  # Then controller-to-target links
  for (ctrl in best) {

    tg <- names(assigned)[assigned == ctrl]

    if (length(tg) > 0) {

      pairs[[length(pairs) + 1]] <- list(
        controller = ctrl,
        target = tg
      )
    }
  }


  # 12. Create kaltoa sync_order


  if (length(pairs) == 0) {

    sync_order <- data.frame(
      controller = character(0),
      target = character(0),
      toa_ct = logical(0),
      toa_tc = logical(0),
      tdoa_ct = logical(0),
      stringsAsFactors = FALSE
    )

  } else {

    sync_order <- tryCatch({

      Reduce(
        `+`,
        lapply(pairs, function(p) {
          kaltoa::sync_pair(
            controller = p$controller,
            target = p$target
          )
        })
      )

    }, error = function(e) {

      warning(
        "Could not construct kaltoa sync_order: ",
        conditionMessage(e),
        ". Returning a plain data.frame."
      )

      do.call(rbind, lapply(pairs, function(p) {

        data.frame(
          controller = p$controller,
          target = p$target,
          toa_ct = TRUE,
          toa_tc = TRUE,
          tdoa_ct = TRUE,
          stringsAsFactors = FALSE
        )
      }))
    })
  }


  # 13. Link diagnostics


  all_pairs <- if (length(pairs) > 0) {

    do.call(rbind, lapply(pairs, function(p) {

      data.frame(
        controller = p$controller,
        target = p$target,
        stringsAsFactors = FALSE
      )
    }))

  } else {

    data.frame(
      controller = character(0),
      target = character(0)
    )
  }

  if (nrow(all_pairs) > 0) {

    ij <- cbind(
      match(all_pairs$controller, rec),
      match(all_pairs$target, rec)
    )

    all_pairs$min_detections <- S[ij]

    all_pairs$weight <- W[ij]

    all_pairs$temporal_coverage <- temporal_coverage[ij]

    all_pairs$distance_m <- distance_matrix[ij]

    weak <- all_pairs[
      all_pairs$min_detections < min_detections,
      ,
      drop = FALSE
    ]

    if (nrow(weak) > 0) {
      warning(
        "Some selected links have fewer than ",
        min_detections,
        " detections. See attr(sync_order, 'links')."
      )
    }
  }


  # 14. Attach metadata


  attr(sync_order, "mode") <- mode

  attr(sync_order, "links") <- all_pairs

  attr(sync_order, "unconnected") <- unconnected

  attr(sync_order, "controllers") <- best

  attr(sync_order, "objective_score") <- best_score

  attr(sync_order, "search_method") <- search_method

  attr(sync_order, "n_usable") <- length(usable)

  sync_order
}

#' Automatically get the optimal receiver synchronisation order
#'
#' @param sync_conn synchronisation model obj
#' @param n number of acoustic receivers to be control receivers
#' @param min_detections min sync-tag detections for a usable link
#' @param exclude receivers to leave out entirely
#' @param max_exhaustive number of cross detections
#'
#' @returns df of control and target receivers to be further used in kaltoa workflow
#' @export
kaltoa_auto_sync_order <- function(sync_conn,
                            n = 1,                 # number of control receivers
                            min_detections = 1000, # min sync-tag detections for a usable link
                            exclude = NULL,        # receivers to leave out entirely
                            max_exhaustive = 20000) {

  M <- sync_conn$connectivity_matrix
  M[is.na(M)] <- 0                      # diagonal is NaN
  rec <- rownames(M)
  stopifnot(setequal(rec, colnames(M)))
  M <- M[rec, rec]

  # A pair is only as strong as its weaker direction (toa_ct and toa_tc are both used)
  S <- pmin(M, t(M))
  diag(S) <- 0
  W <- log1p(S)                         # log scale: no single huge count dominates

  # Receivers that can't be synced at all (best link below the threshold)
  usable <- setdiff(rec[apply(S, 1, max) >= min_detections], exclude)
  unconnected <- setdiff(rec, usable)
  if (length(unconnected) > 0) {
    warning("Left out (no link with >= ", min_detections, " detections): ",
            paste(unconnected, collapse = ", "))
  }
  if (n > length(usable)) stop("n is larger than the number of usable receivers")

  # Backbone: connect the controllers to each other (maximum spanning tree, Prim)
  backbone <- function(ctrl) {
    if (length(ctrl) == 1) {
      return(list(root = ctrl, edges = NULL, score = 0))
    }
    root <- ctrl[which.max(rowSums(W[ctrl, usable, drop = FALSE]))]
    tree <- root
    from <- to <- character(0)
    w <- numeric(0)
    while (length(tree) < length(ctrl)) {
      rest <- setdiff(ctrl, tree)
      sub  <- W[tree, rest, drop = FALSE]
      k    <- which(sub == max(sub), arr.ind = TRUE)[1, ]
      from <- c(from, tree[k[1]])
      to   <- c(to, rest[k[2]])
      w    <- c(w, sub[k[1], k[2]])
      tree <- c(tree, rest[k[2]])
    }
    list(root = root,
         edges = data.frame(controller = from, target = to, stringsAsFactors = FALSE),
         score = sum(w))
  }

  # Score of a controller set: best link of every target + strength of the backbone
  objective <- function(ctrl) {
    others <- setdiff(usable, ctrl)
    tgt <- if (length(others) > 0) {
      sum(apply(W[ctrl, others, drop = FALSE], 2, max))
    } else 0
    tgt + backbone(ctrl)$score
  }

  # Choose controllers: exhaustive if feasible, otherwise greedy
  if (choose(length(usable), n) <= max_exhaustive) {
    combos <- utils::combn(usable, n, simplify = FALSE)
    best <- combos[[which.max(vapply(combos, objective, numeric(1)))]]
  } else {
    best <- character(0)
    for (i in seq_len(n)) {
      cand <- setdiff(usable, best)
      best <- c(best, cand[which.max(vapply(cand, function(x) objective(c(best, x)),
                                            numeric(1)))])
    }
  }

  bb <- backbone(best)
  others <- setdiff(usable, best)
  assigned <- vapply(others, function(o) best[which.max(W[best, o])], character(1))

  # Build the sync_order. Backbone rows come first so every controller is
  # synchronised before it is used to synchronise others.
  pairs <- list()
  if (!is.null(bb$edges)) {
    for (i in seq_len(nrow(bb$edges))) {
      pairs[[length(pairs) + 1]] <- list(controller = bb$edges$controller[i],
                                         target     = bb$edges$target[i])
    }
  }
  for (ctrl in best) {
    tg <- names(assigned)[assigned == ctrl]
    if (length(tg) > 0) pairs[[length(pairs) + 1]] <- list(controller = ctrl, target = tg)
  }

  sync_order <- tryCatch(
    Reduce(`+`, lapply(pairs, function(p)
      kaltoa::sync_pair(controller = p$controller, target = p$target))),
    error = function(e) {   # fallback: plain data.frame with the same columns
      do.call(rbind, lapply(pairs, function(p)
        data.frame(controller = p$controller, target = p$target,
                   toa_ct = TRUE, toa_tc = TRUE, tdoa_ct = TRUE,
                   stringsAsFactors = FALSE)))
    }
  )

  # Link summary: detections in the weaker direction for each chosen pair
  all_pairs <- do.call(rbind, lapply(pairs, function(p)
    data.frame(controller = p$controller, target = p$target, stringsAsFactors = FALSE)))
  all_pairs$min_detections <- S[cbind(all_pairs$controller, all_pairs$target)]
  weak <- all_pairs[all_pairs$min_detections < min_detections, ]
  if (nrow(weak) > 0) warning("Weak links in sync_order: see attr(, 'links')")

  attr(sync_order, "links")       <- all_pairs
  attr(sync_order, "unconnected") <- unconnected
  sync_order
}

#
# It’s a sensible method, but treat it as a good starting heuristic, not a proven optimum.
#
# Why it’s reasonable
#
# It uses the quantity that limits synchronisation, which is how many sync-tag detections link two receivers.
# Counting only the weaker direction of each pair avoids picking links that look strong but only work one way.
# For n of 1 to 3 it checks every combination, so within its own scoring it does find the best set.
# It flags weak links and receivers it can’t connect.
#
# Where it can mislead you
#
# Total counts hide gaps. The drift is estimated per hourly window, so a pair with 100,000 detections concentrated in a few weeks is worse than one with fewer detections spread evenly. The function doesn’t look at coverage over time.
# It ignores timing quality. It doesn’t check whether the detections have milliseconds. You saw partial ms coverage at NRT-05, NRT-07 and NRT-10, and a controller with weak ms data hurts every target linked to it.
# It ignores geometry. Distance and reflection-prone paths aren’t considered, though they affect how clean the latencies are.
# Targets use one controller only. Each target is tied to its single best controller, even if a second link would help.
# Scores aren’t comparable across n. You can’t pick n by score, so your approach of reading the weakest link in attr(, "links") is the right one.
#
# How to check it for your data
#
# For the chosen pairs, count sync detections per hour and check there are no long gaps (your earlier median was 34 per hour).
# Compare sync_order_2 and sync_order_3 after the full workflow. The one with the flatter latency and smaller error plot wins, whatever the function scored.
# Look at which receivers end up with large offsets or error. NRT-10 and NRT-15 (about +12.9 ms) are the ones to look at first.
#
# If you want, I can add an hourly-coverage check, and an option to leave out receivers with poor ms coverage, to kaltoa_auto_sync_order().
