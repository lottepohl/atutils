#' Prepare ETN animal data and retrieve taxonomic information
#'
#' Uses WoRMS as the primary taxonomic source and FishBase as a fallback
#' for missing fish taxonomy. Names that are not accepted in WoRMS are
#' replaced by their `valid_name`, so synonyms are counted as one species. Manual overrides can be supplied for
#' exceptional or ambiguous identifications.
#'
#' @param animals Raw animal metadata returned by `etn::get_animals()`.
#'   Must contain `capture_date_time`, `release_date_time`, and
#'   `scientific_name`.
#' @param exclude Character vector of exact scientific names to exclude.
#' @param exclude_pattern Regular expression identifying technical tags
#'   and non-taxonomic records to exclude.
#' @param overrides Dataframe containing `scientific_name`, `lookup_name`,
#'   `family`, and `class` columns for manual taxonomic assignments.
#' @param use_fishbase Logical. If TRUE (default), use FishBase to fill
#'   missing taxonomic information from WoRMS.
#'
#' @return Dataframe containing the ETN animal metadata, `tagging_date`,
#'   `family`, `class`, `family_source`, and `class_source`. `scientific_name`
#'   contains the accepted name where WoRMS provides one; the name as recorded
#'   in ETN is kept in `scientific_name_etn`.
#'
#' @examples
#' \dontrun{
#' animals <- etn::get_animals()
#' animals_taxa <- get_etn_animals_taxa(animals)
#' }
#'
#' @export
get_etn_animals_taxa <- function(
    animals,
    exclude = c("Sensor tag", "Built-in", "range test"),
    exclude_pattern = paste0(
      "^(sync[[:space:]]*tag|reference[[:space:]]+tag|",
      "range[[:space:]]+tag|range[[:space:]]+test)(\\b|[[:space:]])",
      "|^plastic$"
    ),
    overrides = default_etn_taxa_overrides,
    use_fishbase = TRUE) {

  # --- Input checks ---

  if (!is.data.frame(animals)) {
    stop("'animals' must be a dataframe.", call. = FALSE)
  }

  required_cols <- c(
    "capture_date_time",
    "release_date_time",
    "scientific_name"
  )

  missing_cols <- setdiff(required_cols, names(animals))

  if (length(missing_cols) > 0) {
    stop(
      "Missing required columns: ",
      paste(missing_cols, collapse = ", "),
      call. = FALSE
    )
  }

  override_cols <- c(
    "scientific_name",
    "lookup_name",
    "family",
    "class"
  )

  if (!is.data.frame(overrides) ||
      !all(override_cols %in% names(overrides))) {
    stop(
      "'overrides' must contain: ",
      paste(override_cols, collapse = ", "),
      call. = FALSE
    )
  }

  if (anyDuplicated(overrides$scientific_name)) {
    stop(
      "'overrides' must contain unique scientific_name values.",
      call. = FALSE
    )
  }

  if (!is.logical(use_fishbase) ||
      length(use_fishbase) != 1 ||
      is.na(use_fishbase)) {
    stop("'use_fishbase' must be TRUE or FALSE.", call. = FALSE)
  }

  # --- Prepare animal data ---

  dat <- animals |>
    dplyr::mutate(
      tagging_date = dplyr::coalesce(
        capture_date_time,
        release_date_time
      ),
      scientific_name = trimws(as.character(scientific_name))
    ) |>
    dplyr::filter(
      !is.na(tagging_date),
      !is.na(scientific_name),
      scientific_name != "",
      !tolower(scientific_name) %in% tolower(exclude),
      !grepl(
        exclude_pattern,
        scientific_name,
        ignore.case = TRUE
      )
    )

  if (nrow(dat) == 0) {
    stop(
      "No valid animal records remain after filtering.",
      call. = FALSE
    )
  }

  # --- Apply name mappings ---

  dat <- dat |>
    dplyr::left_join(
      overrides |>
        dplyr::select(
          scientific_name,
          lookup_name,
          override_family = family,
          override_class = class
        ),
      by = "scientific_name"
    ) |>
    dplyr::mutate(
      lookup_name = dplyr::coalesce(
        lookup_name,
        scientific_name
      )
    )

  # --- WoRMS lookup --------------------------------------------------------

  batch_size <- 50L

  lookup_batch <- function(batch, i) {
    for (attempt in seq_len(3L)) {
      res <- tryCatch(
        worrms::wm_records_names(name = batch, marine_only = FALSE),
        error = function(e) e
      )

      if (!inherits(res, "error")) {
        return(res)
      }

      # 204 = none of the names in this batch were found; retrying won't help
      if (grepl("(204)", conditionMessage(res), fixed = TRUE)) {
        return(vector("list", length(batch)))
      }

      if (attempt < 3L) Sys.sleep(2)
    }

    warning(
      "WoRMS batch ", i, " failed after 3 attempts: ",
      conditionMessage(res),
      call. = FALSE
    )
    vector("list", length(batch))
  }

  # Pick one record for one queried name: exact name match first,
  # then accepted names, then records that have a family.
  pick_record <- function(query, records) {
    out <- tibble::tibble(
      lookup_name = query,
      accepted_name = NA_character_,
      worms_family = NA_character_,
      worms_class = NA_character_
    )

    if (!is.data.frame(records) || nrow(records) == 0) {
      return(out)
    }

    get_col <- function(col) {
      if (col %in% names(records)) {
        as.character(records[[col]])
      } else {
        rep(NA_character_, nrow(records))
      }
    }

    family <- dplyr::na_if(get_col("family"), "")
    class <- dplyr::na_if(get_col("class"), "")

    best <- order(
      !(tolower(get_col("scientificname")) %in% tolower(query)),
      !(get_col("status") %in% "accepted"),
      is.na(family)
    )[1]

    # Only rename on an exact match, so a partial match can't change the species
    matched <- get_col("scientificname")[best]
    if (tolower(matched) %in% tolower(query)) {
      valid <- dplyr::na_if(get_col("valid_name")[best], "")
      out$accepted_name <- if (get_col("status")[best] %in% "accepted") {
        matched
      } else {
        valid
      }
    }

    out$worms_family <- family[best]
    out$worms_class <- class[best]
    out
  }

  query_worms <- function(query_names) {
    name_batches <- split(
      query_names,
      ceiling(seq_along(query_names) / batch_size)
    )

    lapply(seq_along(name_batches), function(i) {
      batch <- name_batches[[i]]

      message(
        "WoRMS lookup: batch ", i, "/", length(name_batches),
        " (", length(batch), " names)"
      )

      res <- lookup_batch(batch, i)

      # results are matched to names by position, so the lengths must agree
      if (length(res) != length(batch)) {
        stop(
          "WoRMS returned ", length(res), " results for ", length(batch),
          " names in batch ", i, ".",
          call. = FALSE
        )
      }

      dplyr::bind_rows(Map(pick_record, batch, res))
    }) |>
      dplyr::bind_rows()
  }

  worms <- query_worms(unique(dat$lookup_name))

  # For unaccepted names, look up the valid name and take family and class
  # from the accepted record (they can differ from the synonym's record).
  renamed <- !is.na(worms$accepted_name) &
    tolower(worms$accepted_name) != tolower(worms$lookup_name)

  if (any(renamed)) {
    message("Looking up accepted names for ", sum(renamed), " synonyms")

    valid <- query_worms(unique(worms$accepted_name[renamed]))
    idx <- match(worms$accepted_name, valid$lookup_name)

    worms$worms_family[renamed] <- dplyr::coalesce(
      valid$worms_family[idx], worms$worms_family
    )[renamed]
    worms$worms_class[renamed] <- dplyr::coalesce(
      valid$worms_class[idx], worms$worms_class
    )[renamed]
  }

  dat <- dat |>
    dplyr::left_join(
      worms,
      by = "lookup_name",
      relationship = "many-to-one"
    ) |>
    dplyr::mutate(
      scientific_name_etn = scientific_name,
      scientific_name = dplyr::coalesce(accepted_name, scientific_name),
      # also use the accepted name for the FishBase fallback
      lookup_name = dplyr::coalesce(accepted_name, lookup_name)
    ) |>
    dplyr::select(-accepted_name)

  # --- FishBase fallback ---

  fishbase <- tibble::tibble(
    lookup_name = character(),
    fishbase_family = character(),
    fishbase_class = character()
  )

  if (use_fishbase) {

    if (requireNamespace("rfishbase", quietly = TRUE)) {

      # Only look up names for which WoRMS did not provide
      # both family and class.
      fishbase_names <- dat |>
        dplyr::filter(
          is.na(worms_family) | is.na(worms_class)
        ) |>
        dplyr::pull(lookup_name) |>
        unique()

      if (length(fishbase_names) > 0) {

        fishbase_taxa <- tryCatch(
          rfishbase::load_taxa(server = "fishbase"),
          error = function(e) {
            warning(
              "FishBase lookup failed: ",
              conditionMessage(e),
              call. = FALSE
            )
            NULL
          }
        )

        if (!is.null(fishbase_taxa)) {

          required_fb_cols <- c(
            "Genus",
            "Species",
            "Family",
            "Class"
          )

          missing_fb_cols <- setdiff(
            required_fb_cols,
            names(fishbase_taxa)
          )

          if (length(missing_fb_cols) > 0) {
            stop(
              "FishBase taxonomy is missing columns: ",
              paste(missing_fb_cols, collapse = ", "),
              call. = FALSE
            )
          }

          fishbase <- fishbase_taxa |>
            dplyr::mutate(
              # in current rfishbase, Species is already "Genus species"
              lookup_name = dplyr::if_else(
                startsWith(as.character(Species), paste0(Genus, " ")),
                as.character(Species),
                paste(Genus, Species)
              )
            ) |>
            dplyr::filter(
              lookup_name %in% fishbase_names
            ) |>
            dplyr::select(
              lookup_name,
              fishbase_family = Family,
              fishbase_class = Class
            ) |>
            dplyr::distinct(
              lookup_name,
              .keep_all = TRUE
            ) |>
            dplyr::mutate(
              dplyr::across(
                c(fishbase_family, fishbase_class),
                ~ dplyr::na_if(as.character(.x), "")
              )
            )
        }
      }

    } else {

      warning(
        "Package 'rfishbase' is not installed. ",
        "FishBase fallback was skipped.",
        call. = FALSE
      )
    }
  }

  # --- Combine WoRMS and FishBase taxonomy ---

  dat <- dat |>
    dplyr::left_join(
      fishbase,
      by = "lookup_name"
    ) |>
    dplyr::mutate(
      # WoRMS takes precedence over FishBase.
      family = dplyr::coalesce(
        worms_family,
        fishbase_family
      ),
      class = dplyr::coalesce(
        worms_class,
        fishbase_class
      ),

      family_source = dplyr::case_when(
        !is.na(worms_family) ~ "WoRMS",
        !is.na(fishbase_family) ~ "FishBase",
        TRUE ~ "unresolved"
      ),
      class_source = dplyr::case_when(
        !is.na(worms_class) ~ "WoRMS",
        !is.na(fishbase_class) ~ "FishBase",
        TRUE ~ "unresolved"
      ),

      # Manual overrides take final precedence.
      family = dplyr::coalesce(
        override_family,
        family
      ),
      class = dplyr::coalesce(
        override_class,
        class
      ),

      family_source = dplyr::if_else(
        !is.na(override_family),
        "manual",
        family_source
      ),
      class_source = dplyr::if_else(
        !is.na(override_class),
        "manual",
        class_source
      )
    )

  # --- Retain unresolved animals ---

  unresolved <- is.na(dat$family) | dat$family == ""

  if (any(unresolved)) {

    message(
      sum(unresolved),
      " animals have no resolved family. ",
      "They will be retained under individual-specific ",
      "unresolved family labels: ",
      paste(
        unique(dat$scientific_name[unresolved]),
        collapse = ", "
      )
    )

    dat$family[unresolved] <- paste0(
      "Unresolved (",
      dat$scientific_name[unresolved],
      ")"
    )
  }

  # Missing class information is retained as "other".
  dat$class[
    is.na(dat$class) | dat$class == ""
  ] <- "other"

  # Remove intermediate lookup columns.
  dat <- dat |>
    dplyr::select(
      -lookup_name,
      -override_family,
      -override_class,
      -worms_family,
      -worms_class,
      -fishbase_family,
      -fishbase_class
    )

  dat
}
