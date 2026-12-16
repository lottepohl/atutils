
#' Prepare ETN animal data and retrieve taxonomic information
#'
#' Uses WoRMS as the primary taxonomic source and FishBase as a fallback
#' for missing fish taxonomy. Manual overrides can be supplied for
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
#' @return Dataframe containing the original ETN animal metadata,
#'   `tagging_date`, `family`, `class`, `family_source`, and `class_source`.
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

  # --- WoRMS lookup ---

  lookup_names <- unique(dat$lookup_name)

  worms <- tryCatch(
    worrms::wm_records_names(lookup_names) |>
      dplyr::bind_rows(),
    error = function(e) {
      warning(
        "WoRMS lookup failed: ",
        conditionMessage(e),
        call. = FALSE
      )
      tibble::tibble()
    }
  )

  if (nrow(worms) > 0) {

    required_worms_cols <- c(
      "scientificname",
      "status",
      "family",
      "class"
    )

    missing_worms_cols <- setdiff(
      required_worms_cols,
      names(worms)
    )

    if (length(missing_worms_cols) > 0) {
      stop(
        "WoRMS response is missing columns: ",
        paste(missing_worms_cols, collapse = ", "),
        call. = FALSE
      )
    }

    worms <- worms |>
      dplyr::select(
        lookup_name = scientificname,
        status,
        worms_family = family,
        worms_class = class
      ) |>
      dplyr::arrange(
        !(status %in% "accepted"),
        is.na(worms_family)
      ) |>
      dplyr::distinct(
        lookup_name,
        .keep_all = TRUE
      ) |>
      dplyr::select(-status)

  } else {

    worms <- tibble::tibble(
      lookup_name = character(),
      worms_family = character(),
      worms_class = character()
    )
  }

  dat <- dat |>
    dplyr::left_join(
      worms,
      by = "lookup_name"
    ) |>
    dplyr::mutate(
      dplyr::across(
        c(worms_family, worms_class),
        ~ dplyr::na_if(as.character(.x), "")
      )
    )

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
              lookup_name = paste(Genus, Species)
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
