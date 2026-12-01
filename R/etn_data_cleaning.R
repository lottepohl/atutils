#' Clean comma-separated duplicate values in character columns
#'
#' 1. Renames `acoustic_tag_id_alternative` to `acoustic_tag_id_2`.
#' 2. For every character column containing a comma, splits the value on ",",
#'    trims whitespace, drops empty parts and removes duplicates within the cell.
#'    - one unique value left  -> the cell keeps just that value
#'      ("090Z,090Z" -> "090Z", "A69-1303-1966," -> "A69-1303-1966", "," -> NA)
#'    - several unique values  -> the first stays in the original column, the
#'      others go into new columns with the next free counter
#'      (acoustic_tag_id, acoustic_tag_id_2 exist -> acoustic_tag_id_3)
#'
#' @param df      data frame / tibble (e.g. the animal table)
#' @param exclude character columns to leave untouched (free text where commas
#'                are legitimate, e.g. "comments")
#' @export
etn_remove_double_cols <- function(df, exclude = "comments") {

  # 1) rename alternative tag id
  if ("acoustic_tag_id_alternative" %in% names(df)) {
    if ("acoustic_tag_id_2" %in% names(df)) {
      stop("Both acoustic_tag_id_alternative and acoustic_tag_id_2 exist.")
    }
    names(df)[names(df) == "acoustic_tag_id_alternative"] <- "acoustic_tag_id_2"
  }

  char_cols <- setdiff(names(df)[vapply(df, is.character, logical(1))], exclude)

  for (col in char_cols) {
    x <- df[[col]]
    has_comma <- !is.na(x) & grepl(",", x, fixed = TRUE)
    if (!any(has_comma)) next

    # unique, non-empty parts per row (rows without a comma are left as is)
    parts <- lapply(seq_along(x), function(i) {
      if (!has_comma[i]) return(x[i])
      p <- trimws(strsplit(x[i], ",", fixed = TRUE)[[1]])
      unique(p[nzchar(p)])
    })
    n_parts <- lengths(parts)

    # 2) keep the first unique value in the original column
    x[has_comma] <- vapply(
      parts[has_comma],
      function(p) if (length(p)) p[1] else NA_character_,
      character(1)
    )
    df[[col]] <- x

    # 3) additional distinct values -> new numbered columns
    max_n <- max(c(1L, n_parts[has_comma]))
    if (max_n >= 2) {
      base <- sub("_\\d+$", "", col)            # acoustic_tag_id_2 -> acoustic_tag_id
      fam_pat <- paste0("^", base, "(_\\d+)?$")
      nums <- suppressWarnings(as.integer(
        sub(paste0("^", base, "_(\\d+)$"), "\\1",
            grep(paste0("^", base, "_\\d+$"), names(df), value = TRUE))
      ))
      next_n <- max(c(1L, nums), na.rm = TRUE) + 1L

      new_names <- character(0)
      for (k in 2:max_n) {
        new_name <- paste0(base, "_", next_n)
        df[[new_name]] <- vapply(
          parts,
          function(p) if (length(p) >= k) p[k] else NA_character_,
          character(1)
        )
        new_names <- c(new_names, new_name)
        next_n <- next_n + 1L
      }

      # place new columns right after the last column of this "family"
      rest <- setdiff(names(df), new_names)
      after <- max(grep(fam_pat, rest))
      df <- df[append(rest, new_names, after = after)]
    }
  }

  df
}

# Usage:
# animal_clean <- clean_comma_cols(animal)
# animal_clean <- clean_comma_cols(animal, exclude = c("comments", "tagging_methodology"))

#' Unify sensor types
#'
#' Standardizes sensor type labels into a consistent set of lowercase
#' categories. The mapping of individual sensor labels to categories
#' can be customized through function arguments.
#'
#' @param x Character vector of sensor type labels, e.g. `tags$sensor_type`.
#' @param depth Character vector of labels representing depth sensors.
#' @param temperature Character vector of labels representing temperature sensors.
#' @param acceleration Character vector of labels representing acceleration sensors.
#' @param motion Character vector of labels representing motion sensors.
#' @param digestion Character vector of labels representing digestion sensors.
#' @param conductivity Character vector of labels representing conductivity sensors.
#' @param pressure Character vector of labels representing pressure sensors.
#' @param emf Character vector of labels representing EMF sensors.
#'
#' @return A character vector containing standardized sensor type labels.
#'
#' @details
#' Matching is case-insensitive and ignores leading and trailing whitespace.
#' Missing values (`NA`) are preserved. Unrecognized sensor types are
#' returned unchanged.
#'
#' @examples
#' etn_unify_sensor_type(c("Pressure", "p", "T", "M(A)", "unknown", NA))
#'
#' # Customize sensor mappings
#' etn_unify_sensor_type(
#'   c("Pressure", "D", "T"),
#'   pressure = c("Pressure", "p", "P", "D")
#' )
#'
#' @export
etn_unify_sensor_type <- function(
    x,
    depth = c("Pressure", "p", "P", "Depth", "D"),
    temperature = c("temp", "T", "T(A)", "T(D)", "Temperature"),
    acceleration = c("acceleration", "Acceleration", "A"),
    motion = c("Motion", "M(A)", "M(D)"),
    digestion = c("Digestion", "digestion"),
    conductivity = c("Conductivity"),
    pressure = c(""),
    emf = c("EMF")
) {

  sensor_types <- list(
    depth = depth,
    temperature = temperature,
    acceleration = acceleration,
    motion = motion,
    digestion = digestion,
    conductivity = conductivity,
    pressure = pressure,
    emf = emf
  )

  for (type in names(sensor_types)) {
    x[tolower(trimws(x)) %in% tolower(sensor_types[[type]])] <- type
  }

  x
}

#' Assign Standard Units to ETN Sensor Types
#'
#' Assigns a standard measurement unit to each recognised ETN sensor type.
#' Sensor types must be standardised beforehand using [etn_unify_sensor_type()].
#'
#' @param x A character vector of standardised sensor types.
#'   Supported values are `"depth"`, `"temperature"`, `"acceleration"`,
#'   `"motion"`, `"digestion"`, `"conductivity"`, `"pressure"` and `"emf"`.
#' @param depth Default unit for depth sensors. Defaults to `"m"`.
#' @param temperature Default unit for temperature sensors.
#'   Defaults to `"degree Celsius"`.
#' @param acceleration Default unit for acceleration sensors.
#'   Defaults to `"m/s^2"`.
#' @param motion Default unit for motion sensors. Defaults to `NA`.
#' @param digestion Default unit for digestion sensors. Defaults to `NA`.
#' @param conductivity Default unit for conductivity sensors. Defaults to `NA`.
#' @param pressure Default unit for pressure sensors. Defaults to `NA`.
#' @param emf Default unit for EMF sensors. Defaults to `NA`.
#'
#' @return A character vector containing the corresponding measurement units.
#'   Unrecognised or missing sensor types return `NA`.
#'
#' @examples
#' sensor_type <- c("depth", "temperature", "acceleration", "motion")
#'
#' etn_sensor_unit(sensor_type)
#'
#' # Customise default units
#' etn_sensor_unit(
#'   sensor_type,
#'   depth = "m",
#'   temperature = "C"
#' )
#'
#' @export
etn_sensor_unit <- function(
    x,
    depth = "m",
    temperature = "Celsius",
    acceleration = "m/s^2", #alternatives: m/s²,  m·s⁻²
    motion = NA_character_,
    digestion = NA_character_,
    conductivity = NA_character_,
    pressure = NA_character_,
    emf = "micro Tesla" #µT
) {

  units <- c(
    depth = depth,
    temperature = temperature,
    acceleration = acceleration,
    motion = motion,
    digestion = digestion,
    conductivity = conductivity,
    pressure = pressure,
    emf = emf
  )

  unname(units[x])
}
