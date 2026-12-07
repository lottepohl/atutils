#' make_run_id(): "<label>_<first 6 characters of the hash of the settings>"
#'
#' @param label readable description, e.g. "NRT_setup1_thelma_test_ctrl2"
#' @param settings named list with all settings that influence the result, e.g. settings, date, kaltoa version, git commit of the code, R session info.
#'
#' @returns a run id to be used in the folder name for each run
#' @export
kaltoa_make_run_id <- function(label, settings) {
  paste0(label, "_", substr(rlang::hash(settings), 1, 6))
}

#' write_run_info(): document a run in its folder (run_info.rds + run_info.txt)
#'
#' @param settings named list with all settings that influence the result, e.g. settings, date, kaltoa version, git commit of the code, R session info.
#' @param folder run folder, e.g. file.path(path_positioning, run_id)
#' @param note optional free text, e.g. why this run was made
#'
#' @returns folder with unique run info
#' @export
kaltoa_write_run_info <- function(settings, folder, note = NULL) {

  dir.create(folder, recursive = TRUE, showWarnings = FALSE)

  # git commit of the project (NA if the project is not a git repository)
  git_commit <- tryCatch(
    system2("git", c("rev-parse", "--short", "HEAD"), stdout = TRUE, stderr = FALSE),
    error   = function(e) NA_character_,
    warning = function(w) NA_character_)[1]

  info <- list(
    run_id         = basename(folder),
    created        = Sys.time(),
    note           = note,
    kaltoa_version = as.character(utils::packageVersion("kaltoa")),
    git_commit     = git_commit,
    settings       = settings,
    session        = utils::sessionInfo())

  saveRDS(info, file.path(folder, "run_info.rds"))

  writeLines(c(
    paste("Run ID:        ", info$run_id),
    paste("Created:       ", format(info$created, "%Y-%m-%d %H:%M:%S %Z")),
    paste("Note:          ", if (is.null(note)) "-" else note),
    paste("kaltoa version:", info$kaltoa_version),
    paste("git commit:    ", info$git_commit),
    "",
    "Settings:",
    utils::capture.output(utils::str(settings)),
    "",
    utils::capture.output(print(info$session))),
    file.path(folder, "run_info.txt"))

  invisible(info)
}

#' Load the saved result of an earlier run
#'
#' Reads an `.rds` file from a run folder inside `root`, so that a workflow
#' function can return earlier results instead of running again.
#'
#' @param root Character. Folder that contains the run folders, e.g.
#'   `paths$data$exploration`.
#' @param load_run Character. A run ID, the hash at the end of a run ID, or
#'   `"latest"`.
#' @param file Character. Name of the `.rds` file in the run folder. Defaults
#'   to `"result.rds"`.
#'
#' @return Invisibly, the object stored in `file`. An error is raised if no
#'   matching file is found.
#'
#' @details
#' `"latest"` is based on the file modification time, not on the run ID. Copying
#' or re-saving files can therefore change which run is selected. Use an
#' explicit run ID for reproducible analyses.
#'
#' @examples
#' \dontrun{
#' expl <- kaltoa_load_run_result(paths$data$exploration, "latest")
#'
#' sync <- kaltoa_load_run_result(
#'   root = paths$data$clock_synchronisation,
#'   load_run = "<run_id>",
#'   file = "positioning_inputs.rds"
#' )
#' }
#'
#' @export
kaltoa_load_run_result <- function(root, load_run, file = "result.rds") {
  stopifnot(is.character(load_run), length(load_run) == 1,
            !is.na(load_run), nzchar(load_run))

  runs <- list.dirs(root, recursive = FALSE)

  if (load_run == "latest") {
    files <- file.path(runs, file)
    files <- files[file.exists(files)]
    if (!length(files)) stop("No saved runs with ", file, " in ", root, call. = FALSE)
    path <- files[which.max(file.mtime(files))]

  } else {
    # exact run ID first, otherwise folders ending in the hash
    match <- runs[basename(runs) == load_run]
    # if (!length(match)) match <- runs[endsWith(basename(runs), load_run)]
    if (!length(match)) match <- runs[grepl(load_run, basename(runs), fixed = TRUE)] # search hash anywhere in folder name

    if (!length(match)) {
      stop("No run matching '", load_run, "' in ", root, call. = FALSE)
    }
    if (length(match) > 1) {
      stop("Several runs match '", load_run, "', give the full run ID:\n",
           paste(basename(match), collapse = "\n"), call. = FALSE)
    }

    path <- file.path(match, file)
    if (!file.exists(path)) stop("File not found: ", path, call. = FALSE)
  }

  message("Loading saved results: ", path)
  invisible(readRDS(path))
}
