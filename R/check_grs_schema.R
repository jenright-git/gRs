#' Check that a table has the columns gRs expects
#'
#' Every reader that feeds gRs - [data_processor()] on an esdat or EQuIS
#' export, an esdatr OData feed passed through [data_processor()], or
#' `DPE::as_grs()` on NSW air quality data - promises the same set of column
#' names and types. `check_grs_schema()` checks that promise, so a package or
#' app that hands data to gRs can test its output, and stop with a clear
#' message rather than fail later inside a summary or plot.
#'
#' A chemistry table needs `site_id`, `location_code`, `sampled_date_time`,
#' `chem_name`, `concentration`, `output_unit`, `prefix` and `detect_flag`.
#' `sampled_date_time` must be a date-time (`POSIXct`) or `Date`,
#' `concentration` numeric, and the rest text. `detect_flag` holds only `"Y"`,
#' `"N"` or `NA`, and `prefix` only `"<"` or `NA`.
#'
#' A water level table needs `site_id`, `location_code` and
#' `sampled_date_time`, and at least one of `water_level`, `water_depth`,
#' `water_level_depth` and `reference_elev`, which must be numeric.
#'
#' Extra columns are always allowed.
#'
#' @param data a data frame to check.
#' @param type `"chemistry"` (default) or `"water_level"`.
#' @param error if `TRUE` (default), stop when a check fails. If `FALSE`,
#'   return the problems instead.
#'
#' @returns With `error = TRUE`, `data`, invisibly, when every check passes.
#'   With `error = FALSE`, a character vector of the problems found, empty
#'   when there are none.
#' @export
#' @examples
#' check_grs_schema(gRs_data)
#'
#' # a table missing columns
#' check_grs_schema(data.frame(location_code = "LOC_01"), error = FALSE)
check_grs_schema <- function(data,
                             type = c("chemistry", "water_level"),
                             error = TRUE) {
  type <- match.arg(type)
  if (!is.data.frame(data)) {
    stop("`data` must be a data frame.", call. = FALSE)
  }

  problems <- if (type == "chemistry") {
    grs_chemistry_problems(data)
  } else {
    grs_water_level_problems(data)
  }

  if (!error) {
    return(problems)
  }
  if (length(problems) > 0) {
    stop(
      "`data` does not match the gRs ", type, " schema:\n",
      paste0("* ", problems, collapse = "\n"),
      call. = FALSE
    )
  }
  invisible(data)
}

grs_chemistry_problems <- function(data) {
  problems <- character()
  missing <- setdiff(REQUIRED_COLUMNS, names(data))
  if (length(missing) > 0) {
    problems <- c(
      problems,
      paste0("missing column(s): ", paste(missing, collapse = ", "))
    )
  }

  problems <- c(problems, grs_datetime_problem(data))

  if ("concentration" %in% names(data) && !is.numeric(data$concentration)) {
    problems <- c(
      problems,
      paste0("`concentration` must be numeric, not ", grs_class(data$concentration))
    )
  }

  text_cols <- intersect(
    c("site_id", "location_code", "chem_name", "output_unit", "prefix",
      "detect_flag"),
    names(data)
  )
  for (col in text_cols) {
    # An all-NA column (a prefix with no non-detects) may arrive as logical.
    if (!is.character(data[[col]]) && !all(is.na(data[[col]]))) {
      problems <- c(
        problems,
        paste0("`", col, "` must be text, not ", grs_class(data[[col]]))
      )
    }
  }

  if ("detect_flag" %in% names(data)) {
    bad <- setdiff(unique(stats::na.omit(as.character(data$detect_flag))), c("Y", "N"))
    if (length(bad) > 0) {
      problems <- c(
        problems,
        paste0("`detect_flag` may only hold \"Y\", \"N\" or NA, not: ",
               paste0("\"", utils::head(bad, 5), "\"", collapse = ", "))
      )
    }
  }

  if ("prefix" %in% names(data)) {
    bad <- setdiff(unique(stats::na.omit(as.character(data$prefix))), "<")
    if (length(bad) > 0) {
      problems <- c(
        problems,
        paste0("`prefix` may only hold \"<\" or NA, not: ",
               paste0("\"", utils::head(bad, 5), "\"", collapse = ", "))
      )
    }
  }

  problems
}

grs_water_level_problems <- function(data) {
  problems <- character()
  missing <- setdiff(WATER_LEVEL_REQUIRED_COLUMNS, names(data))
  if (length(missing) > 0) {
    problems <- c(
      problems,
      paste0("missing column(s): ", paste(missing, collapse = ", "))
    )
  }

  problems <- c(problems, grs_datetime_problem(data))

  measures <- intersect(WATER_LEVEL_SIGNATURE_COLS, names(data))
  if (length(measures) == 0) {
    problems <- c(
      problems,
      paste0("no water level measurement column; expected one of: ",
             paste(WATER_LEVEL_SIGNATURE_COLS, collapse = ", "))
    )
  }
  for (col in measures) {
    if (!is.numeric(data[[col]]) && !all(is.na(data[[col]]))) {
      problems <- c(
        problems,
        paste0("`", col, "` must be numeric, not ", grs_class(data[[col]]))
      )
    }
  }

  problems
}

grs_datetime_problem <- function(data) {
  if (!"sampled_date_time" %in% names(data)) {
    return(character())
  }
  x <- data$sampled_date_time
  if (inherits(x, c("POSIXct", "Date"))) {
    return(character())
  }
  paste0("`sampled_date_time` must be a date-time, not ", grs_class(x))
}

grs_class <- function(x) {
  class(x)[[1]]
}
