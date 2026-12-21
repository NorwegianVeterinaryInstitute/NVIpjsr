# build_sql_modules
# Collection of query modules that can be used when building queries for PJS

# build_sql_select_year ----
#' @title Builds SQL modules to be included in select statements for PJS
#' @description Builds SQL modules to be included in select statements for PJS
#'    when building queries for selecting data. The functions takes the values
#'    for which observations should be selected as input and build the
#'    corresponding SQL syntax.
#'
#' @details #' \code{build_sql_select_year} builds the SQL syntax to select observations
#'    from one or more years from PJS. The input can be a single year or a
#'    vector of years. The years do not need to be consecutive.
#'    Duplicate years are removed and the years are sorted before generating
#'    the SQL syntax.
#'
#' The SQL syntax depends on the supplied years:
#' \itemize{
#'   \item If one year is supplied, the equality operator (\code{=}) is used.
#'   \item If consecutive years are supplied, the operators \code{>=} and
#'   \code{<=} are used to select all years in the range.
#'   \item If consecutive years are supplied and the last year is the
#'   current year, only \code{>=} is used, allowing selection of
#'   observations from subsequent years.
#'   \item If non-consecutive years are supplied, the SQL \code{IN}
#'   operator is used to select only the specified years.
#' }
#'
#' \code{build_sql_select_code} builds the SQL syntax to select observations
#'     with the given code values from one variable in PJS with hierarchical
#'     codes. When the code value including sub codes should be selected, add
#'     "\%" after the code, see example.
#'
#' Be aware that these functions only builds an SQL building block to be
#'     included into a select statement. It will not build a complete select
#'     statement. These functions are mainly intended for internal use and
#'     are called from
#'     \ifelse{html}{\code{\link{build_query_hensikt}}}{\code{build_query_hensikt}},
#'     \ifelse{html}{\code{\link{build_query_one_disease}}}{\code{build_query_one_disease}},
#'     \ifelse{html}{\code{\link{build_query_single_disease}}}{\code{build_query_single_disease}}
#'     and
#'     \ifelse{html}{\code{\link{build_query_outbreak}}}{\code{build_query_outbreak}}.
#'     If generating own select statements, these can be used to facilitate
#'     the coding. The building blocks can be combined with "AND" and "OR"
#'     and brackets to get the intended select statement.
#'
#' @template build_query_year
#' @param values [\code{character}]\cr
#'     The value of the codes that should be selected. If sub-codes should be
#'     included, add "\%" after the code, see example.
#' @param varname [\code{character(1)}]\cr
#'     The PJS variable name of the variable in PJS from which the
#'     coded values should be selected.
#' @template build_query_db
#'
#' @return A character string containing SQL syntax to be included
#'     when building SELECT statements for PJS.
#'
#' @author Petter Hopp Petter.Hopp@@vetinst.no
#'
#' @export
#' @rdname build_sql_modules
#' @name build_sql_modules
#'
#' @examples
#' # Select observations from a single year
#' build_sql_select_year(2000, "aar")
#' # "aar = 2000"
#'
#' # Select observations from consecutive years
#' build_sql_select_year(2000:2005, "aar")
#' # "aar >= 2000 AND aar <= 2005"
#'
#' # Select observations from non-consecutive years
#' build_sql_select_year(c(2000, 2005, 2010), "aar")
#' # "aar IN (2000, 2005, 2010)"
#'
#' # Unordered years and duplicates are handled automatically
#' build_sql_select_year(c(2005, 2000, 2005), "aar")
#' # "aar IN (2000, 2005)"
#'
#' # Select observations from a range ending in the current year
#' current_year <- as.integer(format(Sys.Date(), "%Y"))
#' build_sql_select_year((current_year - 2):current_year, "aar")
#' # Uses "aar >= ..." to include subsequent years
#'
#' # SQL-select module for selecting hensiktkode from PJS
#' build_sql_select_code(values = "0100101", varname = "hensiktkode", db = "PJS")
#'
#' build_sql_select_code(values = "0100101%", varname = "hensiktkode", db = "PJS")
#'
#' build_sql_select_code(values = c("0100101", "0100101007", "0100102%", "0100202%"),
#'                       varname = "hensiktkode",
#'                       db = "PJS")
#'
build_sql_select_year <- function(year, varname, db = "PJS") {
  # ARGUMENT CHECKING ----

  # Object to store check-results
  checks <- checkmate::makeAssertCollection()

  # Perform checks
  checkmate::assert_integerish(year,
                               lower = 1990,
                               upper = as.numeric(format(Sys.Date(), "%Y")),
                               min.len = 1,
                               any.missing = FALSE,
                               add = checks)
  checkmate::assert_string(varname, min.chars = 1, add = checks)
  checkmate::assert_choice(db, choices = c("PJS"), add = checks)

  # Report check-results
  checkmate::reportAssertions(checks)

  # CLEAN YEAR INPUT ----
  # Ensure that years are unique and sorted
  year <- sort(unique(year))

  # GENERATE SQL STRING ----
  current_year <- as.numeric(format(Sys.Date(), "%Y"))

  # set equal if only one year
  if (length(year) == 1) {
    select_year <- paste(varname, "=", year)
  }

  # Use larger than and less than if from year to year
  if (length(year) > 1) {
    if (all(diff(year) == 1)) {
      # Consecutive years
      if (max(year) == current_year) {
        select_year <- paste(varname, ">=", min(year))
      } else {
        select_year <- paste(varname, ">=", min(year), "AND",
                             varname, "<=", max(year))
      }

    } else {
      # Non-consecutive years
      select_year <- paste0(varname, " IN (",
                            paste(year, collapse = ", "), ")")
    }
  }
  return(select_year)
}


# build_sql_select_code ----
#' @export
#' @rdname build_sql_modules
#'
build_sql_select_code <- function(values, varname, db = "PJS") {

  # cleaning values argument before argument checking
  if (!is.null(values)) {values <- trimws(values)}

  # ARGUMENT CHECKING ----
  # Object to store check-results
  checks <- checkmate::makeAssertCollection()

  # Perform checks
  checkmate::assert_character(values, null.ok = TRUE, all.missing = FALSE, min.chars = 1, add = checks)
  checkmate::assert_string(varname, min.chars = 1, add = checks)
  checkmate::assert_choice(db, choices = c("PJS"), add = checks)

  # Report check-results
  checkmate::reportAssertions(checks)

  # # Removes NA to avoid problems with CMD check and generating sql string
  # values <- subset(values, !is.na(values))

  # GENERATE SQL STRING ----
  # Generate empty string if values are NULL
  select_code <- ""

  if (!is.null(values) &&
      (length(values) > 1 || (length(values) == 1 & trimws(values[1]) != ""))) {

    # Include missing if any NA
    if (any(is.na(values))) {
      select_code <- paste(varname, "IS NULL OR ")
      values <- values[which(!is.na(values))]
      # values <- subset(values, !is.na(values))
    }

    # use "=" in sql string for values where sub-codes shall not be included when one code
    if (length(grep("%", values, invert = TRUE)) == 1) {
      select_code <- paste0(select_code, varname, " = '", grep("%", values, value = TRUE, invert = TRUE), "'")
    }

    # use "IN" in sql string for values where sub-codes shall not be included when more than one code
    if (length(grep("%", values, invert = TRUE)) > 1) {
      select_code <- paste0(select_code, varname, " IN ('", paste(grep("%", values, value = TRUE, invert = TRUE), collapse = "', '"), "')")
    }

    # use "like" in sql string for values where sub-codes shall be included
    values <- grep("%", values, value = TRUE, invert = FALSE)
    if (length(values) > 0) {
      for (i in 1:length(values)) {
        if (select_code != "" & grepl("OR $", select_code) < 1) {
          select_code <- paste(select_code, "OR")
        }
        # select_code <- paste(select_code, match.call()[1], varname, "LIKE", values[i])
        select_code <- paste(select_code, varname, "LIKE", paste0("'", values[i], "'"))

      }
    }
  }
  # Removes leading space if only sub-codes are included
  return(trimws(select_code))
}
