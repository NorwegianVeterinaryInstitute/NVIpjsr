#' @title Merge sakskonklusjon data into PJSdata
#'
#' @description Retrieves sakskonklusjon data, i.e. sakskonkl_kjennelsekode and
#' sakskonkl_analyttkode from \code{PJSrawdata} and merges the information into
#' \code{PJSdata}.
#'
#' @details The function searches \code{PJSrawdata} for a table with a name
#' containing \code{"sakskonklusjon"} (case-insensitive).
#'
#' If no such table exists, or if the table exists but contains no rows,
#' the columns \code{sakskonkl_kjennelsekode} and
#' \code{sakskonkl_analyttkode} are added to \code{PJSdata} and filled with
#' \code{NA}.
#'
#' If sakskonklusjon data are available, the columns
#' \code{sakskonkl_kjennelsekode} and \code{sakskonkl_analyttkode} are merge
#' into \code{PJSdata}. When multiple sakskonklusjon records belong to the same
#' sak, the values are aggregated into list columns before being merged with
#' \code{PJSdata}.
#'
#' @param PJSdata [\code{data.frame}]\cr
#' A data frame containing processed PJS data.
#'
#' @param PJSrawdata [\code{list}]\cr
#' A named list of data frames containing raw tables retrieved from PJS.
#'
#' @return A \code{data.frame} equal to \code{PJSdata} with the additional
#' columns:
#' \itemize{
#'   \item \code{sakskonkl_kjennelsekode}
#'   \item \code{sakskonkl_analyttkode}
#' }
#'
#' The added columns contain either:
#' \itemize{
#'   \item \code{NA_character_} when sakskonklusjon data are unavailable, or
#'   \item list columns with one or more values per sak when
#'   sakskonklusjon data are available.
#' }
#'
#' @author Petter Hopp Petter.Hopp@@vetinst.no
#'
#' @export
#'
#' @examples
#' \dontrun{
#' saksdata <- add_sakskonklusjon(
#'   PJSdata = PJSdata,
#'   PJSrawdata = PJSrawdata)
#' }
add_sakskonklusjon <- function(PJSdata, PJSrawdata) {

  # ARGUMENT CHECKING ----
  # Object to store check-results
  checks <- checkmate::makeAssertCollection()
  # Perform checks
  checkmate::assert_data_frame(PJSdata, min.rows = 0, add = checks)
  checkmate::assert_list(PJSrawdata,
                         types = "data.frame",
                         names = "named",
                         add = checks)
  # Report check-results
  checkmate::reportAssertions(checks)

  # MERGE SAKSKONKLUSJONER ----
  # In the case there are no table with sakskonklusjon-data, add empty columns to PJSdata
  if (!any((grepl("sakskonklusjon", names(PJSrawdata), ignore.case = TRUE)))) {
    PJSdata <- cbind(
      PJSdata,
      data.frame(
        "sakskonkl_kjennelsekode" = rep(NA_character_, nrow(PJSdata)),
        "sakskonkl_analyttkode" = rep(NA_character_, nrow(PJSdata)))
    )
    return(PJSdata)
  }

  # In the case there are a table with sakskonklusjon-data
  if (grep("sakskonklusjon", names(PJSrawdata), ignore.case = TRUE) > 0) {
    sakskonklusjon <- PJSrawdata[[grep("sakskonklusjon", names(PJSrawdata), ignore.case = TRUE)]]

    if (nrow(sakskonklusjon) == 0) {
      PJSdata <- cbind(
        PJSdata,
        data.frame(
          "sakskonkl_kjennelsekode" = rep(NA_character_, nrow(PJSdata)),
          "sakskonkl_analyttkode" = rep(NA_character_, nrow(PJSdata)))
      )
      return(PJSdata)
    }

    if (nrow(sakskonklusjon) > 0) {
      sakskonklusjon[, c("konklnr", "konkl_typekode", "sist_endret", "endret_av")] <- c(NULL, NULL, NULL, NULL)

      names(sakskonklusjon)[names(sakskonklusjon) == "konkl_kjennelsekode"] <- "sakskonkl_kjennelsekode"
      names(sakskonklusjon)[names(sakskonklusjon) == "analyttkode"] <- "sakskonkl_analyttkode"

      sakskonklusjon <- sakskonklusjon[order(sakskonklusjon$aar,
                                             sakskonklusjon$ansvarlig_seksjon,
                                             sakskonklusjon$innsendelsenr,
                                             sakskonklusjon$sakskonkl_analyttkode), ]

      sakskonklusjon <- stats::aggregate(
        sakskonklusjon[c("sakskonkl_kjennelsekode", "sakskonkl_analyttkode")],
        by = sakskonklusjon[setdiff(names(sakskonklusjon),
                                    c("sakskonkl_kjennelsekode", "sakskonkl_analyttkode"))],
        FUN = list
      )


      PJSdata <- merge(
        PJSdata,
        sakskonklusjon[, c("aar", "ansvarlig_seksjon", "innsendelsenr", "sakskonkl_kjennelsekode", "sakskonkl_analyttkode")],
        by = c("aar", "ansvarlig_seksjon", "innsendelsenr"),
        all.x = TRUE,
        all.y = FALSE)

      rest_sakskonklusjon <- remove_matches_from_x(x = sakskonklusjon, y = PJSdata, by = c("aar", "ansvarlig_seksjon", "innsendelsenr"))
      rest_sakskonklusjon <- align_to_columns(rest_sakskonklusjon, template = PJSdata[0, ], source_view = "v_sakskonklusjon")
      PJSdata <- rbind(PJSdata, rest_sakskonklusjon)
    }
  }
  return(PJSdata)

}

#' @title Remove matching rows from data x by key
#' @description Removes matching rows from data x by a key. Is used here for
#'     removing rows after these rows have been combined together with
#'     konklusjon or resultat. Thereby, these rows are removed from the data
#'     that should be combined. Then, the remaining data is the data that have
#'     not been combined together with konklusjon or resultat.
#' @param x \code{[data.frame]} \cr
#' The source data from which the rows that are in rows should be removed.
#' @param y \code{[data.frame]} \cr
#' Data with the rows that should be removed from data.
#' @param by \code{[character]} \cr
#' The names of the columns that together identify a row. Missing values are
#'     treated as equal.
#'
#' @return \code{[data.frame]} with the remaining rows after the matching rows
#'     in y have been removed.
#'
#' @author Petter Hopp Petter.Hopp@@vetinst.no

remove_matches_from_x <- function(x, y, by) {
  # Nothing to remove from an empty data frame
  if (nrow(x) == 0L) {return(x)}

  # If y is empty, return data unchanged
  if (nrow(y) == 0L) {return(x)}

  # If non-empty data and rows, remove rows from data that are in rows
  # create key for x
  x_key <- do.call(paste, c(x[by], sep = "-"))
  # create key for y
  y_key <- do.call(paste, c(y[by], sep = "-"))
  # remove matches from x
  x <- x[!(x_key %in% y_key), , drop = FALSE]

  return(x)
}


#' @title Align data to the columns of a template
#' @description Adds the columns in template that are missing in data and
#'     fills them with \code{NA}. Thereafter, the columns are sorted in the same
#'     order as in template and columns not in template are removed. Is used
#'     here so that the partial datasets can be combined with rbind.
#' @param data \code{[data.frame]} \cr
#' The data that should get the same columns as template.
#' @param template \code{[data.frame]} \cr
#' Data with the wanted columns in the wanted order. Only the column names
#'     and the column classes are used.
#' @param source_view \code{[character(1)]} \cr
#' The name of the source view from which the data was retrieved. This is added
#'     to the column \code{source_view} in the returned data frame.
#'
#' @return \code{[data.frame]} with the same columns as template. If data has
#'     no rows, an empty data frame with the columns of template is returned.
#'
#' @author Petter Hopp Petter.Hopp@@vetinst.no

align_to_columns <- function(data, template, source_view) {
  # Assigning NA to new columns fails for a data frame without rows
  if (nrow(data) == 0) {
    return(template[0, , drop = FALSE])
  }

  # Imput NA in columns missing compared to the template
  data[, base::setdiff(colnames(template), colnames(data))] <- NA
  data$source_view <- source_view
  # Order the columns as in the template
  data <- data[, colnames(template), drop = FALSE]

  return(data)
}
