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
#' saksdata <- combine_sakskonkl_konkl(
#'   PJSdata = PJSdata,
#'   PJSrawdata = PJSrawdata
#' )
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
      sakskonklusjon <- sakskonklusjon |>
        dplyr::select(-c(konklnr, konkl_typekode, sist_endret, endret_av)) |>
        dplyr::rename(sakskonkl_kjennelsekode = konkl_kjennelsekode, sakskonkl_analyttkode = analyttkode) |>
        arrange(aar, ansvarlig_seksjon, innsendelsenr, sakskonkl_analyttkode)


      sakskonklusjon <- aggregate(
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
