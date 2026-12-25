#' @title Get perutimber data
#'
#' @description
#' Matches a vector of plant names against the "Catalogue of the timber forest
#' species of the Amazon and the Peruvian Yunga" and returns the corresponding
#' catalog information for every matched taxon. If a submitted name is valid,
#' `accepted_name` matches it directly; otherwise, `accepted_name` returns the
#' closest accepted name within `max_distance`.
#'
#' @param splist A character vector specifying the input taxa. Each element
#'   should include a genus and specific epithet and, optionally, an
#'   infraspecific rank, infraspecific epithet, and author name.
#'   Only valid characters are allowed (see \code{\link[base:validEnc]{base::validEnc}}).
#'
#' @param max_distance Maximum generalized Levenshtein distance allowed when
#'   comparing a submitted name with the closest reference name in the
#'   catalogue. It can be expressed as an integer (number of insertions,
#'   deletions, or substitutions) or as a fraction of the binomial name length.
#'   For example, for a name of length 10, `max_distance = 0.1` allows one
#'   change, while `max_distance = 2` allows two changes.
#'
#' @return A `data.frame` containing the matched species and catalog metadata
#'   with columns: `names_submitted`, `accepted_name`, `accepted_name_author`,
#'   `accepted_family`, `common_name`, `accepted_name_rank`, `habit`,
#'   `plant_height_m`, `regions`, `elevation_m`, and `uses`.
#'   Returns an empty `data.frame` with the same columns if no matches are
#'   found or `splist` is empty.
#'
#' @export
#'
#' @examples
#' splist <- c("Euterpe precatoria var. precatorio",
#'             "Welfia alfredi",
#'             "Hibiscus abelmoschus var. betulifolius")
#' get_perutimber_data(splist)
#'
get_perutimber_data <- function(splist, max_distance = 0.2) {
  out_cols <- c(
    "accepted_name", "accepted_name_author", "accepted_family",
    "common_name", "accepted_name_rank", "habit",
    "plant_height_m", "regions", "elevation_m", "uses"
  )
  empty_df <- function() {
    df <- data.frame(names_submitted = character(0), stringsAsFactors = FALSE)
    for (col in out_cols) df[[col]] <- character(0)
    df
  }

  if (length(splist) == 0L) {
    return(empty_df())
  }
  sps_result <- search_pt(splist = splist, max_distance = max_distance)
  if (is.null(sps_result)) {
    return(empty_df())
  }

  keep <- !is.na(sps_result$accepted_name)
  if (!any(keep)) {
    return(empty_df())
  }

  submitted_names <- sps_result$name_submitted[keep]
  names_accepted <- sps_result$accepted_name[keep]

  # Vectorized lookup; safely handles duplicated or missing entries in perutimber_data
  pt_data <- perutimber::perutimber_data
  pos <- match(names_accepted, pt_data$accepted_name)
  matched_data <- pt_data[pos, out_cols, drop = FALSE]
  matched_data$accepted_name[is.na(pos)] <- names_accepted[is.na(pos)]

  result <- cbind(
    data.frame(names_submitted = submitted_names, stringsAsFactors = FALSE),
    as.data.frame(matched_data, stringsAsFactors = FALSE)
  )
  rownames(result) <- NULL
  return(result)
}
