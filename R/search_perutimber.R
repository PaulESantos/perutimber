#' Search species names in the Catalogue of the timber forest species of the
#' Amazon and the Peruvian Yunga
#'
#' @description
#' Checks whether each name in a character vector is present in the
#' "Catalogue of the timber forest species of the Amazon and the Peruvian Yunga".
#' Matching is performed via a staged pipeline (exact standardized match first,
#' followed by optional fuzzy matching).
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
#' @return A character vector of the same length as `splist` with three
#'   possible values:
#'   - `"Present"`: exact standardized match found in the catalogue
#'     (case-insensitive; ignores extra whitespace, `cf.`, `aff.`, and `_`).
#'   - `"P_updated_name"`: fuzzy or approximate match found within
#'     `max_distance`.
#'   - `""`: no match found in the catalogue.
#'
#' @export
#'
#' @examples
#' # Search for multiple species in a vector
#' splist <- c("Euterpe precatoria var. precatorio",
#'             "Welfia alfredi",
#'             "Hibiscus abelmoschus var. betulifolius")
#' search_perutimber(splist)
#'
#' # Search for multiple species in a data.frame
#' df_splist <- data.frame(splist = splist)
#' df_splist$perutimber <- search_perutimber(df_splist$splist)
#'
search_perutimber <- function(splist, max_distance = 0.2) {
  if (length(splist) == 0L) {
    return(character(0))
  }
  result <- search_pt(splist = splist, max_distance = max_distance, show_correct = TRUE)
  if (is.null(result)) {
    return(rep("", length(splist)))
  }

  match_type <- attr(result, "match_type")
  has_match <- !is.na(result$accepted_name)
  is_exact <- !is.na(match_type) & match_type == "exact"

  output_result <- character(length(splist))
  output_result[has_match & is_exact] <- "Present"
  output_result[has_match & !is_exact] <- "P_updated_name"
  output_result[!has_match] <- ""
  return(output_result)
}


