#' Search plant names according to the Catalogue of the timber forest species of
#' the Amazon and the Peruvian Yunga
#'
#' @description
#' Reconciles plant taxon names against the "Catalogue of the timber forest
#' species of the Amazon and the Peruvian Yunga" using a staged exact,
#' grammatical, and fuzzy matching pipeline.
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
#' @param show_correct Logical. If `TRUE`, adds a logical `Correct` column
#'   indicating whether the submitted name had an exact match
#'   (`match_type == "exact"`).
#'
#' @param genus_fuzzy Logical. If `TRUE`, allows fuzzy matching of genus names
#'   and global fuzzy fallback when no match is found within exact genus
#'   candidates. Defaults to `FALSE`.
#'
#' @param grammar_check Logical. If `TRUE`, tests common Latin orthographic
#'   variants (e.g. `-i`/`-ii`/`-ei`, `-ae`/`-iae`, `-ifolia`/`-iifolia`)
#'   before falling back to fuzzy matching. Defaults to `FALSE`.
#'
#' @param progress_bar Logical. If `TRUE`, displays a text progress bar for
#'   queries that are not resolved in the vectorized exact-match stage.
#'   Defaults to `FALSE`.
#'
#' @details
#' Duplicate standardized inputs are deduplicated internally and mapped back to
#' the original input order. The algorithm applies three stages:
#' 1. Vectorized exact matching on normalized binomial/infraspecific keys.
#' 2. Genus resolution (exact or fuzzy when `genus_fuzzy = TRUE`), resolving
#'    ties by preferring genera that contain the exact specific epithet.
#' 3. Within-genus matching (direct epithet, optional grammar variants, and
#'    single-pass Levenshtein fuzzy matching).
#'
#' The returned `data.frame` includes auditable attributes:
#' - `match.names`: logical `data.frame` of matched taxonomic components.
#' - `match_type`: character vector (`"exact"`, `"fuzzy_genus_exact_epithet"`,
#'   `"grammar"`, `"fuzzy"`, or `NA`).
#' - `match_distance`: numeric vector of edit distances.
#' - `matched_mult`: submitted names with multiple tied matches (when present).
#'
#' @return A `data.frame` containing `name_submitted` and matched columns from
#'   \code{\link[perutimber:tab_perutimber]{perutimber::tab_perutimber}}, or
#'   `NULL` when no matches are found or `splist` is empty.
#'
#' @references Vásquez Martínez and Rojas Gonzáles (2022) titled "Catálogo de las
#'   especies forestales maderables de la Amazonía y la Yunga Peruana" in Revista
#'   Forestal del Perú 37(3, Número Especial): 5-138.
#'   https://revistas.lamolina.edu.pe/index.php/rfp/article/view/1956.
#'
#' @keywords internal
search_pt <- function(splist,
                        max_distance = 0.2,
                        show_correct = FALSE,
                        genus_fuzzy = FALSE,
                        grammar_check = FALSE,
                        progress_bar = FALSE) {
  #hasData() # Check if LCVP is installed
  # Defensive function here, check for user input errors
  if (is.factor(splist)) {
    splist <- as.character(splist)
  }
  .names_check(splist, "splist")

  if (length(splist) == 0L) {
    return(NULL)
  }

  # Fix species name
  splist_std <- .names_standardize(splist)

  # Classify splist
  splist_class <- .splist_classify(splist_std)

  # Check binomial
  .check_binomial(splist_class, splist)

  # Now match (staged, deduplicated, typed output)
  matching <- .match_algorithm(splist_class,
                               max_distance,
                               progress_bar = progress_bar,
                               genus_fuzzy = genus_fuzzy,
                               grammar_check = grammar_check)

  # Elaborate the return object
  ## Return NULL if it did not find anything
  if (all(is.na(matching$matched_id))) {
    result_final <- NULL
  } else {
    homonyms <- matching$homonyms
    homonyms[is.na(homonyms)] <- FALSE

    comb_match <- as.data.frame(matching$match_flags)
    names_col <- colnames(perutimber::perutimber_sps_class)[
      -c(1, ncol(perutimber::perutimber_sps_class))
    ]
    colnames(comb_match) <- paste(names_col, "match", sep = "_")

    result_final <- data.frame(
      "name_submitted" = splist,
      perutimber::tab_perutimber[matching$matched_id, , drop = FALSE],
      stringsAsFactors = FALSE
    )

    # Add whether the searched name matched each class and auditable match metadata
    attributes(result_final)$match.names <- comb_match
    attributes(result_final)$match_type <- matching$match_type
    attributes(result_final)$match_distance <- matching$match_distance
    rownames(result_final) <- NULL

    # Warning more than one match
    if (any(homonyms)) {
      warning(
        paste0(
          "More than one name was matched for some species. ",
          "Only the first 'Accepted' (if present) name was returned. ",
          "Consider using the function fuzzy_search ",
          "to return all names for these species:\n",
          paste(result_final[homonyms, 1], collapse = ", ")
        ),
        call. = FALSE
      )
      attributes(result_final)$matched_mult <- result_final[homonyms, 1]
    }
  }

  # If no match, give a warning
  if (is.null(result_final)) {
    warning(paste0("No match found for the species list provided.",
                   " Try increasing the 'max_distance' argument."))
  } else {
    if (show_correct) {
      result_final$Correct <- !is.na(matching$match_type) &
        matching$match_type == "exact"
    }
  }
  return(result_final)
}
