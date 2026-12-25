#-------------------------------------------------------#
# Function to wrap .genus_search for multiple genus names
#' @keywords internal
.genus_search_multiple <- function(gen_pos) {
  if (all(is.na(gen_pos))) {
    return(list(NA_integer_))
  }
  idx <- .get_pt_index()
  gen_pos_mult <- lapply(gen_pos, .genus_search)
  names(gen_pos_mult) <- idx$genus_names[gen_pos]
  gen_pos_mult
}

#-------------------------------------------------------#
# Transform genus index positions into actual row indices
# Uses hash-backed genus_index so non-contiguous genera
# (e.g. Virola split across Myristicaceae & Violaceae)
# are always returned completely.
#' @keywords internal
.genus_search <- function(group_pos) {
  if (length(group_pos) == 0L || all(is.na(group_pos))) {
    return(NA_integer_)
  }
  idx <- .get_pt_index()
  valid <- group_pos[!is.na(group_pos)]
  if (length(valid) == 0L) {
    return(NA_integer_)
  }
  matched_rows <- unlist(idx$genus_index[valid], use.names = FALSE)
  if (length(matched_rows) == 0L) {
    return(NA_integer_)
  }
  sort(unique(as.integer(matched_rows)))
}
