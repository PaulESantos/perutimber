#-------------------------------------------------------#
# Function to search species names,
# based on group (genus, family, order)
# Computes adist() only once per query.
#' @keywords internal
.group_ind <- function(group_name,
                       group_ref,
                       max_distance,
                       only_one = TRUE,
                       closest = FALSE) {
  if (is.na(group_name) || length(group_ref) == 0L) {
    return(NA_integer_)
  }
  # Exact match first
  group_pos <- which(group_ref == group_name)
  if (length(group_pos) > 0L) {
    return(if (only_one) group_pos[1L] else group_pos)
  }
  # Fuzzy match if allowed
  if (max_distance <= 0) {
    return(NA_integer_)
  }
  cand <- .adist_candidates(group_name, group_ref, max_distance = max_distance)
  if (length(cand$index) == 0L) {
    return(NA_integer_)
  }
  group_pos <- cand$index
  dists <- cand$distance

  if (closest || (length(group_pos) > 1L && only_one)) {
    min_d <- min(dists)
    which_closest <- which(dists == min_d)
    group_pos <- group_pos[which_closest]
  }
  if (length(group_pos) > 1L && only_one) {
    group_pos <- group_pos[1L]
  }
  return(group_pos)
}
