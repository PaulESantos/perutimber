
#-------------------------------------------------------#
# Function to check list of names input
#' @keywords internal
.names_check <- function(splist,
                         argument_name) {

  # Check if it is a character
  if (!is.character(splist) | !is.vector(splist)) {
    stop(paste0(argument_name,
                " should be a character vector, not '",
                paste(class(splist), collapse = " "), "'"),
         call. = FALSE)
  }
  enc_valid <- !validEnc(splist)

  # Check if it has invalid encoding
  if (any(enc_valid)) {
    stop(paste(argument_name,
               "should include only valid characters,",
               "please check the name(s) at position(s):",
               paste(which(enc_valid), collapse = ", ")),
         call. = FALSE)
  }
}


#-------------------------------------------------------#
# Check if names are binomial
#' @keywords internal
.check_binomial <- function(splist_class, splist) {

  missing_bino <- which(apply(splist_class[, 2:3, drop = FALSE],
                              1,
                              function(x) {any(is.na(x))}))
  if (length(missing_bino) > 0) {
    stop(paste0("splist should include only binomial names,",
                " please check the following names: ",
                paste(paste0("'", splist[missing_bino], "'"), collapse = ", ")),
         call. = FALSE)

  }
}
#-------------------------------------------------------#
# Make names standard
#' @keywords internal
.names_standardize <- function(splist) {
  fixed1 <- toupper(splist) # all up
  fixed2 <- gsub("CF\\.", "", fixed1)
  fixed3 <- gsub("AFF\\.", "", fixed2)
  fixed4 <- trimws(fixed3) # remove trailing and leading space
  fixed5 <- gsub("_", " ", fixed4) # change names separated by _ to space

  # Hybrids
  fixed6 <- gsub("(^X )|( X$)|( X )", " ", fixed5)
  hybrids <- fixed5 == fixed6
  if (!all(hybrids)) {
    sp_hybrids <- splist[!hybrids]
    warning(paste("The 'x' sign indicating hybrids have been removed in the",
                  "following names before search:",
                  paste(paste0("'", sp_hybrids, "'"), collapse = ", ")),
            immediate. = TRUE, call. = FALSE)
  }
  # Merge multiple spaces
  fixed7 <- gsub("(?<=[\\s])\\s*|^\\s+|\\s+$", "", fixed6, perl = TRUE)
  return(fixed7)
}

#-------------------------------------------------------#
# Function to match the closest fuzzy name
#' @keywords internal
.agrep_whole <- function(x, y, max_distance) {
  .adist_candidates(x, y, max_distance)$index
}

#-------------------------------------------------------#
# Compute generalized Levenshtein distance once and return
# matching indices and their exact edit distances
#' @keywords internal
.adist_candidates <- function(x, y, max_distance) {
  if (length(y) == 0L || is.na(x) || max_distance < 0) {
    return(list(index = integer(0), distance = numeric(0)))
  }
  dist_limit <- max_distance
  if (dist_limit < 1 && dist_limit > 0) {
    dist_limit <- ceiling(nchar(x) * dist_limit)
  }
  d <- as.numeric(utils::adist(x, y))
  idx <- which(!is.na(d) & d <= dist_limit)
  list(index = idx, distance = d[idx])
}

#-------------------------------------------------------#
# Build canonical composite key (inspired by wcvpmatch)
#' @keywords internal
.make_taxon_key <- function(...) {
  parts <- list(...)
  parts <- lapply(parts, function(v) {
    v <- as.character(v)
    v[is.na(v)] <- ""
    v
  })
  do.call(paste, c(parts, list(sep = "\r")))
}

#-------------------------------------------------------#
# Cached in-memory index for perutimber reference tables.
# Tied to table dimensions/content hash-free identity checks
# to avoid stale indexes if data is modified.
.pt_cache <- new.env(parent = emptyenv())

#' @keywords internal
.get_pt_index <- function() {
  sps_class <- perutimber::perutimber_sps_class
  tab_pt <- perutimber::tab_perutimber
  cached <- .pt_cache[["index"]]

  if (!is.null(cached) &&
      identical(cached$sps_dim, dim(sps_class)) &&
      identical(cached$tab_dim, dim(tab_pt)) &&
      identical(cached$sps_id, sps_class[, "id"])) {
    return(cached)
  }

  n_rows <- nrow(sps_class)
  row_ids <- seq_len(n_rows)
  genus_vec <- sps_class[, 2]
  epithet_vec <- sps_class[, 3]
  subsp_vec <- sps_class[, 5]
  var_vec <- sps_class[, 6]
  subvar_vec <- sps_class[, 7]
  forma_vec <- sps_class[, 8]
  subforma_vec <- sps_class[, 9]

  genus_index <- split(row_ids, genus_vec)
  genus_names <- names(genus_index)

  binomial_ref <- paste(genus_vec, epithet_vec)
  binomial_key <- .make_taxon_key(genus_vec, epithet_vec)
  binomial_index <- split(row_ids, binomial_key)

  full_infra_key <- .make_taxon_key(
    genus_vec, epithet_vec, subsp_vec, var_vec, subvar_vec, forma_vec, subforma_vec
  )
  infra_index <- split(row_ids, full_infra_key)

  status_vec <- tab_pt$taxonomic_status
  status_rank <- ifelse(
    status_vec == "Accepted", 2L,
    ifelse(status_vec == "Synonym", 1L, 0L)
  )
  status_rank[is.na(status_rank)] <- 0L

  idx <- list(
    sps_dim = dim(sps_class),
    tab_dim = dim(tab_pt),
    sps_id = sps_class[, "id"],
    n_rows = n_rows,
    n_class = ncol(sps_class),
    genus_vec = genus_vec,
    epithet_vec = epithet_vec,
    genus_index = genus_index,
    genus_names = genus_names,
    binomial_ref = binomial_ref,
    binomial_index = binomial_index,
    infra_index = infra_index,
    status_vec = status_vec,
    status_rank = status_rank
  )
  .pt_cache[["index"]] <- idx
  idx
}

