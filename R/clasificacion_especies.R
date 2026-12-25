
#------------------------------------------------
# Function wrap of .classify_algo for multiple species
#' @keywords internal

.splist_classify <- function(x) {
  col_names <- c(
    "Species",
    "Genus",
    "Epithet",
    "Author",
    "Subspecies",
    "Variety",
    "Subvariety",
    "Forma",
    "Subforma"
  )
  if (length(x) == 0L) {
    return(matrix(character(0), nrow = 0L, ncol = length(col_names),
                  dimnames = list(NULL, col_names)))
  }
  # Infrataxa identifiers
  infrasp <- c("subsp.", "ssp.", "var.", "subvar.",
               "forma", "f.", "subf.")
  Infrasp_cat <- toupper(infrasp)
  # Regular expression to make sure, infra code is between names
  Infrasp_cat_reg <- paste("[[:alpha:]]",
                           gsub("\\.",
                                "\\\\.",
                                Infrasp_cat),
                           "[[:alpha:]]")
  # Split names
  x_split <- strsplit(x, " ")

  # Aply the algorithm
  result <- lapply(x_split,
                   .classify_algo,
                   Infrasp_cat_reg)

  # Combine result list into a matrix
  result <- do.call(rbind, result)
  result <- cbind(x, result)

  # Combine categories and remove
  result[, 5] <- paste0(result[, 5], result[, 6])
  result[, 9] <- paste0(result[, 9], result[, 10])
  result <- result[, -c(6, 10), drop = FALSE]

  # Give the colnames of the matrix
  colnames(result) <- c(
    "Species",
    "Genus",
    "Epithet",
    "Author",
    "Subspecies",
    "Variety",
    "Subvariety",
    "Forma",
    "Subforma"
  )
  return(result)
}

#------------------------------------------------
# The algorithm for one name
#' @keywords internal
.classify_algo <- function(x_split_i,
                           Infrasp_cat_reg) {

  # Base output
  output <- character(10)

  # Count the number of names
  n <- length(x_split_i)

  # Genus and epithet
  output[1:2] <- x_split_i[1:2]


  # Check for infrataxa
  if (n > 2) {
    # Connect previous and next name to check for infras without vector recycling
    x_split_i_paste <- x_split_i
    prev_char <- substr(x_split_i[1:(n - 1)], 1, 1)
    next_char <- c(substr(x_split_i[3:n], 1, 1), "")
    x_split_i_paste[2:n] <- paste(prev_char, x_split_i[2:n], next_char)

    infra_check <- vapply(
      Infrasp_cat_reg,
      function(pat, y) regexpr(pat, y) == 1L,
      logical(n),
      y = x_split_i_paste
    )
    if (!is.matrix(infra_check)) {
      infra_check <- matrix(infra_check, nrow = n)
    }
    infra_id <- rowSums(infra_check) > 0L

    # if there is none get only the author name
    if (!any(infra_id)) {
      output[3] <- paste(x_split_i[3:n],
                         collapse = " ")
    } else {
      # If it has infra categories, get them
      pos <- which(infra_id)
      last_pos_1 <- 0L
      for (i in seq_along(pos)) {
        pos_1 <- pos[i] + 1L
        if (pos_1 <= n) {
          pos_out <- which(infra_check[pos[i], ])[1L] + 3L
          output[pos_out] <- x_split_i[pos_1]
          last_pos_1 <- pos_1
        }
      }
      if (last_pos_1 > 0L && n > last_pos_1) {
        # get the author after last infrataxon
        output[3] <- paste(x_split_i[(last_pos_1 + 1L):n],
                           collapse = " ")
      }
      if (pos[1L] > 3L) {
        # Author names before infras
        output[3] <- paste(x_split_i[3L:(pos[1L] - 1L)],
                           collapse = " ")
      }
    }
  }
  return(output)
}
