#' The staged matching algorithm (inspired by wcvpmatch)
#' @keywords internal
.match_algorithm <- function(splist_class,
                             max_distance,
                             progress_bar = FALSE,
                             keep_closest = TRUE,
                             genus_fuzzy = TRUE,
                             grammar_check = FALSE) {
  n_input <- nrow(splist_class)
  idx <- .get_pt_index()
  sps_class <- perutimber::perutimber_sps_class
  n_class <- idx$n_class
  n_flag_cols <- n_class - 2L # Genus..Subforma (excludes Species and id)

  if (n_input == 0L) {
    return(list(
      matched_id = integer(0),
      match_flags = matrix(logical(0), nrow = 0L, ncol = n_flag_cols),
      homonyms = logical(0),
      match_type = character(0),
      match_distance = numeric(0)
    ))
  }

  # Deduplicate identical parsed queries for speed (wcvpmatch allow_duplicates pattern)
  dedup_keys <- .make_taxon_key(
    splist_class[, 2], splist_class[, 3], splist_class[, 4],
    splist_class[, 5], splist_class[, 6], splist_class[, 7],
    splist_class[, 8], splist_class[, 9]
  )
  unique_pos <- !duplicated(dedup_keys)
  u_class <- splist_class[unique_pos, , drop = FALSE]
  map_back <- match(dedup_keys, dedup_keys[unique_pos])
  n_u <- nrow(u_class)

  matched_id <- rep(NA_integer_, n_u)
  match_flags <- matrix(NA, nrow = n_u, ncol = n_flag_cols)
  homonyms <- rep(FALSE, n_u)
  match_type <- rep(NA_character_, n_u)
  match_distance <- rep(NA_real_, n_u)

  # Identify non-defined epithets ("sp.", "spec.", "agg.")
  check_non_defined <- u_class[, 3] %in% c("SP", "SP.", "SPEC.", "AGG.")

  #-------------------------------------------------------#
  # Stage 1: Vectorized direct match (binomial & infra)
  #-------------------------------------------------------#
  active_idx <- which(!check_non_defined)
  if (length(active_idx) > 0L) {
    q_bino_key <- .make_taxon_key(u_class[active_idx, 2], u_class[active_idx, 3])
    bino_hits <- idx$binomial_index[q_bino_key]
    hit_pos <- which(lengths(bino_hits) > 0L)

    for (h in hit_pos) {
      i <- active_idx[h]
      cand_rows <- bino_hits[[h]]
      chosen <- .pick_best_candidate(u_class[i, ], cand_rows, sps_class, idx)
      matched_id[i] <- chosen$id
      match_flags[i, ] <- chosen$flags
      homonyms[i] <- chosen$homonyms
      match_type[i] <- "exact"
      match_distance[i] <- 0
    }
  }

  #-------------------------------------------------------#
  # Stage 2 & 3: Staged resolution for remaining queries
  #-------------------------------------------------------#
  remaining <- which(is.na(matched_id) & !check_non_defined)

  if (length(remaining) > 0L && progress_bar) {
    pb <- utils::txtProgressBar(min = 0, max = length(remaining), style = 3)
  }

  for (step in seq_along(remaining)) {
    i <- remaining[step]
    splist_class_i <- u_class[i, ]
    max_distance_genus <- if (isTRUE(genus_fuzzy)) max_distance else 0

    # Resolve genus (exact or fuzzy with species-supported tie breaking)
    pos_genus_pre <- .group_ind(
      group_name = splist_class_i[2],
      group_ref = idx$genus_names,
      max_distance = max_distance_genus,
      only_one = FALSE,
      closest = TRUE
    )
    pos_genus <- .genus_search(pos_genus_pre)

    # Tie-breaker inspired by wcvp_fuzzy_match_genus:
    # if fuzzy genus returned multiple genera, prefer those containing the exact epithet
    if (length(pos_genus_pre) > 1L && !any(is.na(pos_genus))) {
      ep_match_rows <- pos_genus[idx$epithet_vec[pos_genus] == splist_class_i[3]]
      if (length(ep_match_rows) > 0L) {
        pos_genus <- ep_match_rows
      }
    }

    if (!any(is.na(pos_genus))) {
      # 3a. Direct epithet match within candidate genus (handles fuzzy-genus + exact-epithet)
      em <- .direct_match_within_rows(splist_class_i, pos_genus, sps_class, idx)
      if (!is.na(em$id)) {
        matched_id[i] <- em$id
        match_flags[i, ] <- em$flags
        homonyms[i] <- em$homonyms
        match_type[i] <- if (identical(splist_class_i[2], idx$genus_vec[em$id])) "exact" else "fuzzy_genus_exact_epithet"
        match_distance[i] <- as.numeric(utils::adist(
          paste(splist_class_i[2], splist_class_i[3]),
          idx$binomial_ref[em$id]
        ))
      }

      # 3b. Common botanical grammar / suffix variants
      if (is.na(matched_id[i]) && isTRUE(grammar_check)) {
        epis <- .sub_common(splist_class_i[3])
        if (length(epis) > 0L) {
          gram_hits <- integer(0)
          gram_flags <- list()
          gram_homs <- logical(0)
          for (k in seq_along(epis)) {
            q_gram <- splist_class_i
            q_gram[3] <- epis[k]
            gm <- .direct_match_within_rows(q_gram, pos_genus, sps_class, idx)
            if (!is.na(gm$id)) {
              gram_hits <- c(gram_hits, gm$id)
              gram_flags[[length(gram_flags) + 1L]] <- gm$flags
              gram_homs <- c(gram_homs, gm$homonyms)
            }
          }
          if (length(gram_hits) > 0L) {
            # Keep unique candidate IDs and resolve deterministically
            uniq_h <- !duplicated(gram_hits)
            gram_hits <- gram_hits[uniq_h]
            gram_flags <- gram_flags[uniq_h]
            gram_homs <- gram_homs[uniq_h]
            ord <- order(-idx$status_rank[gram_hits], gram_hits)
            best_pos <- ord[1L]
            matched_id[i] <- gram_hits[best_pos]
            match_flags[i, ] <- gram_flags[[best_pos]]
            homonyms[i] <- gram_homs[best_pos] || length(gram_hits) > 1L
            match_type[i] <- "grammar"
            match_distance[i] <- as.numeric(utils::adist(
              paste(splist_class_i[2], splist_class_i[3]),
              idx$binomial_ref[matched_id[i]]
            ))
          }
        }
      }

      # 3c. Fuzzy match within candidate genus (or global if genus_fuzzy = TRUE)
      if (is.na(matched_id[i]) && max_distance > 0) {
        fm <- .fuzzy_match_core(
          splist_class_i = splist_class_i,
          pos_genus = pos_genus,
          max_distance = max_distance,
          keep_closest = keep_closest,
          allow_global_fallback = isTRUE(genus_fuzzy),
          max_distance_global = max_distance_genus,
          idx = idx,
          sps_class = sps_class
        )
        if (!is.na(fm$id)) {
          matched_id[i] <- fm$id
          match_flags[i, ] <- fm$flags
          homonyms[i] <- fm$homonyms
          match_type[i] <- "fuzzy"
          match_distance[i] <- fm$distance
        }
      }
    } else if (isTRUE(genus_fuzzy) && max_distance > 0) {
      # Global fuzzy fallback when genus was not found at all and genus_fuzzy = TRUE
      fm <- .fuzzy_match_core(
        splist_class_i = splist_class_i,
        pos_genus = NULL,
        max_distance = max_distance,
        keep_closest = keep_closest,
        allow_global_fallback = TRUE,
        max_distance_global = max_distance_genus,
        idx = idx,
        sps_class = sps_class
      )
      if (!is.na(fm$id)) {
        matched_id[i] <- fm$id
        match_flags[i, ] <- fm$flags
        homonyms[i] <- fm$homonyms
        match_type[i] <- "fuzzy"
        match_distance[i] <- fm$distance
      }
    }

    if (progress_bar) {
      utils::setTxtProgressBar(pb, step)
    }
  }

  if (length(remaining) > 0L && progress_bar) {
    close(pb)
  }

  # Expand deduplicated results back to original input rows
  list(
    matched_id = matched_id[map_back],
    match_flags = match_flags[map_back, , drop = FALSE],
    homonyms = homonyms[map_back],
    match_type = match_type[map_back],
    match_distance = match_distance[map_back]
  )
}

#-------------------------------------------------------#
# Choose the best candidate among matched row indices
# Resolves ties by: subcategory match count -> Accepted status -> first ID
#' @keywords internal
.pick_best_candidate <- function(splist_class_i, cand_rows, sps_class, idx) {
  n_class <- idx$n_class
  ref_cols <- sps_class[cand_rows, -n_class, drop = FALSE]
  eq_mat <- sweep(ref_cols, 2L, splist_class_i, FUN = "==")
  eq_mat[is.na(eq_mat)] <- FALSE

  homonyms <- FALSE
  if (length(cand_rows) > 1L) {
    scores <- rowSums(eq_mat)
    best_score <- max(scores)
    keep <- which(scores == best_score)
    if (length(keep) > 1L) {
      homonyms <- TRUE
      s_rank <- idx$status_rank[cand_rows[keep]]
      best_rank <- max(s_rank)
      keep <- keep[s_rank == best_rank][1L]
    }
    cand_rows <- cand_rows[keep]
    eq_mat <- eq_mat[keep, , drop = FALSE]
  }

  list(
    id = as.integer(cand_rows[1L]),
    flags = as.logical(eq_mat[1L, -1L]),
    homonyms = homonyms
  )
}

#-------------------------------------------------------#
# Direct epithet match restricted to candidate row indices
#' @keywords internal
.direct_match_within_rows <- function(splist_class_i, cand_rows, sps_class, idx) {
  hits <- cand_rows[idx$epithet_vec[cand_rows] == splist_class_i[3]]
  if (length(hits) == 0L) {
    return(list(id = NA_integer_, flags = rep(NA, idx$n_class - 2L), homonyms = FALSE))
  }
  .pick_best_candidate(splist_class_i, hits, sps_class, idx)
}

#-------------------------------------------------------#
# Legacy internal wrapper for direct matching
#' @keywords internal
.exact_match <- function(splist_class_i,
                         pos_genus,
                         n_class,
                         fuzzy = FALSE) {
  idx <- .get_pt_index()
  sps_class <- perutimber::perutimber_sps_class
  if (length(pos_genus) == 0L || all(is.na(pos_genus))) {
    return(rep(NA, n_class + 1L))
  }
  cand_rows <- as.integer(pos_genus)
  res <- if (isTRUE(fuzzy)) {
    .pick_best_candidate(splist_class_i, cand_rows, sps_class, idx)
  } else {
    .direct_match_within_rows(splist_class_i, cand_rows, sps_class, idx)
  }
  if (is.na(res$id)) {
    return(rep(NA, n_class + 1L))
  }
  species_eq <- identical(sps_class[res$id, 1], splist_class_i[1])
  c(as.character(res$id), species_eq, res$flags, res$homonyms)
}

#-------------------------------------------------------#
# Core fuzzy matching (single adist pass, typed return)
#' @keywords internal
.fuzzy_match_core <- function(splist_class_i,
                              pos_genus = NULL,
                              max_distance,
                              keep_closest = TRUE,
                              allow_global_fallback = FALSE,
                              max_distance_global = max_distance,
                              idx = .get_pt_index(),
                              sps_class = perutimber::perutimber_sps_class) {
  name1 <- paste(splist_class_i[2], splist_class_i[3])
  empty_res <- list(
    id = NA_integer_,
    all_ids = integer(0),
    flags = rep(NA, idx$n_class - 2L),
    homonyms = FALSE,
    distance = NA_real_
  )

  cand_rows <- integer(0)
  cand_dists <- numeric(0)

  if (!is.null(pos_genus) && length(pos_genus) > 0L && !all(is.na(pos_genus))) {
    rows_pool <- as.integer(pos_genus)
    ad <- .adist_candidates(name1, idx$binomial_ref[rows_pool], max_distance = max_distance)
    if (length(ad$index) > 0L) {
      cand_rows <- rows_pool[ad$index]
      cand_dists <- ad$distance
    }
  }

  # Global fallback only when explicitly allowed (genus_fuzzy = TRUE)
  if (length(cand_rows) == 0L && isTRUE(allow_global_fallback) && max_distance_global > 0) {
    ad <- .adist_candidates(name1, idx$binomial_ref, max_distance = max_distance_global)
    if (length(ad$index) > 0L) {
      cand_rows <- ad$index
      cand_dists <- ad$distance
    }
  }

  if (length(cand_rows) == 0L) {
    return(empty_res)
  }

  if (isTRUE(keep_closest)) {
    min_d <- min(cand_dists)
    best_mask <- cand_dists == min_d
    cand_rows <- cand_rows[best_mask]
    cand_dists <- cand_dists[best_mask]
  }

  # Evaluate subcategory matches across all surviving fuzzy candidates at once
  n_class <- idx$n_class
  ref_cols <- sps_class[cand_rows, -n_class, drop = FALSE]
  eq_mat <- sweep(ref_cols, 2L, splist_class_i, FUN = "==")
  eq_mat[is.na(eq_mat)] <- FALSE
  rights <- rowSums(eq_mat)
  best_rights <- max(rights)
  best_idx <- which(rights == best_rights)

  homonyms <- FALSE
  if (length(best_idx) > 1L) {
    homonyms <- TRUE
    s_rank <- idx$status_rank[cand_rows[best_idx]]
    best_rank <- max(s_rank)
    chosen_local <- best_idx[s_rank == best_rank][1L]
  } else {
    chosen_local <- best_idx[1L]
  }

  chosen_id <- as.integer(cand_rows[chosen_local])
  list(
    id = chosen_id,
    all_ids = as.integer(cand_rows[best_idx]),
    flags = as.logical(eq_mat[chosen_local, -1L]),
    homonyms = homonyms,
    distance = as.numeric(cand_dists[chosen_local])
  )
}

#-------------------------------------------------------#
# Fuzzy matching wrapper (preserves return_all contract)
#' @keywords internal
.fuzzy_match <- function(splist_class_i,
                         pos_genus = NULL,
                         max_distance,
                         n_class,
                         return_all = FALSE,
                         keep_closest = TRUE,
                         max_distance2 = max_distance) {
  res <- .fuzzy_match_core(
    splist_class_i = splist_class_i,
    pos_genus = pos_genus,
    max_distance = max_distance,
    keep_closest = keep_closest,
    allow_global_fallback = max_distance2 > 0,
    max_distance_global = max_distance2
  )
  if (isTRUE(return_all)) {
    if (length(res$all_ids) == 0L) {
      return(integer(0))
    }
    return(res$all_ids)
  }
  if (is.na(res$id)) {
    return(rep(NA, n_class + 1L))
  }
  sps_class <- perutimber::perutimber_sps_class
  species_eq <- identical(sps_class[res$id, 1], splist_class_i[1])
  c(as.character(res$id), species_eq, res$flags, res$homonyms)
}
