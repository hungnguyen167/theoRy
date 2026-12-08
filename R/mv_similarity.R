# Exact pairwise structural similarity (spec 4.1-4.2), vectorised over a
# claim-indicator matrix. Internal; small N only in Phase 2.

# Claims: "v present at time t" (one column per node and observed time),
# "e causal", "e non-causal". Unknown edges make no claim.
.claim_matrix <- function(mv) {
  N <- length(mv$model_ids)
  cols <- list()
  for (j in seq_along(mv$nodes)) {
    tm <- mv$timing[, j]
    for (t in sort(unique(tm[mv$present[, j]]))) {
      cols[[length(cols) + 1L]] <- as.numeric(mv$present[, j] & !is.na(tm) & tm == t)
    }
  }
  st <- mv$status
  for (k in seq_len(ncol(st))) {
    cols[[length(cols) + 1L]] <- as.numeric(!is.na(st[, k]) & st[, k] == 1L)
    cols[[length(cols) + 1L]] <- as.numeric(!is.na(st[, k]) & st[, k] == 2L)
  }
  if (!length(cols)) return(matrix(0, N, 0L))
  do.call(cbind, cols)
}

#' N x N similarity matrix (diagonal 1)
#' @noRd
similarity_matrix <- function(mv) {
  ids <- mv$model_ids
  K <- .claim_matrix(mv)
  shared <- tcrossprod(K)
  sz <- rowSums(K)
  uni <- outer(sz, sz, "+") - shared
  A <- matrix(as.numeric(!is.na(mv$status)), nrow = nrow(mv$status))
  U <- matrix(as.numeric(!is.na(mv$status) & mv$status == 0L), nrow = nrow(mv$status))
  dm <- tcrossprod(U, 1 - A)
  den <- uni + dm + t(dm)
  S <- ifelse(den == 0, 1, shared / den)
  dimnames(S) <- list(ids, ids)
  S
}

#' Sum of similarity over ordered distinct pairs
#' @noRd
similarity_sum <- function(mv) {
  S <- similarity_matrix(mv)
  sum(S) - sum(diag(S))
}
