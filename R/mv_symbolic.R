# Symbolic mode of the native engine (Phase 4). Internal.
#
# A symbolic multiverse is a product multiverse (blocks + status lists) whose
# members are never enumerated or sampled: class counts n_k (the number of
# models per profile class) are computed exactly by counting canonical models
# with multiplicities (src/mv_symbolic.cpp; method, proofs and benchmarks in
# docs/internal/0312-phase4-report.md). `compatibility()`, `profile_models()`
# (class table without per-model output) and `find_crux()` accept it. Counts
# are exact 128-bit integers in C++ (`n_exact` columns are decimal strings);
# the double columns are exact below 2^53.

# Engine of a symbolic multiverse (rebuilt after readRDS); baseline run included.
.sym_state <- function(mv) {
  st <- mv$cache
  ok <- is.environment(st) && !is.null(st$engine) &&
    tryCatch({ mvc_n_models_(st$engine); TRUE }, error = function(e) FALSE)
  if (!ok) {
    st <- new.env(parent = emptyenv())
    st$engine <- .sym_engine(mv)
  }
  if (is.null(st$run)) st$run <- mvs_run_(st$engine)
  st
}

.sym_engine <- function(mv) {
  reg <- .mvc_registry(mv)
  if (reg$V > 64) stop("at most 64 nodes are supported.", call. = FALSE)
  dg <- c(unknown = 0L, causal = 1L, `non-causal` = 2L)
  bd <- c(present = 0L, absent = 1L)
  mvs_new_(reg, as.integer(mv$blocks$present), as.integer(mv$blocks$time), nrow(mv$blocks$present),
           unname(dg[mv$edge_statuses]), unname(bd[mv$bidirected_statuses]))
}

# turn a product multiverse into a symbolic one
.mv_symbolic <- function(mv) {
  if (!identical(mv$kind, "product")) stop("mode = \"symbolic\" needs a product multiverse.", call. = FALSE)
  if (length(mv$excluded)) stop("exclusions are not supported in symbolic mode.", call. = FALSE)
  st <- new.env(parent = emptyenv())
  st$engine <- .sym_engine(mv)
  st$run <- mvs_run_(st$engine)
  mv$n_models <- st$run$n_models
  mv$n_models_exact <- st$run$n_models_exact
  mv[["mode"]] <- "symbolic"
  mv$cache <- st
  mv
}

.sym_check_mode <- function(mv, what) {
  if (identical(mv[["mode"]], "symbolic")) {
    stop(what, " is not available in symbolic mode.", call. = FALSE)
  }
  invisible(mv)
}

# profile_models(): class table with exact counts, no per-model output
.profile_models_symbolic <- function(mv) {
  st <- .sym_state(mv)
  engine <- st$engine
  ct <- .mvc_classes(engine, mv$nodes)
  ct[, n_exact := mvs_class_n_exact_(engine)[class + 1L]]
  cl <- ct[n > 0]
  cl[, engine_class := class]
  cl[, class_id := seq_len(.N)]
  setcolorder(cl, c("class_id", "engine_class", "n", "n_exact", "mas_id", "mas_key", "identified", "z_key"))
  cl[, class := NULL]
  ukeys <- unique(cl$mas_key)
  mid <- cl$mas_id[match(ukeys, cl$mas_key)]
  sets <- .mvc_mas(engine, mid)
  mas <- lapply(sets, function(ss) lapply(ss, function(s) mv$nodes[s]))
  names(mas) <- ukeys
  run <- mvs_run_(engine)
  list(models = NULL, mas = mas, classes = cl, class_of = NULL,
       n_auxiliary = NA_integer_,
       n_dagitty_calls = as.integer(run$n_mas_computations),
       n_cache_hits = as.integer(run$n_mas_cache_hits),
       engine = engine, stats = run, mode = "symbolic")
}

.compatibility_symbolic <- function(mv, metrics) {
  st <- .sym_state(mv)
  engine <- st$engine
  N <- as.numeric(mv$n_models)
  nd <- N * (N - 1)
  cc <- if (any(metrics != "similarity")) mvs_compat_(engine) else NULL
  rows <- lapply(metrics, function(m) {
    if (m == "similarity") {
      s <- as.numeric(.mvc_sim_sum(mv, engine, method = "closed"))
      return(data.table(metric = m, compatible_dyads = NA_real_, similarity_sum = s,
                        n_dyads = nd, rate = if (nd > 0) s / nd else NA_real_))
    }
    d <- if (m == "mas") cc$mas else cc$identified
    data.table(metric = m, compatible_dyads = d, similarity_sum = NA_real_,
               n_dyads = nd, rate = if (nd > 0) d / nd else NA_real_)
  })
  out <- .compat_exact_cols(rbindlist(rows), N)
  out[, method := "symbolic"]
  out
}

# Check of the relevance lemma by enumeration (docs/internal/0312-phase4-report.md, "Method").
# For every code of the closure of every block (all statuses, also those outside the user's
# status lists) of a product multiverse: class(m) == class(canon(m)) in the exact engine, the C++ canon
# equals an independent R implementation of the definition (on at most `n_ref` random codes per
# block), and the class computed by the symbolic recursion equals the exact engine's class.
# Returns the counts. Closure sizes must be small (3^m codes per block).
.sym_check_lemma <- function(mv, n_ref = 200L, max_closure = 3e5) {
  ex <- .mvc_new(mv, strategy = "hash")
  sy <- .sym_engine(mv)
  nodes <- mv$nodes
  X <- match(mv$exposure, nodes); Y <- match(mv$outcome, nodes)
  ed <- mv$edges
  es <- match(ed$source, nodes); et <- match(ed$target, nodes); edir <- ed$direction == "->"
  bl <- .mvc_blocks(ex)
  out <- list(n_codes = 0, n_class_mismatch = 0, n_canon_mismatch = 0, n_sym_mismatch = 0, n_ref = 0,
              n_not_idempotent = 0, n_changed = 0)
  ckey <- function(engine) {
    cl <- .mvc_classes(engine, nodes)
    paste(cl$mas_key, cl$identified, cl$z_key, sep = "\r")
  }
  for (b in seq_along(bl$size)) {
    sz <- bl$size[b]
    if (sz > max_closure) next
    codes <- seq_len(sz) - 1
    canon <- mvs_canon_codes_(ex, b, codes)
    cls_m <- .mvc_profile(ex, rep(b, length(codes)), codes)
    cls_c <- .mvc_profile(ex, rep(b, length(codes)), canon)
    kex <- ckey(ex)
    out$n_codes <- out$n_codes + length(codes)
    out$n_class_mismatch <- out$n_class_mismatch + sum(kex[cls_m + 1L] != kex[cls_c + 1L])
    out$n_not_idempotent <- out$n_not_idempotent + sum(mvs_canon_codes_(ex, b, canon) != canon)
    out$n_changed <- out$n_changed + sum(canon != codes)
    # the symbolic recursion (canonical vectors, memo) against the exact engine
    cls_s <- mvs_class_codes_(sy, b, codes)
    ksy <- ckey(sy)
    out$n_sym_mismatch <- out$n_sym_mismatch + sum(ksy[cls_s + 1L] != kex[cls_m + 1L])
    # independent R implementation of canon on a subset
    pick <- if (length(codes) > n_ref) sample(codes, n_ref) else codes
    for (cd in pick) {
      st <- mvc_decode_(ex, b, cd)                       # 0 unknown, 1 causal / present, 2 non-causal / absent, NA
      app <- !is.na(st)
      A <- c(X, Y)
      repeat {
        add <- which(app & edir & st != 2L & et %in% A & !(es %in% A))
        if (!length(add)) break
        A <- union(A, es[add])
      }
      # static set S: every applicable edge except the time-ineligible free directed ones
      tm <- mv$blocks$time[b, ]
      inS <- app & (ed$fixed | !edir | (tm[es] < tm[et]))
      Z <- setdiff(which(as.logical(mv$blocks$present[b, ])), c(X, Y))
      # components of the bidirected edges of S on Z (naive closure)
      comp <- as.list(Z); names(comp) <- Z
      for (i in which(inS & !edir & es %in% Z & et %in% Z)) {
        u <- union(comp[[as.character(es[i])]], comp[[as.character(et[i])]])
        for (v in u) comp[[as.character(v)]] <- u
      }
      hx <- unique(c(et[inS & edir & es == X], et[inS & !edir & es == X], es[inS & !edir & et == X]))
      hy <- unique(c(et[inS & edir & es == Y], et[inS & !edir & es == Y], es[inS & !edir & et == Y]))
      live <- function(w) { cc <- comp[[as.character(w)]]; any(cc %in% hx) && any(cc %in% hy) }
      idirr <- vapply(seq_along(es), function(i) {
        if (!app[i]) return(FALSE)
        a <- es[i]; bb <- et[i]
        if (edir[i]) {
          if (!(a %in% c(X, Y))) return(TRUE)
          if (bb %in% Z) return(!live(bb))
          return(FALSE)
        }
        if (a %in% Z && bb %in% Z) return(!live(a))
        if (a %in% Z && bb %in% c(X, Y)) return(!live(a))
        if (bb %in% Z && a %in% c(X, Y)) return(!live(bb))
        FALSE
      }, TRUE)
      irr_d <- app & edir & !ed$fixed & st != 2L & !(et %in% A) & idirr
      irr_b <- app & !edir & !ed$fixed & st != 2L & !(es %in% A & et %in% A) & idirr
      irr <- which(irr_d | irr_b)   # fixed edges cannot be non-causal in a code
      st2 <- st
      st2[irr] <- 2L
      ref <- mvc_encode_(ex, b, st2)
      out$n_ref <- out$n_ref + 1
      if (ref != canon[cd + 1]) out$n_canon_mismatch <- out$n_canon_mismatch + 1
    }
  }
  out
}
