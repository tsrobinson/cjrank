# Internal machinery for the depth diagnostic and its simulated
# faithful-ranking benchmark. None of these functions are exported.

# Convert character attribute columns to factors (mirrors cj_amce)
.cj_factorise <- function(data, att_names) {
  for (att in att_names) {
    if (is.character(data[[att]])) data[[att]] <- as.factor(data[[att]])
  }
  data
}

# Attribute names from a formula's right-hand side
.cj_atts <- function(formula) {
  av <- all.vars(formula)
  if (length(formula) == 3) av[-1] else av
}

# OLS with CR1 ("stata") cluster-robust standard errors. Used only
# inside bootstrap replicates and simulations, where estimatr's CR2
# would be prohibitively slow; agreement of the resulting diagnostic
# quantities with the CR2 point estimates is tested in the test suite.
.cj_lpm_cr1 <- function(X, y, cl) {
  ok <- !is.na(y)
  if (!all(ok)) { X <- X[ok, , drop = FALSE]; y <- y[ok]; cl <- cl[ok] }
  XtX <- crossprod(X)
  ch <- chol(XtX)
  beta <- backsolve(ch, forwardsolve(t(ch), crossprod(X, y)))
  e <- as.numeric(y - X %*% beta)
  S <- rowsum(X * e, cl)
  XtXinv <- chol2inv(ch)
  G <- nrow(S); n <- nrow(X); p <- ncol(X)
  V <- XtXinv %*% crossprod(S) %*% XtXinv *
    (G / (G - 1)) * ((n - 1) / (n - p))
  list(coef = as.numeric(beta), se = sqrt(diag(V)))
}

# Conditional (exploded) logit by Newton-Raphson on the conditional
# multinomial likelihood; coefficients only. `strat` identifies choice
# sets; strata without exactly one chosen row are dropped, matching
# survival::clogit's estimation sample. With one chosen row per
# stratum the Efron/Breslow distinction is moot and this computes the
# same MLE as survival::clogit (verified in the test suite).
.cj_clogit <- function(X, y, strat, maxit = 60L, tol = 1e-9) {
  ok <- !is.na(y)
  if (!all(ok)) { X <- X[ok, , drop = FALSE]; y <- y[ok]; strat <- strat[ok] }
  sidx <- match(strat, unique(strat))
  nch <- tapply(y, sidx, sum)
  keep <- as.numeric(names(nch)[nch == 1])
  if (length(keep) < max(sidx)) {
    kk <- sidx %in% keep
    X <- X[kk, , drop = FALSE]; y <- y[kk]
    sidx <- match(sidx[kk], unique(sidx[kk]))
  }
  y <- as.logical(y)
  p <- ncol(X)
  beta <- rep(0, p)
  for (it in seq_len(maxit)) {
    eta <- as.numeric(X %*% beta)
    if (max(abs(eta)) > 30) eta <- eta - stats::ave(eta, sidx, FUN = max)
    w <- exp(eta)
    denom <- rowsum(w, sidx)
    pr <- w / denom[sidx, 1]
    g <- colSums(X[y, , drop = FALSE]) - colSums(X * pr)
    Xp <- X * pr
    H <- crossprod(X, Xp) - crossprod(rowsum(Xp, sidx))
    step <- tryCatch(solve(H, g), error = function(e) NULL)
    if (is.null(step)) return(rep(NA_real_, p))
    beta <- beta + step
    if (max(abs(g)) < tol) break
  }
  if (any(abs(beta) > 15)) {
    warning("Very large exploded-logit coefficients; possible separation. ",
            "Interpret the shrinkage ratio with caution.", call. = FALSE)
  }
  beta
}

# Exploded (stage-wise) choice sets from long ranked data. Stage d's
# risk set contains the profiles ranked d or worse; the chosen row is
# the profile ranked exactly d. Profiles with missing ranks are
# excluded from every risk set.
.cj_explode <- function(data, id, round, rank) {
  rk <- as.numeric(data[[rank]])
  K <- max(rk, na.rm = TRUE)
  grp <- paste0(data[[id]], "\r", data[[round]])
  out <- vector("list", K - 1)
  for (d in seq_len(K - 1)) {
    keep <- which(!is.na(rk) & rk >= d)
    sub <- data[keep, , drop = FALSE]
    sub$.cj_stage <- d
    sub$.cj_choice <- as.integer(rk[keep] == d)
    sub$.cj_strat <- paste0(grp[keep], "\r", d)
    out[[d]] <- sub
  }
  do.call("rbind", out)
}

# The three depth-diagnostic quantities from prebuilt matrices.
# lp: list(X, y, depth); cl: list(X, y, depth); row indices select a
# (bootstrap) sample; cluster ids and stratum labels are supplied by
# the caller so resampled respondents stay distinct.
.cj_diag_quantities <- function(lp, cl, rows_lp, clust_lp, rows_cl, strat_cl) {
  f_full <- .cj_lpm_cr1(lp$X[rows_lp, , drop = FALSE], lp$y[rows_lp], clust_lp)
  is_top <- !is.na(lp$depth[rows_lp]) & lp$depth[rows_lp] == 1
  f_top <- .cj_lpm_cr1(lp$X[rows_lp[is_top], , drop = FALSE],
                       lp$y[rows_lp[is_top]], clust_lp[is_top])
  s1 <- cl$depth[rows_cl] == 1
  b_top <- .cj_clogit(cl$X[rows_cl[s1], , drop = FALSE],
                      cl$y[rows_cl[s1]], strat_cl[s1])
  b_deep <- .cj_clogit(cl$X[rows_cl[!s1], , drop = FALSE],
                       cl$y[rows_cl[!s1]], strat_cl[!s1])
  c(corr_top_full = stats::cor(f_top$coef[-1], f_full$coef[-1]),
    se_ratio = mean(f_full$se[-1]) / mean(f_top$se[-1]),
    shrinkage = mean(abs(b_deep)) / mean(abs(b_top)),
    stage_corr = stats::cor(b_top, b_deep))
}

# Draw one faithful (or gamma-decayed) Plackett-Luce dataset and
# return its diagnostic quantities. B is a p x n_types matrix of
# stage-1 utility weights; lvls a named list of factor levels;
# rhs a one-sided formula over the attributes.
.cj_pl_sim <- function(N, J, K, B, w_types, lvls, rhs, gamma = 0) {
  G <- N * J
  n_prof <- G * K
  df <- as.data.frame(
    lapply(lvls, function(lv)
      factor(lv[sample.int(length(lv), n_prof, replace = TRUE)], levels = lv)),
    check.names = FALSE
  )
  X <- stats::model.matrix(rhs, df)
  ty <- sample.int(ncol(B), N, replace = TRUE, prob = w_types)
  subj <- rep(seq_len(N), each = J * K)
  vign <- rep(seq_len(G), each = K)
  V <- (X[, -1, drop = FALSE] %*% B)[cbind(seq_len(n_prof), ty[subj])]
  Vm <- matrix(V, nrow = G, ncol = K, byrow = TRUE)

  # sequential Gumbel-max choice = Plackett-Luce ranking
  ranks <- matrix(0L, G, K)
  alive <- matrix(TRUE, G, K)
  for (d in seq_len(K - 1)) {
    lam <- 1 + gamma * (d - 1)
    score <- Vm / lam - log(-log(matrix(stats::runif(G * K), G, K)))
    score[!alive] <- -Inf
    wcol <- max.col(score)
    ranks[cbind(seq_len(G), wcol)] <- d
    alive[cbind(seq_len(G), wcol)] <- FALSE
  }
  ranks[alive] <- K
  rk <- as.integer(t(ranks))

  # pairwise expansion with depth tags (complete data by construction)
  combos <- utils::combn(K, 2)
  offs <- (seq_len(G) - 1L) * K
  n_c <- ncol(combos)
  IDX <- integer(0); Y <- integer(0); DEP <- integer(0)
  for (ci in seq_len(n_c)) {
    ia <- offs + combos[1, ci]; ib <- offs + combos[2, ci]
    ra <- rk[ia]; rb <- rk[ib]
    IDX <- c(IDX, ia, ib)
    Y <- c(Y, as.integer(ra < rb), as.integer(rb < ra))
    DEP <- c(DEP, pmin(ra, rb), pmin(ra, rb))
  }
  lp <- list(X = X[IDX, , drop = FALSE], y = Y, depth = DEP)
  clust <- subj[IDX]

  # exploded stages
  cl_idx <- integer(0); cl_strat <- integer(0); cl_y <- integer(0)
  cl_dep <- integer(0)
  for (d in seq_len(K - 1)) {
    idx <- which(rk >= d)
    cl_idx <- c(cl_idx, idx)
    cl_strat <- c(cl_strat, (vign[idx] - 1L) * (K - 1L) + d)
    cl_y <- c(cl_y, as.integer(rk[idx] == d))
    cl_dep <- c(cl_dep, rep.int(d, length(idx)))
  }
  cl <- list(X = X[cl_idx, -1, drop = FALSE], y = cl_y, depth = cl_dep)

  .cj_diag_quantities(lp, cl,
                      rows_lp = seq_along(lp$y), clust_lp = clust,
                      rows_cl = seq_along(cl$y), strat_cl = cl_strat)
}
