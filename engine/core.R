# Core PLS-SEM estimator. Works on the indicator correlation matrix, so one estimation takes
# milliseconds and can be repeated thousands of times by the resampling methods.
# Convention: every matrix of structural effects is [from, to].

ARROW <- " -> "

`%||%` <- function(a, b) if (is.null(a)) b else a

fail <- function(...) stop(paste0(...), call. = FALSE)

# ---- Model specification -------------------------------------------------------------------

# Turns the JSON model into index structures. An indicator may belong to several constructs
# (repeated indicators approach), so blocks are stacked and `idx` points back to data columns.
build_model <- function(spec, columns) {
  cons <- vapply(spec$constructs, function(k) k$name, "")
  if (!length(cons)) fail("The model has no constructs.")
  if (anyDuplicated(cons)) fail("Construct names must be unique: ", cons[anyDuplicated(cons)])
  items <- lapply(spec$constructs, function(k) as.character(unlist(k$indicators)))
  empty <- cons[lengths(items) == 0]
  if (length(empty)) fail("These constructs have no indicators: ", paste(empty, collapse = ", "))
  unknown <- setdiff(unlist(items), columns)
  if (length(unknown)) fail("Indicators not found in the data file: ", paste(unknown, collapse = ", "))

  paths <- lapply(spec$paths, function(p) as.character(unlist(p)))
  inter <- lapply(spec$interactions, function(i)
    list(name = i$name, factors = as.character(unlist(i$factors)), target = i$target))
  # A moderation needs the direct effect of every factor on the target as well.
  for (i in inter) for (f in unique(i$factors)) paths <- c(paths, list(c(f, i$target)))
  for (i in inter) paths <- c(paths, list(c(i$name, i$target)))
  paths <- unique(paths)

  inames <- vapply(inter, function(i) i$name, "")
  lv <- c(cons, inames)
  if (anyDuplicated(lv)) fail("Interaction names must differ from construct names.")
  D <- matrix(0, length(lv), length(lv), dimnames = list(lv, lv))
  for (p in paths) {
    if (!all(p %in% lv)) fail("A path refers to a construct that does not exist: ", paste(p, collapse = ARROW))
    if (p[1] == p[2]) fail("A construct cannot point to itself: ", p[1])
    D[p[1], p[2]] <- 1
  }

  # An interaction can only be computed after its factors, which matters for ordering.
  dep <- D
  for (i in inter) dep[i$factors, i$name] <- 1
  order <- character(0)
  while (length(order) < length(lv)) {
    left <- setdiff(lv, order)
    ready <- left[colSums(dep[left, left, drop = FALSE]) == 0]
    if (!length(ready)) fail("The structural model contains a loop. PLS-SEM needs a recursive model.")
    order <- c(order, ready)
  }

  block <- rep(seq_along(cons), lengths(items))
  item <- unlist(items)
  M <- matrix(0, length(item), length(cons), dimnames = list(item, cons))
  M[cbind(seq_along(item), block)] <- 1
  mode <- vapply(spec$constructs, function(k) if (identical(k$mode, "B")) "B" else "A", "")
  isolated <- cons[rowSums(D[cons, cons, drop = FALSE]) + colSums(D[cons, cons, drop = FALSE]) == 0]

  list(cons = cons, lv = lv, inter = inter, inames = inames, items = items, item = item, block = block,
       M = M, mode = setNames(mode, cons), D = D, order = order, isolated = isolated,
       endo = lv[colSums(D) > 0], exo = lv[colSums(D) == 0],
       repeated = anyDuplicated(item) > 0, routes = find_routes(D))
}

# Every directed route with at least one mediator, used for specific indirect effects.
find_routes <- function(D) {
  out <- list()
  walk <- function(route) {
    for (nx in colnames(D)[D[route[length(route)], ] > 0]) {
      r <- c(route, nx)
      if (length(r) > 2) out[[length(out) + 1]] <<- r
      walk(r)
    }
  }
  for (s in rownames(D)) walk(s)
  out
}

# ---- Data preparation ----------------------------------------------------------------------

prepare_data <- function(X, m, set, weights = NULL) {
  cols <- unique(m$item)
  X <- as.matrix(X[, cols, drop = FALSE])
  keep <- rep(TRUE, nrow(X))
  if (identical(set$missing, "casewise")) keep <- stats::complete.cases(X)
  if (!is.null(weights)) keep <- keep & is.finite(weights) & weights > 0
  X <- X[keep, , drop = FALSE]
  if (!is.null(weights)) weights <- weights[keep]
  for (j in seq_len(ncol(X))) {
    gap <- is.na(X[, j])
    if (all(gap)) fail("Indicator has no valid values: ", cols[j])
    if (any(gap)) X[gap, j] <- mean(X[!gap, j])
  }
  if (nrow(X) < 5) fail("Too few usable observations (", nrow(X), ").")
  flat <- cols[apply(X, 2, function(v) max(v) - min(v)) < 1e-12]
  if (length(flat)) fail("Indicators with zero variance cannot be used: ", paste(flat, collapse = ", "))
  list(X = X, w = weights, keep = keep)
}

standardise <- function(X, w = NULL) {
  if (is.null(w)) {
    n <- nrow(X); mu <- colMeans(X); Z <- X - rep(mu, each = n); s <- sqrt(colSums(Z^2) / (n - 1))
  } else {
    w <- w / sum(w); mu <- colSums(X * w); Z <- X - rep(mu, each = nrow(X))
    s <- sqrt(colSums(Z^2 * w) / (1 - sum(w^2)))
  }
  if (any(!is.finite(s) | s < 1e-12)) fail("An indicator has zero variance in this sample.")
  list(Z = Z / rep(s, each = nrow(X)), mean = mu, sd = s)
}

covar <- function(Z, w = NULL) {
  if (is.null(w)) return(crossprod(Z) / (nrow(Z) - 1))
  w <- w / sum(w); crossprod(Z * w, Z) / (1 - sum(w^2))
}

# ---- Outer weights (Lohmoeller algorithm) --------------------------------------------------

outer_weights <- function(R, m, scheme = "path", maxit = 3000, tol = 1e-7) {
  M <- m$M; D <- m$D[m$cons, m$cons, drop = FALSE]; J <- ncol(M)
  norm1 <- function(W) W / rep(sqrt(colSums(W * (R %*% W))), each = nrow(W))
  W <- norm1(M)
  changes <- numeric(0); converged <- TRUE
  blocks <- split(seq_along(m$block), m$block)
  if (scheme == "pca") {
    for (j in seq_len(J)) {
      b <- blocks[[j]]; W[b, j] <- eigen(R[b, b, drop = FALSE], symmetric = TRUE)$vectors[, 1]
    }
    W <- norm1(W)
  } else if (scheme != "sum") {
    if (length(m$isolated)) fail("Every construct needs at least one path. Not connected: ",
                                 paste(m$isolated, collapse = ", "))
    adj <- D + t(D)
    Binv <- lapply(seq_len(J), function(j) if (m$mode[j] == "B") {
      b <- blocks[[j]]
      tryCatch(solve(R[b, b, drop = FALSE]), error = function(e)
        fail("Indicators of ", m$cons[j], " are perfectly collinear, so formative weights cannot be computed."))
    })
    for (it in seq_len(maxit)) {
      RW <- R %*% W; C <- crossprod(W, RW)
      E <- switch(scheme, factor = C * adj, centroid = sign(C) * adj, {
        E <- C * t(D)                               # successors: correlation
        for (j in which(colSums(D) > 0)) {          # predecessors: regression weights
          p <- which(D[, j] > 0); E[p, j] <- solve(C[p, p, drop = FALSE], C[p, j])
        }
        E
      })
      P <- (RW %*% E) * M
      for (j in which(m$mode == "B")) { b <- blocks[[j]]; P[b, j] <- Binv[[j]] %*% P[b, j] }
      P <- norm1(P)
      changes[it] <- max(abs(P - W)); W <- P
      if (!is.finite(changes[it])) fail("The PLS algorithm failed numerically.")
      if (changes[it] < tol) break
    }
    converged <- changes[length(changes)] < tol
  }
  # Orient each construct in the direction of the majority of its indicators.
  s <- sign(colSums(M * (R %*% W))); s[s == 0] <- 1
  list(W = W * rep(s, each = nrow(W)), changes = changes, converged = converged)
}

# ---- Structural model ----------------------------------------------------------------------

structural <- function(C, D) {
  B <- F2 <- VIF <- D * NA
  B[] <- 0
  endo <- colnames(D)[colSums(D) > 0]
  r2 <- setNames(numeric(length(endo)), endo)
  for (j in endo) {
    p <- rownames(D)[D[, j] > 0]
    Ci <- tryCatch(solve(C[p, p, drop = FALSE]), error = function(e)
      fail("Predictors of ", j, " are perfectly collinear."))
    b <- drop(Ci %*% C[p, j])
    r2[j] <- sum(b * C[p, j]) / C[j, j]
    B[p, j] <- b
    F2[p, j] <- (b^2 / diag(Ci) / C[j, j]) / (1 - r2[j])
    VIF[p, j] <- diag(Ci) * diag(C)[p]
  }
  list(B = B, r2 = r2, f2 = F2, vif = VIF)
}

total_effects <- function(B) {
  Tt <- solve(diag(nrow(B)) - B) - diag(nrow(B)); dimnames(Tt) <- dimnames(B); Tt
}

# ---- Full estimation -----------------------------------------------------------------------

estimate <- function(X, m, set = list(), w = NULL, fit = TRUE) {
  st <- standardise(X, w); R0 <- covar(st$Z, w)
  idx <- match(m$item, colnames(X))
  R <- R0[idx, idx, drop = FALSE]
  ow <- outer_weights(R, m, set$scheme %||% "path", set$maxit %||% 3000, 10^-(set$stop %||% 7))
  W <- ow$W; RW <- R %*% W; C <- crossprod(W, RW)
  dimnames(C) <- list(m$cons, m$cons); dimnames(RW) <- dimnames(W) <- dimnames(m$M)
  L <- RW * m$M
  blocks <- split(seq_along(m$block), m$block); names(blocks) <- m$cons
  k <- lengths(blocks); reflective <- m$mode == "A" & k > 1

  rhoA <- setNames(rep(NA_real_, length(k)), m$cons)
  for (j in which(reflective)) {
    b <- blocks[[j]]; v <- W[b, j]; S <- R[b, b]; o <- tcrossprod(v)
    rhoA[j] <- sum(v^2)^2 * (sum(v * (S %*% v)) - sum(v^2 * diag(S))) / (sum(v * (o %*% v)) - sum(v^2 * diag(o)))
  }
  if (isTRUE(set$consistent)) {
    if (length(m$inter)) fail("Consistent PLS is not available for models with interaction or quadratic terms.")
    q <- ifelse(reflective, rhoA, 1)
    if (any(!is.finite(q) | q <= 0)) fail("Consistent PLS produced an inadmissible reliability (rho_a <= 0).")
    C <- C / sqrt(tcrossprod(q)); diag(C) <- 1
    for (j in which(reflective)) { b <- blocks[[j]]; L[b, j] <- W[b, j] * sqrt(q[j]) / sum(W[b, j]^2) }
    X2 <- RW / rep(sqrt(q), each = nrow(RW)); X2[m$M > 0] <- L[m$M > 0]; RW <- X2
  }

  Y <- NULL; Cs <- C
  if (length(m$inter)) {
    # Two-stage approach: products of stage-one scores enter the regression as they are.
    Y <- st$Z[, idx, drop = FALSE] %*% W; colnames(Y) <- m$cons
    for (i in m$inter) {
      Y <- cbind(Y, apply(Y[, i$factors, drop = FALSE], 1, prod)); colnames(Y)[ncol(Y)] <- i$name
    }
    ctr <- if (is.null(w)) colMeans(Y) else colSums(Y * w) / sum(w)
    Cs <- covar(Y - rep(ctr, each = nrow(Y)), w)
  }
  s <- structural(Cs, m$D)
  Tt <- total_effects(s$B)

  absR <- abs(R)
  alpha <- rhoC <- ave <- setNames(rep(NA_real_, length(k)), m$cons)
  for (j in which(reflective)) {
    b <- blocks[[j]]; l <- L[b, j]
    alpha[j] <- k[j] / (k[j] - 1) * (1 - k[j] / sum(R[b, b]))
    rhoC[j] <- sum(l)^2 / (sum(l)^2 + sum(1 - l^2)); ave[j] <- mean(l^2)
  }
  ref <- which(m$mode == "A")
  H <- matrix(NA_real_, length(k), length(k), dimnames = list(m$cons, m$cons))
  if (length(ref) > 1) {
    mm <- crossprod(m$M, absR %*% m$M) / tcrossprod(k)
    mono <- ifelse(k > 1, (diag(mm) * k^2 - k) / (k * pmax(k - 1, 1)), 1)
    h <- mm / sqrt(tcrossprod(mono)); H[ref, ref] <- h[ref, ref]; diag(H) <- NA
  }

  n <- nrow(X); np <- colSums(m$D)[names(s$r2)]
  out <- list(n = n, W = W, L = L, cross = RW, C = C, Cs = Cs, B = s$B, r2 = s$r2,
              r2adj = 1 - (1 - s$r2) * (n - 1) / (n - np - 1), f2 = s$f2, vif = s$vif, total = Tt,
              indirect = Tt - s$B, alpha = alpha, rhoA = rhoA, rhoC = rhoC, ave = ave, htmt = H,
              R = R, scaling = st, idx = idx, changes = ow$changes, converged = ow$converged, blocks = blocks)
  if (fit) {
    out$sigma <- implied(out, m); out$fit <- lapply(out$sigma, fit_measures, R = R, n = n)
  }
  out
}

# Scores (standardised), including interaction terms.
lv_scores <- function(est, m, X = NULL) {
  Z <- if (is.null(X)) est$scaling$Z else
    (X - rep(est$scaling$mean, each = nrow(X))) / rep(est$scaling$sd, each = nrow(X))
  Y <- Z[, est$idx, drop = FALSE] %*% est$W; colnames(Y) <- m$cons
  for (i in m$inter) { Y <- cbind(Y, apply(Y[, i$factors, drop = FALSE], 1, prod)); colnames(Y)[ncol(Y)] <- i$name }
  Y
}

# ---- Model fit -----------------------------------------------------------------------------

# Reflective blocks follow the common factor model, formative blocks the composite model.
implied <- function(e, m) {
  sig <- function(C) {
    S <- e$L %*% C %*% t(e$L)
    for (j in seq_along(m$cons)) if (m$mode[j] == "B") { b <- e$blocks[[j]]; S[b, b] <- e$R[b, b] }
    diag(S) <- 1; S
  }
  Ce <- e$Cs; done <- m$exo
  for (j in setdiff(m$order, m$exo)) {
    p <- rownames(m$D)[m$D[, j] > 0]
    v <- drop(crossprod(e$B[p, j], Ce[p, done, drop = FALSE]))
    Ce[j, done] <- v; Ce[done, j] <- v; done <- c(done, j)
  }
  list(saturated = sig(e$C), estimated = sig(Ce[m$cons, m$cons]))
}

fit_measures <- function(S, R, n) {
  p <- nrow(R); d <- (R - S)[lower.tri(R, TRUE)]
  safe <- function(x) tryCatch(suppressWarnings(x), error = function(e) NA_real_)
  ld <- function(A) { z <- determinant(A); if (z$sign <= 0) NA_real_ else as.numeric(z$modulus) }
  ev <- safe(Re(eigen(solve(R, S), only.values = TRUE)$values))
  chi <- safe((n - 1) * (ld(S) - ld(R) + sum(diag(R %*% solve(S))) - p))
  null <- safe(-(n - 1) * ld(R))
  c(SRMR = sqrt(sum(d^2) / (p * (p + 1) / 2)), d_ULS = sum(d^2),
    d_G = if (anyNA(ev) || any(ev <= 0)) NA_real_ else 0.5 * sum(log(ev)^2),
    `Chi-square` = chi, NFI = 1 - chi / null)
}

# ---- Named parameter vector, shared by bootstrapping, MGA and permutation -------------------

parameters <- function(e, m) {
  on <- which(m$D > 0, arr.ind = TRUE); lv <- m$lv
  lab <- function(i) paste0(lv[i[, 1]], ARROW, lv[i[, 2]])
  reach <- which(total_effects(m$D) > 0, arr.ind = TRUE)
  ind <- if (length(m$routes)) unique(do.call(rbind, lapply(m$routes, function(r)
    c(match(r[1], lv), match(r[length(r)], lv))))) else matrix(0L, 0, 2)
  cell <- cbind(seq_along(m$block), m$block); cn <- m$cons[m$block]
  lt <- which(lower.tri(e$C), arr.ind = TRUE)
  pair <- paste0(m$cons[lt[, 1]], " <-> ", m$cons[lt[, 2]])
  ok <- !is.na(e$alpha)
  h <- setNames(e$htmt[lt], pair)
  arrow <- ifelse(m$mode[m$block] == "A", " <- ", ARROW)
  list(
    paths = setNames(e$B[on], lab(on)),
    indirect = setNames(e$indirect[ind], lab(ind)),
    specific = setNames(vapply(m$routes, function(r) prod(e$B[cbind(r[-length(r)], r[-1])]), 0),
                        vapply(m$routes, paste, "", collapse = ARROW)),
    total = setNames(e$total[reach], lab(reach)),
    loadings = setNames(e$L[cell], paste0(m$item, arrow, cn)),
    weights = setNames(e$W[cell], paste0(m$item, arrow, cn)),
    r2 = e$r2, r2adj = e$r2adj, f2 = setNames(e$f2[on], lab(on)),
    ave = e$ave[ok], rhoC = e$rhoC[ok], rhoA = e$rhoA[ok], alpha = e$alpha[ok],
    htmt = h[!is.na(h)], lvcor = setNames(e$C[lt], pair))
}
PARAM_TITLES <- c(paths = "Path coefficients", indirect = "Total indirect effects",
  specific = "Specific indirect effects", total = "Total effects", loadings = "Outer loadings",
  weights = "Outer weights", r2 = "R-square", r2adj = "R-square adjusted", f2 = "f-square",
  ave = "Average variance extracted (AVE)", rhoC = "Composite reliability (rho_c)",
  rhoA = "Composite reliability (rho_a)", alpha = "Cronbach's alpha",
  htmt = "Heterotrait-monotrait ratio (HTMT)", lvcor = "Latent variable correlations")
