# Analysis methods built on the core estimator. Each function returns plain R objects;
# turning them into report tables happens in report.R.

# ---- Parallel helper -----------------------------------------------------------------------

progress <- function(share, text) {
  cat(sprintf("PROGRESS %.3f %s\n", share, text), file = stderr()); flush(stderr())
}

# Runs fun(i) for i in 1..B. Every replication sets its own seed, so results do not depend on
# the number of processor cores. Failed replications become NULL and are counted by the caller.
replicate_par <- function(B, fun, set, label, from = 0, to = 1) {
  seed <- as.integer(set$seed %||% 12345)
  one <- seeded(fun, seed)
  cores <- if (isFALSE(set$parallel) || B < 200) 1 else max(1, min(parallel::detectCores() - 1, 12))
  parts <- split(seq_len(B), ceiling(seq_len(B) / max(1, ceiling(B / 20))))
  cl <- NULL
  if (cores > 1) {
    # The function (with its data) is sent once; afterwards only replication numbers travel.
    cl <- parallel::makePSOCKcluster(cores); on.exit(parallel::stopCluster(cl))
    parallel::clusterExport(cl, ls(globalenv()), globalenv())
    parallel::clusterCall(cl, function(f) { assign(".task", f, envir = globalenv()); NULL }, one)
  }
  out <- vector("list", B)
  for (k in seq_along(parts)) {
    out[parts[[k]]] <- if (is.null(cl)) lapply(parts[[k]], one) else parallel::parLapply(cl, parts[[k]], RUN_TASK)
    progress(from + (to - from) * k / length(parts), label)
  }
  out
}
seeded <- function(fun, seed) { force(fun); force(seed); function(i) { set.seed(seed + i); tryCatch(fun(i), error = function(e) NULL) } }
RUN_TASK <- function(i) get(".task", envir = globalenv())(i)
environment(RUN_TASK) <- globalenv()

# ---- Bootstrapping -------------------------------------------------------------------------

flat <- function(par) unlist(lapply(names(par), function(g) setNames(par[[g]], paste0(g, "\r", names(par[[g]])))))

bootstrap <- function(X, m, set, w = NULL, from = 0, to = 1, label = "Bootstrapping", jack = TRUE) {
  est <- estimate(X, m, set, w); O <- flat(parameters(est, m)); n <- nrow(X); B <- set$subsamples %||% 10000
  light <- function(i) {
    r <- sample.int(n, n, TRUE); e <- estimate(X[r, , drop = FALSE], m, set, w[r], fit = FALSE)
    if (!e$converged) stop("not converged")
    flat(parameters(e, m))
  }
  bca <- identical(set$ci, "bca") && jack
  runs <- replicate_par(B, light, set, label, from, if (bca) from + (to - from) * .8 else to)
  ok <- !vapply(runs, is.null, NA)
  if (sum(ok) < max(20, B * .5)) fail("Only ", sum(ok), " of ", B, " bootstrap samples could be estimated.")
  M <- do.call(rbind, runs[ok])
  acc <- NULL
  if (bca) {
    J <- replicate_par(n, function(i) flat(parameters(estimate(X[-i, , drop = FALSE], m, set, w[-i], fit = FALSE), m)),
                       set, "Jackknife for BCa intervals", from + (to - from) * .8, to)
    J <- do.call(rbind, J); d <- rep(colMeans(J), each = nrow(J)) - J
    acc <- colSums(d^3) / (6 * colSums(d^2)^1.5); acc[!is.finite(acc)] <- 0
  }
  list(est = est, O = O, M = M, acc = acc, n = n, B = B, failed = sum(!ok))
}

boot_table <- function(b, set, group) {
  take <- startsWith(names(b$O), paste0(group, "\r")); if (!any(take)) return(NULL)
  O <- b$O[take]; M <- b$M[, take, drop = FALSE]; lab <- sub("^[^\r]*\r", "", names(O))
  a <- set$alpha %||% .05; one <- identical(set$tails, "one"); q <- if (one) c(a, 1 - a) else c(a / 2, 1 - a / 2)
  se <- apply(M, 2, stats::sd); mu <- colMeans(M); fixed <- se < 1e-10
  tv <- ifelse(fixed, NA, abs(O / se)); df <- nrow(M) - 1
  p <- stats::pt(tv, df, lower.tail = FALSE) * if (one) 1 else 2
  bias <- mu - O
  lim <- vapply(seq_along(O), function(k) {
    v <- M[, k]; if (fixed[k]) return(c(O[k], O[k]))
    switch(set$ci %||% "percentile",
      studentized = O[k] + stats::qt(q, df) * se[k],
      bca = {
        z <- stats::qnorm(min(max(mean(v < O[k]), 1 / (length(v) + 1)), 1 - 1 / (length(v) + 1)))
        zq <- z + stats::qnorm(q); stats::quantile(v, stats::pnorm(z + zq / (1 - b$acc[take][k] * zq)), names = FALSE)
      }, stats::quantile(v, q, names = FALSE))
  }, c(0, 0))
  list(labels = lab, O = O, mean = mu, sd = se, t = tv, p = p, bias = bias, lo = lim[1, ], hi = lim[2, ], q = q)
}

# Bollen-Stine type test of exact fit (Dijkstra & Henseler 2015).
fit_bootstrap <- function(X, m, set, est) {
  if (m$repeated) return(NULL)
  Z <- est$scaling$Z[, est$idx, drop = FALSE]; n <- nrow(Z); B <- set$subsamples %||% 10000
  power <- function(S, p) { e <- eigen(S, symmetric = TRUE); if (min(e$values) <= 1e-10) return(NULL)
    e$vectors %*% (e$values^p * t(e$vectors)) }
  out <- list()
  for (type in c("saturated", "estimated")) {
    A <- power(est$R, -.5); S <- power(est$sigma[[type]], .5)
    if (is.null(A) || is.null(S)) next
    T0 <- Z %*% A %*% S; colnames(T0) <- colnames(X)[est$idx]
    runs <- replicate_par(B, function(i) estimate(T0[sample.int(n, n, TRUE), ], m, set)$fit[[type]][1:3], set,
                          paste("Exact fit test,", type, "model"), if (type == "saturated") .6 else .8, if (type == "saturated") .8 else 1)
    M <- do.call(rbind, runs)
    out[[type]] <- cbind(`Original sample (O)` = est$fit[[type]][1:3], `Sample mean (M)` = colMeans(M, na.rm = TRUE),
      `95%` = apply(M, 2, stats::quantile, .95, na.rm = TRUE), `99%` = apply(M, 2, stats::quantile, .99, na.rm = TRUE))
  }
  out
}

# ---- PLSpredict and CVPAT ------------------------------------------------------------------

# technique "EA": only exogenous constructs are observed in the holdout sample (SmartPLS default);
# technique "DA": direct antecedents are observed.
plspredict <- function(X, m, set) {
  n <- nrow(X); k <- min(set$folds %||% 10, n); reps <- set$reps %||% 10; ea <- !identical(set$technique, "DA")
  endo <- intersect(m$cons, m$endo); target <- unique(unlist(m$items[match(endo, m$cons)]))
  exo_items <- unique(unlist(m$items[match(intersect(m$cons, m$exo), m$cons)]))
  owner <- vapply(target, function(i) endo[vapply(endo, function(e) i %in% m$items[[match(e, m$cons)]], NA)][1], "")
  root <- function(j) { p <- rownames(m$D)[m$D[, j] > 0]; for (i in m$inter) if (i$name %in% p) p <- c(p, i$factors); intersect(m$cons, p) }
  set.seed(set$seed %||% 12345)
  E <- list(pls = 0, lm = 0, ia = 0)
  sq <- ab <- lapply(1:3, function(i) matrix(0, n, length(target), dimnames = list(NULL, target))); names(sq) <- names(ab) <- names(E)
  lvE <- lvA <- lv0 <- matrix(0, n, length(endo), dimnames = list(NULL, endo))
  last <- NULL
  for (r in seq_len(reps)) {
    fold <- if (k == n) seq_len(n) else sample(rep_len(seq_len(k), n))
    pr <- lapply(1:3, function(i) matrix(NA_real_, n, length(target), dimnames = list(NULL, target))); names(pr) <- names(E)
    for (f in seq_len(k)) {
      te <- fold == f; tr <- !te; e <- estimate(X[tr, , drop = FALSE], m, set, fit = FALSE)
      Xt <- X[te, , drop = FALSE]; S <- lv_scores(e, m, Xt); P <- S
      icpt <- colMeans(lv_scores(e, m))                       # product terms have a non-zero mean
      for (j in m$order) {
        ia <- Filter(function(i) i$name == j, m$inter)
        if (length(ia)) P[, j] <- apply((if (ea) P else S)[, ia[[1]]$factors, drop = FALSE], 1, prod)
        else if (j %in% m$endo) {
          p <- rownames(m$D)[m$D[, j] > 0]; src <- if (ea) P else S
          P[, j] <- (src[, p, drop = FALSE] - rep(icpt[p], each = sum(te))) %*% e$B[p, j]
        }
      }
      for (j in endo) {
        its <- m$items[[match(j, m$cons)]]; its <- its[owner[its] == j]; l <- e$L[cbind(match(its, m$item), match(j, m$cons))]
        if (m$repeated) l <- e$L[m$block == match(j, m$cons), j][match(its, m$items[[match(j, m$cons)]])]
        pr$pls[te, its] <- outer(P[, j], l) * rep(e$scaling$sd[its], each = sum(te)) + rep(e$scaling$mean[its], each = sum(te))
        src <- if (ea) exo_items else unique(unlist(m$items[match(root(j), m$cons)])); src <- setdiff(src, its)
        if (length(src)) {
          cf <- stats::lm.fit(cbind(1, X[tr, src, drop = FALSE]), X[tr, its, drop = FALSE])$coefficients; cf[is.na(cf)] <- 0
          pr$lm[te, its] <- cbind(1, Xt[, src, drop = FALSE]) %*% cf
        }
      }
      pr$ia[te, ] <- rep(e$scaling$mean[target], each = sum(te))
      lvE[te, ] <- lvE[te, ] + (S[, endo] - P[, endo])^2; lvA[te, ] <- lvA[te, ] + abs(S[, endo] - P[, endo]); lv0[te, ] <- lv0[te, ] + S[, endo]^2
    }
    for (b in names(pr)) { d <- X[, target, drop = FALSE] - pr[[b]]; sq[[b]] <- sq[[b]] + d^2 / reps; ab[[b]] <- ab[[b]] + abs(d) / reps }
    last <- pr; progress(r / reps, "PLSpredict")
  }
  rmse <- function(Q) sqrt(colMeans(Q)); q2 <- 1 - colSums(sq$pls) / colSums(sq$ia)
  mv <- cbind(`Q²predict` = q2, `PLS-SEM_RMSE` = rmse(sq$pls), `PLS-SEM_MAE` = colMeans(ab$pls), LM_RMSE = rmse(sq$lm),
              LM_MAE = colMeans(ab$lm), IA_RMSE = rmse(sq$ia), IA_MAE = colMeans(ab$ia))
  lvm <- cbind(`Q²predict` = 1 - colSums(lvE) / colSums(lv0), RMSE = sqrt(colSums(lvE) / (n * reps)), MAE = colSums(lvA) / (n * reps))
  cv <- function(bench) {
    t(vapply(c(endo, "Overall"), function(j) {
      its <- if (j == "Overall") target else target[owner == j]
      a <- rowMeans(sq$pls[, its, drop = FALSE]); b <- rowMeans(sq[[bench]][, its, drop = FALSE]); d <- a - b
      tv <- mean(d) / (stats::sd(d) / sqrt(n))
      c(mean(a), mean(b), mean(d), abs(tv), 2 * stats::pt(-abs(tv), n - 1))
    }, numeric(5)))
  }
  list(mv = mv, lv = lvm, cv_ia = cv("ia"), cv_lm = cv("lm"), errors = X[, target, drop = FALSE] - last$pls, loss = sq$pls)
}

# ---- Blindfolding (Stone-Geisser Q2) -------------------------------------------------------

blindfold <- function(X, m, set) {
  if (length(m$inter)) fail("Blindfolding is not available for models with interaction terms. Use PLSpredict.")
  D <- set$distance %||% 7; n <- nrow(X); if (n %% D == 0) fail("The omission distance (", D, ") must not divide the number of observations (", n, ").")
  out <- lapply(c("redundancy", "communality"), function(kind) {
    cs <- if (kind == "redundancy") intersect(m$cons, m$endo) else m$cons
    t(vapply(cs, function(j) {
      its <- m$items[[match(j, m$cons)]]; Z <- standardise(X)$Z; pos <- matrix((seq_len(n * length(its)) - 1) %% D, n, byrow = TRUE)
      sse <- sso <- 0
      for (g in 0:(D - 1)) {
        gap <- pos == g; Zg <- Z; V <- Zg[, its, drop = FALSE]; V[gap] <- NA
        mu <- colMeans(V, na.rm = TRUE); for (q in seq_along(its)) V[gap[, q], q] <- mu[q]
        Zg[, its] <- V; e <- estimate(Zg, m, set, fit = FALSE); Y <- lv_scores(e, m)
        p <- rownames(m$D)[m$D[, j] > 0]
        y <- if (kind == "redundancy") drop(Y[, p, drop = FALSE] %*% e$B[p, j]) else Y[, j]
        l <- e$L[m$block == match(j, m$cons), j]
        P <- outer(y, l) * rep(e$scaling$sd[its], each = n) + rep(e$scaling$mean[its], each = n)
        sse <- sse + sum((Z[, its, drop = FALSE] - P)[gap]^2); sso <- sso + sum((Z[, its, drop = FALSE] - rep(mu, each = n))[gap]^2)
      }
      c(SSO = sso, SSE = sse, `Q² (=1-SSE/SSO)` = 1 - sse / sso)
    }, numeric(3)))
  })
  names(out) <- c("redundancy", "communality"); out
}

# ---- Importance-performance map ------------------------------------------------------------

ipma <- function(X, m, set) {
  if (length(m$inter)) fail("IPMA is not available for models with interaction terms.")
  target <- set$target; if (!(target %in% intersect(m$endo, m$cons))) fail("Choose an endogenous construct as IPMA target.")
  e <- estimate(X, m, set, fit = FALSE); it <- unique(m$item)
  lo <- if (is.null(set$scaleMin)) apply(X, 2, min) else rep(set$scaleMin, ncol(X))
  hi <- if (is.null(set$scaleMax)) apply(X, 2, max) else rep(set$scaleMax, ncol(X)); names(lo) <- names(hi) <- colnames(X)
  if (any(X < rep(lo, each = nrow(X)) - 1e-9) || any(X > rep(hi, each = nrow(X)) + 1e-9)) fail("Some data values fall outside the scale minimum/maximum you entered.")
  P <- (X - rep(lo, each = nrow(X))) / rep(hi - lo, each = nrow(X)) * 100
  wu <- e$W / apply(P, 2, stats::sd)[m$item]; tot <- colSums(wu); wn <- wu / rep(tot, each = nrow(wu))
  sdlv <- 1 / tot; perf <- drop(colMeans(P)[m$item] %*% wn)
  Bu <- e$B * outer(1 / sdlv, sdlv); Tu <- total_effects(Bu)
  pick <- if (identical(set$scope, "direct")) m$cons[m$D[, target] > 0] else m$cons[Tu[, target] != 0 | m$D[, target] > 0]
  mv <- m$block %in% match(pick, m$cons)
  list(target = target, lv = cbind(Importance = Tu[pick, target], Performance = perf[pick]), target_perf = perf[[target]],
       mv = cbind(Importance = wn[cbind(seq_along(m$block), m$block)][mv] * Tu[m$cons[m$block[mv]], target], Performance = colMeans(P)[m$item[mv]]),
       mv_names = m$item[mv], std = e$total[pick, target], negative = any(wn[m$M > 0] < 0), unstd = Bu)
}

# ---- Multigroup analysis -------------------------------------------------------------------

mga_boot <- function(XA, XB, m, set) {
  a <- bootstrap(XA, m, set, from = 0, to = .5, label = "Bootstrapping group A", jack = FALSE)
  b <- bootstrap(XB, m, set, from = .5, to = 1, label = "Bootstrapping group B", jack = FALSE)
  na <- a$n; nb <- b$n
  sa <- apply(a$M, 2, stats::sd); sb <- apply(b$M, 2, stats::sd); d <- a$O - b$O
  p1 <- vapply(seq_along(d), function(k) {          # Henseler, Ringle & Sinkovics (2009)
    u <- 2 * mean(a$M[, k]) - a$M[, k]; v <- sort(2 * mean(b$M[, k]) - b$M[, k])
    1 - mean(findInterval(u, v)) / length(v)
  }, 0)
  tp <- d / (sqrt(((na - 1)^2 * sa^2 + (nb - 1)^2 * sb^2) / (na + nb - 2)) * sqrt(1 / na + 1 / nb))
  tw <- d / sqrt(sa^2 + sb^2); dfw <- (sa^2 + sb^2)^2 / (sa^4 / (na - 1) + sb^4 / (nb - 1))
  list(a = a, b = b, diff = d, p1 = p1, p2 = 2 * pmin(p1, 1 - p1), t = abs(tp), pt = 2 * stats::pt(-abs(tp), na + nb - 2),
       tw = abs(tw), dfw = dfw, pw = 2 * stats::pt(-abs(tw), dfw), df = na + nb - 2)
}

permutation <- function(XA, XB, m, set) {
  X <- rbind(XA, XB); na <- nrow(XA); n <- nrow(X); ref <- estimate(X, m, set, fit = FALSE); Y0 <- lv_scores(ref, m)[, m$cons, drop = FALSE]
  run <- function(ia) {
    a <- estimate(X[ia, , drop = FALSE], m, set, fit = FALSE); b <- estimate(X[-ia, , drop = FALSE], m, set, fit = FALSE)
    cc <- colSums(a$W * (ref$R %*% b$W)) / sqrt(colSums(a$W * (ref$R %*% a$W)) * colSums(b$W * (ref$R %*% b$W)))
    ya <- Y0[ia, , drop = FALSE]; yb <- Y0[-ia, , drop = FALSE]; pa <- flat(parameters(a, m)); pb <- flat(parameters(b, m))
    list(a = pa, b = pb, v = c(pa - pb, cc, colMeans(ya) - colMeans(yb), log(apply(ya, 2, stats::var)) - log(apply(yb, 2, stats::var))))
  }
  o <- run(seq_len(na))
  P <- replicate_par(set$permutations %||% 1000, function(i) run(sample.int(n, na))$v, set, "Permutation")
  P <- do.call(rbind, P); if (is.null(P) || nrow(P) < 20) fail("Too few permutations could be estimated.")
  one <- identical(set$tails, "one"); al <- set$alpha %||% .05; q <- if (one) c(al, 1 - al) else c(al / 2, 1 - al / 2)
  np <- length(o$a); J <- length(m$cons); v <- o$v; at <- function(k) np + (k - 1) * J + seq_len(J)
  pv <- if (one) vapply(seq_along(v), function(k) mean(P[, k] * sign(v[k]) >= abs(v[k])), 0) else colMeans(abs(P) >= rep(abs(v), each = nrow(P)) - 1e-12)
  lim <- apply(P, 2, stats::quantile, q, names = FALSE)
  diffs <- function(k) cbind(`Original difference` = v[k], `Permutation mean difference` = colMeans(P[, k, drop = FALSE]), lo = lim[1, k], hi = lim[2, k], `Permutation p value` = pv[k])
  s2 <- at(1); step2 <- cbind(`Original correlation` = v[s2], `Correlation permutation mean` = colMeans(P[, s2, drop = FALSE]),
    `5.0%` = apply(P[, s2, drop = FALSE], 2, stats::quantile, .05), `Permutation p value` = colMeans(P[, s2, drop = FALSE] <= rep(v[s2], each = nrow(P)) + 1e-12))
  rownames(step2) <- m$cons; s3a <- diffs(at(2)); s3b <- diffs(at(3)); rownames(s3a) <- rownames(s3b) <- m$cons
  list(a = o$a, b = o$b, diff = diffs(seq_len(np)), names = names(o$a), step2 = step2, mean = s3a, var = s3b, q = q, used = nrow(P))
}

# ---- FIMIX-PLS -----------------------------------------------------------------------------

struct_blocks <- function(Y, m) lapply(setNames(nm = m$endo), function(j) {
  p <- rownames(m$D)[m$D[, j] > 0]; list(X = cbind(Intercept = 1, Y[, p, drop = FALSE]), y = Y[, j])
})

fimix <- function(Y, m, K, set) {
  n <- nrow(Y); bl <- struct_blocks(Y, m); best <- NULL
  dens <- function(par) rowSums(vapply(names(bl), function(j)
    stats::dnorm(bl[[j]]$y, drop(bl[[j]]$X %*% par[[j]]$b), sqrt(par[[j]]$s2), log = TRUE), numeric(n)))
  for (s in seq_len(if (K == 1) 1 else set$starts %||% 10)) {
    set.seed((set$seed %||% 12345) + s); P <- matrix(stats::rexp(n * K), n); P <- P / rowSums(P); old <- -Inf; res <- NULL
    for (it in seq_len(set$fimixIter %||% 5000)) {
      pk <- colMeans(P); if (any(pk * n < ncol(Y) + 1)) { res <- NULL; break }
      par <- lapply(seq_len(K), function(k) lapply(bl, function(b) {
        q <- P[, k]; f <- stats::lm.wfit(b$X, b$y, q); cf <- f$coefficients; cf[is.na(cf)] <- 0
        list(b = cf, s2 = max(sum(q * (b$y - drop(b$X %*% cf))^2) / sum(q), 1e-6))
      }))
      L <- vapply(par, dens, numeric(n)) + rep(log(pk), each = n); L <- matrix(L, n); mx <- apply(L, 1, max)
      ll <- sum(mx + log(rowSums(exp(L - mx)))); P <- exp(L - mx); P <- P / rowSums(P); res <- list(ll = ll, P = P, par = par, pk = pk, it = it)
      if (ll - old < 10^-(set$fimixStop %||% 10) * max(1, abs(ll))) break
      old <- ll
    }
    if (!is.null(res) && (is.null(best) || res$ll > best$ll)) best <- res
  }
  if (is.null(best)) return(NULL)
  np <- K * sum(vapply(bl, function(b) ncol(b$X) + 1, 0)) + K - 1; ll <- best$ll; ln <- log(n)
  en <- if (K == 1) NA else 1 + sum(best$P * log(pmax(best$P, 1e-300))) / (n * log(K))
  best$crit <- c(AIC = -2 * ll + 2 * np, AIC3 = -2 * ll + 3 * np, AIC4 = -2 * ll + 4 * np, BIC = -2 * ll + ln * np, CAIC = -2 * ll + (ln + 1) * np,
    HQ = -2 * ll + 2 * log(ln) * np, MDL5 = -2 * ll + 5 * ln * np, LnL = ll, `EN (entropy)` = en)
  best$r2 <- vapply(seq_len(K), function(k) vapply(bl, function(b) { q <- best$P[, k]; j <- match(TRUE, vapply(bl, identical, NA, b))
    mu <- sum(q * b$y) / sum(q); 1 - best$par[[k]][[j]]$s2 / (sum(q * (b$y - mu)^2) / sum(q)) }, 0), numeric(length(bl)))
  best$r2 <- matrix(best$r2, length(bl), dimnames = list(names(bl), NULL)); best
}

# ---- PLS-POS (Becker et al. 2013): hill climbing on the sum of R-square --------------------

pls_pos <- function(X, m, K, set) {
  if (length(m$inter)) fail("PLS-POS is not available for models with interaction terms.")
  n <- nrow(X); least <- max(10, 2 * max(colSums(m$D)), ncol(X) + 2)
  if (n < K * least) fail("The sample is too small for ", K, " segments.")
  fitg <- function(g) lapply(seq_len(K), function(k) if (sum(g == k) >= least) tryCatch(estimate(X[g == k, , drop = FALSE], m, set, fit = FALSE), error = function(e) NULL))
  score <- function(E, g) if (any(vapply(E, is.null, NA))) -Inf else sum(vapply(seq_len(K), function(k) sum(E[[k]]$r2) * sum(g == k), 0)) / n
  dist <- function(E, g) vapply(seq_len(K), function(k) {
    Y <- lv_scores(E[[k]], m, X); rowSums(vapply(m$endo, function(j) { p <- rownames(m$D)[m$D[, j] > 0]
      r <- (Y[, j] - Y[, p, drop = FALSE] %*% E[[k]]$B[p, j])^2; sqrt(drop(r) / sum(r[g == k])) }, numeric(n)))
  }, numeric(n))
  set.seed(set$seed %||% 12345); best <- NULL; starts <- set$posStarts %||% 3
  for (s in seq_len(starts)) {
    g <- if (s == 1 && !is.null(set$initial)) set$initial else sample(rep_len(seq_len(K), n)); E <- fitg(g); f <- score(E, g)
    if (!is.finite(f)) next
    g2 <- max.col(-dist(E, g), "first"); E2 <- fitg(g2); f2 <- score(E2, g2); if (f2 > f) { g <- g2; E <- E2; f <- f2 }
    for (it in seq_len(set$posIter %||% 200)) {
      d <- dist(E, g); cur <- d[cbind(seq_len(n), g)]; alt <- max.col(-d, "first"); gain <- cur - d[cbind(seq_len(n), alt)]
      cand <- order(-gain); cand <- cand[gain[cand] > 0]; cand <- head(cand, set$depth %||% n); moved <- FALSE
      for (size in unique(c(length(cand) %/% c(2, 8, 32), 1))) if (size > 0 && !moved) for (blk in split(cand, ceiling(seq_along(cand) / size))) {
        h <- g; h[blk] <- alt[blk]; Eh <- fitg(h); fh <- score(Eh, h)
        if (fh > f + 1e-9) { g <- h; E <- Eh; f <- fh; moved <- TRUE; break }
      }
      if (!moved) break
      if (it %% 10 == 0) progress(min(.99, (s - 1 + it / (set$posIter %||% 200)) / starts), "PLS-POS")
    }
    if (is.null(best) || f > best$f) best <- list(g = g, E = E, f = f, it = it)
  }
  if (is.null(best)) fail("PLS-POS found no admissible segmentation. Try fewer segments."); best
}

# ---- Confirmatory tetrad analysis ----------------------------------------------------------

# Picks a non-redundant set of tetrads by checking the rank of their gradient at a generic
# one-factor covariance matrix.
tetrad_set <- function(k) {
  lam <- .5 + .4 * (seq_len(k) * .6180339887) %% 1; S <- tcrossprod(lam); id <- matrix(0, k, k); id[lower.tri(id)] <- seq_len(k * (k - 1) / 2); id <- id + t(id)
  G <- NULL; out <- list()
  for (q in utils::combn(k, 4, simplify = FALSE)) for (o in list(q, q[c(1, 3, 4, 2)], q[c(1, 4, 2, 3)])) {
    g <- numeric(k * (k - 1) / 2); ad <- function(a, b, v) g[id[a, b]] <<- g[id[a, b]] + v
    ad(o[1], o[2], S[o[3], o[4]]); ad(o[3], o[4], S[o[1], o[2]]); ad(o[1], o[3], -S[o[2], o[4]]); ad(o[2], o[4], -S[o[1], o[3]])
    if (qr(rbind(G, g), tol = 1e-8)$rank > NROW(G) * !is.null(G)) { G <- rbind(G, g); out <- c(out, list(o)) }
    if (length(out) == k * (k - 3) / 2) return(out)
  }
  out
}

cta <- function(X, m, set) {
  cs <- m$cons[lengths(m$items) >= 4]; if (!length(cs)) fail("CTA-PLS needs at least one construct with four or more indicators.")
  sets <- lapply(m$items[match(cs, m$cons)], function(i) { t <- do.call(rbind, tetrad_set(length(i))); matrix(match(i, colnames(X))[t], ncol = 4) })
  tau <- function(S) unlist(lapply(sets, function(t) S[t[, 1:2, drop = FALSE]] * S[t[, 3:4, drop = FALSE]] - S[t[, c(1, 3), drop = FALSE]] * S[t[, c(2, 4), drop = FALSE]]))
  O <- tau(stats::cov(X)); n <- nrow(X)
  M <- do.call(rbind, replicate_par(set$subsamples %||% 10000, function(i) tau(stats::cov(X[sample.int(n, n, TRUE), ])), set, "CTA-PLS"))
  se <- apply(M, 2, stats::sd); tv <- abs(O / se); p <- 2 * stats::pt(-tv, nrow(M) - 1); a <- set$alpha %||% .05; at <- 0
  lapply(setNames(seq_along(cs), cs), function(j) {
    t <- sets[[j]]; k <- at + seq_len(nrow(t)); at <<- at + nrow(t); z <- stats::qnorm(1 - a / 2 / nrow(t)); b <- colMeans(M[, k, drop = FALSE]) - O[k]
    r <- cbind(`Original sample (O)` = O[k], `Sample mean (M)` = O[k] + b, `Standard deviation (STDEV)` = se[k], `T statistics` = tv[k], `P values` = p[k],
               `CI low adj.` = O[k] - b - z * se[k], `CI up adj.` = O[k] - b + z * se[k])
    rownames(r) <- apply(t, 1, function(v) paste(colnames(X)[v], collapse = ", ")); r
  })
}

# ---- Necessary condition analysis ----------------------------------------------------------

nca_one <- function(x, y) {
  sx <- range(x); sy <- range(y); scope <- diff(sx) * diff(sy); o <- order(x, -y); px <- x[o]; py <- cummax(y[o])
  keep <- c(TRUE, diff(py) > 0); px <- px[keep]; py <- py[keep]                 # upper-left peers
  zone <- sum((sy[2] - py) * diff(c(px, sx[2])))
  cr <- 0; acc <- 1; a <- sy[2]; b <- 0
  if (length(px) > 1) {
    f <- stats::lm.fit(cbind(1, px), py)$coefficients; a <- f[1]; b <- f[2]
    if (b > 0) { yl <- a + b * sx[1]; xt <- (sy[2] - a) / b
      g <- seq(sx[1], sx[2], length.out = 2001); h <- pmin(pmax(sy[2] - pmax(a + b * g, sy[1]), 0), diff(sy))
      cr <- sum((h[-1] + h[-2001]) / 2) * (g[2] - g[1]); acc <- mean(y <= a + b * x + 1e-9) }
  }
  list(ce = zone / scope, cr = cr / scope, acc = acc, px = px, py = py, a = unname(a), b = unname(b), sx = sx, sy = sy)
}

nca <- function(X, y, set) {
  B <- set$permutations %||% 1000; r <- lapply(seq_len(ncol(X)), function(j) nca_one(X[, j], y)); names(r) <- colnames(X)
  P <- replicate_par(B, function(i) { yy <- sample(y); unlist(lapply(seq_len(ncol(X)), function(j) unlist(nca_one(X[, j], yy)[c("ce", "cr")]))) }, set, "NCA permutation")
  P <- do.call(rbind, P); O <- unlist(lapply(r, function(v) c(v$ce, v$cr))); p <- (colSums(P >= rep(O, each = nrow(P)) - 1e-12) + 1) / (nrow(P) + 1)
  lv <- seq(0, 100, 10); need <- function(v, type) vapply(lv, function(q) {
    t <- v$sy[1] + q / 100 * diff(v$sy)
    x <- if (type == "ce") { i <- which(v$py >= t - 1e-12)[1]; v$px[i] } else if (v$b <= 0) v$sx[1] else (t - v$a) / v$b
    if (x <= v$sx[1] + 1e-12) NA else min((x - v$sx[1]) / diff(v$sx) * 100, 100) }, 0)
  list(res = r, p = matrix(p, 2), ce = vapply(r, need, lv, "ce"), cr = vapply(r, need, lv, "cr"), levels = lv)
}
