# Regression, PROCESS, CB-SEM, GSCA, Gaussian copula and power analysis.

tval <- function(O, se) ifelse(se < 1e-10, NA, abs(O / se))

coef_table <- function(b, se, t, p, ...) cbind(`Unstandardized coefficients` = b, ..., `Standard error` = se, `T value` = t, `P value` = p)

regression <- function(d, y, xs, set) {
  if (!length(xs)) fail("Choose at least one independent variable."); if (y %in% xs) fail("The dependent variable cannot also be a predictor.")
  D <- stats::na.omit(d[, c(y, xs), drop = FALSE]); n <- nrow(D); Y <- D[[1]]; X <- cbind(Intercept = 1, as.matrix(D[, -1, drop = FALSE])); k <- ncol(X)
  if (n <= k) fail("Not enough complete observations (", n, ").")
  if (qr(X)$rank < k) fail("The predictors are perfectly collinear.")
  vif <- c(NA, if (k > 2) diag(solve(stats::cor(X[, -1]))) else 1)
  if (identical(set$logistic, TRUE)) {
    if (!all(Y %in% 0:1)) fail("Logistic regression needs a dependent variable coded 0/1.")
    f <- stats::glm.fit(X, Y, family = stats::binomial()); if (!f$converged) fail("The logistic regression did not converge.")
    V <- solve(crossprod(X * f$weights, X)); se <- sqrt(diag(V)); b <- f$coefficients; z <- b / se; p <- 2 * stats::pnorm(-abs(z))
    ll <- -f$deviance / 2; l0 <- -f$null.deviance / 2; cs <- 1 - exp(2 * (l0 - ll) / n); hit <- table(Observed = factor(Y, 0:1), Predicted = factor(as.numeric(f$fitted.values >= .5), 0:1))
    sm <- c(`-2 log likelihood` = -2 * ll, `Chi-square` = 2 * (ll - l0), df = k - 1, `P value` = stats::pchisq(2 * (ll - l0), k - 1, lower.tail = FALSE), `McFadden R-square` = 1 - ll / l0,
            `Cox-Snell R-square` = cs, `Nagelkerke R-square` = cs / (1 - exp(2 * l0 / n)), AIC = -2 * ll + 2 * k, BIC = -2 * ll + log(n) * k, `Hit rate` = sum(diag(hit)) / n)
    cf <- cbind(coef_table(b, se, z, p), `Odds ratio` = exp(b), `2.5% (OR)` = exp(b - 1.96 * se), `97.5% (OR)` = exp(b + 1.96 * se), VIF = vif); colnames(cf)[3] <- "Z value"
    hm <- matrix(hit, 2, dimnames = list(c("Observed 0", "Observed 1"), c("Predicted 0", "Predicted 1")))
    return(list(section("Final results", "Coefficients", tbl(cf, "Summary coefficients", list(`P value` = "p", VIF = "vif"))), section("Quality criteria", "Model summary", tbl(cbind(Value = sm), "Summary"), tbl(hm, "Classification table"))))
  }
  XtXi <- solve(crossprod(X)); b <- drop(XtXi %*% crossprod(X, Y)); r <- drop(Y - X %*% b); s2 <- sum(r^2) / (n - k); h <- rowSums((X %*% XtXi) * X)
  se <- sqrt(diag(XtXi) * s2); hc3 <- sqrt(diag(XtXi %*% crossprod(X * (r / (1 - h))) %*% XtXi)); beta <- c(NA, b[-1] * apply(X[, -1, drop = FALSE], 2, stats::sd) / stats::sd(Y))
  tv <- b / se; q <- stats::qt(.975, n - k); sst <- sum((Y - mean(Y))^2); r2 <- 1 - sum(r^2) / sst; Fv <- r2 / (k - 1) / ((1 - r2) / (n - k))
  cf <- cbind(coef_table(b, se, tv, 2 * stats::pt(-abs(tv), n - k), `Standardized coefficients` = beta), `2.5%` = b - q * se, `97.5%` = b + q * se, VIF = vif)
  rob <- coef_table(b, hc3, b / hc3, 2 * stats::pt(-abs(b / hc3), n - k))
  an <- cbind(`Sum square` = c(sum((Y - mean(Y))^2) - sum(r^2), sum(r^2), sst), df = c(k - 1, n - k, n - 1), `Mean square` = c((sst - sum(r^2)) / (k - 1), s2, NA), F = c(Fv, NA, NA), `P value` = c(stats::pf(Fv, k - 1, n - k, lower.tail = FALSE), NA, NA)); rownames(an) <- c("Regression", "Error", "Total")
  aux <- summary(stats::lm(I(r^2) ~ X[, -1]))$r.squared; bp <- n * aux
  sm <- c(`R-square` = r2, `R-square adjusted` = 1 - (1 - r2) * (n - 1) / (n - k), `Durbin-Watson test` = sum(diff(r)^2) / sum(r^2), `Breusch-Pagan (Koenker) chi-square` = bp, `Breusch-Pagan p value` = stats::pchisq(bp, k - 1, lower.tail = FALSE), Observations = n)
  boot <- NULL
  if (isTRUE(set$bootstrap)) {
    M <- do.call(rbind, replicate_par(set$subsamples %||% 10000, function(i) { z <- sample.int(n, n, TRUE); solve(crossprod(X[z, ]), crossprod(X[z, ], Y[z]))[, 1] }, set, "Regression bootstrapping"))
    sb <- apply(M, 2, stats::sd); qs <- apply(M, 2, stats::quantile, c(.025, .975))
    boot <- section("Final results", "Bootstrapping", tbl(cbind(`Original sample (O)` = b, `Sample mean (M)` = colMeans(M), `Standard deviation (STDEV)` = sb, `T statistics` = abs(b / sb), `P values` = 2 * stats::pt(-abs(b / sb), nrow(M) - 1), `2.5%` = qs[1, ], `97.5%` = qs[2, ]), "Coefficients", list(`P values` = "p")))
  }
  Filter(Negate(is.null), list(section("Final results", "Coefficients", tbl(cf, "Summary coefficients", list(`P value` = "p", VIF = "vif")), tbl(rob, "Robust standard errors (HC3)", list(`P value` = "p"))), boot,
    section("Quality criteria", "Summary ANOVA", tbl(an, "ANOVA", list(`P value` = "p"))), section("Quality criteria", "Model summary", tbl(cbind(Value = sm), "Summary")),
    section("Final results", "Residuals", chart("scatter", "Residuals vs. fitted", x = I(drop(X %*% b)), y = I(r), xlab = "Fitted value", ylab = "Residual"))))
}

# Path analysis on observed composites (mean of the indicators), unstandardized OLS as in PROCESS.
process <- function(X, m, set) {
  cen <- set$center %||% "none"; n <- nrow(X); B <- set$subsamples %||% 10000; dep <- m$endo
  scores <- function(X) {
    S <- vapply(m$cons, function(j) rowMeans(X[, m$items[[match(j, m$cons)]], drop = FALSE]), numeric(nrow(X)))
    if (cen == "mean") for (i in m$inter) for (f in intersect(unique(i$factors), m$cons)) S[, f] <- S[, f] - mean(S[, f])
    for (i in m$inter) { S <- cbind(S, apply(S[, i$factors, drop = FALSE], 1, prod)); colnames(S)[ncol(S)] <- i$name }
    S
  }
  S <- scores(X); mods <- lapply(Filter(function(i) length(unique(i$factors)) == 2 && length(i$factors) == 2, m$inter), function(i) { z <- S[, i$factors[2]]
    v <- if (length(unique(z)) == 2) range(z) else mean(z) + c(-1, 0, 1) * stats::sd(z); list(i = i, at = v, lab = if (length(v) == 2) signif(v, 3) else c("-1 SD", "Mean", "+1 SD")) })
  solve_all <- function(S) { A <- m$D * 0; for (j in dep) { p <- rownames(m$D)[m$D[, j] > 0]; Z <- cbind(1, S[, p, drop = FALSE]); A[p, j] <- solve(crossprod(Z), crossprod(Z, S[, j]))[-1] }; A }
  eff <- function(A) {
    on <- which(m$D > 0, arr.ind = TRUE); o <- list(direct = setNames(A[on], paste0(m$lv[on[, 1]], ARROW, m$lv[on[, 2]])))
    r <- Filter(function(r) !any(r %in% m$inames), m$routes)
    o$indirect <- setNames(vapply(r, function(r) prod(A[cbind(r[-length(r)], r[-1])]), 0), vapply(r, paste, "", collapse = ARROW))
    cd <- list(); im <- list()
    for (q in mods) { f <- q$i$factors; tg <- q$i$target; b3 <- A[q$i$name, tg]
      cd <- c(cd, setNames(as.list(A[f[1], tg] + b3 * q$at), paste0(f[1], ARROW, tg, " | ", f[2], " at ", q$lab)))
      for (rt in r) { k <- which(rt[-length(rt)] == f[1] & rt[-1] == tg); if (length(k)) { ed <- A[cbind(rt[-length(rt)], rt[-1])]
        for (h in seq_along(q$at)) { e2 <- ed; e2[k] <- ed[k] + b3 * q$at[h]; cd[[paste0(paste(rt, collapse = ARROW), " | ", f[2], " at ", q$lab[h])]] <- prod(e2) }
        im[[paste0(paste(rt, collapse = ARROW), " by ", f[2])]] <- prod(ed[-k]) * b3 } } }
    o$conditional <- unlist(cd); o$index <- unlist(im); o
  }
  A <- solve_all(S); E <- eff(A); fl <- unlist(E)
  M <- do.call(rbind, replicate_par(B, function(i) unlist(eff(solve_all(scores(X[sample.int(n, n, TRUE), , drop = FALSE])))), set, "PROCESS bootstrapping"))
  a <- set$alpha %||% .05; at <- 0
  ttl <- c(direct = "Direct effects", indirect = "Specific indirect effects", conditional = "Conditional effects", index = "Index of moderated mediation")
  secs <- lapply(names(E), function(g) { if (!length(E[[g]])) return(NULL); k <- at + seq_along(E[[g]]); at <<- at + length(k); se <- apply(M[, k, drop = FALSE], 2, stats::sd); q <- apply(M[, k, drop = FALSE], 2, stats::quantile, c(a / 2, 1 - a / 2))
    x <- cbind(Effect = E[[g]], `Bootstrap SE` = se, `T statistics` = abs(E[[g]] / se), `P values` = 2 * stats::pt(-abs(E[[g]] / se), nrow(M) - 1), q[1, ], q[2, ]); colnames(x)[5:6] <- pct(c(a / 2, 1 - a / 2)); rownames(x) <- names(E[[g]])
    section("Final results", ttl[[g]], tbl(x, "Effects", list(`P values` = "p"))) })
  reg <- lapply(dep, function(j) { p <- rownames(m$D)[m$D[, j] > 0]; s <- summary(stats::lm(S[, j] ~ S[, p, drop = FALSE])); cf <- s$coefficients; rownames(cf) <- c("Intercept", p); colnames(cf) <- c("Coefficient", "Standard error", "T value", "P value"); tbl(cf, paste0(j, " (R-square ", sprintf("%.3f", s$r.squared), ")"), list(`P value` = "p")) })
  r2 <- vapply(dep, function(j) summary(stats::lm(S[, j] ~ S[, rownames(m$D)[m$D[, j] > 0], drop = FALSE]))$r.squared, 0)
  on <- which(m$D > 0, arr.ind = TRUE); se <- apply(M[, seq_len(nrow(on)), drop = FALSE], 2, stats::sd)
  list(sections = c(Filter(Negate(is.null), secs), list(do.call(section, c(list("Final results", "Regression models"), reg)), section("Quality criteria", "R-square", tbl(cbind(`R-square` = r2), "Overview")), section("Final results", "Scores", tbl(S, "Composite scores"), tbl(moments(S), "Descriptives")))),
       canvas = list(paths = lapply(seq_len(nrow(on)), function(k) list(from = m$lv[on[k, 1]], to = m$lv[on[k, 2]], coef = A[on[k, , drop = FALSE]], p = 2 * stats::pt(-abs(A[on[k, , drop = FALSE]] / se[k]), nrow(M) - 1), t = abs(A[on[k, , drop = FALSE]] / se[k]))),
                     items = list(), constructs = lapply(m$cons, function(j) list(name = j, r2 = if (j %in% dep) r2[[j]]))))
}

# ---- CB-SEM through lavaan -----------------------------------------------------------------

cbsem <- function(X, m, set, group = NULL) {
  if (length(m$inter)) fail("Interaction terms are not supported for CB-SEM in this version. Use PLS-SEM or PROCESS.")
  if (m$repeated) fail("CB-SEM does not allow an indicator to belong to several constructs.")
  if (any(m$mode == "B")) fail("CB-SEM needs reflective constructs. Switch these to reflective: ", paste(m$cons[m$mode == "B"], collapse = ", "))
  iv <- paste0("x", seq_along(m$item)); lv <- paste0("f", seq_along(m$cons)); D <- as.data.frame(X[, m$item, drop = FALSE]); names(D) <- iv
  cfa <- isTRUE(set$cfa); syn <- unlist(lapply(seq_along(m$cons), function(j) { b <- which(m$block == j); c(paste(lv[j], "=~", paste(iv[b], collapse = " + ")), if (length(b) == 1) paste(iv[b], "~~ 0*", iv[b])) }))
  if (!cfa) syn <- c(syn, unlist(lapply(m$endo, function(j) paste(lv[match(j, m$cons)], "~", paste(lv[m$D[, j] > 0], collapse = " + ")))))
  # Correlations drawn by the user: between constructs (or their residuals), or between two indicator error terms.
  cr <- lapply(m$cor, function(q) { k <- identical(q$kind, "c"); id <- if (k) lv[match(c(q$a, q$b), m$cons)] else iv[match(c(q$a, q$b), m$item)]
    if (anyNA(id)) fail("A correlation refers to an item that is not in the model: ", q$a, " and ", q$b)
    if (!k && any(lengths(m$items)[m$block[match(c(q$a, q$b), m$item)]] == 1)) fail("A single indicator has no error term, so it cannot be correlated: ", q$a, " and ", q$b); id })
  syn <- c(syn, vapply(cr, function(id) paste(id[1], "~~", id[2]), ""))
  if (!is.null(group)) D$g <- group
  nm <- function(v) { o <- v; k <- match(v, iv); o[!is.na(k)] <- m$item[k[!is.na(k)]]; k <- match(v, lv); o[!is.na(k)] <- m$cons[k[!is.na(k)]]; o }
  run <- function(...) { a <- list(model = syn, data = D, estimator = set$estimator %||% "ML", std.lv = FALSE, ...); if (!is.null(group)) a$group <- "g"
    f <- tryCatch(withCallingHandlers(do.call(if (cfa) lavaan::cfa else lavaan::sem, a), warning = function(w) { warns <<- unique(c(warns, conditionMessage(w))); invokeRestart("muffleWarning") }), error = function(e) fail("lavaan could not estimate the model: ", conditionMessage(e)))
    if (!lavaan::lavInspect(f, "converged")) fail("The CB-SEM estimation did not converge."); f }
  warns <- character(0); FM <- c("chisq", "df", "pvalue", "cfi", "tli", "nfi", "rmsea", "rmsea.ci.lower", "rmsea.ci.upper", "srmr", "gfi", "agfi", "aic", "bic")
  if (!is.null(group)) {
    lev <- list(Configural = NULL, Metric = "loadings", Scalar = c("loadings", "intercepts"), Strict = c("loadings", "intercepts", "residuals")); fs <- lapply(lev, function(g) if (is.null(g)) run() else run(group.equal = g))
    ft <- t(vapply(fs, function(f) lavaan::fitMeasures(f, FM), numeric(length(FM)))); lr <- lapply(2:4, function(k) as.data.frame(lavaan::lavTestLRT(fs[[k - 1]], fs[[k]]))[2, ])
    cmp <- t(vapply(1:3, function(k) c(`Chi-square difference` = lr[[k]][["Chisq diff"]], `df difference` = lr[[k]][["Df diff"]], `P value` = lr[[k]][["Pr(>Chisq)"]], `Delta CFI` = ft[k + 1, "cfi"] - ft[k, "cfi"], `Delta RMSEA` = ft[k + 1, "rmsea"] - ft[k, "rmsea"]), numeric(5))); rownames(cmp) <- c("Metric vs. configural", "Scalar vs. metric", "Strict vs. scalar")
    pe <- lavaan::standardizedSolution(fs[[1]]); gl <- lavaan::lavInspect(fs[[1]], "group.label"); pe <- pe[pe$op %in% c("=~", "~"), ]; if (is.null(pe$group)) pe$group <- 1
    gt <- lapply(seq_along(gl), function(g) { q <- pe[pe$group == g, ]; x <- cbind(Standardized = q$est.std, `Standard error` = q$se, `Z value` = q$z, `P value` = q$pvalue); rownames(x) <- ifelse(q$op == "~", paste0(nm(q$rhs), ARROW, nm(q$lhs)), paste0(nm(q$rhs), " <- ", nm(q$lhs))); tbl(x, paste("Group", gl[g]), list(`P value` = "p")) })
    return(list(sections = list(section("Final results", "Measurement invariance", tbl(cmp, "Model comparison"), tbl(ft, "Fit by model"), note("Invariance holds when the chi-square difference is not significant, or when CFI drops by no more than 0.010.")), do.call(section, c(list("Final results", "Group estimates"), gt)), if (length(warns)) section("Algorithm", "Warnings", note(paste(warns, collapse = "\n")))), canvas = NULL))
  }
  B <- if (isTRUE(set$bootstrap)) set$subsamples %||% 1000 else 0
  f <- if (B) { set.seed(set$seed %||% 12345); progress(.1, "CB-SEM bootstrapping (lavaan)"); run(se = "bootstrap", bootstrap = B, parallel = "snow", ncpus = max(1, min(parallel::detectCores() - 1, 12)), iseed = set$seed %||% 12345) } else run()
  pe <- lavaan::parameterEstimates(f, ci = TRUE, boot.ci.type = if (B) "perc" else NULL, standardized = TRUE); mk <- function(op) { q <- pe[pe$op == op & (op != "~~" | pe$lhs != pe$rhs), ]; if (!nrow(q)) return(NULL)
    x <- cbind(`Unstandardized` = q$est, `Standardized` = q$std.all, `Standard error` = q$se, `Z value` = q$z, `P value` = q$pvalue, `2.5%` = q$ci.lower, `97.5%` = q$ci.upper); rownames(x) <- switch(op, `~` = paste0(nm(q$rhs), ARROW, nm(q$lhs)), `=~` = paste0(nm(q$rhs), " <- ", nm(q$lhs)), paste0(nm(q$lhs), " <-> ", nm(q$rhs))); x }
  std <- lavaan::lavInspect(f, "std"); L <- std$lambda; Phi <- lavaan::lavInspect(f, "cor.lv"); dimnames(Phi) <- list(nm(rownames(Phi)), nm(colnames(Phi))); Phi <- unclass(Phi)[m$cons, m$cons]
  l <- L[cbind(match(iv, rownames(L)), match(lv[m$block], colnames(L)))]; k <- lengths(m$items); R <- stats::cor(D)
  rel <- t(vapply(which(k > 1), function(j) { b <- m$block == j; a <- l[b]; c(`Cronbach's alpha` = k[[j]] / (k[[j]] - 1) * (1 - k[[j]] / sum(R[b, b])), `Composite reliability (rho_c)` = sum(a)^2 / (sum(a)^2 + sum(1 - a^2)), `Average variance extracted (AVE)` = mean(a^2)) }, numeric(3)))
  if (length(rel)) rownames(rel) <- m$cons[k > 1]
  fl <- Phi; fl[upper.tri(fl)] <- NA; diag(fl) <- vapply(seq_along(m$cons), function(j) sqrt(mean(l[m$block == j]^2)), 0); h <- estimate(X, build_model(list(constructs = lapply(seq_along(m$cons), function(j) list(name = m$cons[j], indicators = m$items[[j]], mode = "A")), paths = list()), colnames(X)), list(scheme = "sum"), fit = FALSE)$htmt; h[upper.tri(h)] <- NA
  r2 <- lavaan::lavInspect(f, "rsquare"); r2 <- r2[names(r2) %in% lv]; names(r2) <- nm(names(r2)); mi <- tryCatch(lavaan::modindices(f, sort. = TRUE, maximum.number = 40), error = function(e) NULL)
  ind <- NULL
  if (!cfa && length(m$routes)) { cf <- lavaan::coef(f); V <- lavaan::vcov(f); pn <- function(a, b) paste0(lv[match(b, m$cons)], "~", lv[match(a, m$cons)]); sb <- std$beta; dimnames(sb) <- list(nm(rownames(sb)), nm(colnames(sb)))
    ind <- t(vapply(m$routes, function(r) { id <- mapply(pn, r[-length(r)], r[-1]); b <- cf[id]; e <- prod(b); g <- e / b; s <- sqrt(drop(g %*% V[id, id] %*% g)); c(Unstandardized = e, Standardized = prod(sb[cbind(r[-1], r[-length(r)])]), `Standard error (delta)` = s, `Z value` = e / s, `P value` = 2 * stats::pnorm(-abs(e / s))) }, numeric(5))); rownames(ind) <- vapply(m$routes, paste, "", collapse = ARROW) }
  P <- mk("~"); LO <- mk("=~"); fit <- lavaan::fitMeasures(f, FM); if (!is.null(mi)) { mt <- cbind(`Modification index` = mi$mi, `Expected parameter change` = mi$epc, `Standardized EPC` = mi$sepc.all); rownames(mt) <- paste(nm(mi$lhs), mi$op, nm(mi$rhs)) }
  on <- which(m$D > 0, arr.ind = TRUE); pk <- match(paste0(m$lv[on[, 1]], ARROW, m$lv[on[, 2]]), rownames(P)); ik <- match(paste0(m$item, " <- ", m$cons[m$block]), rownames(LO))
  list(sections = Filter(Negate(is.null), list(if (!is.null(P)) section("Final results", "Path coefficients", tbl(P, "List", list(`P value` = "p"))), if (!is.null(ind)) section("Final results", "Indirect effects", tbl(ind, "Specific indirect effects", list(`P value` = "p"))),
      section("Final results", "Outer loadings", tbl(LO, "List", list(`P value` = "p", Standardized = "loading"))), section("Final results", "Covariances", if (is.null(mk("~~"))) note("None estimated.") else tbl(mk("~~"), "Covariances", list(`P value` = "p")), tbl(Phi, "Latent variable correlations")),
      section("Quality criteria", "Model fit", tbl(cbind(`Estimated model` = unclass(fit)), "Fit summary"), note("Common guidelines: CFI and TLI at least 0.90 (better 0.95), RMSEA at most 0.08 (better 0.06), SRMR at most 0.08.")), if (length(r2)) section("Quality criteria", "R-square", tbl(cbind(`R-square` = r2), "Overview")),
      if (length(rel)) section("Quality criteria", "Construct reliability and validity", tbl(rel, "Overview", list(`Cronbach's alpha` = "rel", `Composite reliability (rho_c)` = "rel", `Average variance extracted (AVE)` = "ave"))), section("Quality criteria", "Discriminant validity", tbl(h, "HTMT", "htmt"), tbl(fl, "Fornell-Larcker criterion")),
      if (!is.null(mi) && nrow(mi)) section("Quality criteria", "Modification indices", tbl(mt, "Largest 40")), section("Algorithm", "Setting", tbl(data.frame(Value = c("lavaan", set$estimator %||% "ML", as.character(nrow(X)), if (B) paste("bootstrap,", B, "samples") else "standard"), row.names = c("Engine", "Estimator", "Observations", "Standard errors")), "Setting"), if (length(warns)) note(paste("lavaan warnings:", paste(warns, collapse = "\n"))) else note("No warnings.")))),
    canvas = list(correlations = lapply(cr, function(id) { q <- pe[pe$op == "~~" & ((pe$lhs == id[1] & pe$rhs == id[2]) | (pe$lhs == id[2] & pe$rhs == id[1])), ][1, ]; list(coef = q$std.all, p = q$pvalue, t = abs(q$z)) }), paths = if (is.null(P)) list() else lapply(seq_len(nrow(on)), function(q) list(from = m$lv[on[q, 1]], to = m$lv[on[q, 2]], coef = P[pk[q], 2], p = P[pk[q], 5], t = abs(P[pk[q], 4]))), items = lapply(seq_along(m$item), function(q) list(construct = m$cons[m$block[q]], item = m$item[q], loading = l[q], weight = NULL, p = LO[ik[q], 5], t = LO[ik[q], 4])), constructs = lapply(m$cons, function(j) list(name = j, r2 = if (j %in% names(r2)) r2[[j]]))))
}

# ---- GSCA through cSEM ---------------------------------------------------------------------

gsca <- function(X, m, set) {
  if (length(m$inter) || m$repeated) fail("GSCA does not support interaction terms or repeated indicators in this version.")
  iv <- paste0("x", seq_along(m$item)); lv <- paste0("f", seq_along(m$cons)); D <- as.data.frame(X[, m$item, drop = FALSE]); names(D) <- iv
  syn <- paste(c(vapply(m$endo, function(j) paste(lv[match(j, m$cons)], "~", paste(lv[m$D[, j] > 0], collapse = " + ")), ""), vapply(seq_along(lv), function(j) paste(lv[j], if (m$mode[j] == "A") "=~" else "<~", paste(iv[m$block == j], collapse = " + ")), "")), collapse = "\n")
  # cSEM labels parameters itself, so estimates are read as matrices and relabelled here.
  one <- function(D) { o <- cSEM::csem(D, syn, .approach_weights = "GSCA", .disattenuate = FALSE)$Estimates; list(P = t(o$Path_estimates[lv[m$cons %in% m$endo], lv, drop = FALSE]), W = t(o$Weight_estimates[lv, iv, drop = FALSE]), L = t(o$Loading_estimates[lv, iv, drop = FALSE]), C = o$Construct_VCV[lv, lv]) }
  progress(.05, "GSCA"); e <- one(D); en <- m$cons[m$cons %in% m$endo]; on <- which(m$D > 0, arr.ind = TRUE); cell <- cbind(seq_along(iv), m$block)
  vec <- function(e) { B <- m$D * 0; B[, en] <- e$P; s <- sign(colSums(e$L * m$M)); B <- B * tcrossprod(s); c(B[on], (e$W[cell]) * s[m$block], (e$L[cell]) * s[m$block]) }
  O <- vec(e); n <- nrow(D); M <- do.call(rbind, replicate_par(set$subsamples %||% 1000, function(i) vec(one(D[sample.int(n, n, TRUE), ])), set, "GSCA bootstrapping")); se <- apply(M, 2, stats::sd); q <- apply(M, 2, stats::quantile, c(.025, .975))
  x <- cbind(`Original sample (O)` = O, `Sample mean (M)` = colMeans(M), `Standard deviation (STDEV)` = se, `T statistics` = tval(O, se), `P values` = 2 * stats::pt(-tval(O, se), nrow(M) - 1), `2.5%` = q[1, ], `97.5%` = q[2, ]); np <- nrow(on); ni <- length(iv)
  rownames(x) <- c(paste0(m$lv[on[, 1]], ARROW, m$lv[on[, 2]]), rep(paste0(m$item, " <- ", m$cons[m$block]), 2)); B <- m$D * 0; B[on] <- O[seq_len(np)]; L <- O[np + ni + seq_len(ni)]
  r2 <- setNames(vapply(en, function(j) { p <- m$D[, j] > 0; k <- match(j, m$cons); s <- solve(e$C[p, p, drop = FALSE], e$C[p, k]); sum(s * e$C[p, k]) }, 0), en)
  J <- length(lv); sse <- sum(1 - r2) + sum(1 - L^2); fitv <- 1 - (sse + J - length(en)) / (J + ni); npar <- ni + ni + np; af <- 1 - (1 - fitv) * (n * ni) / (n * ni - npar)
  rl <- list(`P values` = "p")
  list(sections = list(section("Final results", "Path coefficients", tbl(x[seq_len(np), , drop = FALSE], "List", rl)), section("Final results", "Outer loadings", tbl(x[np + ni + seq_len(ni), , drop = FALSE], "List", rl)), section("Final results", "Outer weights", tbl(x[np + seq_len(ni), , drop = FALSE], "List", rl)),
      section("Quality criteria", "R-square", tbl(cbind(`R-square` = r2), "Overview")), section("Quality criteria", "Model fit", tbl(cbind(Value = c(FIT = fitv, AFIT = af)), "Overall fit"), note("FIT is the share of the total variance of all indicators and constructs that the model explains."))),
    canvas = list(paths = lapply(seq_len(np), function(k) list(from = m$lv[on[k, 1]], to = m$lv[on[k, 2]], coef = x[k, 1], t = x[k, 4], p = x[k, 5])), items = lapply(seq_len(ni), function(k) list(construct = m$cons[m$block[k]], item = m$item[k], loading = L[k], weight = O[np + k], t = x[np + (if (m$mode[m$block[k]] == "B") 0 else ni) + k, 4], p = x[np + (if (m$mode[m$block[k]] == "B") 0 else ni) + k, 5])), constructs = lapply(m$cons, function(j) list(name = j, r2 = if (j %in% en) r2[[j]]))))
}

# ---- Gaussian copula -----------------------------------------------------------------------

# Control function approach with the model re-estimated in every bootstrap sample, plus REndo's
# copulaIMA estimator as an independent robustness check.
copula <- function(X, m, set, pairs) {
  if (!length(pairs)) fail("Mark at least one path with the Gaussian copula tool first."); if (length(m$inter)) fail("The Gaussian copula approach is not available together with interaction terms in this version.")
  tg <- unique(vapply(pairs, function(p) p[[2]], "")); n <- nrow(X)
  # Adjusted empirical distribution function (Liengaard et al. 2025).
  term <- function(x) stats::qnorm(1 / (2 * length(x)) + (length(x) - 1) / length(x) * rank(x, ties.method = "max") / length(x))
  run <- function(X) { Y <- lv_scores(estimate(X, m, set, fit = FALSE), m); unlist(lapply(setNames(nm = tg), function(j) { p <- rownames(m$D)[m$D[, j] > 0]; g <- vapply(Filter(function(q) q[[2]] == j, pairs), function(q) q[[1]], ""); G <- vapply(g, function(k) term(Y[, k]), numeric(nrow(Y))); Z <- cbind(1, Y[, p, drop = FALSE], G); b <- solve(crossprod(Z), crossprod(Z, Y[, j]))[-1]; setNames(b, c(paste0(p, ARROW, j), paste0("GC (", g, ")", ARROW, j))) }), use.names = TRUE) }
  O <- run(X); names(O) <- sub("^.*?\\.(?=.* -> )", "", names(O), perl = TRUE); M <- do.call(rbind, replicate_par(set$subsamples %||% 10000, function(i) run(X[sample.int(n, n, TRUE), , drop = FALSE]), set, "Gaussian copula", 0, .8)); se <- apply(M, 2, stats::sd); q <- apply(M, 2, stats::quantile, c(.025, .975))
  x <- cbind(`Original sample (O)` = O, `Sample mean (M)` = colMeans(M), `Standard deviation (STDEV)` = se, `T statistics` = tval(O, se), `P values` = 2 * stats::pt(-tval(O, se), nrow(M) - 1), `2.5%` = q[1, ], `97.5%` = q[2, ]); rownames(x) <- names(O)
  Y <- lv_scores(estimate(X, m, set, fit = FALSE), m); src <- unique(vapply(pairs, function(p) p[[1]], "")); mo <- moments(Y[, src, drop = FALSE])
  nt <- t(vapply(src, function(k) { z <- (Y[, k] - mean(Y[, k])) / stats::sd(Y[, k]); s <- sort(z); u <- stats::pnorm(s); W <- 1 / (12 * n) + sum((u - (2 * seq_len(n) - 1) / (2 * n))^2); ws <- W * (1 + .5 / n); c(`Cramér-von Mises statistic` = W, `Cramér-von Mises p value` = if (ws < .0275) 1 - exp(-13.953 + 775.5 * ws - 12542.61 * ws^2) else if (ws < .051) 1 - exp(-5.903 + 179.546 * ws - 1515.29 * ws^2) else if (ws < .092) exp(.886 - 31.62 * ws + 10.897 * ws^2) else if (ws < 1.1) exp(1.111 - 34.242 * ws + 12.832 * ws^2) else 7.37e-10, Skewness = mo[k, "Skewness"], `Excess kurtosis` = mo[k, "Excess kurtosis"]) }, numeric(4)))
  progress(.85, "REndo cross-check")
  rendo <- lapply(tg, function(j) { p <- rownames(m$D)[m$D[, j] > 0]; g <- vapply(Filter(function(q) q[[2]] == j, pairs), function(q) q[[1]], ""); D <- as.data.frame(Y[, c(j, p)]); names(D) <- c("y", paste0("x", seq_along(p))); f <- stats::as.formula(paste("y ~", paste(names(D)[-1], collapse = " + "), "|", paste0("continuous(", paste(paste0("x", match(g, p)), collapse = ", "), ")")))
    r <- tryCatch({ set.seed(set$seed %||% 12345); suppressWarnings(REndo::copulaIMA(f, data = D, num.boots = 200, verbose = FALSE)) }, error = function(e) conditionMessage(e)); if (is.character(r)) return(note("REndo could not estimate ", j, ": ", r))
    b <- stats::coef(r); s <- tryCatch(sqrt(diag(stats::vcov(r))), error = function(e) rep(NA, length(b))); nn <- names(b); for (k in rev(seq_along(p))) nn <- gsub(paste0("x", k, "_cop"), paste0("GC (", p[k], ")"), nn, fixed = TRUE); for (k in rev(seq_along(p))) nn <- gsub(paste0("x", k, "\\b"), p[k], nn); y <- cbind(Coefficient = b, `Bootstrap SE (200)` = s[names(b)]); rownames(y) <- nn; tbl(y, paste("Dependent construct:", j)) })
  list(section("Final results", "Gaussian copula", tbl(x, "Path coefficients with copula terms", list(`P values` = "p")), note("A significant GC term points to endogeneity in that path. If it is not significant, the regular path coefficient can be kept.")), section("Quality criteria", "Non-normality of regressors", tbl(nt, "Normality test"), note("The approach needs non-normal regressors: the Cramér-von Mises p value should be below 0.05.")), do.call(section, c(list("Final results", "REndo cross-check (copulaIMA)"), rendo)))
}

power_table <- function(set) {
  a <- set$alpha %||% .05; pw <- set$power %||% .8; k <- (stats::qnorm(1 - a) + stats::qnorm(pw))^2; b <- c(.05, .1, .11, .15, .2, .25, .3, .35, .4, .45, .5); n <- set$n
  x <- cbind(`Required sample size` = ceiling(k / b^2)); if (length(n)) x <- cbind(x, `Power with your sample` = stats::pnorm(abs(b) * sqrt(n) - stats::qnorm(1 - a))); rownames(x) <- sprintf("|path| = %.2f", b); x
}
