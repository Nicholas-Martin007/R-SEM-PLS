# Turns results into one generic report format that the interface can render without knowing
# anything about the method: sections (group + name) that hold tables, charts or notes.

tbl <- function(x, name = NULL, rule = NULL, corner = "") {
  if (is.null(x) || !NROW(x)) return(note("No results for this model."))
  if (!is.data.frame(x) && is.null(dim(x))) x <- cbind(Value = x)
  rn <- if (is.data.frame(x) && is.character(attr(x, "row.names")) || is.matrix(x)) rownames(x)
  cols <- if (is.data.frame(x)) as.list(x) else lapply(seq_len(ncol(x)), function(j) x[, j])
  cols <- lapply(cols, function(v) { v <- unname(v); if (is.numeric(v)) v[!is.finite(v)] <- NA; I(v) })
  list(kind = "table", name = name, corner = corner, columns = I(as.character(colnames(x))), rows = I(as.character(rn %||% seq_len(NROW(x)))),
       cells = unname(cols), rule = rule)
}
note <- function(...) list(kind = "note", text = paste0(...))
chart <- function(type, name, ...) list(kind = "chart", type = type, name = name, ...)
section <- function(group, name, ...) list(group = group, name = name, blocks = Filter(Negate(is.null), list(...)))
bars <- function(v, name, line = NULL) { v <- v[is.finite(v)]; if (length(v)) chart("bar", name, labels = I(names(v)), values = I(unname(v)), line = line) }
as_list <- function(v) as.list(v)
sel <- function(M) { M[M == 0 | is.na(M)] <- NA; M[rowSums(!is.na(M)) > 0, colSums(!is.na(M)) > 0, drop = FALSE] }

# ---- PLS-SEM algorithm report --------------------------------------------------------------

pls_sections <- function(e, m, set, X) {
  D <- m$D; pr <- parameters(e, m); Bm <- ifelse(D > 0, e$B, NA)
  rn <- rownames(D)[rowSums(D) > 0]; cn <- colnames(D)[colSums(D) > 0]
  reach <- total_effects(D) > 0; ind <- (reach & e$indirect != 0)
  cut <- function(A, keep) { A[!keep] <- NA; A[rowSums(keep) > 0, colSums(keep) > 0, drop = FALSE] }
  L <- ifelse(m$M > 0, e$L, NA); W <- ifelse(m$M > 0, e$W, NA)
  rel <- cbind(`Cronbach's alpha` = e$alpha, `Composite reliability (rho_a)` = e$rhoA, `Composite reliability (rho_c)` = e$rhoC, `Average variance extracted (AVE)` = e$ave)
  rel <- rel[!is.na(e$alpha), , drop = FALSE]
  fl <- e$C; fl[upper.tri(fl)] <- NA; diag(fl) <- ifelse(is.na(e$ave), NA, sqrt(e$ave))
  ht <- e$htmt; ht[upper.tri(ht)] <- NA; ht <- ht[rowSums(!is.na(e$htmt)) > 0, colSums(!is.na(e$htmt)) > 0, drop = FALSE]
  vo <- unlist(lapply(seq_along(m$cons), function(j) { b <- e$blocks[[j]]
    v <- tryCatch(diag(solve(e$R[b, b, drop = FALSE])), error = function(x) rep(NA, length(b))); setNames(v, m$item[b]) }))
  Y <- lv_scores(e, m); st <- moments(Y)
  fit <- cbind(`Saturated model` = e$fit$saturated, `Estimated model` = e$fit$estimated)
  n <- e$n; ic <- t(vapply(names(e$r2), function(j) {
    k <- sum(D[, j]) + 1; s <- (1 - e$r2[[j]]) * (n - 1)
    c(AIC = n * (log(s / n) + 2 * k / n), AICu = n * (log(s / (n - k)) + 2 * k / n), AICc = n * (log(s / n) + (n + k) / (n - k - 2)),
      BIC = n * (log(s / n) + k * log(n) / n), HQ = n * (log(s / n) + 2 * k * log(log(n)) / n), HQc = n * (log(s / n) + 2 * k * log(log(n)) / (n - k - 2)))
  }, numeric(6)))
  U <- e$scaling$sd; wu <- e$W / U[m$item]; sdl <- 1 / colSums(wu)
  Bu <- Bm[m$cons, m$cons, drop = FALSE] * outer(1 / sdl, sdl)
  resid <- vapply(m$endo, function(j) { p <- rownames(D)[D[, j] > 0]; Yc <- Y[, p, drop = FALSE]; Yc <- Yc - rep(colMeans(Yc), each = n); drop(Y[, j] - Yc %*% e$B[p, j]) }, numeric(n))
  slopes <- lapply(m$inter, function(i) simple_slope(e, m, i))
  spec <- pr$specific
  c(list(
    section("Final results", "Path coefficients", tbl(cut(e$B, D > 0), "Matrix"), tbl(cbind(`Path coefficients` = pr$paths), "List"), bars(pr$paths, "Chart"),
            if (!length(m$inter)) tbl(cut(Bu, D[m$cons, m$cons] > 0), "Unstandardized")),
    section("Final results", "Indirect effects", tbl(cut(e$indirect, ind), "Total indirect effects"),
            if (length(spec)) tbl(cbind(`Specific indirect effects` = spec), "Specific indirect effects"), bars(spec, "Chart")),
    section("Final results", "Total effects", tbl(cut(e$total, reach), "Matrix"), tbl(cbind(`Total effects` = pr$total), "List"), bars(pr$total, "Chart")),
    section("Final results", "Outer loadings", tbl(L, "Matrix", "loading"), tbl(cbind(`Outer loadings` = pr$loadings), "List", "loading")),
    section("Final results", "Outer weights", tbl(W, "Matrix"), tbl(cbind(`Outer weights` = pr$weights), "List")),
    section("Final results", "Latent variables", tbl(Y, "Scores"), tbl(stats::cor(Y), "Correlations"), tbl(stats::cov(Y), "Covariances"), tbl(st, "Descriptives")),
    section("Final results", "Residuals", tbl(resid, "Inner model residual scores"), tbl(moments(resid), "Inner model residual descriptives"),
            if (!m$repeated) tbl(e$R - e$sigma$saturated, "Outer model residual correlations"))),
    if (length(slopes)) list(do.call(section, c(list("Final results", "Simple slope analysis"), slopes))),
    list(
    section("Quality criteria", "R-square", tbl(cbind(`R-square` = e$r2, `R-square adjusted` = e$r2adj), "Overview"), bars(e$r2, "R-square chart"), bars(e$r2adj, "R-square adjusted chart")),
    section("Quality criteria", "f-square", tbl(cut(e$f2, D > 0), "Matrix", "f2"), tbl(cbind(`f-square` = pr$f2), "List", "f2"), bars(pr$f2, "Chart", .15)),
    section("Quality criteria", "Construct reliability and validity",
            if (nrow(rel)) tbl(rel, "Overview", list(`Cronbach's alpha` = "rel", `Composite reliability (rho_a)` = "rel", `Composite reliability (rho_c)` = "rel", `Average variance extracted (AVE)` = "ave"))
            else note("Reliability needs at least one reflective construct with two or more indicators."),
            bars(e$alpha, "Cronbach's alpha", .7), bars(e$rhoA, "rho_a", .7), bars(e$rhoC, "rho_c", .7), bars(e$ave, "AVE", .5)),
    section("Quality criteria", "Discriminant validity", if (length(ht)) tbl(ht, "HTMT - matrix", "htmt"), if (length(pr$htmt)) tbl(cbind(HTMT = pr$htmt), "HTMT - list", "htmt"), bars(pr$htmt, "HTMT - chart", .9),
            tbl(fl, "Fornell-Larcker criterion"), tbl(e$cross[!duplicated(m$item), , drop = FALSE], "Cross loadings")),
    section("Quality criteria", "Collinearity statistics (VIF)", tbl(cbind(VIF = vo), "Outer model - list", "vif"), tbl(cut(e$vif, D > 0), "Inner model - matrix", "vif"),
            tbl(cbind(VIF = setNames(e$vif[D > 0], names(pr$paths))), "Inner model - list", "vif")),
    section("Quality criteria", "Model fit", tbl(fit, "Fit summary"), gof_table(e, m), note("Reflective blocks use the common factor model, formative blocks the composite model. SRMR below 0.08 is usually read as good fit."), note("GoF is the square root of mean AVE times mean R-square, over reflective constructs with several indicators. Common labels: 0.10 small, 0.25 medium, 0.36 large. Henseler and Sarstedt (2013) showed that GoF cannot separate valid from invalid models, so report SRMR as well.")),
    section("Quality criteria", "Model selection criteria", tbl(ic, "Overview"), note("Use these to compare models with the same endogenous construct: lower is better. BIC is the recommended criterion for prediction-oriented selection.")),
    section("Algorithm", "Setting", tbl(settings_table(set, m, nrow(X)), "Setting")),
    section("Algorithm", "Stop criterion changes", if (length(e$changes)) tbl(cbind(`Largest weight change` = setNames(e$changes, paste("Iteration", seq_along(e$changes)))), "Iterations") else note("This weighting scheme does not iterate.")),
    section("Model and data", "Inner model", tbl(D, "Inner model")),
    section("Model and data", "Outer model", tbl(m$M, "Outer model")),
    section("Model and data", "Indicator data", tbl(X, "Original"), tbl(e$scaling$Z, "Standardized"), tbl(stats::cor(X), "Correlations"), tbl(moments(X), "Descriptives"))))
}

moments <- function(X) {
  X <- as.matrix(X)
  t(apply(X, 2, function(v) { v <- v[!is.na(v)]; n <- length(v); s <- stats::sd(v); z <- (v - mean(v)) / s
    c(Mean = mean(v), Median = stats::median(v), `Observed min` = min(v), `Observed max` = max(v), `Standard deviation` = s,
      `Excess kurtosis` = n * (n + 1) / ((n - 1) * (n - 2) * (n - 3)) * sum(z^4) - 3 * (n - 1)^2 / ((n - 2) * (n - 3)),
      Skewness = n / ((n - 1) * (n - 2)) * sum(z^3), `Observations used` = n) }))
}

settings_table <- function(set, m, n) {
  v <- c(`Observations used` = n, `Weighting scheme` = set$scheme %||% "path", `Maximum iterations` = set$maxit %||% 3000, `Stop criterion` = paste0("10^-", set$stop %||% 7),
         `Missing values` = set$missing %||% "mean", `Consistent PLS` = if (isTRUE(set$consistent)) "yes" else "no",
         `Weighting vector` = set$weight %||% "none", `Subsamples / permutations` = set$subsamples %||% set$permutations %||% "-", `Interval method` = set$ci %||% "-",
         `Test type` = set$tails %||% "-", `Significance level` = set$alpha %||% "-", `Random seed` = set$seed %||% 12345,
         `Interaction terms` = if (length(m$inter)) "two-stage, product term not re-standardized" else "none")
  data.frame(Value = as.character(v), row.names = names(v))
}

# Goodness of Fit after Tenenhaus et al. (2005), still asked for in many theses.
gof_table <- function(e, m) {
  k <- m$cons[m$mode == "A" & lengths(m$items) > 1]; if (!length(k) || !length(e$r2)) return(NULL)
  a <- mean(unlist(e$ave[k])); r <- mean(unlist(e$r2)); tbl(cbind(Value = c(`Mean AVE` = a, `Mean R-square` = r, GoF = sqrt(a * r))), "Goodness of Fit (GoF)")
}

simple_slope <- function(e, m, i) {
  if (length(unique(i$factors)) == 1) {
    x <- seq(-2, 2, .1); f <- i$factors[1]; y <- e$B[f, i$target] * x + e$B[i$name, i$target] * x^2
    return(chart("line", i$name, x = I(x), series = list(list(name = "Quadratic effect", y = I(y))), xlab = f, ylab = i$target))
  }
  # Every lower-order interaction of the same constructs on the same outcome belongs in the slope as well.
  x <- c(-1, 1); f <- i$factors; b <- e$B[, i$target]; sub <- Filter(function(k) k$target == i$target && all(k$factors %in% f), m$inter)
  y <- function(at) b[f[1]] * x + sum(b[f[-1]] * at) + Reduce(`+`, lapply(sub, function(k) b[k$name] * Reduce(`*`, lapply(k$factors, function(q) if (q == f[1]) x else at[[q]]))))
  grid <- if (length(f) == 2) lapply(c(-1, 0, 1), function(z) c(z)) else list(c(-1, -1), c(1, -1), c(-1, 1), c(1, 1))
  chart("line", paste(f[1], "x", paste(f[-1], collapse = " x ")), x = I(x), xlab = f[1], ylab = i$target, series = lapply(grid, function(z)
    list(name = paste(f[-1], "at", c("-1 SD", "Mean", "+1 SD")[z + 2], collapse = ", "), y = I(unname(y(setNames(z, f[-1])))))))
}

canvas_values <- function(e, m, b = NULL, set = NULL) {
  on <- which(m$D > 0, arr.ind = TRUE); g <- function(group) if (!is.null(b)) boot_table(b, set, group)
  P <- g("paths"); L <- g("loadings"); W <- g("weights"); ex <- function(t, k) if (is.null(t)) NULL else list(t = t$t[k], p = t$p[k])
  list(paths = lapply(seq_len(nrow(on)), function(k) c(list(from = m$lv[on[k, 1]], to = m$lv[on[k, 2]], coef = e$B[on[k, , drop = FALSE]], total = e$total[on[k, , drop = FALSE]], f2 = e$f2[on[k, , drop = FALSE]]), ex(P, k))),
       items = lapply(seq_along(m$item), function(k) { j <- m$block[k]; f <- m$mode[j] == "B"
         c(list(construct = m$cons[j], item = m$item[k], loading = e$L[k, j], weight = e$W[k, j]), ex(if (f) W else L, k)) }),
       constructs = lapply(m$cons, function(j) list(name = j, r2 = if (j %in% names(e$r2)) e$r2[[j]], r2adj = if (j %in% names(e$r2)) e$r2adj[[j]],
         ave = e$ave[[j]], alpha = e$alpha[[j]], rhoA = e$rhoA[[j]], rhoC = e$rhoC[[j]])))
}

pct <- function(q) sprintf("%.1f%%", 100 * q)
boot_blocks <- function(b, set, group) {
  t <- boot_table(b, set, group); if (is.null(t)) return(list(note("Not applicable to this model.")))
  mk <- function(...) { x <- cbind(...); rownames(x) <- t$labels; x }
  k <- which(names(PARAM_TITLES) == group)
  a <- mk(`Original sample (O)` = t$O, `Sample mean (M)` = t$mean, `Standard deviation (STDEV)` = t$sd, `T statistics (|O/STDEV|)` = t$t, `P values` = t$p)
  ci <- mk(`Original sample (O)` = t$O, `Sample mean (M)` = t$mean, t$lo, t$hi); colnames(ci)[3:4] <- pct(t$q)
  cb <- mk(`Original sample (O)` = t$O, `Sample mean (M)` = t$mean, Bias = t$bias, t$lo, t$hi); colnames(cb)[4:5] <- pct(t$q)
  bca <- identical(set$ci, "bca")
  list(if (group %in% c("htmt", "lvcor", "ave", "rhoC", "rhoA", "alpha")) tbl(a, "Mean, STDEV, T values, p values") else tbl(a, "Mean, STDEV, T values, p values", list(`P values` = "p")),
       tbl(if (bca) cb else ci, if (bca) "Confidence intervals bias corrected (BCa)" else "Confidence intervals"),
       if (group %in% c("paths", "specific", "total", "indirect")) histogram(b, group, t$labels))
}

histogram <- function(b, group, labels) {
  M <- b$M[, startsWith(names(b$O), paste0(group, "\r")), drop = FALSE]
  chart("hist", "Histogram", items = lapply(seq_along(labels), function(k) {
    v <- M[, k]; if (stats::sd(v) < 1e-10) return(list(name = labels[k], mids = I(v[1]), counts = I(length(v))))
    h <- graphics::hist(v, breaks = 40, plot = FALSE); list(name = labels[k], mids = I(h$mids), counts = I(h$counts))
  }))
}
