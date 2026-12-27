# Entry point: Rscript worker.R <engine folder> <request.json> <response.json>
# Reads one calculation request, runs it and writes one report. Progress goes to stderr.
arg <- commandArgs(TRUE)
for (f in c("core.R", "methods.R", "report.R", "other_models.R")) source(file.path(arg[1], f), encoding = "UTF-8")

main <- function(q) {
  set <- q$settings %||% list(); cols <- as.character(unlist(q$columns))
  d <- utils::read.csv(q$csv, header = FALSE, na.strings = c("", "NA"), colClasses = "numeric"); names(d) <- cols
  calc <- q$calc; done <- function(sections, canvas = NULL, ...) list(sections = Filter(Negate(is.null), sections), canvas = canvas, ...)

  # Methods that work on variables instead of a path model
  if (calc == "regression") return(done(regression(d, set$dependent, as.character(unlist(set$independent)), set)))
  if (calc == "pca") {
    v <- as.character(unlist(set$variables)); if (length(v) < 2) fail("Choose at least two variables.")
    X <- as.matrix(stats::na.omit(d[, v])); R <- stats::cor(X); if (anyNA(R)) fail("A selected variable has zero variance.")
    e <- eigen(R, symmetric = TRUE); keep <- max(1, sum(e$values > 1)); L <- e$vectors[, 1:keep, drop = FALSE] %*% diag(sqrt(e$values[1:keep]), keep); L <- L * rep(ifelse(colSums(L) < 0, -1, 1), each = nrow(L))
    dimnames(L) <- list(v, paste("Component", 1:keep)); ev <- cbind(Eigenvalue = e$values, `Explained variance (%)` = 100 * e$values / length(v), `Cumulative (%)` = 100 * cumsum(e$values) / length(v)); rownames(ev) <- paste("Component", seq_along(v))
    rot <- if (keep > 1) { r <- unclass(stats::varimax(L)$loadings); dimnames(r) <- dimnames(L); r }
    Ri <- tryCatch(solve(R), error = function(e) NULL); n <- nrow(X); p <- length(v)
    ad <- if (!is.null(Ri)) { P <- -Ri / sqrt(tcrossprod(diag(Ri))); o <- lower.tri(R); ch <- -(n - 1 - (2 * p + 5) / 6) * log(det(R)); c(KMO = sum(R[o]^2) / (sum(R[o]^2) + sum(P[o]^2)), `Bartlett chi-square` = ch, df = p * (p - 1) / 2, `Bartlett p value` = stats::pchisq(ch, p * (p - 1) / 2, lower.tail = FALSE)) }
    return(done(list(section("Final results", "Eigenvalues", tbl(ev, "Overview"), chart("line", "Scree plot", x = I(seq_along(v)), xlab = "Component", ylab = "Eigenvalue", series = list(list(name = "Eigenvalue", y = I(e$values))))),
      section("Final results", "Component loadings", tbl(L, "Unrotated"), if (!is.null(rot)) tbl(rot, "Varimax"), tbl(cbind(Communality = setNames(rowSums(L^2), v)), "Communalities")), section("Quality criteria", "Sampling adequacy", if (is.null(ad)) note("The correlation matrix is singular.") else tbl(cbind(Value = ad), "KMO and Bartlett")))))
  }
  if (calc == "describe") return(done(list(section("Data", "Indicators", tbl(moments(d[, colSums(!is.na(d)) > 3, drop = FALSE]), "Descriptives"), tbl(stats::cor(d, use = "pairwise"), "Correlations")))))
  if (calc == "power") return(done(list(section("Final results", "Sample size and power", tbl(power_table(c(set, n = nrow(d))), "Overview"), note("Inverse square root method (Kock & Hadaya 2018). Your data file has ", nrow(d), " observations.")))))

  m <- build_model(q$model, cols); m$cor <- q$model$correlations
  w <- if (length(set$weight) && nzchar(set$weight)) d[[set$weight]]
  p <- prepare_data(d, m, set, w); X <- p$X; w <- p$w
  if (!is.null(w) && !(calc %in% c("pls", "bootstrap"))) fail("A weighting vector is available for the PLS-SEM algorithm and bootstrapping only.")
  grp <- function() {
    g <- d[[set$group]][p$keep]; if (is.null(g)) fail("Choose a grouping variable."); a <- g %in% unlist(set$valuesA); b <- g %in% unlist(set$valuesB)
    if (any(a & b)) fail("Groups A and B overlap."); if (min(sum(a), sum(b)) < 10) fail("Each group needs at least 10 observations (A: ", sum(a), ", B: ", sum(b), ")."); list(a = a, b = b)
  }
  gname <- function(k) paste0(set$group, " = ", paste(unlist(set[[k]]), collapse = "/"))
  strip <- function(x) sub("^[^\r]*\r", "", x)
  by_param <- function(nm, tab, rule) lapply(names(PARAM_TITLES), function(g) { k <- startsWith(nm, paste0(g, "\r")); if (!any(k)) return(NULL); t <- tab[k, , drop = FALSE]; rownames(t) <- strip(nm[k]); section("Final results", PARAM_TITLES[[g]], tbl(t, "Overview", rule)) })
  drop0 <- function(l) Filter(Negate(is.null), l)

  if (calc == "pls") {
    e <- estimate(X, m, set, w)
    r <- done(pls_sections(e, m, set, X), canvas_values(e, m), scores = list(names = I(m$lv), rows = lv_scores(e, m), keep = I(which(p$keep))))
    if (!e$converged) r$warning <- "The PLS algorithm did not converge. Do not interpret these results."
    return(r)
  }
  if (calc == "bootstrap") {
    full <- isTRUE(set$complete); b <- bootstrap(X, m, set, w, 0, if (full) .6 else 1); e <- b$est
    groups <- if (full) names(PARAM_TITLES) else c("paths", "indirect", "specific", "total", "loadings", "weights")
    s <- lapply(groups, function(g) do.call(section, c(list(if (g %in% c("paths", "indirect", "specific", "total", "loadings", "weights")) "Final results" else "Quality criteria", PARAM_TITLES[[g]]), boot_blocks(b, set, g))))
    if (full) { if (!is.null(w)) f <- NULL else f <- fit_bootstrap(X, m, set, e)
      s <- c(s, list(if (length(f)) section("Quality criteria", "Model fit", tbl(f$saturated, "Saturated model"), tbl(f$estimated, "Estimated model"), note("Exact fit holds when the original value is below the 95% bound.")) else section("Quality criteria", "Model fit", note("The exact fit test is not available for this model.")))) }
    s <- c(s, list(section("Algorithm", "Setting", tbl(settings_table(set, m, nrow(X)), "Setting"), note(b$B - b$failed, " of ", b$B, " bootstrap samples were used."))))
    r <- done(s, canvas_values(e, m, b, set)); if (b$failed) r$warning <- paste(b$failed, "bootstrap samples could not be estimated and were left out."); return(r)
  }
  if (calc == "predict") {
    r <- plspredict(X, m, set); cn <- function(b) c("PLS-SEM average loss", paste(b, "average loss"), "Average loss difference", "t value", "p value"); a <- r$cv_ia; b <- r$cv_lm; colnames(a) <- cn("IA"); colnames(b) <- cn("LM")
    return(done(list(section("Final results", "LV prediction summary", tbl(r$lv, "Overview", list(`Q²predict` = "q2"))), section("Final results", "MV prediction summary", tbl(r$mv, "Overview", list(`Q²predict` = "q2", `PLS-SEM_RMSE` = "vsLM_RMSE", `PLS-SEM_MAE` = "vsLM_MAE")), bars(setNames(r$mv[, 1], rownames(r$mv)), "Q²predict chart")),
      section("Final results", "CVPAT", tbl(a, "PLS-SEM vs. indicator average (IA)", list(`p value` = "p")), tbl(b, "PLS-SEM vs. linear model (LM)", list(`p value` = "p")), note("A negative loss difference means that the PLS model predicts better than the benchmark.")), section("Final results", "Prediction errors", tbl(r$errors, "MV errors (last repetition)"), tbl(moments(r$errors), "MV error descriptives"), chart("hist", "MV error histogram", items = lapply(colnames(r$errors), function(k) { h <- graphics::hist(r$errors[, k], breaks = 25, plot = FALSE); list(name = k, mids = I(h$mids), counts = I(h$counts)) }))))))
  }
  if (calc == "blindfolding") { r <- blindfold(X, m, set); return(done(list(section("Final results", "Construct cross-validated redundancy", tbl(r$redundancy, "Total", list(`Q² (=1-SSE/SSO)` = "q2"))), section("Final results", "Construct cross-validated communality", tbl(r$communality, "Total"))))) }
  if (calc == "ipma") {
    r <- ipma(X, m, set); mv <- r$mv; rownames(mv) <- make.unique(r$mv_names)
    o <- done(list(section("Final results", "Importance-performance map", tbl(r$lv, "Constructs"), chart("scatter", paste("Construct map:", r$target), x = I(r$lv[, 1]), y = I(r$lv[, 2]), labels = I(rownames(r$lv)), xlab = paste("Importance (total effect on", paste0(r$target, ")")), ylab = "Performance (0-100)", means = TRUE), tbl(mv, "Indicators"), chart("scatter", paste("Indicator map:", r$target), x = I(mv[, 1]), y = I(mv[, 2]), labels = I(rownames(mv)), xlab = "Importance", ylab = "Performance (0-100)", means = TRUE)),
      section("Final results", "Total effects", tbl(cbind(Standardized = r$std, Unstandardized = r$lv[, 1]), "Total effects on target")), section("Final results", "Target performance", tbl(cbind(Performance = setNames(r$target_perf, r$target)), "Overview"))))
    if (r$negative) o$warning <- "Some outer weights are negative. IPMA results are only meaningful when all outer weights are positive."; return(o)
  }
  if (calc == "mga") {
    g <- grp(); r <- mga_boot(X[g$a, ], X[g$b, ], m, set); nm <- names(r$diff)
    mk <- function(...) { x <- cbind(...); rownames(x) <- nm; x }; P <- list(`p value` = "p", `2-tailed p value (A vs B)` = "p")
    a <- mk(Difference = r$diff, `1-tailed p value (A vs B)` = r$p1, `2-tailed p value (A vs B)` = r$p2); b <- mk(Difference = r$diff, `t value` = r$t, `p value` = r$pt); c3 <- mk(Difference = r$diff, `t value` = r$tw, df = r$dfw, `p value` = r$pw)
    s <- lapply(c("paths", "specific", "total", "loadings", "weights", "r2"), function(k) { i <- startsWith(nm, paste0(k, "\r")); if (!any(i)) return(NULL); cut <- function(x) { x <- x[i, , drop = FALSE]; rownames(x) <- strip(rownames(x)); x }; ta <- boot_table(r$a, set, k); tb <- boot_table(r$b, set, k); gt <- cbind(`Original (A)` = ta$O, `Original (B)` = tb$O, `STDEV (A)` = ta$sd, `STDEV (B)` = tb$sd, `t value (A)` = ta$t, `t value (B)` = tb$t, `p value (A)` = ta$p, `p value (B)` = tb$p); rownames(gt) <- ta$labels; ci <- cbind(ta$O, ta$lo, ta$hi, tb$O, tb$lo, tb$hi); dimnames(ci) <- list(ta$labels, c("Original (A)", paste(pct(ta$q), "(A)"), "Original (B)", paste(pct(ta$q), "(B)")))
      section("Final results", PARAM_TITLES[[k]], tbl(cut(a), "Bootstrap MGA", P), tbl(cut(b), "Parametric test", P), tbl(cut(c3), "Welch-Satterthwaite test", P), tbl(gt, "Bootstrapping results by group", list(`p value (A)` = "p", `p value (B)` = "p")), tbl(ci, "Confidence intervals")) })
    return(done(c(drop0(s), list(section("Algorithm", "Groups", tbl(cbind(Observations = setNames(c(r$a$n, r$b$n), c(paste("A:", gname("valuesA")), paste("B:", gname("valuesB"))))), "Groups"), note("Establish measurement invariance (MICOM, in the permutation analysis) before you interpret group differences."))))))
  }
  if (calc == "permutation") {
    g <- grp(); r <- permutation(X[g$a, ], X[g$b, ], m, set); fx <- function(x) { i <- match(c("lo", "hi"), colnames(x)); colnames(x)[i] <- pct(r$q); x }
    t0 <- cbind(`Original (A)` = r$a, `Original (B)` = r$b, fx(r$diff)); P <- list(`Permutation p value` = "p")
    return(done(c(drop0(by_param(r$names, t0, P)), list(section("Quality criteria", "MICOM", tbl(r$step2, "Step 2: compositional invariance", list(`Permutation p value` = "pinv")), tbl(fx(r$mean), "Step 3a: equal means", list(`Permutation p value` = "p")), tbl(fx(r$var), "Step 3b: equal variances", list(`Permutation p value` = "p")), note("Partial invariance: step 2 p value of at least 0.05. Full invariance: the step 3 p values are also not significant (above 0.05).")),
      section("Algorithm", "Groups", tbl(cbind(Observations = setNames(c(sum(g$a), sum(g$b)), c(paste("A:", gname("valuesA")), paste("B:", gname("valuesB"))))), "Groups"), note(r$used, " permutations were used."))))))
  }
  if (calc %in% c("fimix", "pos")) {
    K <- set$segments %||% 2; e <- estimate(X, m, set, fit = FALSE); Y <- lv_scores(e, m); on <- which(m$D > 0, arr.ind = TRUE); lab <- paste0(m$lv[on[, 1]], ARROW, m$lv[on[, 2]])
    if (calc == "fimix") {
      fs <- lapply(seq_len(max(K, set$upto %||% K)), function(k) { progress(k / (max(K, set$upto %||% K) + 1), paste("FIMIX-PLS,", k, "segments")); fimix(Y, m, k, set) }); ok <- !vapply(fs, is.null, NA); f <- fs[[K]]; if (is.null(f)) fail("FIMIX-PLS found no admissible solution with ", K, " segments.")
      cr <- vapply(fs[ok], function(z) z$crit, numeric(9)); colnames(cr) <- paste(which(ok), "segment(s)")
      B <- vapply(seq_len(K), function(k) vapply(seq_len(nrow(on)), function(i) f$par[[k]][[m$lv[on[i, 2]]]]$b[[m$lv[on[i, 1]]]], 0), numeric(nrow(on))); B <- matrix(B, nrow(on), dimnames = list(lab, paste("Segment", seq_len(K)))); r2 <- f$r2; colnames(r2) <- colnames(B); seg <- max.col(f$P, "first"); pr <- f$P; colnames(pr) <- colnames(B)
      sz <- cbind(`Relative size` = f$pk, Observations = tabulate(seg, K)); rownames(sz) <- colnames(B)
      return(done(list(section("Final results", "Path coefficients", tbl(cbind(`Global model` = e$B[on], B), "Overview")), section("Final results", "Segment sizes", tbl(sz, "Overview")), section("Quality criteria", "Fit indices", tbl(cr, "Information criteria"), note("Choose the number of segments where AIC3 and CAIC, or AIC4 and BIC, agree on the minimum. Entropy above 0.50 means the segments are well separated.")), section("Quality criteria", "R-square", tbl(cbind(`Global model` = e$r2, r2), "Overview")), section("Final results", "Final partition", tbl(cbind(Segment = seg, pr), "Segment assignment"))), segment = list(name = paste0("FIMIX_", K), values = I(seg), keep = I(which(p$keep)))))
    }
    if (isTRUE(set$fimixStart)) { f <- fimix(Y, m, K, set); if (!is.null(f)) set$initial <- max.col(f$P, "first") }
    f <- pls_pos(X, m, K, set); B <- vapply(f$E, function(z) z$B[on], numeric(nrow(on))); B <- matrix(B, nrow(on), dimnames = list(lab, paste("Segment", seq_len(K)))); r2 <- matrix(vapply(f$E, function(z) z$r2, numeric(length(e$r2))), length(e$r2), dimnames = list(names(e$r2), colnames(B)))
    return(done(list(section("Final results", "Path coefficients", tbl(cbind(`Original sample` = e$B[on], B), "Overview")), section("Final results", "Segment sizes", tbl(cbind(Observations = setNames(tabulate(f$g, K), colnames(B))), "Overview")), section("Quality criteria", "R-square", tbl(cbind(`Original sample` = e$r2, r2, `Weighted average` = drop(r2 %*% tabulate(f$g, K)) / nrow(X)), "Overview")), section("Final results", "Final partition", tbl(cbind(Segment = f$g), "Segment assignment"))), segment = list(name = paste0("POS_", K), values = I(f$g), keep = I(which(p$keep)))))
  }
  if (calc == "cta") { r <- cta(X, m, set); return(done(c(lapply(names(r), function(j) section("Final results", j, tbl(r[[j]], "Model-implied non-redundant vanishing tetrads", list(`P values` = "p")))), list(section("Algorithm", "Reading the results", note("If at least one adjusted confidence interval excludes zero, the reflective specification is rejected in favour of a formative one. Intervals are Bonferroni-adjusted.")))))) }
  if (calc == "nca") {
    j <- set$target; if (!(j %in% m$endo)) fail("Choose an endogenous construct as NCA outcome."); e <- estimate(X, m, set, fit = FALSE); wu <- e$W / e$scaling$sd[m$item]; if (length(m$inter)) fail("NCA is not available for models with interaction terms."); Y <- X[, e$idx, drop = FALSE] %*% (wu / rep(colSums(wu), each = nrow(wu))); colnames(Y) <- m$cons
    pr <- rownames(m$D)[m$D[, j] > 0]; r <- nca(Y[, pr, drop = FALSE], Y[, j], set); g <- function(k) vapply(r$res, function(v) v[[k]], 0); bt <- function(x) { x <- matrix(x, length(r$levels), dimnames = list(paste0(r$levels, "%"), pr)); x }
    ef <- cbind(`CE-FDH effect size d` = g("ce"), `CE-FDH p value` = r$p[1, ], `CR-FDH effect size d` = g("cr"), `CR-FDH p value` = r$p[2, ], `CR-FDH accuracy (%)` = 100 * g("acc"))
    return(done(list(section("Final results", "NCA effect sizes", tbl(ef, "Overview", list(`CE-FDH p value` = "p", `CR-FDH p value` = "p")), note("A condition counts as necessary when d is at least 0.10 and its permutation p value is below 0.05. Based on unstandardized construct scores.")), section("Final results", "Bottleneck tables", tbl(bt(r$ce), "CE-FDH (% of range)", corner = j), tbl(bt(r$cr), "CR-FDH (% of range)", corner = j), note("Empty cells: the condition is not necessary at that outcome level.")),
      do.call(section, c(list("Final results", "Ceiling line charts"), lapply(pr, function(k) { v <- r$res[[k]]; chart("scatter", paste(k, "->", j), x = I(Y[, k]), y = I(Y[, j]), xlab = k, ylab = j, step = list(x = I(c(v$px, v$sx[2])), y = I(c(v$py, v$sy[2]))), line = if (v$b > 0) list(a = v$a, b = v$b)) }))))))
  }
  if (calc == "copula") return(done(copula(X, m, set, q$model$copulas)))
  if (calc == "process") { r <- process(X, m, set); return(done(r$sections, r$canvas)) }
  if (calc == "gsca") { r <- gsca(X, m, set); return(done(r$sections, r$canvas)) }
  if (calc == "cbsem") { r <- cbsem(X, m, set); return(done(r$sections, r$canvas)) }
  if (calc == "cbsem_mga") { g <- grp(); k <- g$a | g$b; r <- cbsem(X[k, ], m, set, ifelse(g$a[k], "A", "B")); return(done(r$sections)) }
  fail("Unknown calculation: ", calc)
}

out <- tryCatch({
  q <- jsonlite::fromJSON(arg[2], simplifyVector = FALSE); t0 <- Sys.time()
  r <- main(q); r$ok <- TRUE; r$seconds <- as.numeric(Sys.time() - t0, units = "secs"); r
}, error = function(e) list(ok = FALSE, error = conditionMessage(e)))
con <- file(arg[3], "w", encoding = "UTF-8"); writeLines(jsonlite::toJSON(out, auto_unbox = TRUE, null = "null", na = "null", digits = 10), con, useBytes = TRUE); close(con)
