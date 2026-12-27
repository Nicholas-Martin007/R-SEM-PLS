# Checks results that had no independent comparison before. Usage: Rscript tests/validate_more.R
root <- normalizePath(file.path(dirname(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))), ".."), "/")
for (f in c("core.R", "methods.R", "report.R", "other_models.R")) source(file.path(root, "engine", f), encoding = "UTF-8")
bad <- 0; check <- function(what, a, b, tol) { d <- max(abs(a - b)); ok <- is.finite(d) && d <= tol; if (!ok) bad <<- bad + 1; cat(if (ok) "ok  " else "FAIL", what, " max difference", format(d, digits = 3), " allowed", tol, "\n") }
d <- utils::read.csv(file.path(root, "samples", "corporate_reputation.csv"), na.strings = c("NA", "-99", ""))
con <- function(n, i, mode = "A") list(name = n, indicators = as.list(i), mode = mode)
C <- list(con("COMP", paste0("comp_", 1:3)), con("LIKE", paste0("like_", 1:3)), con("CUSA", "cusa"), con("CUSL", paste0("cusl_", 1:3)))
P <- list(c("COMP", "CUSA"), c("COMP", "CUSL"), c("LIKE", "CUSA"), c("LIKE", "CUSL"), c("CUSA", "CUSL")); set <- list(missing = "mean", seed = 1, parallel = TRUE)
m <- build_model(list(constructs = C, paths = P), names(d)); X <- prepare_data(d, m, set)$X; e <- estimate(X, m, set)
sc <- function(e, m) scale(lv_scores(e, m)); hit <- function(l, t) l[[which(vapply(l, function(s) s$name == t, NA))]]

# Goodness of Fit, from its definition
Y <- sc(e, m); r2 <- c(summary(lm(Y[, "CUSA"] ~ Y[, c("COMP", "LIKE")]))$r.squared, summary(lm(Y[, "CUSL"] ~ Y[, c("COMP", "LIKE", "CUSA")]))$r.squared)
ave <- vapply(c("COMP", "LIKE", "CUSL"), function(k) mean(cor(X[, unlist(C[[match(k, m$cons)]]$indicators)], Y[, k])^2), 0)
g <- gof_table(e, m); check("GoF vs definition", g$cells[[1]][[3]], sqrt(mean(ave) * mean(r2)), 1e-6)

# Three-way interaction against lm() on the same scores
C3 <- c(C, list(con("SC", paste0("switch_", 1:4)))); it <- list(list(name = "LxC", factors = c("LIKE", "SC"), target = "CUSL"), list(name = "LxU", factors = c("LIKE", "CUSA"), target = "CUSL"), list(name = "UxC", factors = c("CUSA", "SC"), target = "CUSL"), list(name = "LxUxC", factors = c("LIKE", "CUSA", "SC"), target = "CUSL"))
m3 <- build_model(list(constructs = C3, paths = P, interactions = it), names(d)); X3 <- prepare_data(d, m3, set)$X; e3 <- estimate(X3, m3, set); S <- as.data.frame(sc(e3, m3)[, m3$cons])
f <- lm(CUSL ~ COMP + LIKE * CUSA * SC, S); cf <- coef(f); names(cf) <- sub("LIKE:CUSA:SC", "LxUxC", sub("^CUSA:SC", "UxC", sub("^LIKE:SC", "LxC", sub("^LIKE:CUSA$", "LxU", names(cf)))))
k <- setdiff(names(cf), "(Intercept)"); check("Three-way interaction vs lm()", e3$B[k, "CUSL"], cf[k], 1e-6)
sl <- simple_slope(e3, m3, m3$inter[[4]]); nd <- expand.grid(CUSA = c(-1, 1), SC = c(-1, 1)); pr <- unlist(lapply(1:4, function(i) predict(f, data.frame(COMP = 0, LIKE = c(-1, 1), nd[i, ], row.names = NULL)) - cf[["(Intercept)"]]))
check("Three-way simple slopes vs predict()", unlist(lapply(sl$series, function(q) q$y)), pr, 1e-6)

# BCa intervals against the boot package (same statistic, 4,000 resamples each)
b <- bootstrap(X, m, c(set, list(subsamples = 4000, ci = "bca"))); t1 <- boot_table(b, list(ci = "bca", tails = "two", alpha = .05), "paths")
st <- function(X, i) { q <- estimate(X[i, ], m, set, fit = FALSE); q$B[cbind(vapply(P, `[`, "", 1), vapply(P, `[`, "", 2))] }
RNGkind("Mersenne-Twister"); set.seed(7); bo <- boot::boot(X, st, 4000); ci <- t(vapply(1:5, function(i) boot::boot.ci(bo, type = "bca", index = i)$bca[4:5], numeric(2)))
o <- match(paste0(vapply(P, `[`, "", 1), ARROW, vapply(P, `[`, "", 2)), t1$labels); check("BCa intervals vs boot::boot.ci", cbind(t1$lo, t1$hi)[o, ], ci, .02)

# Blindfolding against a plain rewrite of the published procedure, omission distance 7
bf <- blindfold(X, m, c(set, distance = 7)); Z <- scale(X); q2 <- function(j) { it <- unlist(C[[match(j, m$cons)]]$indicators); sse <- sso <- 0
  for (g in 1:7) { W <- Z; om <- matrix(FALSE, nrow(X), length(it)); om[seq(g, length(om), 7)] <- TRUE; for (h in seq_along(it)) W[om[, h], it[h]] <- NA; mu <- colMeans(W[, it, drop = FALSE], na.rm = TRUE); for (h in seq_along(it)) W[om[, h], it[h]] <- mu[h]
    q <- estimate(W, m, set, fit = FALSE); V <- sc(q, m); p <- V[, m$cons] %*% q$B[m$cons, j]; for (h in seq_along(it)) { s <- sd(W[, it[h]]); r <- om[, h]; sse <- sse + sum((Z[r, it[h]] - mu[h] - s * q$L[match(it[h], m$item), j] * p[r])^2); sso <- sso + sum((Z[r, it[h]] - mu[h])^2) } }; 1 - sse / sso }
en <- c("CUSA", "CUSL"); cat("     Q2 engine", round(bf$redundancy[en, ncol(bf$redundancy)], 3), "\n"); r <- vapply(en, q2, 0); check("Blindfolding vs plain rewrite", bf$redundancy[en, ncol(bf$redundancy)], r, .01)

# Parametric and Welch group tests from their textbook formulas, on the engine's own bootstrap errors
gA <- d$servicetype == 1; gB <- d$servicetype == 2; mg <- mga_boot(X[gA, ], X[gB, ], m, c(set, list(subsamples = 1000))); a <- boot_table(mg$a, list(tails = "two", alpha = .05), "paths"); b2 <- boot_table(mg$b, list(tails = "two", alpha = .05), "paths"); n1 <- sum(gA); n2 <- sum(gB); i <- startsWith(names(mg$diff), "paths\r")
sp <- sqrt((n1 - 1)^2 / (n1 + n2 - 2) * a$sd^2 + (n2 - 1)^2 / (n1 + n2 - 2) * b2$sd^2) * sqrt(1 / n1 + 1 / n2); check("Parametric MGA t vs Keil formula", abs(mg$t[i]), abs(a$O - b2$O) / sp, 1e-6)
check("Welch MGA t vs formula", abs(mg$tw[i]), abs(a$O - b2$O) / sqrt((n1 - 1) / n1 * a$sd^2 + (n2 - 1) / n2 * b2$sd^2), .02)

# CR-FDH: least squares through the ceiling points
set.seed(3); x <- runif(80, 1, 5); y <- pmin(5, 1 + .8 * x - rexp(80, 1)); y <- pmax(y, 1); nc <- nca(cbind(x = x), y, list(permutations = 100, seed = 1, parallel = FALSE)); o <- order(x, -y); pk <- o[y[o] > c(-Inf, cummax(y[o])[-80])]; ln <- coef(lm(y[pk] ~ x[pk])); check("CR-FDH line vs lm() on the ceiling points", c(nc$res[[1]]$a, nc$res[[1]]$b), ln, 1e-6)

# CB-SEM with correlations against lavaan written by hand
mc <- build_model(list(constructs = C, paths = P[-2]), names(d)); mc$cor <- list(list(kind = "x", a = "comp_1", b = "comp_2")); cb <- cbsem(X, mc, set)
fit <- lavaan::sem("COMP =~ comp_1 + comp_2 + comp_3\nLIKE =~ like_1 + like_2 + like_3\nCUSA =~ cusa\nCUSL =~ cusl_1 + cusl_2 + cusl_3\ncusa ~~ 0*cusa\nCUSA ~ COMP + LIKE\nCUSL ~ LIKE + CUSA\ncomp_1 ~~ comp_2", as.data.frame(X)); ss <- lavaan::standardizedSolution(fit); w <- ss[ss$op == "~", ]
check("CB-SEM paths vs lavaan", vapply(cb$canvas$paths, `[[`, 0, "coef"), w$est.std[match(vapply(cb$canvas$paths, function(q) paste(q$to, q$from), ""), paste(w$lhs, w$rhs))], 1e-6)
check("CB-SEM error correlation vs lavaan", cb$canvas$correlations[[1]]$coef, ss$est.std[ss$lhs == "comp_1" & ss$op == "~~" & ss$rhs == "comp_2"], 1e-6)

# CVPAT against seminr's implementation
if (requireNamespace("seminr", quietly = TRUE)) { r <- plspredict(X, m, c(set, list(folds = 10, reps = 10))); cat("     CVPAT vs LM, engine:\n"); print(round(r$cv_lm, 4))
  mm <- seminr::constructs(seminr::composite("COMP", seminr::multi_items("comp_", 1:3)), seminr::composite("LIKE", seminr::multi_items("like_", 1:3)), seminr::composite("CUSA", seminr::single_item("cusa")), seminr::composite("CUSL", seminr::multi_items("cusl_", 1:3)))
  s <- suppressMessages(seminr::estimate_pls(as.data.frame(X), mm, seminr::relationships(seminr::paths(c("COMP", "LIKE"), c("CUSA", "CUSL")), seminr::paths("CUSA", "CUSL")))); set.seed(5); v <- suppressMessages(seminr::predict_pls(s, technique = seminr::predict_EA, noFolds = 10, reps = 1, cores = 1))
  loss <- function(E) { E <- as.matrix(as.data.frame(unclass(E))); c(CUSA = mean(E[, "cusa"]^2), CUSL = mean(rowMeans(E[, paste0("cusl_", 1:3)]^2)), Overall = mean(rowMeans(E[, c("cusa", paste0("cusl_", 1:3))]^2))) }
  a <- loss(v$items$PLS_out_of_sample_residuals); b <- loss(v$items$lm_out_of_sample_residuals); check("CVPAT loss of PLS vs seminr errors (ratio)", r$cv_lm[names(a), 1] / a, 1, .02); check("CVPAT loss of LM vs seminr errors (ratio)", r$cv_lm[names(b), 2] / b, 1, .02) }
cat(if (bad) paste(bad, "checks failed\n") else "All checks passed\n"); quit(status = as.integer(bad > 0))
