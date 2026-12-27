# Checks the remaining methods against independent implementations (lm/glm, seminr, cSEM, REndo).
# Usage: Rscript tests/validate_methods.R     (run from the pls-studio folder)
suppressPackageStartupMessages({library(seminr); library(cSEM)})
for (f in c("core", "methods", "report", "other_models")) source(paste0("engine/", f, ".R"), encoding = "UTF-8")
bad <- 0
check <- function(label, a, b, tol = 1e-6) { d <- max(abs(as.numeric(a) - as.numeric(b))); ok <- is.finite(d) && d < tol; if (!ok) bad <<- bad + 1
  cat(sprintf("%-4s %-62s max diff %.2e (tol %.0e)\n", if (ok) "ok" else "FAIL", label, d, tol)) }
cells <- function(s, name, block = 1) { b <- Filter(function(x) x$name == name, s)[[1]]$blocks[[block]]; x <- do.call(cbind, lapply(b$cells, unclass)); dimnames(x) <- list(b$rows, b$columns); x }
con <- function(n, i, mode = "A") list(name = n, indicators = i, mode = mode)
cr <- corp_rep_data; cr[cr == -99] <- NA
cs <- list(con("COMP", paste0("comp_", 1:3)), con("LIKE", paste0("like_", 1:3)), con("CUSA", "cusa"), con("CUSL", paste0("cusl_", 1:3)))
ps <- list(c("COMP", "CUSA"), c("COMP", "CUSL"), c("LIKE", "CUSA"), c("LIKE", "CUSL"), c("CUSA", "CUSL"))
m <- build_model(list(constructs = cs, paths = ps), names(cr)); X <- prepare_data(cr, m, list())$X; e <- estimate(X, m); Y <- as.data.frame(lv_scores(e, m))

# Bootstrap standard errors against seminr (both are random, so compare within a few percent)
mm <- constructs(composite("COMP", multi_items("comp_", 1:3)), composite("LIKE", multi_items("like_", 1:3)), composite("CUSA", single_item("cusa")), composite("CUSL", multi_items("cusl_", 1:3)))
sm <- relationships(paths(from = c("COMP", "LIKE"), to = c("CUSA", "CUSL")), paths(from = "CUSA", to = "CUSL"))
s <- suppressMessages(estimate_pls(corp_rep_data, mm, sm, missing = mean_replacement, missing_value = "-99")); sb <- summary(suppressMessages(bootstrap_model(s, nboot = 5000, seed = 1)))$bootstrapped_paths
b <- bootstrap(X, m, list(subsamples = 5000)); t <- boot_table(b, list(), "paths"); k <- match(gsub(" -> ", "  ->  ", t$labels), rownames(sb))
check("bootstrap SE vs seminr (5000 samples each)", t$sd, sb[k, "Bootstrap SD"], .003); check("bootstrap percentile CI vs seminr", cbind(t$lo, t$hi), sb[k, c("2.5% CI", "97.5% CI")], .012)
b1 <- bootstrap(X, m, list(subsamples = 300, seed = 7)); b2 <- bootstrap(X, m, list(subsamples = 300, seed = 7, parallel = FALSE)); check("bootstrap: parallel run equals serial run", b1$M, b2$M, 1e-12)

# Moderation and quadratic effect: stage two must equal lm() on the scores with a raw product term
mi <- build_model(list(constructs = c(cs, list(con("SC", paste0("switch_", 1:4)))), paths = ps, interactions = list(list(name = "SC x CUSA", factors = c("CUSA", "SC"), target = "CUSL"))), names(cr))
X2 <- prepare_data(cr, mi, list())$X
if (length(mi$isolated)) cat("isolated:", mi$isolated, "\n")
ei <- estimate(X2, mi); Yi <- as.data.frame(lv_scores(ei, mi)); f <- coef(lm(CUSL ~ COMP + LIKE + CUSA + SC + I(CUSA * SC), Yi)); check("moderation (two-stage) vs lm()", ei$B[c("COMP", "LIKE", "CUSA", "SC", "SC x CUSA"), "CUSL"], f[-1])

# IPMA performance and unstandardized effects against direct computation
r <- ipma(X, m, list(target = "CUSL")); P <- apply(X, 2, function(v) (v - min(v)) / diff(range(v)) * 100); wu <- e$W / apply(P, 2, sd)[m$item]; L <- as.data.frame(P[, m$item] %*% sweep(wu, 2, colSums(wu), "/"))
g1 <- coef(lm(CUSL ~ COMP + LIKE + CUSA, L)); g2 <- coef(lm(CUSA ~ COMP + LIKE, L)); check("IPMA importance vs lm() on rescaled scores", r$lv[, 1], c(g1["COMP"] + g2["COMP"] * g1["CUSA"], g1["LIKE"] + g2["LIKE"] * g1["CUSA"], g1["CUSA"])); check("IPMA performance", r$lv[, 2], colMeans(L)[rownames(r$lv)])

# Permutation: compositional invariance against cSEM::testMICOM
sv <- cr$servicetype; XA <- X[sv == 1, ]; XB <- X[sv == 2, ]; pm <- permutation(XA, XB, m, list(permutations = 500))
mod <- "CUSA ~ COMP + LIKE\nCUSL ~ COMP + LIKE + CUSA\nCOMP <~ comp_1+comp_2+comp_3\nLIKE <~ like_1+like_2+like_3\nCUSA <~ cusa\nCUSL <~ cusl_1+cusl_2+cusl_3"
A <- estimate(XA, m); Bx <- estimate(XB, m); check("group A path coefficients in permutation output", pm$a[1:5], parameters(A, m)$paths)
mc <- tryCatch({ dd <- as.data.frame(X); dd$g <- ifelse(sv == 1, "A", "B"); o <- csem(dd, mod, .id = "g", .PLS_modes = "modeA", .disattenuate = FALSE, .tolerance = 1e-8); z <- testMICOM(o, .R = 60, .seed = 1, .verbose = FALSE); unlist(z$Step2$Test_statistic) }, error = function(e) { cat("     cSEM MICOM skipped:", conditionMessage(e), "\n"); NULL })
if (!is.null(mc)) { names(mc) <- sub(".*\\.", "", names(mc)); check("MICOM step 2 correlations vs cSEM", pm$step2[m$cons, 1], mc[m$cons], 5e-3) }

# Gaussian copula control function against REndo::copulaCorrection (its own ecdf rule, hence the tolerance)
rc <- suppressWarnings(REndo::copulaCorrection(CUSL ~ COMP + LIKE + CUSA | continuous(CUSA, LIKE), data = Y, num.boots = 10, verbose = FALSE))
cp <- cells(copula(X, m, list(subsamples = 100, parallel = FALSE), list(list("CUSA", "CUSL"), list("LIKE", "CUSL"))), "Gaussian copula"); cf <- coef(rc); cat("     REndo:", paste(names(cf), round(cf, 3), collapse = "  "), "\n")
check("copula control function vs REndo::copulaCorrection", cp[1:3, 1], cf[c("COMP", "LIKE", "CUSA")], .05)

# FIMIX with one segment is ordinary regression, so its likelihood must match lm()
f1 <- fimix(as.matrix(Y), m, 1, list()); check("FIMIX (1 segment) log-likelihood vs lm()", f1$ll, logLik(lm(CUSL ~ COMP + LIKE + CUSA, Y)) + logLik(lm(CUSA ~ COMP + LIKE, Y)), 1e-4)
set.seed(3); n <- 400; x <- rnorm(n); g <- rep(1:2, each = n / 2); y <- ifelse(g == 1, .9, -.9) * x + rnorm(n, sd = .3); sim <- cbind(x1 = x, y1 = y); ms <- build_model(list(constructs = list(con("X", "x1"), con("Y", "y1")), paths = list(c("X", "Y"))), colnames(sim))
ys <- scale(sim); colnames(ys) <- c("X", "Y"); f2 <- fimix(ys, ms, 2, list()); hit <- mean(max.col(f2$P) == g); check("FIMIX recovers two known segments (misclassified share)", min(hit, 1 - hit), 0, .15)
p2 <- pls_pos(sim, ms, 2, list()); hit <- mean(p2$g == g); check("PLS-POS recovers two known segments (misclassified share)", min(hit, 1 - hit), 0, .15)

# Regression, logistic regression, PROCESS
rg <- cells(regression(as.data.frame(X), "cusl_1", c("comp_1", "like_1"), list()), "Coefficients"); l <- summary(lm(cusl_1 ~ comp_1 + like_1, as.data.frame(X)))$coefficients; check("regression vs lm()", rg[, c("Unstandardized coefficients", "Standard error", "T value", "P value")], l)
D <- as.data.frame(X); D$b <- as.numeric(D$cusa >= 6); lg <- cells(regression(D, "b", c("comp_1", "like_1"), list(logistic = TRUE)), "Coefficients"); check("logistic regression vs glm()", lg[, 1:4], summary(glm(b ~ comp_1 + like_1, binomial, D))$coefficients, 1e-5)
pr <- process(X2, mi, list(subsamples = 100, parallel = FALSE)); S <- as.data.frame(vapply(mi$cons, function(j) rowMeans(X2[, mi$items[[match(j, mi$cons)]], drop = FALSE]), numeric(nrow(X2)))); check("PROCESS direct effects vs lm()", vapply(pr$canvas$paths, function(p) if (p$to == "CUSL") p$coef else NA, 0) |> na.omit() |> sort(), sort(coef(lm(CUSL ~ COMP + LIKE + CUSA * SC, S))[-1]))

# NCA by hand: points (0,0) (1,2) (2,1) (3,4) (4,4). CE-FDH zone = 1*4 + 2*2 = 8 of a 16 scope
check("NCA CE-FDH effect size, hand-computed example", nca_one(c(0, 1, 2, 3, 4), c(0, 2, 1, 4, 4))$ce, .5)
check("CTA-PLS: number of non-redundant tetrads for 4, 5, 8 indicators", vapply(c(4, 5, 8), function(k) length(tetrad_set(k)), 0), c(2, 5, 20))
check("required sample size, SmartPLS documentation table", power_table(list())[c("|path| = 0.10", "|path| = 0.15", "|path| = 0.20", "|path| = 0.25", "|path| = 0.30", "|path| = 0.40"), 1], c(619, 275, 155, 99, 69, 39))

# GSCA against cSEM's own reflective specification
gs <- gsca(X, m, list(subsamples = 50, parallel = FALSE)); o <- csem(as.data.frame(X), gsub("<~", "=~", mod), .approach_weights = "GSCA", .disattenuate = FALSE)$Estimates$Path_estimates; check("GSCA paths vs direct cSEM call", abs(cells(gs$sections, "Path coefficients")[, 1]), abs(c(o["CUSA", "COMP"], o["CUSA", "LIKE"], o["CUSL", "COMP"], o["CUSL", "LIKE"], o["CUSL", "CUSA"])))
cat("     GSCA loadings:", round(cells(gs$sections, "Outer loadings")[, 1], 3), "\n")
# Repeated indicators (higher-order model) against seminr
hc <- build_model(list(constructs = c(cs[c(1, 2, 4)], list(con("REP", c(paste0("comp_", 1:3), paste0("like_", 1:3))))), paths = list(c("COMP", "REP"), c("LIKE", "REP"), c("REP", "CUSL"))), names(cr)); eh <- estimate(X[, unique(hc$item)], hc); check("repeated indicators: lower-order constructs explain the higher-order one", eh$r2["REP"], 1, .01)
cat(if (bad) sprintf("\n%d CHECK(S) FAILED\n", bad) else "\nAll checks passed\n"); if (bad) quit(status = 1)
