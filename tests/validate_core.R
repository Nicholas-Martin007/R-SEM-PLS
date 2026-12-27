# Validates the engine against seminr (independent implementation) and its published fixtures.
# Usage: Rscript tests/validate_core.R        (run from the pls-studio folder)
suppressPackageStartupMessages(library(seminr))
source("engine/core.R"); source("engine/methods.R")
bad <- 0
check <- function(label, a, b, tol = 1e-5) {
  d <- max(abs(as.numeric(a) - as.numeric(b))); ok <- is.finite(d) && d < tol
  if (!ok) bad <<- bad + 1
  cat(sprintf("%-4s %-52s max diff %.2e\n", if (ok) "ok" else "FAIL", label, d))
}
quiet <- function(x) suppressMessages(x)
con <- function(n, i, mode = "A") list(name = n, indicators = i, mode = mode)
it <- function(p, k) paste0(p, k)

# --- 1. Reflective model, mobi data ---
cs <- list(con("Image", it("IMAG", 1:5)), con("Expectation", it("CUEX", 1:3)), con("Value", it("PERV", 1:2)), con("Satisfaction", it("CUSA", 1:3)))
ps <- list(c("Image", "Satisfaction"), c("Expectation", "Satisfaction"), c("Value", "Satisfaction"))
m <- build_model(list(constructs = cs, paths = ps), names(mobi))
mm <- constructs(composite("Image", multi_items("IMAG", 1:5)), composite("Expectation", multi_items("CUEX", 1:3)),
                 composite("Value", multi_items("PERV", 1:2)), composite("Satisfaction", multi_items("CUSA", 1:3)))
sm <- relationships(paths(from = c("Image", "Expectation", "Value"), to = "Satisfaction"))
for (sc in c("path", "factor")) {
  s <- quiet(estimate_pls(mobi, mm, sm, inner_weights = if (sc == "path") path_weighting else path_factorial))
  e <- estimate(as.matrix(mobi[, unique(m$item)]), m, list(scheme = sc)); u <- summary(s)
  check(paste("mobi", sc, "path coefficients"), e$B[m$cons, m$cons], s$path_coef[m$cons, m$cons])
  check(paste("mobi", sc, "outer weights"), e$W, s$outer_weights[m$item, m$cons])
  check(paste("mobi", sc, "outer loadings"), e$L, s$outer_loadings[m$item, m$cons])
  check(paste("mobi", sc, "alpha / rhoC / AVE / rhoA"), cbind(e$alpha, e$rhoC, e$ave, e$rhoA), u$reliability[m$cons, c("alpha", "rhoC", "AVE", "rhoA")])
  h <- u$validity$htmt; h <- h[m$cons, m$cons]; lt <- lower.tri(h); hs <- ifelse(is.na(h), t(h), h)
  check(paste("mobi", sc, "HTMT"), e$htmt[lt], hs[lt])
  # seminr re-estimates the model for f-square; the standard definition keeps the scores fixed.
  y <- as.data.frame(s$construct_scores); r1 <- summary(lm(Satisfaction ~ Image + Expectation + Value, y))$r.squared
  r0 <- summary(lm(Satisfaction ~ Expectation + Value, y))$r.squared
  check(paste("mobi", sc, "f-square (Image) vs lm()"), e$f2["Image", "Satisfaction"], (r1 - r0) / (1 - r1))
}

# --- 2. PLSc ---
mmc <- as.reflective(mm); s <- quiet(estimate_pls(mobi, mmc, sm))
e <- estimate(as.matrix(mobi[, unique(m$item)]), m, list(consistent = TRUE))
check("mobi PLSc path coefficients", e$B[m$cons, m$cons], s$path_coef[m$cons, m$cons])
check("mobi PLSc loadings", e$L, s$outer_loadings[m$item, m$cons])

# --- 3. Corporate reputation, formative + single item, published fixture and book values ---
cr <- corp_rep_data; cr[cr == -99] <- NA
cs <- list(con("QUAL", it("qual_", 1:8), "B"), con("PERF", it("perf_", 1:5), "B"), con("CSOR", it("csor_", 1:5), "B"),
  con("ATTR", it("attr_", 1:3), "B"), con("COMP", it("comp_", 1:3)), con("LIKE", it("like_", 1:3)), con("CUSA", "cusa"), con("CUSL", it("cusl_", 1:3)))
px <- list(); for (a in c("QUAL", "PERF", "CSOR", "ATTR")) for (b in c("COMP", "LIKE")) px <- c(px, list(c(a, b)))
ps <- c(px, list(c("COMP", "CUSA"), c("COMP", "CUSL"), c("LIKE", "CUSA"), c("LIKE", "CUSL"), c("CUSA", "CUSL")))
m <- build_model(list(constructs = cs, paths = ps), names(cr))
mm <- constructs(composite("QUAL", multi_items("qual_", 1:8), weights = mode_B), composite("PERF", multi_items("perf_", 1:5), weights = mode_B),
  composite("CSOR", multi_items("csor_", 1:5), weights = mode_B), composite("ATTR", multi_items("attr_", 1:3), weights = mode_B),
  composite("COMP", multi_items("comp_", 1:3)), composite("LIKE", multi_items("like_", 1:3)), composite("CUSA", single_item("cusa")), composite("CUSL", multi_items("cusl_", 1:3)))
sm <- relationships(paths(from = c("QUAL", "PERF", "CSOR", "ATTR"), to = c("COMP", "LIKE")), paths(from = c("COMP", "LIKE"), to = c("CUSA", "CUSL")), paths(from = "CUSA", to = "CUSL"))
s <- quiet(estimate_pls(corp_rep_data, mm, sm, missing = mean_replacement, missing_value = "-99"))
d <- prepare_data(cr, m, list(missing = "mean")); e <- estimate(d$X, m)
check("corp_rep extended path coefficients", e$B[m$cons, m$cons], s$path_coef[m$cons, m$cons])
check("corp_rep extended weights", e$W, s$outer_weights[m$item, m$cons])
check("corp_rep extended R-square", e$r2, s$rSquared["Rsq", names(e$r2)])
check("corp_rep extended R-square adjusted", e$r2adj, s$rSquared["AdjRsq", names(e$r2)])

m2 <- build_model(list(constructs = cs[5:8], paths = ps[9:13]), names(cr))
e2 <- estimate(prepare_data(cr, m2, list())$X, m2)
fx <- as.matrix(read.csv("tests/reference/corp_rep_simple_paths.csv", row.names = 1))
check("corp_rep simple paths (seminr 3.6 fixture)", e2$B[rownames(fx), colnames(fx)], fx, 1e-5)
check("corp_rep rho_a, Hair et al. 2021 book p.84", e2$rhoA[c("COMP", "CUSL", "LIKE")], c(.832, .839, .836), 6e-4)
check("corp_rep alpha, Hair et al. 2021 book p.84", e2$alpha[c("COMP", "CUSL", "LIKE")], c(.776, .831, .831), 6e-4)
check("corp_rep AVE, Hair et al. 2021 book p.85", e2$ave[c("COMP", "CUSL", "LIKE")], c(.681, .748, .747), 6e-4)

# --- 3b. PLSpredict, leave-one-out, against the seminr fixtures (rows: PLS in RMSE/MAE, PLS out, LM in, LM out) ---
for (tech in c("DA", "EA")) {
  f <- as.matrix(read.csv(paste0("tests/reference/predict_pls_", tech, ".csv")))
  p <- plspredict(d$X, m, list(folds = nrow(d$X), reps = 1, technique = tech))$mv[colnames(f), ]
  check(paste("PLSpredict", tech, "PLS RMSE and MAE"), p[, 2:3], t(f[3:4, ]))
  check(paste("PLSpredict", tech, "LM RMSE and MAE"), p[, 4:5], t(f[7:8, ]))
}

# --- 4. Fit measures against cSEM (common factor model, PLSc) ---
if (requireNamespace("cSEM", quietly = TRUE)) {
  dat <- cSEM::threecommonfactors
  mod <- "eta2 ~ eta1\neta3 ~ eta1 + eta2\neta1 =~ y11+y12+y13\neta2 =~ y21+y22+y23\neta3 =~ y31+y32+y33"
  o <- cSEM::csem(dat, mod, .tolerance = 1e-8)
  m3 <- build_model(list(constructs = lapply(1:3, function(i) con(paste0("eta", i), paste0("y", i, 1:3))),
    paths = list(c("eta1", "eta2"), c("eta1", "eta3"), c("eta2", "eta3"))), colnames(dat))
  e3 <- estimate(as.matrix(dat), m3, list(consistent = TRUE))
  check("PLSc paths vs cSEM", c(e3$B["eta1", "eta2"], e3$B["eta1", "eta3"], e3$B["eta2", "eta3"]),
        c(o$Estimates$Path_estimates["eta2", "eta1"], o$Estimates$Path_estimates["eta3", c("eta1", "eta2")]))
  check("SRMR vs cSEM", e3$fit$estimated["SRMR"], cSEM::calculateSRMR(o))
  check("d_G vs cSEM (cSEM uses log10, we use ln)", e3$fit$estimated["d_G"] / log(10)^2, cSEM::calculateDG(o))
  check("d_ULS vs cSEM", e3$fit$estimated["d_ULS"], cSEM::calculateDL(o))
  check("NFI vs cSEM", e3$fit$estimated["NFI"], cSEM::calculateNFI(o), 1e-3)
}
cat(if (bad) sprintf("\n%d CHECK(S) FAILED\n", bad) else "\nAll checks passed\n"); if (bad) quit(status = 1)
