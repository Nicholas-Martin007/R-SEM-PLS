# Compares the engine with figures read from a SmartPLS 4 screenshot (extended corporate reputation model).
# Usage: Rscript tests/validate_smartpls.R
root <- normalizePath(file.path(dirname(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))), ".."), "/")
for (f in c("core.R", "report.R")) source(file.path(root, "engine", f), encoding = "UTF-8")
d <- utils::read.csv(file.path(root, "samples", "corporate_reputation.csv"), na.strings = c("NA", "-99", ""))
ref <- utils::read.csv(file.path(root, "tests", "reference", "smartpls4_extended_model.csv"), na.strings = "NA")
s <- jsonlite::fromJSON(file.path(root, "samples", "corporate_reputation.json"), simplifyVector = FALSE)$models[[2]]
s$constructs <- Filter(function(c) c$name != "SC", s$constructs); s$paths <- Filter(function(p) p[[1]] != "SC", s$paths); s$interactions <- list()
m <- build_model(s, names(d)); p <- prepare_data(d, m, list(missing = "mean")); e <- estimate(p$X, m, list())
v <- canvas_values(e, m)
get <- function(k, a, b) switch(k, path = Filter(function(q) q$from == a && q$to == b, v$paths)[[1]]$coef, r2 = Filter(function(q) q$name == a, v$constructs)[[1]]$r2,
  weight = Filter(function(q) q$construct == a && q$item == b, v$items)[[1]]$weight, loading = Filter(function(q) q$construct == a && q$item == b, v$items)[[1]]$loading)
ref$engine <- mapply(get, ref$kind, ref$from, ref$to); ref$diff <- round(ref$engine, 3) - ref$value
bad <- abs(ref$diff) > .0011
print(ref[abs(ref$diff) > 1e-9, ], digits = 4)
cat(sum(abs(ref$diff) < 1e-9), "of", nrow(ref), "values identical to three decimals;", sum(bad), "differ by more than 0.001\n")
quit(status = as.integer(any(bad)))
