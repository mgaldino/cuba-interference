# Shared setup: packages, paths, seed, core functions ------------------------
suppressPackageStartupMessages({
  library(haven); library(dplyr); library(tidyr); library(readr)
  library(ggplot2); library(quadprog); library(lpSolve); library(patchwork)
})
set.seed(19590101)
root <- if (file.exists("run_all.R")) "." else if (file.exists("../run_all.R")) ".." else stop("Run from project root")
p_ <- function(...) file.path(root, ...)
ORIG <- p_("original_replication", "cuba-replication")
for (d in c("data/processed", "output/tables", "output/figures", "output/diagnostics"))
  dir.create(p_(d), recursive = TRUE, showWarnings = FALSE)
save_tab <- function(x, name) { write_csv(x, p_("output/tables", paste0(name, ".csv"))); invisible(x) }

fix_name <- function(x) { x <- iconv(x, "latin1", "UTF-8"); x }

load_master <- function() {
  read_dta(p_(ORIG_rel(), "data/master.dta")) |> zap_labels() |> zap_formats()
}
ORIG_rel <- function() file.path("original_replication", "cuba-replication")

# ---- Synthetic control -------------------------------------------------------
# Mirrors Stata synth's default: regression-based diagonal V, predictors scaled
# by SD over all units, weights rounded to 3 decimals and rescaled to sum to one
# (allsynth's convention, documented in the authors' README).
solve_w <- function(X1, X0, V) {
  J <- ncol(X0); H <- 2 * t(X0) %*% (V * X0)
  H <- H / max(abs(H)); s <- max(abs(2 * t(X0) %*% (V * X0)))
  d <- as.vector(2 * t(X0) %*% (V * X1)) / s
  H <- H + diag(1e-9, J)
  A <- cbind(rep(1, J), diag(J)); b <- c(1, rep(0, J))
  w <- solve.QP(H, d, A, b, meq = 1)$solution
  w[w < 0] <- 0; w / sum(w)
}
reg_V <- function(Xs, Z) {
  # Xs: K x (J+1) scaled predictors, Z: T0 x (J+1) pre-period outcomes
  X <- cbind(1, t(Xs)); 
  B <- tryCatch(solve(crossprod(X), t(X) %*% t(Z)), error = function(e) MASS::ginv(crossprod(X)) %*% t(X) %*% t(Z))
  v <- rowSums(B[-1, , drop = FALSE]^2); v / sum(v)
}
# preds: list of list(var=, years=) ; years = NULL -> mean over full pre-period
build_X <- function(df, preds, units, pre) {
  m <- sapply(units, function(u) sapply(preds, function(p) {
    yy <- if (is.null(p$years)) pre else p$years
    mean(df[[p$var]][df$id == u & df$year %in% yy], na.rm = TRUE)
  }))
  matrix(m, nrow = length(preds), dimnames = list(sapply(preds, function(p) paste0(p$var, if (!is.null(p$years)) p$years)), units))
}
scm <- function(df, outcome, preds, treated, donors, t0 = 1959, V = NULL, round3 = TRUE) {
  units <- c(treated, donors); pre <- sort(unique(df$year[df$year < t0])); yrs <- sort(unique(df$year))
  X <- build_X(df, preds, units, pre)
  sdv <- apply(X, 1, sd); Xs <- X / sdv
  Y <- sapply(units, function(u) df[[outcome]][df$id == u][match(yrs, df$year[df$id == u])])
  rownames(Y) <- yrs; colnames(Y) <- units
  Z <- Y[as.character(pre), , drop = FALSE]; Z <- Z[complete.cases(Z), , drop = FALSE]
  if (is.null(V)) V <- reg_V(Xs, Z)
  w <- solve_w(Xs[, 1], Xs[, -1, drop = FALSE], V)
  if (round3) { w <- round(w, 3); w <- w / sum(w) }
  names(w) <- donors
  synth <- as.vector(Y[, -1, drop = FALSE] %*% w)
  path <- tibble(year = yrs, y = Y[, 1], synth = synth, gap = y - synth)
  rmspe <- sqrt(mean(path$gap[path$year < t0]^2, na.rm = TRUE))
  list(w = w, V = V, path = path, rmspe = rmspe, X = X, Y = Y, treated = treated, donors = donors)
}
# In-place placebos following the authors: Cuba stays in the donor pool of placebos,
# but is excluded from the comparison group when computing the p-value.
scm_placebo <- function(df, outcome, preds, treated, donors, t0 = 1959) {
  all <- c(treated, donors)
  bind_rows(lapply(all, function(u) {
    f <- scm(df, outcome, preds, u, setdiff(all, u), t0)
    f$path |> mutate(id = u, ratio = gap^2 / f$rmspe^2)
  }))
}
# type = "cumulative": post/pre MSPE ratio with the post-period running from t0 to yr.
#   This is what allsynth stores and what the authors' published p-values use.
# type = "pointwise": gap_t^2 / pre-MSPE, the formula written in the authors' README.
placebo_p <- function(pl, treated, yr, type = c("cumulative", "pointwise"), t0 = 1959) {
  type <- match.arg(type)
  d <- if (type == "pointwise") filter(pl, year == yr) else
    pl |> filter(year >= t0, year <= yr) |> group_by(id) |> summarise(ratio = mean(ratio), .groups = "drop")
  mean(d$ratio[d$id != treated] >= d$ratio[d$id == treated])
}
hhi <- function(w) sum((w / sum(w))^2)
