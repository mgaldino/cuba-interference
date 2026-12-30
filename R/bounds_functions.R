# Alipio-Correa bounds: B(w) = sum_j w_j delta_j over exposed controls -------------
# F1: 0 <= delta_j <= d_j.   F2: F1 plus (1/n1) sum_j delta_j = psi.
# Numbering follows Alipio-Correa (3 July 2026): Theorems 2.2, 4.9, 4.10, 4.11.
check_in <- function(w, d) { stopifnot(length(w) == length(d), all(is.finite(w)), all(is.finite(d)), all(d >= 0), all(w >= 0)) }

# L1 set: no mean constraint
bounds_L1 <- function(w, d) { check_in(w, d); c(lower = 0, upper = sum(w * d)) }

# L2 set by sorting. Returns NA with feasible = FALSE when A6 (0 <= psi <= mean(d)) fails.
alloc_sort <- function(ord, d, budget) {           # greedy fill in the order given
  delta <- numeric(length(d)); left <- budget
  for (j in ord) { delta[j] <- min(d[j], left); left <- left - delta[j]; if (left <= 0) break }
  delta
}
bounds_L2 <- function(w, d, psi, tol = 1e-9) {
  check_in(w, d); n1 <- length(w)
  if (psi < -tol || psi > mean(d) + tol * max(1, mean(d))) return(list(feasible = FALSE, lower = NA_real_, upper = NA_real_))
  bud <- min(max(psi, 0) * n1, sum(d))
  dU <- alloc_sort(order(-w), d, bud); dL <- alloc_sort(order(w), d, bud)
  list(feasible = TRUE, lower = sum(w * dL), upper = sum(w * dU), delta_U = dU, delta_L = dL)
}
# Theorem 4.11 (II), eq. 42, literally: weights ascending, C(k) = sum_{j>=k} d_(j), threshold k*
upper_thm411 <- function(w, d, psi) {
  o <- order(w); w <- w[o]; d <- d[o]; n1 <- length(w); bud <- n1 * psi
  if (bud <= 0) return(0)
  C <- c(rev(cumsum(rev(d))), 0)                   # C[k], k = 1..n1+1
  k <- max(which(C[1:n1] >= bud - 1e-9))
  sum((w * d)[seq_len(n1) > k]) + w[k] * (bud - C[k + 1])
}
# Signed spillovers (Section 8 of the paper sketches this extension): -l_j <= delta_j <= d_j, via the shift delta' = delta + l
bounds_L2_signed <- function(w, l, d, psi) {
  b <- bounds_L2(w, d + l, psi + mean(l)); if (!b$feasible) return(b)
  list(feasible = TRUE, lower = b$lower - sum(w * l), upper = b$upper - sum(w * l))
}
# LP verification
bounds_LP <- function(w, d, psi = NULL) {
  n <- length(w); A <- diag(n); dir <- rep("<=", n); rhs <- d
  if (!is.null(psi)) { A <- rbind(A, rep(1, n)); dir <- c(dir, "="); rhs <- c(rhs, n * psi) }
  s <- max(1, rhs); hi <- lp("max", w, A, dir, rhs / s); lo <- lp("min", w, A, dir, rhs / s)
  if (hi$status != 0) return(list(feasible = FALSE, lower = NA_real_, upper = NA_real_))
  list(feasible = TRUE, lower = lo$objval * s, upper = hi$objval * s)
}
# Brute force: extreme points of F2 have at most one coordinate strictly inside (0, d_j)
bounds_brute <- function(w, d, psi) {
  n <- length(w); bud <- n * psi; best <- c(Inf, -Inf)
  for (k in seq_len(n)) { oth <- setdiff(seq_len(n), k)
    for (m in 0:(2^length(oth) - 1)) { on <- oth[bitwAnd(m, 2^(seq_along(oth) - 1)) > 0]
      r <- bud - sum(d[on]); if (r >= -1e-9 && r <= d[k] + 1e-9) { v <- sum(w[on] * d[on]) + w[k] * r; best <- c(min(best[1], v), max(best[2], v)) } } }
  best
}
# Width bound of Theorem 4.10 (iii)
width_bound <- function(w, d, psi) 2 * max(abs(w - mean(w))) * length(w) * min(psi, mean(d) - psi)
# Smallest average spillover psi for which the upper bound reaches target
min_psi_for <- function(w, d, target) {
  o <- order(-w); got <- cumsum(w[o] * d[o]); if (tail(got, 1) < target - 1e-9) return(NA_real_)
  k <- which(got >= target - 1e-9)[1]; prev <- if (k > 1) got[k - 1] else 0
  (sum(d[o][seq_len(k - 1)]) + (target - prev) / w[o][k]) / length(w)
}
# Imbens-Manski interval
im_ci <- function(lo, hi, se_lo, se_hi, level = .95) {
  D <- hi - lo; s <- max(se_lo, se_hi); if (s == 0) return(c(lo, hi))
  cc <- uniroot(function(c) pnorm(c + D / s) - pnorm(-c) - level, c(0, 10))$root
  c(lo - cc * se_lo, hi + cc * se_hi)
}
# Doubly robust average spillover on exposed controls
psi_dr <- function(dY, E, X, ridge = 1) {
  X <- as.matrix(X); Xs <- scale(X); n1 <- sum(E); n0 <- sum(1 - E)
  mu <- lm.fit(cbind(1, Xs[E == 0, , drop = FALSE]), dY[E == 0]); m0 <- as.vector(cbind(1, Xs) %*% mu$coefficients)
  nll <- function(b) { e <- b[1] + as.vector(Xs %*% b[-1]); -sum(E * e - log1p(exp(e))) + ridge / 2 * sum(b[-1]^2) }
  b <- optim(rep(0, ncol(Xs) + 1), nll, method = "BFGS")$par; ps <- plogis(b[1] + as.vector(Xs %*% b[-1]))
  odds <- ps / (1 - ps); r <- dY - m0
  psi <- sum(r[E == 1]) / n1 - sum((odds * r)[E == 0]) / n1
  inf <- (E * (r - psi) - (1 - E) * odds * r) * length(E) / n1
  list(psi = psi, se = sqrt(mean(inf^2) / length(E)), ps = ps, ess0 = sum(odds[E == 0])^2 / sum(odds[E == 0]^2), max_wt0 = max(odds[E == 0]) / sum(odds[E == 0]))
}
