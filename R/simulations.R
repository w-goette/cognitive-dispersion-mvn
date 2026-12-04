# Monte Carlo quantities: Table 5, Table 6, the CoV and (OTBM, ISD) AUCs in Results 5-6,
# the inverted U in Result 7, and the ISD-versus-s^2 reliability gap in Result 3.
# Each block uses its own fixed seed. Results are cached in results/simulations.rds;
# delete that file (or set rerun = TRUE) to regenerate. Full run: a few minutes.

run_simulations <- function(path = "results/simulations.rds", rerun = FALSE) {
  if (!rerun && file.exists(path)) return(readRDS(path))
  dir.create(dirname(path), showWarnings = FALSE)
  sims <- list()

  rmvn_equi <- function(n, p, rho, mu = rep(0, p)) {
    # equicorrelated normal scores
    G <- rnorm(n)
    Z <- sqrt(rho) * G + sqrt(1 - rho) * matrix(rnorm(n * p), n, p)
    sweep(Z, 2, mu, "+")
  }
  rowvar <- function(Z) rowSums((Z - rowMeans(Z))^2) / (ncol(Z) - 1)
  auc <- function(case, ctrl) {                        # P(case > ctrl) by ranks
    r <- rank(c(case, ctrl)); n1 <- as.numeric(length(case)); n0 <- as.numeric(length(ctrl))
    (sum(r[seq_len(n1)]) - n1 * (n1 + 1) / 2) / (n1 * n0)
  }
  d_std <- function(a, b) (mean(a) - mean(b)) / sqrt((var(a) + var(b)) / 2)

  # Result 3: reliability of the ISD versus s^2 (r = .75, rho = .35, p = 5 to 16)
  set.seed(301)
  sims$rel_gap <- sapply(5:16, function(p) {
    n <- 2e5; r <- .75; rho <- .35
    G <- rnorm(n); U <- matrix(rnorm(n * p), n, p)
    T <- sqrt(rho) * G + sqrt(r - rho) * U                      # true scores
    s2a <- rowvar(T + sqrt(1 - r) * matrix(rnorm(n * p), n, p))
    s2b <- rowvar(T + sqrt(1 - r) * matrix(rnorm(n * p), n, p))
    cor(s2a, s2b) - cor(sqrt(s2a), sqrt(s2b))
  })

  # Result 5: CoV AUC when groups differ only in level (10 tests, rho = .35, every test -1)
  set.seed(501)
  n <- 1e6
  H <- rmvn_equi(n, 10, .35); K <- rmvn_equi(n, 10, .35, rep(-1, 10))
  cov_T <- function(Z) sqrt(rowvar(Z)) / (5 + rowMeans(Z))
  sims$r5_auc_cov <- auc(cov_T(K), cov_T(H))

  # Result 6: CoV and best (OTBM, ISD) AUCs for the 12-test memory example and its half
  set.seed(601)
  sims$r6 <- lapply(c(full = 1, half = .5), function(f) {
    p <- 12; rho <- .25; mu <- f * c(rep(-2, 4), rep(-0.5, 8)); n <- 1e6
    H <- rmvn_equi(n, p, rho); K <- rmvn_equi(n, p, rho, mu)
    G  <- (1 + (p - 1) * rho) / p; ncp <- sum((mu - mean(mu))^2) / (1 - rho)
    llr <- function(Z) {
      # log likelihood ratio of (zbar, s2)
      zb <- rowMeans(Z); y <- (p - 1) * rowvar(Z) / (1 - rho)
      dnorm(zb, mean(mu), sqrt(G), log = TRUE) - dnorm(zb, 0, sqrt(G), log = TRUE) +
        dchisq(y, p - 1, ncp, log = TRUE) - dchisq(y, p - 1, log = TRUE)
    }
    c(pair = auc(llr(K), llr(H)), cov = auc(cov_T(K), cov_T(H)))
  })

  # Result 7: inverted U with test-specific floors
  set.seed(701)
  deltas <- seq(0, 8, by = 0.25)
  floors <- c(rep(-3, 3), rep(-4, 7))
  sims$r7 <- do.call(rbind, lapply(deltas, function(dl) {
    mu <- c(rep(-dl, 3), rep(-0.4 * dl, 7))
    Z <- rmvn_equi(2e5, 10, .35, mu)
    F <- pmax(Z, matrix(floors, nrow(Z), 10, byrow = TRUE))
    data.frame(delta = dl,
               es2_nofloor = .65 + sum((mu - mean(mu))^2) / 9,
               es2_floor = mean(rowvar(F)),
               at_floor = mean(Z <= matrix(floors, nrow(Z), 10, byrow = TRUE)))
  }))

  # Table 5: impairment rules applied to healthy people (10 tests, rho = .35, tests 1-3 memory)
  set.seed(1201)
  n <- 2e6; p <- 10; rho <- .35
  Z <- rmvn_equi(n, p, rho)
  s2 <- rowvar(Z); isd <- sqrt(s2)
  crit <- (1 - rho) * qchisq(.95, p - 1) / (p - 1)
  mem <- Z[, 1:3]
  rules <- list(
    "None (all healthy people)"         = rep(TRUE, n),
    "≥ 1 of 3 memory scores ≤ −1.5"     = rowSums(mem <= -1.5) >= 1,
    "≥ 2 of 3 memory scores ≤ −1.0"     = rowSums(mem <= -1.0) >= 2,
    "≥ 2 of 10 scores ≤ −1.0"           = rowSums(Z <= -1.0) >= 2,
    "Mean of 3 memory scores ≤ −1.0"    = rowMeans(mem) <= -1.0)
  C <- diag(p) - matrix(1 / p, p, p)
  sims$table5 <- do.call(rbind, lapply(names(rules), function(nm) {
    g <- rules[[nm]]; Zg <- Z[g, , drop = FALSE]
    mu <- colMeans(Zg); S <- cov(Zg)
    data.frame(rule = nm, pct = 100 * mean(g),
               var_term = sum(diag(C %*% S)) / (p - 1),
               prof_term = sum((mu - mean(mu))^2) / (p - 1),
               es2 = mean(s2[g]), isd_T = 10 * mean(isd[g]),
               above95 = 100 * mean(s2[g] > crit),
               d = if (all(g)) NA else d_std(isd[g], isd[!g]))
  }))
  rm(Z, mem, s2, isd); gc()

  # Table 6 and the Schretlen et al. comparison: 32 tests, sample-referenced scores
  md_stats <- function(X) {
    X <- scale(X) # standardize against the sample
    md <- apply(X, 1, function(x) diff(range(x)))
    c(r = cor(md, rowMeans(X)), mean = mean(md), sd = sd(md),
      ge3 = 100 * mean(md >= 3), ge4 = 100 * mean(md >= 4))
  }
  set.seed(1301)
  n <- 2e5
  sims$schretlen_ideal <- sapply(c(r30 = .30, r40 = .40), function(rho) md_stats(rmvn_equi(n, 32, rho)))
  ceiling16 <- function(W) { W[, 1:16] <- pmin(W[, 1:16], 0.5); W }
  heavy <- function(k) function(W) { W[, 1:k] <- -exp(-0.5 * W[, 1:k]); W }
  variants <- list("Idealized battery" = identity,
                   "16 tests with a ceiling at *z* = +0.5" = ceiling16,
                   "8 tests with a heavy lower tail" = heavy(8),
                   "16 tests with a heavy lower tail" = heavy(16))
  sims$table6 <- t(sapply(variants, function(f) md_stats(f(rmvn_equi(n, 32, .40)))))
  sims$heavy_skew <- local({ w <- rnorm(1e6); x <- -exp(-0.5 * w); mean((x - mean(x))^3) / sd(x)^3 })

  saveRDS(sims, path)
  sims
}
