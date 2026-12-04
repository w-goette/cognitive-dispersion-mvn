# Exact (non-simulated) quantities reported in Results 3-12 and in the return to the
# five questions. Sourced by manuscript.qmd after R/analysis.R.

# Helpers ----------------------------------------------------------------------
equi <- function(p, rho) { R <- matrix(rho, p, p); diag(R) <- 1; R }
Cmat <- function(p) diag(p) - matrix(1 / p, p, p)
profile_term <- function(mu) { p <- length(mu); sum((mu - mean(mu))^2) / (p - 1) }
# s^2 on an equicorrelated battery whose group mean profile is mu:
# (p - 1) s^2 / (1 - rho) ~ noncentral chi-square(p - 1, ncp = mu'C mu / (1 - rho))
ncp_of <- function(mu, rho) sum((mu - mean(mu))^2) / (1 - rho)
moments_s <- function(p, rho, ncp = 0) {
  # E(s), Var(s) by numerical integration
  sc <- (1 - rho) / (p - 1)
  f  <- function(x, k) (sc * x)^(k / 2) * dchisq(x, p - 1, ncp)
  m1 <- integrate(f, 0, Inf, k = 1)$value
  m2 <- sc * (p - 1 + ncp)
  c(mean = m1, var = m2 - m1^2)
}
d_isd <- function(p, rho, mu) {
  # standardized ISD difference, group vs healthy
  g <- moments_s(p, rho, ncp_of(mu, rho)); h <- moments_s(p, rho)
  unname((g["mean"] - h["mean"]) / sqrt((g["var"] + h["var"]) / 2))
}
auc_isd <- function(p, rho, mu) {
  # P(s2 group > s2 healthy), exact by integration
  ncp <- ncp_of(mu, rho)
  integrate(function(x) pchisq(x, p - 1) * dchisq(x, p - 1, ncp), 0, Inf)$value
}
auc_otbm <- function(p, rho, mu) pnorm(abs(mean(mu)) / sqrt(2 * (1 + (p - 1) * rho) / p))
auc_best <- function(R, mu) pnorm(sqrt(drop(t(mu) %*% solve(R) %*% mu)) / sqrt(2))

# Result 1 / Table 4 summaries ---------------------------------------------------
t4 <- table4()
t4_num <- function(col) as.numeric(sub("−", "-", t4[[col]]))
isd_typical_range <- range(t4_num("50th (*T*)"))
isd95_range       <- range(t4_num("95th (*T*)"))
pct10_6_25  <- t4_num("ISD ≥ 10*T* (%)")[1]
pct10_16_45 <- t4_num("ISD ≥ 10*T* (%)")[9]

# Result 3 -------------------------------------------------------------------------
rel_r <- .75; rel_rho <- .35
k_stab <- (rel_r - rel_rho) / (1 - rel_rho)

# Result 4: memory example (12 tests, rho = .25) ----------------------------------
r4 <- list(p = 12, rho = .25, mu = c(rep(-2, 4), rep(-0.5, 8)))
r4$profile <- profile_term(r4$mu)
r4$es2     <- 1 - r4$rho + r4$profile
r4$exceed  <- pchisq(qchisq(.95, r4$p - 1), r4$p - 1, ncp_of(r4$mu, r4$rho), lower.tail = FALSE)
r4$d       <- d_isd(r4$p, r4$rho, r4$mu)
r4$delta   <- 1.5; r4$k <- 4
r4$domain  <- r4$delta^2 * r4$k * (r4$p - r4$k) / r4$p
loadings   <- c(.85, .80, .70, .60, .50)
loading_increase <- profile_term(-2 * loadings)

# Small deficits: 10 tests, rho = .30, deficit delta on 2 tests
small <- data.frame(delta = c(.25, .5, 1, 2))
small$d_isd  <- sapply(small$delta, function(dl) d_isd(10, .30, c(rep(-dl, 2), rep(0, 8))))
small$d_mean <- small$delta / sqrt((1 + .30) / 2)

# Result 5: level-only difference (10 tests, rho = .35, every test -1) --------------
r5 <- list(p = 10, rho = .35, mu = rep(-1, 10))
r5$auc_isd  <- auc_isd(r5$p, r5$rho, r5$mu)
r5$auc_otbm <- auc_otbm(r5$p, r5$rho, r5$mu)

# Result 6: the memory example and its halved version --------------------------------
r6 <- lapply(c(full = 1, half = .5), function(f) {
  mu <- f * r4$mu
  c(best = auc_best(equi(12, .25), mu), otbm = auc_otbm(12, .25, mu), isd = auc_isd(12, .25, mu))
})

# Result 7: unequal floors example and the dispersion of the floors themselves ---------
floor_pair_s2 <- var(c(-3, -2))
floors7 <- c(rep(-3, 3), rep(-4, 7))
floor_s2 <- var(floors7)

# Result 8: rounding -------------------------------------------------------------------
round_add <- function(h) h^2 / 12
rd_scaled <- round_add(1 / 3); rd_T <- round_add(1 / 10); rd_mix <- (rd_scaled + rd_T) / 2

# Result 9: offsets and reliability (10 tests, rho = .35, reliability .75) ----------------
r9 <- list(p = 10, rho = .35, r = .75, m = c(1, 1, rep(0, 8)))
r9$add <- profile_term(r9$m)
r9$k   <- (r9$r - r9$rho) / (1 - r9$rho)
r9$rel <- local({
  w1 <- (r9$p - 1) * (1 - r9$rho)^2
  w2 <- 2 * (1 - r9$rho) * sum((r9$m - mean(r9$m))^2)
  (w1 * r9$k^2 + w2 * r9$k) / (w1 + w2)
})

# Result 10: deficit breadth (12 tests, delta = 1) --------------------------------------
breadth <- sapply(c(2, 4, 6), function(k) 1^2 * k * (12 - k) / 12 / 11)

# Result 11: demographic adjustment ---------------------------------------------------------
r11 <- list(rbar = .35, beta = .4)
r11$adj <- (1 - r11$rbar) / (1 - r11$beta^2)
r11$isd_before <- 10 * sqrt(1 - r11$rbar); r11$isd_after <- 10 * sqrt(r11$adj)

# Unadjusted scores, covariate correlations rising evenly from .1 to .5 across 10 tests
es2_given_x <- function(x, b = seq(.1, .5, length.out = 10), rho = .35) {
  p <- length(b); C <- Cmat(p); R <- equi(p, rho)
  (sum(diag(C %*% (R - b %*% t(b)))) + x^2 * drop(t(b) %*% C %*% b)) / (p - 1)
}
r11$u <- sapply(0:2, es2_given_x)

# Return to the five questions ----------------------------------------------------------------
# Teaching case of Kiselica, Karr, et al. (2024, Table 5)
kis <- list(T = c(30, 17, 18, 35, 40, 26, 45, 36, 37, 44, 31, 30, 34, 26, 45, 42),
            printed_mean = 29.4, printed_sd = 6.5)
kis$mean <- mean(kis$T); kis$isd <- sd(kis$T); kis$cov <- kis$isd / kis$mean
kis$pct <- function(rho, sdT = kis$isd) 100 * pchisq(15 * (sdT / 10)^2 / (1 - rho), 15)
kis$zbar <- (kis$mean - 50) / 10
kis$G <- (1 + 15 * .35) / 16
kis$comp <- kis$zbar / sqrt(kis$G)
kis$cov_avg <- kis$isd / 50

# Two-test ISD: the absolute value of a normal variable, so SD/mean = sqrt(pi/2 - 1)
halfnormal_ratio <- sqrt(pi / 2 - 1)

# Inverting Result 3: stable share implied by a reliability
k_from_rel <- function(rel) sqrt(rel)

# Correctly normed 10-test battery, rho = .25: expected ISD
isd_ideal10 <- unname(moments_s(10, .25)["mean"])

# Rounding difference between scaled and T metrics
rd_diff <- rd_scaled - rd_T

# NACC correlation matrices (cognitively normal participants at baseline, March 2026 freeze) ----
# Raw-score correlations equal those of unadjusted z-scores, since a correlation does not change
# under linear rescaling; Trail Making raw times are reversed so that higher = better.
nacc <- local({
  m <- read_nacc_blocks()
  u2_raw <- c("LOGIMEM", "MEMUNITS", "DIGIF", "DIGIB", "ANIMALS", "VEG", "TRAILA", "TRAILB", "WAIS", "BOSTON")
  u2_z   <- unname(uds2_z_names)
  u3_raw <- c("CRAFTVRS", "CRAFTDVR", "UDSBENTC", "UDSBENTD", "DIGFORCT", "DIGBACCT", "ANIMALS", "VEG",
              "TRAILA", "TRAILB", "MINTTOTS", "UDSVERTN")
  u3_z   <- c("CVRSz", "CDVRz", "BENCz", "BENDz", "DIGFz", "DIGBz", "Aniz", "Vegz", "TMTAz", "TMTBz",
              "MINTz", "Tz")
  flip <- function(R) { s <- ifelse(grepl("TRAIL", rownames(R)), -1, 1); R * outer(s, s) }
  rb <- function(R) mean(R[upper.tri(R)])
  out <- list(n = 22851, freeze = "March 2026",
              R2_raw = flip(m$uds2_raw[u2_raw, u2_raw]), R2_z = m$uds2_z[u2_z, u2_z],
              R3_raw = flip(m$uds3_raw[u3_raw, u3_raw]), R3_z = m$uds3_z[u3_z, u3_z])
  out$rbar <- c(uds2_raw = rb(out$R2_raw), uds2_z = rb(out$R2_z), uds3_raw = rb(out$R3_raw), uds3_z = rb(out$R3_z))
  # Equation for demographic adjustment solved for the single covariate correlation beta
  out$beta <- c(uds2 = sqrt(1 - (1 - out$rbar[["uds2_raw"]]) / (1 - out$rbar[["uds2_z"]])),
                uds3 = sqrt(1 - (1 - out$rbar[["uds3_raw"]]) / (1 - out$rbar[["uds3_z"]])))
  # Result 2: conditional expectation of s^2 at an average level and two SD away
  ushape <- function(R, u) { rbar <- rb(R); 1 - rbar + var(rowMeans(R)) / mean(R) * (u^2 - 1) }
  out$ushape <- rbind(uds2 = sapply(c(0, 2), ushape, R = out$R2_z), uds3 = sapply(c(0, 2), ushape, R = out$R3_z))
  # Logical Memory immediate-delayed correlation and the two-test ISD it implies
  out$r_lm <- out$R2_z["LMIz", "LMIIz"]
  out$lm_mean <- sqrt(1 - out$r_lm) * sqrt(2 / pi)
  out$lm_sd   <- sqrt(1 - out$r_lm) * sqrt(1 - 2 / pi)
  out
})

# Exact ISD distribution on a battery with correlation matrix R (Result 1, general form)
isd_distribution <- function(R, probs = c(.50, .90, .95, .99), n_mc = 1e6, seed = 401) {
  p <- nrow(R); C <- diag(p) - matrix(1 / p, p, p)
  lam <- sort(eigen(C %*% R %*% C, symmetric = TRUE)$values, decreasing = TRUE)[1:(p - 1)]
  cdf <- function(x) suppressWarnings(1 - CompQuadForm::imhof(x, lam)$Qq)
  q <- sapply(probs, function(pr) uniroot(function(x) cdf(x) - pr, c(1e-6, 50 * p))$root)
  set.seed(seed)
  # mean ISD (no closed form for unequal weights)
  s <- sqrt(colSums(lam * matrix(rchisq(n_mc * (p - 1), 1), p - 1)) / (p - 1))
  list(p = p, rbar = mean(R[upper.tri(R)]), es2 = sum(lam) / (p - 1), mean_isd = 10 * mean(s),
       q = setNames(10 * sqrt(q / (p - 1)), probs), ge10 = 100 * (1 - cdf((p - 1) * 1)))
}
nacc$dist2 <- isd_distribution(nacc$R2_z)
nacc$dist3 <- isd_distribution(nacc$R3_z)
nacc$isd_uds2_mean <- nacc$dist2$mean_isd / 10 
# expected ISD (z units), correctly normed UDS 2
