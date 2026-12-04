# Quantities reported in the text and Tables 1-4. Sourced by manuscript.qmd.
library(CompQuadForm)

# Formatting helpers ---------------------------------------------------------
fmt <- function(x, d = 2) {
  x <- round(x, d); x[!is.na(x) & x == 0] <- 0  # no "-0.00"
  s <- formatC(x, format = "f", digits = d, big.mark = ",")
  sub("^-", "−", s)                       # typographic minus
}
ord <- function(x) {                            # 82 -> "82nd"
  n <- round(x)
  suf <- ifelse(n %% 100 %in% 11:13, "th",
         c("th", "st", "nd", "rd", rep("th", 6))[n %% 10 + 1])
  paste0(n, suf)
}
apa_r <- function(x, d = 2) sub("^(−?)0\\.", "\\1.", fmt(x, d))   # .35 and −.35, not 0.35

# Running patient (Table 2) ---------------------------------------------------
tests <- c("Trail Making, Part A", "Trail Making, Part B", "Confrontation Naming",
           "Letter Fluency", "Category Fluency", "Story Recall, Immediate",
           "Story Recall, Delayed", "List Learning, Immediate", "List Learning, Delayed")
z     <- c(0.2, -0.2, -1.3, 0, -1.1, 0, -2.6, 0.2, -1.4)
p     <- length(z)
zbar  <- mean(z)
dev   <- z - zbar
s2    <- var(z)                                 # divisor p - 1
isd   <- sqrt(s2)
gbar  <- (1 + (p - 1) * .35) / p                # variance of the OTBM at rho = .35

# Result 1: exact percentiles under equal correlations
pct_isd <- function(rho) 100 * pchisq((p - 1) * s2 / (1 - rho), df = p - 1)
# maximum discrepancy: 
#   range of p equicorrelated normals = sqrt(1 - rho) x range of iid normals
pct_md  <- function(rho, md = 2.8) 100 * ptukey(md / sqrt(1 - rho), nmeans = p, df = Inf)

# Structured (illustrative) correlation matrix for the patient's nine tests
R_struct <- matrix(.30, p, p); diag(R_struct) <- 1
set_r <- function(R, i, j, v) { R[i, j] <- R[j, i] <- v; R }
R_struct <- set_r(R_struct, 6, 7, .80)          # story immediate-delayed
R_struct <- set_r(R_struct, 8, 9, .75)          # list immediate-delayed
for (i in 6:7) for (j in 8:9) R_struct <- set_r(R_struct, i, j, .40)
R_struct <- set_r(R_struct, 1, 2, .50)          # Trails A-B
R_struct <- set_r(R_struct, 4, 5, .50)          # letter-category fluency
R_struct <- set_r(R_struct, 3, 5, .45)          # naming-category fluency
C   <- diag(p) - matrix(1 / p, p, p)
lam <- sort(eigen(C %*% R_struct %*% C, symmetric = TRUE)$values, decreasing = TRUE)[1:(p - 1)]
pct_struct <- 100 * (1 - imhof((p - 1) * s2, lam)$Qq)
Q_index <- function(z, R) {
  Ri <- solve(R); one <- rep(1, length(z))
  drop(t(z) %*% Ri %*% z - (t(one) %*% Ri %*% z)^2 / (t(one) %*% Ri %*% one))
}
Q_struct <- Q_index(z, R_struct)
Q_flat   <- Q_index(replace(z, 7, 0), R_struct)

# Result 2: U-shaped conditional expectation of s^2 given the standardized composite u
u_shape <- function(u, R = R_struct) {
  rbar <- mean(R[upper.tri(R)]); vh <- var(rowMeans(R)); G <- mean(R)
  1 - rbar + vh / G * (u^2 - 1)
}

# Table 1: percentiles of an average of two T-scores ----------------------------
table1 <- function(T = c(40, 45, 50, 55, 60), r = c(.90, .60, .20, -.10, -.40, -.70)) {
  zt <- (T - 50) / 10
  pc <- function(x) { v <- round(100 * x); ifelse(v < 1, "<1", ifelse(v > 99, ">99", v)) }
  out <- data.frame(T, pc(pnorm(zt)), sapply(r, function(rr) pc(pnorm(zt / sqrt((1 + rr) / 2)))))
  names(out) <- c("Averaged *T*-score", "Single-score percentile",
                  paste0("*r* = ", sub("^(-?)0", "\\1", formatC(r, format = "f", digits = 2))))
  sub("^-", "−", as.matrix(out)) |> as.data.frame(check.names = FALSE)
}

# Table 2: the patient's arithmetic --------------------------------------------
table2 <- function() {
  Tsc <- 50 + 10 * z; d <- 10 * dev
  sgn <- function(x) ifelse(x > 0, paste0("+", fmt(x)), fmt(x))
  rbind(data.frame(`Test score` = tests, `*T*-score` = fmt(Tsc, 0), `*z*-score` = fmt(z),
                   `Deviation from battery mean (*T*)` = sgn(d),
                   `Squared deviation (*T*^2^)` = fmt(d^2), check.names = FALSE),
        data.frame(`Test score` = "Total battery",
                   `*T*-score` = paste(fmt(mean(Tsc)), "(mean)"),
                   `*z*-score` = paste(fmt(zbar), "(mean)"),
                   `Deviation from battery mean (*T*)` = "0.00 (sum)",
                   `Squared deviation (*T*^2^)` = paste(fmt(sum(d^2)), "(sum)"), check.names = FALSE))
}

# Table 3: the same five scores on four metrics ---------------------------------
table3_z <- c(1.14, 1.04, -0.04, 0.11, -0.55)
table3 <- function(zz = table3_z) {
  rhu <- function(x) floor(x + 0.5) # round half up per published norms tables
  sc <- list(z = zz, T = rhu(50 + 10 * zz), Scaled = rhu(10 + 3 * zz), Index = rhu(100 + 15 * zz))
  dig <- c(2, 0, 0, 0)
  rows <- mapply(function(x, d) c(fmt(x, d), fmt(mean(x)), fmt(sd(x)), fmt(sd(x) / mean(x))), sc, dig)
  out <- data.frame(Measure = c(paste("Test", 1:5), "Mean", "ISD", "CoV"), rows, check.names = FALSE)
  names(out)[2:3] <- c("*z*", "*T*"); out
}

# Table 4: exact ISD distribution on equicorrelated idealized batteries ---------
table4 <- function(ps = c(6, 10, 16), rhos = c(.25, .35, .45)) {
  g <- expand.grid(rho = rhos, p = ps)[, 2:1]
  q_isd <- function(pr, p, rho) 10 * sqrt((1 - rho) * qchisq(pr, p - 1) / (p - 1))
  mean_isd <- function(p, rho) 10 * sqrt((1 - rho) / (p - 1)) * sqrt(2) * exp(lgamma(p / 2) - lgamma((p - 1) / 2))
  with(g, data.frame(
    `Tests (*p*)` = p, `Correlation (*ρ*)` = apa_r(rho), `Expected *s*^2^` = fmt(1 - rho),
    `Mean ISD (*T*)` = fmt(mean_isd(p, rho), 1),
    `50th (*T*)` = fmt(q_isd(.50, p, rho), 1), `90th (*T*)` = fmt(q_isd(.90, p, rho), 1),
    `95th (*T*)` = fmt(q_isd(.95, p, rho), 1), `99th (*T*)` = fmt(q_isd(.99, p, rho), 1),
    `ISD ≥ 10*T* (%)` = fmt(100 * pchisq((p - 1) * 1 / (1 - rho), p - 1, lower.tail = FALSE), 1),
    check.names = FALSE))
}

# Two-score examples (bivariate section and Appendix A2) -----------------------
sd_diff   <- function(r) sqrt(2 * (1 - r))
p_absdiff <- function(dT, r) 2 * (1 - pnorm((dT / 10) / sd_diff(r))) # 2-tailed
z_avg     <- function(T1, T2, r) ((T1 + T2) / 2 - 50) / 10 / sqrt((1 + r) / 2)
pct_avg   <- function(T1, T2, r) 100 * pnorm(z_avg(T1, T2, r))
fmt_signed <- function(x, d = 2) ifelse(x >= 0, paste0("+", fmt(x, d)), fmt(x, d))

# Table 4 rows for the UDS batteries, using the NACC correlation matrices (built in R/results.R)
table4_nacc <- function(dists, labels) {
  do.call(rbind, mapply(function(d, lab) data.frame(
    `Tests (*p*)` = paste0(d$p, " (", lab, ")"), `Correlation (*ρ*)` = paste0("NACC (", apa_r(d$rbar), ")"),
    `Expected *s*^2^` = fmt(d$es2), `Mean ISD (*T*)` = fmt(d$mean_isd, 1),
    `50th (*T*)` = fmt(d$q[["0.5"]], 1), `90th (*T*)` = fmt(d$q[["0.9"]], 1),
    `95th (*T*)` = fmt(d$q[["0.95"]], 1), `99th (*T*)` = fmt(d$q[["0.99"]], 1),
    `ISD ≥ 10*T* (%)` = fmt(d$ge10, 1), check.names = FALSE), dists, labels, SIMPLIFY = FALSE))
}
