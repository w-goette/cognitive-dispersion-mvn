# Statistics quoted from published studies, used as inputs to calculations in the
# return to the five questions. Values are typed from the sources; derived quantities
# are computed in R/results.R and below.

# Schretlen et al. (2003): 197 healthy adults, maximum discrepancy across 32 z-scores
schretlen <- list(n = 197, k = 32, r_md_mean = -.51, mean_md = 3.4, sd_md = 0.8,
                  ge3 = c(65, 66), ge4 = 20, min_skew = -2.40, extreme_n = 39,
                  extreme_low = -3.1, extreme_high = 1.5)

# Test-retest reliabilities of dispersion
compton_rel <- .41 # Compton et al. (2026), NACC, ~14 months

# Compton et al. (2026), Table A2: 
#   raw ISD and global composite test-retest r by retest interval
compton_int <- data.frame(
  interval = c("6-12 months", "13-18 months", "19-24 months"),
  n = c(512, 1531, 181), 
  isd = c(.55, .39, .20), 
  composite = c(.85, .81, .81))

# Karr & Ali (2026), NIH Toolbox, 1-2 weeks
karr_rel <- c(.33, .49)

# Fatima et al. (2026) ------------------------------------------------------------
# Per-test means and SDs of the 10 demographically adjusted UDS 2 z-scores (Table 3) and the
# ISD means and SDs by group (Table 2), overall baseline sample (883 remained cognitively
# normal, 394 converted to MCI, 318 to dementia), are in data/fatima2026_tests.csv and
# data/fatima2026_isd.csv.
fatima_tests <- read.csv("data/fatima2026_tests.csv")
fatima_isd   <- read.csv("data/fatima2026_isd.csv")
fatima_groups <- c("normal", "mci_converter", "dementia_converter")
language_tests <- c("Animal fluency", "Vegetable fluency", "Boston Naming Test")

# Result 4 applied to published group means and SDs, with an assumed common correlation
es2_from_summary <- function(m, s, rho) {
  p <- length(m); Sig <- rho * outer(s, s); diag(Sig) <- s^2
  C <- diag(p) - matrix(1 / p, p, p)
  c(variance = sum(diag(C %*% Sig)) / (p - 1), profile = sum((m - mean(m))^2) / (p - 1))
}
fatima_complete <- !anyNA(fatima_tests$mean_z) && !anyNA(fatima_tests$sd_z) &&
  !anyNA(fatima_isd[fatima_isd$index == "global", c("isd_mean", "isd_sd")])

if (fatima_complete) {
  grp <- function(g, tests = NULL) {
    d <- fatima_tests[fatima_tests$group == g, ]
    if (!is.null(tests)) d <- d[d$test %in% tests, ]
    d
  }
  obs_es2 <- function(g, idx) with(fatima_isd[fatima_isd$group == g & fatima_isd$index == idx, ],
                                   isd_mean^2 + isd_sd^2)
  fat <- list(
    observed = sapply(fatima_groups, obs_es2, idx = "global"),
    pred25   = sapply(fatima_groups, function(g) sum(es2_from_summary(grp(g)$mean_z, grp(g)$sd_z, .25))),
    pred35   = sapply(fatima_groups, function(g) sum(es2_from_summary(grp(g)$mean_z, grp(g)$sd_z, .35))),
    profile  = sapply(fatima_groups, function(g) es2_from_summary(grp(g)$mean_z, grp(g)$sd_z, .25)["profile"]),
    db_share = local({ m <- grp("normal")$mean_z; j <- grp("normal")$test == "Digit Span Backward"
                       (m[j] - mean(m))^2 / sum((m - mean(m))^2) }),
    normal_mean = mean(grp("normal")$mean_z),
    lang_profile = sapply(c("normal", "dementia_converter"), function(g)
      es2_from_summary(grp(g, language_tests)$mean_z, grp(g, language_tests)$sd_z, .30)["profile"]),
    lang_pred = sapply(c("normal", "dementia_converter"), function(g)
      sum(es2_from_summary(grp(g, language_tests)$mean_z, grp(g, language_tests)$sd_z, .30))),
    lm_ratio = with(fatima_isd[fatima_isd$index == "memory_lm", ], setNames(isd_sd / isd_mean, group)))
} else {
  stop("data/fatima2026_tests.csv and data/fatima2026_isd.csv must be complete ",
       "(Fatima et al., 2026, Tables 2 and 3).", call. = FALSE)
}
lang_isd <- fatima_isd[fatima_isd$index == "language", ]
fat$lang_obs <- setNames(lang_isd$isd_mean^2 + lang_isd$isd_sd^2, lang_isd$group)
fat$lang_isd_mean <- setNames(lang_isd$isd_mean, lang_isd$group)
fat$normal_isd <- fatima_isd$isd_mean[fatima_isd$group == "normal" & fatima_isd$index == "global"]
fz <- function(g, test) fatima_tests$mean_z[fatima_tests$group == g & fatima_tests$test == test]
fisd <- function(g, idx, what = "isd_mean") fatima_isd[[what]][fatima_isd$group == g & fatima_isd$index == idx]

# Common correlation implied by each group's published values: solve
# observed E(s^2) = variance term(rho) + profile term for rho
implied_rho <- function(g) {
  d <- fatima_tests[fatima_tests$group == g, ]; m <- d$mean_z; s <- d$sd_z; p <- nrow(d)
  A <- sum(s^2) * (1 - 1 / p); B <- (sum(s)^2 - sum(s^2)) / p
  (A - (fat$observed[[g]] - sum((m - mean(m))^2) / (p - 1)) * (p - 1)) / B
}
fat$implied_rho <- sapply(fatima_groups, implied_rho)

# Sensitivity of the implied correlation to rounding of the published two-decimal ISD summaries
fat$rho_rounding <- local({
  g <- "normal"; isd <- fatima_isd[fatima_isd$group == g & fatima_isd$index == "global", ]
  d <- fatima_tests[fatima_tests$group == g, ]; m <- d$mean_z; s <- d$sd_z; p <- nrow(d)
  A <- sum(s^2) * (1 - 1 / p); B <- (sum(s)^2 - sum(s^2)) / p; prof <- sum((m - mean(m))^2) / (p - 1)
  r <- sapply(c(-1, 1), function(e) (A - (((isd$isd_mean + e * .005)^2 + (isd$isd_sd + e * .005)^2) - prof) * (p - 1)) / B)
  max(abs(r - fat$implied_rho[["normal"]]))
})

# External check: the NACC correlation matrix (R/nacc_correlations.R), if it has been created
source("R/nacc_correlations.R")
nacc_R <- read_nacc_R()
has_nacc <- !is.null(nacc_R)
if (has_nacc) {
  fat$nacc_rbar <- mean(nacc_R[upper.tri(nacc_R)])
  fat$nacc_n <- 22851 # cognitively normal participants at baseline (pairwise complete correlations)
  
  # Language index: Result 4 with the NACC correlations among the three language tests
  fat$lang_pred <- sapply(fatima_groups, function(g) {
    d <- fatima_tests[fatima_tests$group == g & fatima_tests$test %in% language_tests, ]
    Sig <- diag(d$sd_z) %*% nacc_R[d$test, d$test] %*% diag(d$sd_z); p <- nrow(d)
    C <- diag(p) - matrix(1 / p, p, p)
    (sum(diag(C %*% Sig)) + sum((d$mean_z - mean(d$mean_z))^2)) / (p - 1)
  })
  
  fat$pred_nacc <- sapply(fatima_groups, function(g) {
    d <- fatima_tests[fatima_tests$group == g, ]
    R <- nacc_R[d$test, d$test]                      # align by test name
    Sig <- diag(d$sd_z) %*% R %*% diag(d$sd_z); p <- nrow(d)
    C <- diag(p) - matrix(1 / p, p, p)
    (sum(diag(C %*% Sig)) + sum((d$mean_z - mean(d$mean_z))^2)) / (p - 1)
  })
}
