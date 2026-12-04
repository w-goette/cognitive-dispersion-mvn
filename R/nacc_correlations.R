# Correlation matrices of the UDS neuropsychological batteries among cognitively normal NACC
# participants at their baseline visits (data/nacc_cn_baseline_correlations.csv).
#
# The file holds four matrices separated by blank rows, in this order:
#   1. UDS 2 battery, raw scores
#   2. UDS 2 battery, demographically adjusted z-scores (Trail Making signed so higher = better)
#   3. UDS 3 battery, raw scores
#   4. UDS 3 battery, demographically adjusted z-scores

read_nacc_blocks <- function(path = "data/nacc_cn_baseline_correlations.csv") {
  if (!file.exists(path)) return(NULL)
  lines <- readLines(path, warn = FALSE)
  blank <- grepl("^[,[:space:]]*$", lines)
  run <- cumsum(c(TRUE, diff(blank) != 0))
  blocks <- split(lines[!blank], run[!blank])
  mats <- lapply(blocks, function(b) {
    h <- strsplit(b[1], ",")[[1]]; h <- h[h != ""]
    m <- do.call(rbind, lapply(b[-1], function(r) as.numeric(strsplit(r, ",")[[1]][seq_along(h)])))
    dimnames(m) <- list(h, h)
    stopifnot(isSymmetric(unname(round(m, 8))), all(diag(m) == 1))
    m
  })
  setNames(mats, c("uds2_raw", "uds2_z", "uds3_raw", "uds3_z"))
}

# The 10 UDS 2 scores analyzed by Fatima et al. (2026), labelled as in data/fatima2026_tests.csv
uds2_z_names <- c(
  "Logical Memory, immediate" = "LMIz",  "Logical Memory, delayed"  = "LMIIz",
  "Digit Span Forward"        = "DSFz",  "Digit Span Backward"      = "DSBz",
  "Animal fluency"            = "Aniz",  "Vegetable fluency"        = "Vegz",
  "Trail Making Test Part A"  = "TMTAz", "Trail Making Test Part B" = "TMTBz",
  "Digit Symbol (Coding)"     = "CDz",   "Boston Naming Test"       = "BNTz")

# Adjusted UDS 2 correlation matrix for the 10 Fatima et al. scores; NULL if the file is absent
read_nacc_R <- function(path = "data/nacc_cn_baseline_correlations.csv") {
  m <- read_nacc_blocks(path)
  if (is.null(m)) return(NULL)
  R <- m$uds2_z[uds2_z_names, uds2_z_names]
  dimnames(R) <- list(names(uds2_z_names), names(uds2_z_names))
  R
}
