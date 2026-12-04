# Figures for the manuscript. Sourced by manuscript.qmd; each function returns a ggplot.
# mode = "color" uses the Okabe-Ito palette (distinguishable with common color-vision
# deficiencies); mode = "bw" uses grays only. Line types and fills carry the same distinctions
# in both modes, so each figure note applies to either version.
library(ggplot2)

fig_pal <- function(mode = c("color", "bw")) {
  mode <- match.arg(mode)
  if (mode == "color") list(
    level = "#0072B2", shape = "#D55E00", hyp = "grey35", pts = "grey78",
    band = c("Person and test" = "#E4EEF7", "Scoring" = "#FBECDD", "Assessor" = "#E1F2EA"),
    band_text = c("Person and test" = "#0B4F80", "Scoring" = "#9A4A06", "Assessor" = "#0B6B4A"),
    channel = c(V = "#0072B2", C = "#009E73", O = "#D55E00", S = "#CC79A7"))
  else list(
    level = "black", shape = "black", hyp = "grey30", pts = "grey75",
    band = c("Person and test" = "grey95", "Scoring" = "grey95", "Assessor" = "grey95"),
    band_text = c("Person and test" = "black", "Scoring" = "black", "Assessor" = "black"),
    channel = c(V = "grey20", C = "grey20", O = "grey20", S = "grey20"))
}

# Figure 1 -------------------------------------------------------------------
# Two tests as a plane: healthy people (r = .80), the line of flat profiles,
# and the patient's level and shape legs.
figure1 <- function(z1 = 0, z2 = -2.6, r = .80, n = 1500, seed = 1, mode = "color") {
  pal <- fig_pal(mode)
  set.seed(seed)
  e <- matrix(rnorm(2 * n), n) %*% chol(matrix(c(1, r, r, 1), 2))
  pts <- data.frame(x = e[, 1], y = e[, 2])
  m <- (z1 + z2) / 2
  ggplot() +
    geom_point(data = pts, aes(x, y), colour = pal$pts, size = 0.5) +
    geom_abline(slope = 1, intercept = 0, linewidth = 0.4) +
    geom_hline(yintercept = 0, colour = "grey60", linewidth = 0.2) +
    geom_vline(xintercept = 0, colour = "grey60", linewidth = 0.2) +
    # level leg: origin to (m, m); shape leg: (m, m) to patient; hypotenuse
    geom_segment(aes(x = 0, y = 0, xend = m, yend = m), linewidth = 1.1, colour = pal$level) +
    geom_segment(aes(x = m, y = m, xend = z1, yend = z2), linewidth = 1.1, linetype = "22", colour = pal$shape) +
    geom_segment(aes(x = 0, y = 0, xend = z1, yend = z2), linewidth = 0.4, colour = pal$hyp) +
    geom_point(aes(x = c(0, m, z1), y = c(0, m, z2)), size = 2.2) +
    annotate("text", x = z1 + 0.12, y = z2 - 0.05, hjust = 0, size = 3.2, family = "serif",
             label = "Patient (0.0, -2.6)") +
    annotate("text", x = m - 0.15, y = m + 0.05, hjust = 1, size = 3.2, family = "serif", colour = pal$level,
             label = "Level: closest flat\nprofile (-1.3, -1.3)") +
    annotate("text", x = (m + z1) / 2 + 0.2, y = (m + z2) / 2 - 0.2, hjust = 0, size = 3.2, family = "serif", colour = pal$shape,
             label = "Shape (spread):\ndistance = ISD") +
    annotate("text", x = 0.08, y = -1.0, hjust = 0, size = 3.2,
             family = "serif", label = "Distance from the\naverage person") +
    annotate("text", x = 2.6, y = 2.95, hjust = 1, size = 3.2, family = "serif", label = "'Flat profiles: ' * italic(z)[1] == italic(z)[2]",
             parse = TRUE) +
    coord_equal(xlim = c(-3.2, 3.2), ylim = c(-3.2, 3.2)) +
    labs(x = expression("Immediate story recall (" * italic(z)[1] * ")"),
         y = expression("Delayed story recall (" * italic(z)[2] * ")")) +
    theme_classic(base_size = 10, base_family = "serif")
}

# Figure 2 -------------------------------------------------------------------
# The chain from ability to an analyzed dispersion value, with what sets each
# step, what it does, the channels it acts through, and where it is quantified.
fig2_steps <- data.frame(
  stage = rep(c("Person and test", "Scoring", "Assessor"), each = 3),
  step = c("1. Abilities", "2. Measurement error", "3. Raw scoring",
           "4. Norming", "5. Reporting metric", "6. Harmonization",
           "7. Tests and scores", "8. Summary index", "9. Impairment rule"),
  set_by = c("The person", "The person and the test", "The test",
             "Norm developers", "Test publishers", "Clinician or researcher",
             "Clinician or researcher", "Clinician or researcher", "Clinician, researcher, or protocol"),
  what = c(
    "Each score is a weighted combination of correlated abilities plus a specific part; the loadings set R. A shared ability cancels out of dispersion, but unequal loadings let a uniform deficit raise it.",
    "Error variance (1 − reliability) is independent across tests; it lowers the correlations and adds the battery's average unreliability to expected dispersion.",
    "Raw score is a nondecreasing function of performance with floors and ceilings; counts, timed counts, and completion times differ in spread and skew.",
    "Cell, regression, or normalized norms. Linear norms carry skew forward; norms that do not fit the people tested give each test a mean offset; floors and ceilings take demographic-dependent values.",
    "Rounding to a grid of step h adds the average of h²/12; a common bound (e.g., T = 20 to 80) can only lower dispersion.",
    "Mixing normative sources gives unequal offsets; sample-referenced z-scores leave unequal demographic offsets within the sample.",
    "Fixes p and R; several scores from one test raise the average correlation and weight that test more; composition decides which deficits can register.",
    "ISD, MD, CoV, or Q: decides which function of the profile is compared with a reference distribution (the CoV adds level).",
    "A low-score threshold and count define a region of profiles; the selected group differs in its mean profile and its variances."),
  channels = c("C O", "V C", "V C S", "V O S", "V", "O", "C", "", "V O"),
  results = c("1, 4", "3", "2, 7", "7, 9, 11", "7, 8", "9, 11", "1, 10", "2, 5", "12"),
  stringsAsFactors = FALSE)

figure2 <- function(steps = fig2_steps, mode = "color") {
  pal <- fig_pal(mode)
  n <- nrow(steps)
  steps$y <- rev(seq_len(n)) * 1.0 + c(0.6, 0.6, 0.6, 0.3, 0.3, 0.3, 0, 0, 0)
  steps$what_wrapped <- vapply(steps$what, function(s) paste(strwrap(s, 70), collapse = "\n"), "")
  steps$set_wrapped <- vapply(steps$set_by, function(s) paste(strwrap(s, 16), collapse = "\n"), "")
  ch <- do.call(rbind, lapply(seq_len(n), function(i) {
    cc <- strsplit(steps$channels[i], " ")[[1]]
    all <- c("V", "C", "O", "S")
    data.frame(y = steps$y[i], x = 8.6 + 0.3 * (seq_along(all) - 1), lab = all,
               on = all %in% cc)
  }))
  bands <- aggregate(y ~ stage, steps, range)
  bands <- data.frame(stage = bands$stage, ymin = bands$y[, 1] - 0.48, ymax = bands$y[, 2] + 0.48)
  ggplot(steps) +
    geom_rect(data = bands, aes(xmin = -0.15, xmax = 10.55, ymin = ymin, ymax = ymax, fill = stage),
              colour = NA, show.legend = FALSE) +
    scale_fill_manual(values = pal$band) +
    geom_text(data = bands, aes(x = -0.05, y = (ymin + ymax) / 2, label = stage),
              colour = pal$band_text[bands$stage],
              angle = 90, vjust = 1, fontface = "bold", size = 3, family = "serif") +
    geom_rect(aes(xmin = 0.35, xmax = 8.35, ymin = y - 0.42, ymax = y + 0.42),
              fill = "white", colour = "grey30", linewidth = 0.3) +
    geom_segment(data = steps[-n, ], aes(x = 1.4, xend = 1.4, y = y - 0.42,
                 yend = y - 0.58 - ifelse(seq_len(n - 1) %in% c(3, 6), 0.3, 0)),
                 arrow = arrow(length = unit(1.4, "mm"), type = "closed"), linewidth = 0.3) +
    geom_text(aes(x = 0.45, y = y + 0.22, label = step), hjust = 0, fontface = "bold",
              size = 2.75, family = "serif") +
    geom_text(aes(x = 0.45, y = y - 0.1, label = set_wrapped), hjust = 0, size = 2.35,
              fontface = "italic", family = "serif", lineheight = 0.85) +
    geom_text(aes(x = 2.6, y = y, label = what_wrapped), hjust = 0, size = 2.5,
              family = "serif", lineheight = 0.88) +
    geom_point(data = ch, aes(x = x, y = y, shape = on), size = 4.2,
               colour = ifelse(ch$on, pal$channel[ch$lab], "grey45"), show.legend = FALSE) +
    scale_shape_manual(values = c(`TRUE` = 15, `FALSE` = 0)) +
    geom_text(data = ch, aes(x = x, y = y, label = lab, colour = on), size = 2.3,
              family = "serif", fontface = "bold", show.legend = FALSE) +
    scale_colour_manual(values = c(`TRUE` = "white", `FALSE` = "grey55")) +
    geom_text(aes(x = 10.1, y = y, label = results), size = 2.5, family = "serif") +
    annotate("text", x = c(9.05, 10.1), y = max(steps$y) + 0.75,
             label = c("Channel", "Result(s)"), size = 2.7, fontface = "bold", family = "serif") +
    annotate("text", x = c(0.45, 2.6), y = max(steps$y) + 0.75, hjust = 0,
             label = c("Step and who sets it", "What happens and how it reaches dispersion"),
             size = 2.7, fontface = "bold", family = "serif") +
    coord_cartesian(xlim = c(-0.15, 10.6), ylim = c(0.5, max(steps$y) + 0.95), expand = FALSE) +
    theme_void()
}

# Write both versions of every figure (vector PDF and 600-dpi PNG) for submission --------------
export_figures <- function(dir = "figures") {
  dir.create(dir, showWarnings = FALSE)
  figs <- list(figure1 = list(f = figure1, w = 5, h = 5), figure2 = list(f = figure2, w = 6.5, h = 7.6))
  for (nm in names(figs)) for (mode in c("color", "bw")) {
    g <- figs[[nm]]$f(mode = mode); base <- file.path(dir, paste0(nm, "_", mode))
    ggsave(paste0(base, ".pdf"), g, width = figs[[nm]]$w, height = figs[[nm]]$h, device = cairo_pdf)
    ggsave(paste0(base, ".png"), g, width = figs[[nm]]$w, height = figs[[nm]]$h, dpi = 600, bg = "white")
  }
  invisible(list.files(dir, full.names = TRUE))
}
