# Table rendering with flextable. Sourced by manuscript.qmd after R/analysis.R, R/published.R,
# and R/results.R.

library(flextable)
library(officer)

table_style <- function() getOption("ms.table_style", "preprint")

set_flextable_defaults(font.family = "Times New Roman", font.size = 10, line_spacing = 1,
                       padding.top = 2.5, padding.bottom = 2.5, padding.left = 4, padding.right = 4,
                       table.layout = "fixed")

# Citation keys used anywhere in the manuscript. Passing them all to pandoc as nocite keeps
# APA disambiguation (e.g., 2026a/2026b) identical to the text when a table cites only one.
manuscript_cite_keys <- local({
  keys <- NULL
  function(qmd = "manuscript.qmd", bib = "references.bib") {
    if (is.null(keys)) {
      used <- unlist(regmatches(readLines(qmd, warn = FALSE),
                                gregexpr("(?<=@)[A-Za-z][A-Za-z0-9_:-]*[A-Za-z0-9]", readLines(qmd, warn = FALSE), perl = TRUE)))
      in_bib <- sub("^@\\w+\\{([^,]+),.*", "\\1", grep("^@\\w+\\{", readLines(bib, warn = FALSE), value = TRUE))
      keys <<- intersect(unique(used), in_bib)
    }
    keys
  }
})

# Markdown strings -> list (one element per string) of flextable chunk lists
md_chunks <- function(x, bib = "references.bib", csl = "apa.csl") {
  x <- ifelse(is.na(x), "", as.character(x))
  x <- sub("^([>#+]|[0-9]+\\. )", "\\\\\\1", x)   # ">99" is a value, not a block quote
  u <- unique(x)
  src <- c("---", paste0("nocite: '", paste0("@", manuscript_cite_keys(), collapse = ", "), "'"),
           "suppress-bibliography: true", "---", "",
           unlist(lapply(u, function(s) c("::: {.mdcell}", s, ":::", ""))))
  f <- tempfile(fileext = ".md"); writeLines(enc2utf8(src), f, useBytes = TRUE)
  json <- system2(rmarkdown::pandoc_exec(),
                  c(shQuote(f), "-f", "markdown", "-t", "json", "--citeproc",
                    "--bibliography", shQuote(bib), "--csl", shQuote(csl)), stdout = TRUE)
  ast <- jsonlite::fromJSON(paste(json, collapse = ""), simplifyVector = FALSE)
  divs <- Filter(function(b) b$t == "Div" && "mdcell" %in% unlist(b$c[[1]][[2]]), ast$blocks)
  stopifnot(length(divs) == length(u))
  runs <- function(xs, it = FALSE, bd = FALSE, va = "baseline") {
    out <- list()
    for (e in xs) {
      v <- e$c
      add <- switch(e$t,
        Str = list(c(v, it, bd, va)), Space = , SoftBreak = list(c(" ", it, bd, va)),
        LineBreak = list(c("\n", it, bd, va)),
        Emph = runs(v, TRUE, bd, va), Strong = runs(v, it, TRUE, va),
        Superscript = runs(v, it, bd, "superscript"), Subscript = runs(v, it, bd, "subscript"),
        Cite = runs(v[[2]], it, bd, va), Span = runs(v[[2]], it, bd, va), Link = runs(v[[2]], it, bd, va),
        Quoted = c(list(c("“", it, bd, va)), runs(v[[2]], it, bd, va), list(c("”", it, bd, va))),
        Math = list(c(v[[2]], it, bd, va)), list())
      out <- c(out, add)
    }
    out
  }
  to_chunks <- function(div) {
    inl <- unlist(lapply(div$c[[2]], function(b) if (b$t %in% c("Para", "Plain")) b$c), recursive = FALSE)
    r <- runs(inl)
    if (!length(r)) return(list(as_chunk("")))
    r <- as.data.frame(do.call(rbind, r), stringsAsFactors = FALSE)
    key <- do.call(paste, r[2:4]); grp <- cumsum(c(TRUE, key[-1] != key[-length(key)]))
    lapply(split(r, grp), function(g) {      
      # merge adjacent runs with the same format
      txt <- paste(g[[1]], collapse = ""); f <- g[1, ]
      ch <- switch(f[[4]], superscript = as_sup(txt), subscript = as_sub(txt), as_chunk(txt))
      if (f[[2]] == "TRUE") ch <- as_i(ch)
      if (f[[3]] == "TRUE") ch <- as_b(ch)
      ch
    })
  }
  parsed <- lapply(divs, to_chunks)
  parsed[match(x, u)]
}

# Build a manuscript table.
#   df        data frame whose names and cells are Markdown
#   widths    column widths in inches (portrait text block is 6.5 in)
#   align     one of "l", "c", "r" per column
#   groups    optional vector (length nrow(df)) of group labels; each group gets a label row
#   spanner   optional list(labels =, spans =) for a header row above the column heads
#   rule_above optional rows of df (e.g., summary rows) to set off with a thin rule
table_ms <- function(df, widths, align = rep("c", ncol(df)), groups = NULL, spanner = NULL,
                     rule_above = NULL, size = 10, style = table_style()) {
  p <- ncol(df); stopifnot(length(widths) == p, length(align) == p)
  body <- as.data.frame(lapply(df, as.character), stringsAsFactors = FALSE)
  names(body) <- keys <- paste0("V", seq_len(p))
  grp_rows <- integer(0); rows_map <- seq_len(nrow(body))
  if (!is.null(groups)) {
    blocks <- list(); at <- 0; rows_map <- integer(nrow(body))
    for (g in unique(groups)) {
      lab <- body[1, ]; lab[] <- ""; lab$V1 <- g
      idx <- which(groups == g)
      blocks <- c(blocks, list(lab, body[idx, , drop = FALSE]))
      grp_rows <- c(grp_rows, at + 1); rows_map[idx] <- at + 1 + seq_along(idx); at <- at + 1 + length(idx)
    }
    body <- do.call(rbind, blocks); rownames(body) <- NULL
  }
  ft <- flextable(body, col_keys = keys)
  if (!is.null(spanner))
    ft <- add_header_row(ft, values = spanner$labels, colwidths = spanner$spans, top = TRUE)
  nh <- nrow_part(ft, "header")

  # Markdown -> runs, one pandoc call per table
  head_txt <- names(df)
  span_txt <- if (is.null(spanner)) character(0) else spanner$labels
  body_txt <- unlist(body)
  ch <- md_chunks(c(head_txt, span_txt, body_txt))
  for (j in seq_len(p)) ft <- mk_par(ft, i = nh, j = j, part = "header", value = as_paragraph(list_values = ch[[j]]))
  if (!is.null(spanner)) {
    starts <- cumsum(c(1, head(spanner$spans, -1)))
    for (k in seq_along(starts))
      ft <- mk_par(ft, i = 1, j = starts[k], part = "header", value = as_paragraph(list_values = ch[[p + k]]))
  }
  bch <- ch[-seq_len(p + length(span_txt))]
  n <- nrow(body)
  for (j in seq_len(p)) for (i in seq_len(n)) {
    if (i %in% grp_rows && j > 1) next
    ft <- mk_par(ft, i = i, j = j, part = "body", value = as_paragraph(list_values = bch[[(j - 1) * n + i]]))
  }

  # Alignment and layout
  al <- c(l = "left", c = "center", r = "right")[align]
  for (j in seq_len(p)) ft <- align(ft, j = j, align = al[j], part = "all")
  if (!is.null(spanner)) ft <- align(ft, i = 1, align = "center", part = "header")
  ft <- valign(ft, valign = "bottom", part = "header")
  ft <- valign(ft, valign = "top", part = "body")
  ft <- width(ft, j = seq_len(p), width = widths)

  # Rules: APA horizontal rules only
  thick <- fp_border(color = "black", width = 1)
  thin  <- fp_border(color = "black", width = 0.5)
  soft  <- fp_border(color = if (style == "apa") "black" else "#8C99A6", width = 0.5)
  ft <- border_remove(ft)
  ft <- hline_top(ft, border = thick, part = "header")
  ft <- hline_bottom(ft, border = thin, part = "header")
  ft <- hline_bottom(ft, border = thick, part = "body")
  if (!is.null(spanner)) {
    starts <- cumsum(c(1, head(spanner$spans, -1)))
    for (k in seq_along(starts)) if (nzchar(spanner$labels[k]))
      ft <- hline(ft, i = 1, j = starts[k]:(starts[k] + spanner$spans[k] - 1), border = thin, part = "header")
  }
  if (length(rule_above)) ft <- hline(ft, i = rows_map[rule_above] - 1, border = soft, part = "body")
  if (length(grp_rows)) {
    for (g in grp_rows) ft <- merge_h_range(ft, i = g, j1 = 1, j2 = p, part = "body")
    ft <- align(ft, i = grp_rows, j = 1, align = "left", part = "body")
    if (any(grp_rows > 1)) ft <- hline(ft, i = grp_rows[grp_rows > 1] - 1, border = soft, part = "body")
    ft <- padding(ft, i = grp_rows, padding.top = 5, part = "body")
  }

  # Emphasis and shading
  if (style == "apa") {
    if (length(grp_rows)) ft <- italic(ft, i = grp_rows, part = "body")
  } else {
    ft <- bold(ft, part = "header")
    ft <- bg(ft, bg = "#E6ECF2", part = "header")
    data_rows <- setdiff(seq_len(n), grp_rows)
    if (length(grp_rows)) {
      ft <- bold(ft, i = grp_rows, part = "body")
      ft <- color(ft, i = grp_rows, color = "#1F3A5F", part = "body")
      ft <- bg(ft, i = grp_rows, bg = "#F0F3F6", part = "body")
      band <- unlist(lapply(split(data_rows, findInterval(data_rows, grp_rows)), function(r) r[seq_along(r) %% 2 == 0]))
    } else band <- data_rows[seq_along(data_rows) %% 2 == 0]
    if (length(band)) ft <- bg(ft, i = band, bg = "#F7F9FB", part = "body")
  }
  ft <- fontsize(ft, size = size, part = "all")
  ft <- font(ft, fontname = "Times New Roman", part = "all")
  ft <- line_spacing(ft, space = 1, part = "all")
  if (length(grp_rows)) ft <- keep_with_next(ft, i = grp_rows, value = TRUE, part = "body")
  set_table_properties(ft, layout = "fixed",
                       opts_word = list(split = FALSE, keep_with_next = FALSE, repeat_headers = TRUE))
}

# Tables 1-8 --------------------------------------------------------------------

ms_table1 <- function() {
  d <- table1(); r_cols <- 3:ncol(d)
  names(d)[r_cols] <- sub("^\\*r\\* = ", "", names(d)[r_cols])
  table_ms(d, widths = c(1.05, 1.15, rep(4.3 / length(r_cols), length(r_cols))),
           align = c("c", "c", rep("c", length(r_cols))),
           spanner = list(labels = c("", "Percentile of the averaged score when the two scores correlate *r* ="),
                          spans = c(2, length(r_cols))))
}

ms_table2 <- function() {
  d <- table2()
  table_ms(d, widths = c(1.9, 0.75, 0.85, 1.5, 1.5), align = c("l", "c", "c", "c", "c"),
           rule_above = nrow(d))
}

ms_table3 <- function() {
  d <- table3()
  table_ms(d, widths = c(1.3, 1.3, 1.3, 1.3, 1.3), align = c("l", "c", "c", "c", "c"),
           rule_above = which(d[[1]] == "Mean"))
}

ms_table4 <- function() {
  a <- table4(); b <- table4_nacc(list(nacc$dist2, nacc$dist3), c("UDS 2", "UDS 3"))
  first <- c(a[["Correlation (*ρ*)"]],
             paste0(c("UDS 2, ", "UDS 3, "), c(nacc$dist2$p, nacc$dist3$p), " tests (",
                    apa_r(c(nacc$dist2$rbar, nacc$dist3$rbar)), ")"))
  rest <- rbind(a[, -(1:2)], b[, -(1:2)])
  d <- data.frame(first, rest, check.names = FALSE)
  names(d)[1] <- "Correlation (*ρ*)"
  names(d) <- sub(" \\(\\*T\\*\\)$", "", names(d))
  names(d)[names(d) == "Mean ISD"] <- "Mean ISD (*T*)"
  groups <- c(paste(a[["Tests (*p*)"]], "equally correlated tests"),
              rep("UDS batteries with NACC correlation matrices", 2))
  table_ms(d, widths = c(1.5, 0.8, 0.7, rep(0.58, 4), 0.78), align = c("l", rep("c", 7)),
           groups = groups,
           spanner = list(labels = c("", "ISD percentile (*T*-points)", ""), spans = c(3, 4, 1)))
}

ms_table5 <- function(t5 = sims$table5) {
  d <- data.frame(
    `Rule applied to the battery` = t5$rule,
    `Meeting rule (%)` = fmt(t5$pct, 1),
    `Variance term` = fmt(t5$var_term, 3),
    `Profile term` = ifelse(t5$prof_term < 5e-4, "0", fmt(t5$prof_term, 3)),
    `Expected *s*^2^` = fmt(t5$es2, 3),
    `Mean ISD (*T*)` = fmt(t5$isd_T),
    `Above 95th percentile (%)` = fmt(t5$above95, 1),
    `*d* for ISD` = ifelse(is.na(t5$d), "—", fmt(t5$d)),
    check.names = FALSE)
  table_ms(d, widths = c(1.75, 0.65, 0.7, 0.65, 0.72, 0.65, 0.75, 0.63), align = c("l", rep("c", 7)))
}

ms_table6 <- function(t6 = sims$table6) {
  d <- data.frame(
    Battery = c("Observed [@schretlen2003examining]", rownames(t6)),
    `Correlation of MD with mean *z*` = c(apa_r(schretlen$r_md_mean), apa_r(t6[, "r"])),
    `Mean MD` = c(fmt(schretlen$mean_md, 1), fmt(t6[, "mean"])),
    `SD of MD` = c(fmt(schretlen$sd_md, 1), fmt(t6[, "sd"])),
    `MD ≥ 3 (%)` = c(paste0(schretlen$ge3, collapse = "–"), fmt(t6[, "ge3"], 0)),
    `MD ≥ 4 (%)` = c(schretlen$ge4, fmt(t6[, "ge4"], 0)),
    check.names = FALSE)
  table_ms(d, widths = c(2.2, 1.0, 0.8, 0.8, 0.85, 0.85), align = c("l", rep("c", 5)),
           rule_above = 2)
}

ms_table7 <- function() {
  d <- data.frame(check.names = FALSE, stringsAsFactors = FALSE, rbind(
    c("How much is normal?", "Teaching case with CoV of .22 [@kiselica2024advances]", "Highly variable profile",
      paste0("Spread at the ", ord(kis$pct(.25)), " to ", ord(kis$pct(.45)), " percentile; level at the ",
             fmt(100 * pnorm(kis$comp), 1), "th percentile"), "1, 5"),
    c("How much is normal?", "MD ≥ 3 in 65% to 66% of healthy adults [@schretlen2003examining]",
      "Large spreads are common", "Center matches the idealized battery; excess upper tail needs skewed tests", "1, 2"),
    c("How much is normal?", paste0("Two-test memory ISD, SD/mean = ", fmt(fat$lm_ratio["normal"]), " [@fatima2026utility]"),
      "Not addressed", paste0("Matches the idealized value (", fmt(halfnormal_ratio, 3), ") in the cognitively normal group"), "1"),
    c("Which index?", "CoV outperforms ISD [@leese2026examining; @freilich2026dispersion]", "CoV removes a level confound",
      "The advantage is level; groups defined by the battery add more", "5, 12"),
    c("Is it reliable?", paste0(apa_r(compton_rel), " in NACC [@compton2026reliability]; ", apa_r(karr_rel[1]), " to ",
                                apa_r(karr_rel[2]), " on the NIH Toolbox [@karr2026nihtoolbox]"),
      "Measurement error", "About two thirds of normal dispersion is stable", "3"),
    c("Is it reliable?", "Higher reliability expected in healthy groups [@delbene2026cognitive]", "Restricted range",
      "Healthy groups should show the lowest reliability; .69 in MCI expected", "3, 9"),
    c("Is it reliable?", "Fully adjusted *T*-scores more reliable [@karr2026nihtoolbox]", "Not addressed", "Unexplained", "9, 11"),
    c("Separable from level?", "OTBM and ISD not independent [@delbene2026cognitive]", "Adjusting for the mean is problematic",
      "Uncorrelated on an idealized battery; a correlation signals asymmetry", "2"),
    c("Separable from level?", "MD–mean *r* = −.51 [@schretlen2003examining]", "Ceilings",
      "Heavy lower tails reproduce every signature; ceilings only the correlation", "2"),
    c("Separable from level?", "Rise then fall across severity [@reckess2014within; @grewal2023intraindividual]", "Floor effects",
      "Inverted U from test-specific floors", "7"),
    c("Separable from level?", paste0("Group *E*(*s*^2^) of ", paste(fmt(fat$observed), collapse = ", "), " [@fatima2026utility]"),
      "Dispersion marks impairment",
      "MCI and dementia groups differ in the variance term; the normal group's profile term is a normative offset", "4, 9"),
    c("Separable from level?", "No gain beyond composites or recall [@fatima2026utility; @marsault2026cognitive; @webber2022dispersion]",
      "Not addressed", "Expected when groups differ in mean profile", "6"),
    c("Testing and scoring", "Age, education, and race gradients with sample-referenced or partly adjusted scores [@watermeyer2020cognitive; @delbene2025social; @kiselica2024norms]",
      "Cognition or social determinants", "Unequal covariate effects left unadjusted", "11"),
    c("Testing and scoring", "Adjustment increased dispersion [@karr2026spanish]", "Not addressed",
      "Expected whenever covariates affect all tests", "11"),
    c("Testing and scoring", "Contaminated norms [@karstens2024mayo]", "Not addressed", "Unequal offsets add dispersion", "9"),
    c("Testing and scoring", "Scaled scores reduce variability [@delbene2026cognitive]", "Loss of granularity",
      "Rounding slightly raises dispersion; negligible", "8")))
  names(d) <- c("Question", "Published finding", "Reading offered", "Reading against the baseline", "Result(s)")
  table_ms(d[, -1], widths = c(2.15, 1.35, 2.3, 0.7), align = c("l", "l", "l", "c"), groups = d$Question)
}

ms_table8 <- function() {
  d <- data.frame(check.names = FALSE, stringsAsFactors = FALSE, rbind(
    c("Is this patient's ISD unusual?", "Use the exact percentile for the tests actually given, computed from their correlation matrix, rather than a fixed ISD or CoV cutoff", "Result 1; Table 4"),
    c("Is this patient's profile unusual?", "Report level and pattern alongside spread; where the correlation matrix is available, report *Q* or the abnormality of specific discrepancies", "Results 1, 2"),
    c("A test was omitted", "Refer the ISD of the remaining tests to their own exact distribution, without imputing", "Result 1"),
    c("CoV or ISD?", "Report the ISD together with the OTBM; do not use the CoV to remove a level confound or compare CoVs across metrics", "Results 2, 5"),
    c("Is low reliability disqualifying?", "No; it is expected even when most dispersion is stable. Interpret change in dispersion only with a reliable-change model built from the two-occasion covariance", "Result 3"),
    c("Is higher reliability reassuring?", "Not by itself, since stable normative offsets and unadjusted covariate effects raise reliability without cognitive content", "Results 9, 11"),
    c("Does dispersion add to mean performance?", "Survival after adjustment for the OTBM is expected; test whether dispersion adds to the best linear composite of the scores", "Results 4, 6"),
    c("Small or preclinical deficits", "Expect dispersion differences near zero, and plan sample sizes for an effect that grows with the square of the deficit", "Result 4"),
    c("Scores at floor or ceiling", "Interpret dispersion cautiously when several scores sit at a floor or ceiling, and report which tests do", "Result 7"),
    c("Normative sources", "Compute dispersion from one normative source where possible, and report sources and metrics when mixing", "Result 9"),
    c("Demographic adjustment", "Compare dispersion only across scores adjusted the same way; expect adjustment to raise dispersion and unadjusted scores to show demographic gradients", "Result 11"),
    c("Which tests and scores", "Report every test and score entering the index, and avoid counting one test several times unless that weighting is intended", "Result 10"),
    c("Comparing groups", "Define groups with information that does not enter the index; otherwise compute and report the dispersion difference the rule creates by itself", "Result 12")))
  names(d) <- c("Question", "Recommendation", "Basis")
  groups <- rep(c("Interpreting a patient's profile", "Choosing and evaluating an index", "Designing and reporting studies"),
                c(3, 4, 6))
  table_ms(d, widths = c(1.75, 3.85, 0.9), align = c("l", "l", "l"), groups = groups)
}
