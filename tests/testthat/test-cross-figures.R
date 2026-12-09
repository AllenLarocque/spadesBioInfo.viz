st <- projectPlotStyle()

asm <- function(sel = TRUE) {
  d <- expand.grid(amplicon = c("ampA", "ampB"), group = c("g2", "g1"), stringsAsFactors = FALSE)
  data.frame(engine = "icamp", metric = "drift", comparison = NA_character_, group = d$group,
             group2 = NA_character_, subset = "all", selected = sel, amplicon = d$amplicon,
             value = c(0.1, 0.2, 0.3, 0.4), lower = NA_real_, upper = NA_real_, p = NA_real_,
             n = c(10L, 12L, 10L, 12L), signal_fallback = FALSE,
             signal_ra_sig_adj = 0.5, signal_r_cumulative_ds = NA_real_,
             signal_p_cumulative_ds = NA_real_, stringsAsFactors = FALSE)
}
alphaT <- function() {
  set.seed(1)
  ids <- paste0("s", 1:8)
  d <- expand.grid(id = ids, amplicon = c("ampA", "ampB"), stringsAsFactors = FALSE)
  data.frame(id = d$id, group = ifelse(d$id %in% ids[1:4], "g1", "g2"), subset = "all", selected = TRUE,
             metric = "shannon", amplicon = d$amplicon, value = rnorm(16), hill_size = NA_real_,
             stringsAsFactors = FALSE)
}
corrT <- function()
  data.frame(subset = "all", metric = "shannon", amplicon_a = "ampA", amplicon_b = "ampB",
             scope = c("pooled", "within_group", "within_group"), group = c(NA, "g1", "g2"),
             rho = c(0.61234, NA, -0.2), n = c(8L, 4L, 4L),
             reason = c(NA, "fewer than 5 pairs", NA), stringsAsFactors = FALSE)
respT <- function(ident = FALSE, sel = TRUE) {
  data.frame(subset = "all", selected = sel, response = "r1", structure = "s1", term = c("t1", "t1", "t2", "t2"),
             amplicon = rep(c("ampA", "ampB"), 2), estimate = c(1, 1, 2, 3), conf_low = c(0, 0, 1, 2),
             conf_high = c(2, 2, 3, 4), p_value = 0.1, converged = TRUE, n_obs = 10L,
             numerically_identical = c(ident, ident, FALSE, FALSE), stringsAsFactors = FALSE)
}
commT <- function(sel = TRUE) {
  mk <- function(an, method, dist, term, stat, value, amp)
    data.frame(subset = "all", selected = sel, analysis = an, method = method, distance = dist,
               term_or_rank = term, statistic = stat, value = value, n = NA_integer_, amplicon = amp,
               stringsAsFactors = FALSE)
  da <- function(amp, term, hits, tested)
    rbind(mk("da_hits", "e/m/s/c/n", NA_character_, term, "hits", hits, amp),
          mk("da_hits", "e/m/s/c/n", NA_character_, term, "tested", tested, amp))
  rbind(mk("permanova", "pcoa", "bray", NA, "R2", 0.2, "ampA"),
        mk("permanova", "pcoa", "jaccard", NA, "R2", 0.25, "ampA"),
        mk("permanova", "pcoa", "bray", NA, "R2", 0.3, "ampB"),
        mk("rda", "rda", "hellinger", NA, "adj_r2", 0.1, "ampA"),
        mk("rda", "rda", "hellinger", NA, "r2", 0.9, "ampA"),
        da("ampA", "Genus", 0, 0), da("ampB", "Genus", 3, 20),
        da("ampB", "Family", 1, 9), da("ampA", "Order", 0, 5), da("ampB", "Order", 5, 5))
}

test_that("configured kept, gaps filled without reuse", {
  r <- resolveAmpliconColours(c("ampA", "ampB", "ampC"), c(ampB = "#E69F00", zzz = "#000000", ampC = NA), st)
  expect_named(r, c("ampA", "ampB", "ampC"))
  expect_equal(unname(r["ampB"]), "#E69F00")
  expect_false(anyDuplicated(r) > 0)
  expect_equal(unname(r["ampA"]), "#56B4E9")
})
test_that("inaccessible pair stops", {
  expect_error(resolveAmpliconColours(c("ampA", "ampB"), c(ampA = "#111111", ampB = "#121212"), st), "accessible")
})
test_that("exhausted palette stops", {
  expect_error(resolveAmpliconColours(paste0("a", 1:9), character(), st), "No colours left")
})
test_that("fallback colours without style$amplicons", {
  expect_equal(unname(ampliconColours(st, c("ampA", "ampB"))), st$qualitative[1:2])
  st2 <- st; st2$amplicons <- c(ampA = "#0072B2", ampB = "#D55E00")
  expect_equal(unname(ampliconColours(st2, c("ampB", "ampA"))), c("#D55E00", "#0072B2"))
})

test_that("figures build", {
  p <- plotAssemblyAcross(asm(), st, c(g1 = 1, g2 = 2))
  b <- ggplot2::ggplot_build(p)
  expect_equal(levels(p$data$x), c("g1", "g2"))
  txt <- ggplot2::layer_data(p, 2)$label
  expect_match(txt, "ampA/all: n=10, ra_sig_adj=0.5", fixed = TRUE)
  expect_match(txt, "ampB/all: n=12", fixed = TRUE)
  expect_s3_class(plotAssemblyAcross(asm(), st), "ggplot")
  a <- plotAlphaAcross(alphaT(), corrT(), st, NULL)
  expect_named(a$pairs, "ampA_vs_ampB")
  ggplot2::ggplot_build(a$pairs[[1]]); ggplot2::ggplot_build(a$means)
  ggplot2::ggplot_build(plotResponseEffectsAcross(respT(), st))
  cc <- plotCommunityAcross(commT(), st)
  ggplot2::ggplot_build(cc$r2); ggplot2::ggplot_build(cc$da)
})
test_that("NULL on no selected rows", {
  expect_null(plotAssemblyAcross(asm(FALSE), st))
  a <- alphaT(); a$selected <- FALSE
  expect_null(plotAlphaAcross(a, corrT(), st))
  expect_null(plotResponseEffectsAcross(respT(sel = FALSE), st))
  expect_null(plotCommunityAcross(commT(FALSE), st))
})
test_that("unselected subset not in plot data", {
  x <- rbind(asm(), transform(asm(), subset = "hidden", selected = FALSE))
  p <- plotAssemblyAcross(x, st)
  expect_false("hidden" %in% p$data$subset)
  expect_equal(nrow(ggplot2::layer_data(p, 1)), 4)
  r <- rbind(respT(), transform(respT(), subset = "hidden", selected = FALSE))
  expect_false("hidden" %in% plotResponseEffectsAcross(r, st)$data$subset)
})
test_that("identical responses appear once", {
  p <- plotResponseEffectsAcross(respT(ident = TRUE), st)
  expect_equal(sum(p$data$series == "identical"), 1)
  expect_equal(sum(p$data$term == "t1"), 1)
  expect_equal(sum(p$data$term == "t2"), 2)
  cols <- unique(ggplot2::layer_data(p, 2)$colour)
  expect_true(referenceLineColour(st) %in% cols)
})
test_that("scatter uses only finite pairs", {
  a <- alphaT(); a$value[1] <- NA
  p <- plotAlphaAcross(a, corrT(), st)$pairs[[1]]
  expect_equal(nrow(p$data), 7)
  expect_true(all(is.finite(p$data$value.a) & is.finite(p$data$value.b)))
})
test_that("rho annotation text equals corr values", {
  p <- plotAlphaAcross(alphaT(), corrT(), st)$pairs[[1]]
  lab <- ggplot2::layer_data(p, 2)$label
  expect_equal(lab, "pooled rho=0.61 (n=8)\ng1: fewer than 5 pairs (n=4)\ng2: rho=-0.2 (n=4)")
})
test_that("DA 0/0 distinct from blank; label colour follows fill", {
  da <- plotCommunityAcross(commT(), st)$da
  expect_setequal(ggplot2::layer_data(da, 2)$label, c("0/0", "3/20", "1/9", "0/5", "5/5"))
  tiles <- ggplot2::layer_data(da, 1)
  expect_equal(nrow(tiles), 5)   # ampA x Family has no tile
  lab <- ggplot2::layer_data(da, 2)
  col <- stats::setNames(lab$colour, lab$label)
  expect_equal(unname(col["0/0"]), "black")   # no fill (grey)
  expect_equal(unname(col["0/5"]), "white")   # darkest fill
  expect_equal(unname(col["5/5"]), "black")   # lightest fill
})
test_that("DA is rank x amplicon, faceted by method and subset", {
  da <- plotCommunityAcross(commT(), st)$da
  expect_equal(c(rlang::as_label(da$mapping$x), rlang::as_label(da$mapping$y)), c("term_or_rank", "amplicon"))
  expect_setequal(names(da$facet$params$rows), "method")
})
test_that("r2 bars: two distances sharing a method both show; RDA uses adj_r2", {
  r2 <- plotCommunityAcross(commT(), st)$r2
  ld <- ggplot2::layer_data(r2, 1)
  expect_equal(nrow(ld), 4)
  expect_equal(nrow(unique(ld[c("xmin", "xmax")])), 4)
  expect_equal(length(unique(round(ld$x))), 3)
  expect_false(0.9 %in% ld$y)
  expect_true(0.1 %in% ld$y)
})
test_that("assembly between-group rows get their own x, after within-group levels", {
  x <- rbind(asm(), transform(asm()[1:2, ], group = "g1", group2 = "g2", comparison = "between"))
  p <- plotAssemblyAcross(x, st, c(g2 = 1, g1 = 2))
  expect_equal(levels(p$data$x), c("g2", "g1", "g1 vs g2"))
  ld <- ggplot2::layer_data(p, 1)
  expect_equal(sort(unique(round(ld$x))), 1:3)
})
test_that("means are mean +/- 1 SE; groups follow groupColours order", {
  a <- alphaT()
  p <- plotAlphaAcross(a, corrT(), st, c(g2 = "#000000", g1 = "#E69F00"))$means
  expect_equal(levels(p$data$group), c("g2", "g1"))
  ld <- ggplot2::layer_data(p, 1)
  v <- a$value[a$amplicon == "ampA" & a$group == "g1"]
  r <- ld[abs(ld$y - mean(v)) < 1e-9, ]
  expect_equal(r$ymin, mean(v) - sd(v) / sqrt(length(v)))
  expect_equal(r$ymax, mean(v) + sd(v) / sqrt(length(v)))
})
test_that("subset-pair scatter from unselected subsets, with the pair's rho", {
  a <- alphaT()
  pr <- a[a$amplicon == "ampA", ]; pr$subset <- "x:y"; pr$selected <- FALSE
  pb <- a[a$amplicon == "ampB", ]; pb$subset <- "z"; pb$selected <- FALSE
  pb$value[1] <- NA
  al <- rbind(a, pr, pb)
  cr <- rbind(corrT(), data.frame(subset = "ampA:x:y|ampB:z", metric = "shannon", amplicon_a = "ampA",
                                  amplicon_b = "ampB", scope = "pooled", group = NA_character_,
                                  rho = 0.9, n = 7L, reason = NA_character_))
  p <- plotAlphaAcross(al, cr, st)$pairs[[1]]
  expect_true("ampA:x:y|ampB:z" %in% p$data$subset)
  expect_equal(sum(p$data$subset == "ampA:x:y|ampB:z"), 7)
  expect_true("pooled rho=0.9 (n=7)" %in% ggplot2::layer_data(p, 2)$label)
  expect_true(!is.null(p$facet$params$rows))
  al$selected <- FALSE
  ld <- plotAlphaAcross(al, cr, st)
  expect_null(ld$means)
  expect_length(ld$pairs, 1)
  expect_null(plotAlphaAcross(al, corrT(), st))
})
test_that("assembly facets by subset when several are selected", {
  f <- asm(); f$engine <- "fava"; f$group <- "g1"; f <- f[f$amplicon == "ampA", ]
  x <- rbind(f, transform(f, subset = "other", value = f$value + 1))
  p <- plotAssemblyAcross(x, st)
  ld <- ggplot2::layer_data(p, 1)
  expect_equal(length(unique(ld$PANEL)), 2)
  ic <- asm(); ic$n <- NA_integer_; ic$signal_ra_sig_adj <- NA_real_
  expect_false(grepl("n=|ra_sig", ggplot2::layer_data(plotAssemblyAcross(ic, st), 2)$label))
})
