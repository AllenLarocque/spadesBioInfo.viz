mkTests <- function(p0 = FALSE) {
  keys <- paste0("t", 1:4)
  mk <- function(setting, p, minp)
    data.frame(key = keys, setting = setting, scale = c("community", "community", "bin", "bin"),
               p = p, min_p = minp, stringsAsFactors = FALSE)
  rbind(mk("bootstrap", c(0.001, 0.2, 0.01, 0.5), NA_real_),
        mk("perm_pairwise_strata", c(if (p0) 0 else 0.002, 0.3, 0.02, NA), 0.001),
        mk("perm_global_none", c(0.01, 0.4, 0.04, 0.6), 0.0001))
}
bootFloor <- 2 / (200^2 + 1)

test_that("plotTestMethodComparison returns a ggplot with finite coordinates when p = 0", {
  g <- plotTestMethodComparison(mkTests(p0 = TRUE), bootFloor)
  expect_s3_class(g, "ggplot")
  b <- ggplot2::ggplot_build(g)
  d <- b$data[[which(vapply(g$layers, function(l) inherits(l$geom, "GeomPoint"), NA))]]
  expect_true(all(is.finite(d$x)) && all(is.finite(d$y)))
  expect_equal(nrow(d), 7)   # NA-p row left out; reference setting is not a facet
  expect_setequal(unique(g$data$setting), c("perm_pairwise_strata", "perm_global_none"))
})

test_that("plotTestMethodComparison floors the reference at bootFloor and errors on a missing reference", {
  tt <- mkTests(); tt$p[tt$setting == "bootstrap"][1] <- 0
  d <- plotTestMethodComparison(tt, bootFloor)$data
  expect_equal(max(d$x), -log10(bootFloor))
  expect_error(plotTestMethodComparison(tt, bootFloor, reference = "nope"), "reference")
})

test_that("plotTestMethodComparison stops when a tested non-reference row lacks min_p", {
  tt <- mkTests(); tt$min_p[tt$setting == "perm_global_none"][1] <- NA
  expect_error(plotTestMethodComparison(tt, bootFloor), "min_p")
})

test_that("plotTestMethodComparison draws one floor line per setting, at its smallest min_p", {
  tt <- mkTests()
  # min_p varies per row (ties at the maximum raise it): several values per setting
  tt$min_p[tt$setting == "perm_pairwise_strata"] <- c(0.001, 0.002, 0.004, 0.003)
  tt$min_p[tt$setting == "perm_global_none"] <- c(0.0002, 0.0001, 0.0003, 0.0004)
  g <- plotTestMethodComparison(tt, bootFloor)
  hl <- Filter(function(l) inherits(l$geom, "GeomHline") && is.data.frame(l$data) &&
                 "setting" %in% names(l$data), g$layers)
  expect_length(hl, 1)
  fl <- hl[[1]]$data
  expect_identical(nrow(fl), 2L)
  expect_false(anyDuplicated(fl$setting) > 0)
  expect_equal(fl$y[match(c("perm_pairwise_strata", "perm_global_none"), fl$setting)],
               -log10(c(0.001, 0.0001)))
  b <- ggplot2::ggplot_build(g)
  i <- which(vapply(g$layers, function(l) identical(l, hl[[1]]), NA))
  expect_true(all(table(b$data[[i]]$PANEL) == 1L))
})

test_that("plotTestMethodComparison colours come from the style and are accessible", {
  g <- plotTestMethodComparison(mkTests(), bootFloor)
  cols <- ggplot2::ggplot_build(g)$plot$scales$get_scales("colour")$palette(2)
  expect_true(all(cols %in% projectPlotStyle()$qualitative))
  expect_true(assertPaletteAccessible(unname(cols)))
})

mkGroups <- function() {
  gr <- factor(c("a", "b", "c"), levels = c("c", "b", "a"))
  gv <- expand.grid(group = gr, process = c("p1", "p2"))
  gv$importance <- c(.2, .3, .5, .6, .4, .2); gv$ci_lower <- gv$importance - .1
  gv$ci_upper <- gv$importance + .1
  gv
}
mkUnits <- function() {
  u <- data.frame(group = rep(c("a", "b", "c"), 3), unit = c("u1", "u2", "u3", "u4", "u5", "u6", "u7", "u8", "u9"),
                  blk = c("s1", "s1", "s1", "s2", "s2", "s2", "s3", "s3", "s3"))
  u <- u[-9, ]   # s3 has only a and b: not balanced
  u <- merge(u, data.frame(process = c("p1", "p2")))
  u$importance <- seq_len(nrow(u)) / 40
  u
}

test_that("plotGroupUnitValues returns a ggplot; group order follows the factor levels", {
  g <- plotGroupUnitValues(mkGroups(), mkUnits(), style = projectPlotStyle())
  expect_s3_class(g, "ggplot")
  expect_equal(levels(g$layers[[length(g$layers)]]$data$group), c("c", "b", "a"))
  b <- ggplot2::ggplot_build(g)
  expect_true(all(is.finite(unlist(lapply(b$data, function(d) d$y[!is.na(d$y)])))))
})

test_that("pairedBy draws lines for balanced strata only", {
  g <- plotGroupUnitValues(mkGroups(), mkUnits(), pairedBy = "blk", style = projectPlotStyle())
  lines <- Filter(function(l) inherits(l$geom, "GeomLine") || inherits(l$geom, "GeomPath"), g$layers)
  expect_length(lines, 1)
  ld <- lines[[1]]$data
  expect_setequal(unique(as.character(ld$blk)), c("s1", "s2"))
  expect_false("s3" %in% ld$blk)
  expect_true(all(c("a", "b", "c") %in% as.character(ld$group)))
  expect_s3_class(plotGroupUnitValues(mkGroups(), mkUnits(), caption = "x", style = projectPlotStyle()), "ggplot")
})

test_that("pairedBy lines are split per process: a stratum balanced in one process only", {
  u <- mkUnits()
  # s3 gains c in p1 only: balanced in p1, still unbalanced in p2
  u <- rbind(u, data.frame(group = "c", unit = "u9", blk = "s3", process = "p1", importance = 0.9))
  g <- plotGroupUnitValues(mkGroups(), u, pairedBy = "blk", style = projectPlotStyle())
  i <- which(vapply(g$layers, function(l) inherits(l$geom, "GeomLine"), logical(1)))
  ld <- g$layers[[i]]$data
  expect_setequal(unique(ld$blk[ld$process == "p1"]), c("s1", "s2", "s3"))
  expect_setequal(unique(ld$blk[ld$process == "p2"]), c("s1", "s2"))
  # drawn in its own facet: one line per (stratum, process), three points each
  b <- ggplot2::ggplot_build(g)$data[[i]]
  expect_equal(nrow(unique(b[, c("PANEL", "group")])), 5)
  expect_true(all(table(paste(b$PANEL, b$group)) == 3L))
})

test_that("group colours come from the style and pass the accessibility check", {
  st <- projectPlotStyle(c(a = "#E69F00", b = "#56B4E9", c = "#009E73"))
  g <- plotGroupUnitValues(mkGroups(), mkUnits(), style = st)
  cols <- g$scales$get_scales("colour")$palette(3)
  expect_true(all(unname(cols) %in% unname(st$groupColours)))
  expect_true(assertPaletteAccessible(unname(cols)))
})

test_that("plotPermNull draws a histogram per facet with the first draw marked", {
  set.seed(1)
  dr <- do.call(rbind, lapply(c("perm_global_none", "perm_pairwise_strata"), function(s)
    data.frame(setting = s, process = rep(c("p1", "p2"), each = 20), group = "a", group2 = "b",
               stat = c(0.9, rnorm(19), 0.9, rnorm(19)), stringsAsFactors = FALSE)))
  g <- plotPermNull(dr, projectPlotStyle())
  expect_s3_class(g, "ggplot")
  b <- ggplot2::ggplot_build(g)
  expect_length(unique(b$layout$layout$PANEL), 4)
  vl <- Filter(function(l) inherits(l$geom, "GeomVline"), g$layers)
  expect_length(vl, 1)
  expect_equal(nrow(vl[[1]]$data), 4)
  expect_true(all(vl[[1]]$data$stat == 0.9))
  expect_true(all(is.finite(b$data[[1]]$y)))
})
