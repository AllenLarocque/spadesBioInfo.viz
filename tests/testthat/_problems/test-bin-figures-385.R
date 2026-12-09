# Extracted from test-bin-figures.R:385

# prequel ----------------------------------------------------------------------
.heatValues <- function(nRow = 6, panels = c("P1", "P2", "P3")) {
  set.seed(3)
  g <- expand.grid(row = paste0("r", seq_len(nRow)), column = c("c1", "c2", "c3"),
                   panel = panels, stringsAsFactors = FALSE)
  g$column <- factor(g$column, levels = c("c3", "c1", "c2"))
  g$panel <- factor(g$panel, levels = panels)
  g$value <- stats::runif(nrow(g), -0.04, 0.03)
  g$value[1] <- 0.04
  g$marked <- seq_len(nrow(g)) %% 5 == 0
  g
}
.builtQuiet <- function(p) suppressMessages(ggplot2::ggplot_build(p))
.circleInputs <- function(nRing = 2, n = 8) {
  set.seed(5)
  tr <- ape::ladderize(ape::rtree(n))
  tips <- tr$tip.label
  rings <- paste0("ring", seq_len(nRing))
  changes <- expand.grid(tip = tips, ring = rings, stringsAsFactors = FALSE)
  changes$ring <- factor(changes$ring, levels = rev(rings))
  changes$value <- stats::runif(nrow(changes), -0.01, 0.01)
  changes$marked <- seq_len(nrow(changes)) %% 3 == 0
  list(tree = tr,
       tiles = data.frame(tip = tips, class = rep(c("a", "b", "c", NA), length.out = n)),
       bars = data.frame(tip = tips, value = seq_len(n) / n),
       stacks = expand.grid(tip = tips, part = c("p", "q", "r"), stringsAsFactors = FALSE) |>
         transform(value = 1 / 3),
       changes = changes)
}
.circle <- function(x, ...) plotBinCircle(x$tree, x$tiles, x$bars, x$stacks, x$changes, ...)
.probeExtents <- function(built, zeroX, probeY, tol = 1e-9) {
  out <- list()
  for (ld in built$data) {
    if (!all(c("xmin", "xmax", "ymin", "ymax") %in% names(ld))) next
    for (k in seq_along(zeroX)) for (j in seq_along(probeY)) {
      hit <- ld[abs((ld$ymin + ld$ymax) / 2 - probeY[j]) < tol &
                (abs(ld$xmin - zeroX[k]) < tol | abs(ld$xmax - zeroX[k]) < tol), , drop = FALSE]
      if (nrow(hit))
        out[[length(out) + 1]] <- data.frame(ring = k, probe = j, zero = zeroX[k],
          xmin = hit$xmin[1], xmax = hit$xmax[1], extent = hit$xmax[1] - hit$xmin[1],
          fill = hit$fill[1])
    }
  }
  do.call(rbind, out)
}
.tipY <- function(p) {
  d <- p$data[p$data$isTip, c("label", "y")]
  stats::setNames(d$y, d$label)
}
.changeLayer <- function(p, b) {
  i <- which(vapply(p$layers, function(l) identical(l$name, "binChanges"), logical(1)))
  b$data[[i]]
}

# test -------------------------------------------------------------------------
skip_if_not_installed("ggtree")
x <- .circleInputs(nRing = 2)
x$changes$value[1] <- 0
x$changes$marked[1] <- TRUE
p <- .circle(x)
b <- .builtQuiet(p)
dv <- divergingPalette(projectPlotStyle(), 7)
cl <- .changeLayer(p, b)
expect_equal(cl$fill[1], "grey50")
i <- which(vapply(p$layers, function(l) identical(l$name, "binMarks"), logical(1)))
expect_equal(b$data[[i]]$fill[1], "grey50")
