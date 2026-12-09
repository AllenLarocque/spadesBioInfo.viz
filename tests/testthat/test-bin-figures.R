# Bin heatmap and circular bin tree, on synthetic inputs.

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

test_that("heatmap builds and dots sit on marked tiles", {
  v <- .heatValues()
  p <- plotBinHeatmap(v)
  b <- .builtQuiet(p)
  pts <- b$data[[which(vapply(p$layers, function(l) inherits(l$geom, "GeomPoint"), logical(1)))]]
  tiles <- b$data[[which(vapply(p$layers, function(l) inherits(l$geom, "GeomTile"), logical(1)))]]
  key <- function(d) sort(paste(d$x, d$y, d$PANEL))
  expect_equal(nrow(tiles), nrow(v))
  expect_equal(key(pts), key(tiles[v$marked, ]))
  # and from the inputs: x = column level, y = row from the top, PANEL = panel level
  rows <- unique(v$row)
  exp <- data.frame(x = as.integer(v$column), y = length(rows) + 1 - match(v$row, rows),
                    PANEL = as.integer(v$panel))[v$marked, ]
  expect_equal(key(pts), key(exp))
})

test_that("heatmap row order follows rowOrder", {
  v <- .heatValues()
  ord <- c("r4", "r2", "r6", "r1", "r3", "r5")
  b <- .builtQuiet(plotBinHeatmap(v, rowOrder = ord))
  expect_equal(b$layout$panel_scales_y[[1]]$get_limits(), rev(ord))
  # without rowOrder: first appearance, top to bottom
  b2 <- .builtQuiet(plotBinHeatmap(v[order(v$row, decreasing = TRUE), ]))
  expect_equal(b2$layout$panel_scales_y[[1]]$get_limits(), paste0("r", 1:6))
})

test_that("heatmap row labels are drawn for 60 rows or fewer", {
  v <- .heatValues()
  lab <- stats::setNames(paste0("bin ", 1:6), paste0("r", 1:6))
  b <- .builtQuiet(plotBinHeatmap(v, rowLabels = lab))
  expect_equal(b$layout$panel_params[[1]]$y$get_labels(), rev(unname(lab)))
  big <- .heatValues(nRow = 61, panels = "P1")
  b2 <- .builtQuiet(plotBinHeatmap(big))
  expect_true(all(b2$layout$panel_params[[1]]$y$get_labels() == ""))
})

test_that("heatmap legend labels are untransformed", {
  b <- .builtQuiet(plotBinHeatmap(.heatValues()))
  sc <- b$plot$scales$get_scales("fill")
  br <- sc$get_breaks()
  lab <- sc$get_labels()
  hit <- which(abs(br - .signedSqrt(0.01)) < 1e-12)
  expect_length(hit, 1)
  expect_equal(lab[hit], "0.01")
  expect_equal(lab[which(abs(br) < 1e-12)], "0")
  expect_equal(sc$get_limits(), c(-1, 1) * .signedSqrt(0.04))
})

test_that("heatmap caption names the transform", {
  p <- plotBinHeatmap(.heatValues(), caption = "Change against the reference.")
  expect_match(p$labels$caption, "^Change against the reference\\.")
  expect_match(p$labels$caption, "signed\\s+square\\s+root")
  expect_match(plotBinHeatmap(.heatValues())$labels$caption, "signed\\s+square\\s+root")
})

test_that("heatmap one panel", {
  v <- .heatValues(panels = "only")
  b <- .builtQuiet(plotBinHeatmap(v))
  expect_equal(nrow(b$layout$layout), 1)
  expect_identical(attr(plotBinHeatmap(v), "saveSize")[1], 8)
})

test_that("heatmap saveSize grows with rows and caps at 40", {
  s6 <- attr(plotBinHeatmap(.heatValues()), "saveSize")
  expect_equal(s6, c(max(8, 3 + 0.35 * 9), max(8, 2.5 + 0.14 * 6)))
  s100 <- attr(plotBinHeatmap(.heatValues(nRow = 100)), "saveSize")
  expect_equal(s100[2], 2.5 + 0.14 * 100)
  s300 <- attr(plotBinHeatmap(.heatValues(nRow = 300)), "saveSize")
  expect_equal(s300[2], 40)
})

test_that("heatmap dots are visible on dark tiles: filled black with a white outline", {
  p <- plotBinHeatmap(.heatValues())
  i <- which(vapply(p$layers, function(l) inherits(l$geom, "GeomPoint"), logical(1)))
  pts <- .builtQuiet(p)$data[[i]]
  expect_true(all(pts$shape == 21))
  expect_true(all(pts$fill == "black"))
  expect_true(all(pts$colour == "white"))
})

test_that("heatmap legend title follows fillTitle; guides() still overrides it", {
  ttl <- function(p) .builtQuiet(p)$plot$scales$get_scales("fill")$name
  expect_equal(ttl(plotBinHeatmap(.heatValues())), "value")
  expect_equal(ttl(plotBinHeatmap(.heatValues(), fillTitle = "Change")), "Change")
  p <- plotBinHeatmap(.heatValues()) +
    ggplot2::guides(fill = ggplot2::guide_colourbar(title = "Other"))
  expect_equal(attr(p, "saveSize"), attr(plotBinHeatmap(.heatValues()), "saveSize"))
  txt <- function(g) if (inherits(g, "text") || inherits(g, "titleGrob")) c(g$label, unlist(lapply(g$children, txt)))
                     else c(unlist(lapply(g$grobs, txt)), unlist(lapply(g$children, txt)))
  labs <- unlist(txt(suppressMessages(ggplot2::ggplotGrob(p))))
  expect_true("Other" %in% labs)
  expect_false("value" %in% labs)
})

test_that("heatmap stops on duplicate tiles and duplicate rowOrder", {
  v <- .heatValues()
  expect_error(plotBinHeatmap(rbind(v, v[1, ])), "duplicate (row, column, panel)", fixed = TRUE)
  expect_error(plotBinHeatmap(v, rowOrder = c(paste0("r", 1:6), "r1")), "duplicates", fixed = TRUE)
})

test_that("heatmap keeps an empty column level and an empty panel level", {
  v <- .heatValues()
  v$column <- factor(as.character(v$column), levels = c("c3", "c1", "c2", "c4"))
  v$panel <- factor(as.character(v$panel), levels = c("P1", "P2", "P3", "P4"))
  b <- .builtQuiet(plotBinHeatmap(v))
  expect_equal(b$layout$panel_scales_x[[1]]$get_limits(), c("c3", "c1", "c2", "c4"))
  expect_equal(as.character(b$layout$layout$panel), c("P1", "P2", "P3", "P4"))
})

test_that("heatmap with all-zero values builds", {
  v <- .heatValues(); v$value <- 0
  expect_no_error(.builtQuiet(plotBinHeatmap(v)))
})

# ---- circle ----------------------------------------------------------------------------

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

# Probe extents: rect rows whose centre y is a probe tip's y and which touch a ring's zero line.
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

test_that("circle tip order is the ladderized edge order", {
  skip_if_not_installed("ggtree")
  x <- .circleInputs()
  p <- .circle(x)
  b <- .builtQuiet(p)
  d <- as.data.frame(b$plot$data)
  d <- d[d$isTip, ]
  tr <- x$tree
  expect_equal(d$label[order(d$y)], tr$tip.label[tr$edge[tr$edge[, 2] <= ape::Ntip(tr), 2]])
})

test_that("circle builds with 1, 2 and 5 change rings", {
  skip_if_not_installed("ggtree")
  for (k in c(1, 2, 5)) {
    x <- .circleInputs(nRing = k)
    p <- .circle(x)
    expect_no_error(b <- .builtQuiet(p))
    expect_length(attr(p, "ringZero"), k)
    expect_equal(names(attr(p, "ringZero")), levels(x$changes$ring))
    expect_equal(attr(p, "saveSize"), rep(min(40, 8 + 0.6 * (3 + k)), 2))
    expect_equal(nrow(.changeLayer(p, b)), nrow(x$changes))
  }
  expect_equal(attr(.circle(.circleInputs(nRing = 60)), "saveSize"), c(40, 40))
})

test_that("equal absolute values give equal lengths across rings", {
  skip_if_not_installed("ggtree")
  x <- .circleInputs(nRing = 2, n = 60)
  tips <- x$tree$tip.label
  ch <- x$changes
  ch$ring <- factor(as.character(ch$ring), levels = c("ring1", "ring2"))
  set.seed(9)
  a <- ch$ring == "ring1"; bb <- ch$ring == "ring2"
  ch$value[a] <- stats::runif(sum(a), -0.08, 0.02)
  ch$value[bb] <- stats::runif(sum(bb), -0.001, 0.001)
  probe <- tips[c(5, 6)]
  ch$value[ch$tip == probe[1]] <- 0.0005
  ch$value[ch$tip == probe[2]] <- -0.0005
  x$changes <- ch
  p <- .circle(x)
  b <- .builtQuiet(p)
  zero <- attr(p, "ringZero")
  ex <- .probeExtents(b, zero, .tipY(p)[probe])
  expect_equal(nrow(ex), 4)
  pos <- ex[ex$probe == 1, ]; neg <- ex[ex$probe == 2, ]
  expect_lt(abs(diff(pos$extent)), 1e-8)
  expect_lt(abs(diff(neg$extent)), 1e-8)
  expect_lt(abs(pos$extent[1] - neg$extent[1]), 1e-8)
  expect_gt(pos$extent[1], 0)
  # positives outward from the zero line, negatives inward
  expect_true(all(abs(pos$xmin - pos$zero) < 1e-12) && all(pos$xmax > pos$zero))
  expect_true(all(abs(neg$xmax - neg$zero) < 1e-12) && all(neg$xmin < neg$zero))
  # equal values get equal fill, across rings
  expect_length(unique(pos$fill), 1)
  expect_length(unique(neg$fill), 1)
  expect_false(pos$fill[1] == neg$fill[1])

  # an all-negative ring and an all-zero ring
  ch$value[a] <- -abs(ch$value[a]) - 1e-4
  ch$value[bb] <- 0
  x$changes <- ch
  expect_no_error(.builtQuiet(.circle(x)))
  x$changes$value <- 0
  expect_no_error(.builtQuiet(.circle(x)))
})

test_that("outline follows marked", {
  skip_if_not_installed("ggtree")
  x <- .circleInputs(nRing = 3)
  p <- .circle(x)
  b <- .builtQuiet(p)
  cl <- .changeLayer(p, b)
  expect_equal(!is.na(cl$colour) & cl$colour == "grey10", x$changes$marked)
  expect_true(all(cl$linewidth[x$changes$marked] == 0.4))
})

test_that("direction colours are mid-luminance and marked bars keep theirs", {
  skip_if_not_installed("ggtree")
  x <- .circleInputs(nRing = 3)
  x$changes$value[1:2] <- c(-0.003, 0.004)
  x$changes$marked[1:2] <- TRUE
  p <- .circle(x)
  b <- .builtQuiet(p)
  dv <- divergingPalette(projectPlotStyle(), 7)
  cl <- .changeLayer(p, b)
  expect_equal(cl$fill, ifelse(x$changes$value < 0, dv[2], dv[6]))
  i <- which(vapply(p$layers, function(l) identical(l$name, "binMarks"), logical(1)))
  mk <- b$data[[i]]
  m <- x$changes[x$changes$marked, ]
  expect_equal(nrow(mk), nrow(m))
  expect_equal(mk$fill, ifelse(m$value < 0, dv[2], dv[6]))
  expect_true(all(mk$colour == "grey10"))
  # the dot sits past the bar end, outside the bar: beyond xmax for increases, inside xmin for
  # decreases; a bar at the full domain reaches the ring edge, where the dot sits on its end
  bars <- cl[x$changes$marked, ]
  full <- abs(abs(m$value) - max(abs(x$changes$value))) < 1e-12
  past <- ifelse(m$value < 0, mk$x < bars$xmin, mk$x > bars$xmax)
  onEnd <- ifelse(m$value < 0, abs(mk$x - bars$xmin), abs(mk$x - bars$xmax)) < 1e-9
  expect_true(all(ifelse(full, onEnd, past)))
  expect_true(all(abs(mk$y - (bars$ymin + bars$ymax) / 2) < 1e-9))
})

test_that("zero lines are lighter than the bars", {
  skip_if_not_installed("ggtree")
  p <- .circle(.circleInputs())
  b <- .builtQuiet(p)
  i <- which(vapply(p$layers, function(l) identical(l$name, "binZeroLines"), logical(1)))
  expect_true(all(b$data[[i]]$linewidth < 0.4))
  expect_true(all(b$data[[i]]$alpha < 1))
})

test_that("NA class is grey70 and labelled naLabel", {
  skip_if_not_installed("ggtree")
  x <- .circleInputs()
  p <- .circle(x, naLabel = "None")
  b <- .builtQuiet(p)
  i <- which(vapply(p$layers, function(l) identical(l$name, "binTiles"), logical(1)))
  tl <- b$data[[i]]
  y <- .tipY(p)
  naTips <- x$tiles$tip[is.na(x$tiles$class)]
  expect_true(all(tl$fill[match(y[naTips], tl$y)] == "grey70"))
  expect_false(any(tl$fill[!tl$y %in% y[naTips]] == "grey70"))
  labs <- unlist(lapply(b$plot$scales$scales, function(s)
    if (any(grepl("^fill", s$aesthetics))) s$get_labels() else NULL))
  expect_true("None" %in% labs)
  # default label
  b2 <- .builtQuiet(.circle(x))
  labs2 <- unlist(lapply(b2$plot$scales$scales, function(s)
    if (any(grepl("^fill", s$aesthetics))) s$get_labels() else NULL))
  expect_true("Other / no majority" %in% labs2)
})

test_that("qualitative colours used pass the palette check", {
  skip_if_not_installed("ggtree")
  x <- .circleInputs()
  x$tiles$class <- rep(letters[1:7], length.out = 8)
  x$tiles$class[8] <- NA
  p <- .circle(x)
  b <- .builtQuiet(p)
  fills <- function(name) {
    i <- which(vapply(p$layers, function(l) identical(l$name, name), logical(1)))
    unique(b$data[[i]]$fill)
  }
  tileCols <- setdiff(fills("binTiles"), "grey70")
  expect_length(tileCols, 7)
  expect_no_error(assertPaletteAccessible(tileCols, "qualitative"))
  expect_no_error(assertPaletteAccessible(fills("binStacks"), "qualitative"))
})

test_that("circle input guards: duplicate tips, empty changes", {
  skip_if_not_installed("ggtree")
  x <- .circleInputs()
  y <- x; y$tiles <- rbind(y$tiles, y$tiles[1, ])
  expect_error(.circle(y), "`tiles` has duplicate tips", fixed = TRUE)
  y <- x; y$bars <- rbind(y$bars, y$bars[1, ])
  expect_error(.circle(y), "`bars` has duplicate tips", fixed = TRUE)
  y <- x; y$changes <- y$changes[0, ]
  expect_error(.circle(y), "`changes` has no rows", fixed = TRUE)
})

test_that("circle keeps an empty ring level and an all-NA ring", {
  skip_if_not_installed("ggtree")
  x <- .circleInputs(nRing = 2)
  x$changes$ring <- factor(as.character(x$changes$ring), levels = c("ring2", "ring1", "ring3"))
  expect_equal(names(attr(.circle(x), "ringZero")), c("ring2", "ring1", "ring3"))
  x$changes$value[x$changes$ring == "ring1"] <- NA
  p <- .circle(x)
  expect_no_error(.builtQuiet(p))
  expect_length(attr(p, "ringZero"), 3)
})

test_that("values ring is darker than the NA class grey", {
  skip_if_not_installed("ggtree")
  p <- .circle(.circleInputs())
  b <- .builtQuiet(p)
  i <- which(vapply(p$layers, function(l) identical(l$name, "binBars"), logical(1)))
  expect_true(all(b$data[[i]]$fill == "grey35"))
})

test_that("a marked dot stays inside its ring at the full domain", {
  skip_if_not_installed("ggtree")
  x <- .circleInputs(nRing = 2)
  x$changes$value[1:2] <- c(0.05, -0.05)   # the domain maximum, both directions
  x$changes$marked[1:2] <- TRUE
  p <- .circle(x)
  b <- .builtQuiet(p)
  i <- which(vapply(p$layers, function(l) identical(l$name, "binMarks"), logical(1)))
  mk <- b$data[[i]]
  zero <- attr(p, "ringZero")
  halfW <- unname(diff(zero)[1]) / (2 + 0.03 / 0.08)   # ring pitch = 2 * halfW + gap, gap = 0.375 halfW
  m <- x$changes[x$changes$marked, ]
  z <- unname(zero[as.character(m$ring)])
  expect_true(all(mk$x <= z + halfW + 1e-9 & mk$x >= z - halfW - 1e-9))
})

test_that("a zero change gets no direction colour", {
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
  # the legend names only the two directions
  sc <- Filter(function(s) identical(s$name, "Change"), b$plot$scales$scales)[[1]]
  expect_equal(sc$get_labels(), c("decrease", "increase"))
})

test_that("tip labels follow tipLabels and the 60-tip limit", {
  skip_if_not_installed("ggtree")
  hasLabels <- function(p) any(vapply(p$layers, function(l) identical(l$name, "binTipLabels"), logical(1)))
  x <- .circleInputs()
  expect_true(hasLabels(.circle(x)))
  expect_false(hasLabels(.circle(x, tipLabels = FALSE)))
  expect_false(hasLabels(.circle(.circleInputs(n = 61))))
})

test_that("circle caption names the transform", {
  skip_if_not_installed("ggtree")
  p <- .circle(.circleInputs(), caption = "Bins.")
  expect_match(p$labels$caption, "^Bins\\.")
  expect_match(p$labels$caption, "signed\\s+square\\s+root")
  x <- .circleInputs()
  x$changes$value[1] <- -0.0612
  cap <- gsub("\\s+", " ", .circle(x)$labels$caption)
  expect_match(cap, "ring edge is \u00b10.061, half-way is \u00b10.015", fixed = TRUE)
  expect_no_match(cap, "legend shows", fixed = TRUE)
})

test_that("missing packages give the clear error", {
  testthat::local_mocked_bindings(.hasCirclePkgs = function() FALSE,
                                  .package = "spadesBioInfo.viz")
  expect_error(plotBinCircle(NULL, NULL, NULL, NULL, NULL),
               "plotBinCircle needs the packages ggtree and ggnewscale", fixed = TRUE)
})
