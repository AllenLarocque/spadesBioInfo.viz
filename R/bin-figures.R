# Bin figures: a rows x columns heatmap with column panels, and a circular tree with rings keyed
# by tip label. Column names are the only contract; no study or method names live here. Colours
# come from `style` (diverging and qualitative palettes, reference line) plus fixed greys: grey70
# for missing classes, grey35 for the values ring, grey50 for a zero change, grey10 outlines for
# marked items, black-and-white heatmap dots.

# sign(x) * sqrt(|x|): spreads small values apart while keeping the sign.
.signedSqrt <- function(x) sign(x) * sqrt(abs(x))

.transformSentence <- paste(
  "Colour uses the signed square root, sign(x) * sqrt(|x|), so small values stay",
  "visible; the legend shows untransformed values.")

# Untransformed legend breaks for a symmetric domain [-m, m]: 0, about m/4 and m, each rounded
# down to one significant digit so it stays inside the limits.
.signedBreaks <- function(m) {
  if (!is.finite(m) || m <= 0) return(0)
  down <- function(x) { e <- 10^floor(log10(x)); floor(x / e + 1e-9) * e }
  b <- unique(c(down(m / 4), down(m)))
  sort(c(-b, 0, b))
}

.breakLabels <- function(b)
  vapply(b, function(v) format(v, scientific = FALSE, drop0trailing = TRUE, trim = TRUE), character(1))

# Factor levels as given (empty levels kept, so an all-missing column or ring is drawn empty), else
# order of first appearance.
.levelsInOrder <- function(x) if (is.factor(x)) levels(x) else unique(as.character(x))

# The caption with `sentence` appended, wrapped to about 12 characters per inch of plot width.
.appendCaption <- function(caption, sentence, widthIn) {
  txt <- if (is.null(caption) || !nzchar(caption)) sentence else paste(caption, sentence)
  paste(strwrap(txt, width = floor(12 * widthIn)), collapse = "\n")
}

#' Heatmap of signed values: rows by columns, one panel per `panel`, marked tiles dotted.
#'
#' Rows run top to bottom in `rowOrder`, else in order of first appearance. Columns and panels keep
#' their factor order (character columns keep their order of first appearance). The fill is the
#' style's diverging palette on the signed square root of `value`, symmetric about 0 with limits
#' +-max|value|; the legend shows untransformed values. A black dot with a white outline marks each
#' tile with `marked`. Empty factor levels of `column` and `panel` are kept (drawn empty).
#' @param values Long table with `row`, `column`, `panel`, `value` (numeric) and `marked` (logical).
#' @param rowOrder Optional character vector of row ids, top to bottom.
#' @param rowLabels Optional named character vector: labels keyed by row id. Row labels are drawn
#'   only for 60 rows or fewer.
#' @param style A [projectPlotStyle()].
#' @param caption Optional caption; the transform sentence is appended.
#' @param fillTitle Legend title; a `+ guides(fill = ...)` with its own title overrides it.
#' @return A ggplot with `attr(, "saveSize")` = c(width, height) in inches, growing with the number
#'   of columns across panels and of rows, each between 8 and 40.
#' @export
plotBinHeatmap <- function(values, rowOrder = NULL, rowLabels = NULL, style = projectPlotStyle(),
                           caption = NULL, fillTitle = "value") {
  need <- c("row", "column", "panel", "value", "marked")
  if (!all(need %in% names(values)))
    stop("`values` needs columns: ", paste(need, collapse = ", "), call. = FALSE)
  d <- as.data.frame(values)
  if (anyDuplicated(d[, c("row", "column", "panel")]))
    stop("`values` has a duplicate (row, column, panel)", call. = FALSE)
  if (anyDuplicated(as.character(rowOrder))) stop("`rowOrder` has duplicates", call. = FALSE)
  rows <- if (is.null(rowOrder)) unique(as.character(d$row)) else as.character(rowOrder)
  if (!all(as.character(d$row) %in% rows)) stop("`rowOrder` misses rows of `values`", call. = FALSE)
  d$row <- factor(as.character(d$row), levels = rev(rows))
  d$column <- factor(as.character(d$column), levels = .levelsInOrder(d$column))
  d$panel <- factor(as.character(d$panel), levels = .levelsInOrder(d$panel))
  d$marked <- !is.na(d$marked) & as.logical(d$marked)
  d$fillValue <- .signedSqrt(d$value)

  m <- max(abs(d$value), na.rm = TRUE)
  if (!is.finite(m)) m <- 0
  br <- .signedBreaks(m)
  lim <- if (m > 0) c(-1, 1) * .signedSqrt(m) else c(-1, 1)
  nRows <- length(rows)
  yLabels <- if (nRows > 60) function(x) rep("", length(x))
             else if (is.null(rowLabels)) ggplot2::waiver()
             else function(x) ifelse(x %in% names(rowLabels), unname(rowLabels[x]), x)

  p <- ggplot2::ggplot(d, ggplot2::aes(x = .data$column, y = .data$row)) +
    ggplot2::geom_tile(ggplot2::aes(fill = .data$fillValue)) +
    ggplot2::geom_point(data = d[d$marked, , drop = FALSE], shape = 21, fill = "black",
                        colour = "white", size = 1.2, stroke = 0.4) +
    ggplot2::scale_fill_gradientn(colours = divergingPalette(style, 7), limits = lim,
                                  breaks = .signedSqrt(br), labels = .breakLabels(br),
                                  name = fillTitle) +
    ggplot2::scale_y_discrete(labels = yLabels, drop = FALSE) +
    ggplot2::scale_x_discrete(drop = FALSE) +
    ggplot2::facet_grid(cols = ggplot2::vars(.data$panel), drop = FALSE) +
    ggplot2::labs(x = NULL, y = NULL) +
    reviewTheme(style) +
    ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 90, hjust = 1, vjust = 0.5),
                   plot.caption = ggplot2::element_text(hjust = 0))
  if (nRows > 60) p <- p + ggplot2::theme(axis.ticks.y = ggplot2::element_blank())
  nCols <- nrow(unique(d[, c("panel", "column")]))
  size <- c(min(40, max(8, 3 + 0.35 * nCols)), min(40, max(8, 2.5 + 0.14 * nRows)))
  p <- p + ggplot2::labs(caption = .appendCaption(caption, .transformSentence, size[1]))
  attr(p, "saveSize") <- size
  p
}

# TRUE when the Suggests packages the circle needs are installed.
.hasCirclePkgs <- function()
  all(vapply(c("ggtree", "ggnewscale"), requireNamespace, logical(1), quietly = TRUE))

#' Circular tree with rings keyed by tip label.
#'
#' From the centre outward: the tree (a fan with a 10 degree opening, drawn as given, so the caller
#' ladderizes it), a class tile per tip, a bar per tip, a stacked bar per tip, then one change ring
#' per `ring` level of `changes` in factor order. Change bars start at a ring's zero line and go
#' outward for positive and inward for negative values; all change rings share one symmetric domain
#' and the signed square-root transform, so equal absolute values have equal lengths in every ring.
#' The domain is this circle's own: two circles are not comparable with each other.
#' Change fill shows only the direction (mid-luminance ends of the diverging palette; a zero or
#' missing change is grey50). Marked change bars get a dark outline and a dot, in the direction
#' colour, just past the bar end (kept inside the ring at the full domain), so a marked bar keeps its
#' direction colour even when it is only a few pixels long. Empty factor levels of `ring`, `part` and
#' `class` are kept. Rings start beyond the longest tip; dotted lines join shorter tips to the first
#' ring.
#' @param tree An `ape` phylo.
#' @param tiles `data.frame(tip, class)`, one row per tip; `NA` classes are drawn grey70 and named `naLabel`.
#' @param bars `data.frame(tip, value)`, non-negative; the largest value fills the ring (grey35).
#' @param stacks `data.frame(tip, part, value)`, non-negative; parts stack in factor order and the
#'   largest tip total fills the ring.
#' @param changes `data.frame(tip, ring, value, marked)`, at least one row.
#' @param style A [projectPlotStyle()].
#' @param caption Optional caption; a sentence on the change rings is appended: their order, the
#'   transform and the shared domain (a bar reaching the ring edge is +-max|value|).
#' @param tipLabels Draw tip labels (only with 60 tips or fewer).
#' @param naLabel Legend label for `NA` classes.
#' @return A ggplot with `attr(, "saveSize")` (square, growing with the number of change rings, at
#'   most 40 in) and `attr(, "ringZero")`, the radial position of each change ring's zero line.
#' @export
plotBinCircle <- function(tree, tiles, bars, stacks, changes, style = projectPlotStyle(),
                          caption = NULL, tipLabels = TRUE, naLabel = "Other / no majority") {
  if (!.hasCirclePkgs()) stop("plotBinCircle needs the packages ggtree and ggnewscale", call. = FALSE)
  .need <- function(x, cols, nm)
    if (!is.data.frame(x) || !all(cols %in% names(x)))
      stop("`", nm, "` needs columns: ", paste(cols, collapse = ", "), call. = FALSE)
  .need(tiles, c("tip", "class"), "tiles")
  .need(bars, c("tip", "value"), "bars")
  .need(stacks, c("tip", "part", "value"), "stacks")
  .need(changes, c("tip", "ring", "value", "marked"), "changes")
  if (!nrow(changes)) stop("`changes` has no rows", call. = FALSE)
  inputs <- list(tiles = tiles, bars = bars, stacks = stacks, changes = changes)
  for (nm in c("tiles", "bars"))
    if (anyDuplicated(as.character(inputs[[nm]]$tip)))
      stop("`", nm, "` has duplicate tips", call. = FALSE)

  p0 <- suppressMessages(ggtree::ggtree(tree, layout = "fan", open.angle = 10, ladderize = FALSE))
  td <- p0$data
  tipY <- stats::setNames(td$y[td$isTip], td$label[td$isTip])
  tipX <- stats::setNames(td$x[td$isTip], td$label[td$isTip])
  for (nm in names(inputs))
    if (!all(as.character(inputs[[nm]]$tip) %in% names(tipY)))
      stop("`", nm, "` has tips not in `tree`", call. = FALSE)
  nTip <- length(tipY)
  xmax <- max(td$x)
  if (!is.finite(xmax) || xmax <= 0) xmax <- 1
  gap <- 0.03 * xmax
  w <- 0.08 * xmax
  hh <- 0.4
  yr <- range(tipY)
  refCol <- referenceLineColour(style)

  # ring 1: class tiles
  x1 <- xmax + gap
  ti <- data.frame(y = unname(tipY[as.character(tiles$tip)]), class = as.character(tiles$class))
  cls <- .levelsInOrder(stats::na.omit(if (is.factor(tiles$class)) tiles$class else ti$class))
  clsCols <- qualitativePalette(style, cls)
  if (anyNA(ti$class)) {
    ti$class[is.na(ti$class)] <- naLabel
    clsCols <- c(clsCols, stats::setNames("grey70", naLabel))
  }
  ti$class <- factor(ti$class, levels = names(clsCols))

  # ring 2: bars
  x2 <- x1 + w + gap
  ba <- data.frame(y = unname(tipY[as.character(bars$tip)]), value = as.numeric(bars$value))
  bm <- max(ba$value, 0, na.rm = TRUE)
  ba$xend <- x2 + if (bm > 0) pmax(ba$value, 0) / bm * w else 0

  # ring 3: stacked parts
  x3 <- x2 + w + gap
  st <- data.frame(tip = as.character(stacks$tip),
                   part = factor(as.character(stacks$part), levels = .levelsInOrder(stacks$part)),
                   value = pmax(as.numeric(stacks$value), 0))
  st$value[is.na(st$value)] <- 0
  st <- st[order(st$tip, st$part), , drop = FALSE]
  st$hi <- stats::ave(st$value, st$tip, FUN = cumsum)
  st$lo <- st$hi - st$value
  sm <- max(st$hi, 0)
  if (sm > 0) { st$lo <- st$lo / sm; st$hi <- st$hi / sm }
  st$y <- unname(tipY[st$tip])
  partCols <- qualitativePalette(style, levels(st$part))

  # rings 4+: signed changes on one shared domain
  rings <- .levelsInOrder(changes$ring)
  halfW <- w
  x0 <- x3 + w + gap + (seq_along(rings) - 1) * (2 * halfW + gap)
  zero <- stats::setNames(x0 + halfW, rings)
  ch <- data.frame(y = unname(tipY[as.character(changes$tip)]), ring = as.character(changes$ring),
                   value = as.numeric(changes$value),
                   marked = !is.na(changes$marked) & as.logical(changes$marked))
  ch$value[is.na(ch$value)] <- 0
  m <- max(abs(ch$value), 0)
  ch$xzero <- unname(zero[ch$ring])
  ch$xend <- ch$xzero + if (m > 0) .signedSqrt(ch$value) / .signedSqrt(m) * halfW else 0
  # a zero change has no direction: level "none", drawn grey50 and left out of the legend
  ch$direction <- factor(ifelse(ch$value < 0, "decrease", ifelse(ch$value > 0, "increase", "none")),
                         levels = c("decrease", "increase", "none"))
  ch$outline <- ifelse(ch$marked, "grey10", NA_character_)
  ch$lw <- ifelse(ch$marked, 0.4, 0)
  dv <- divergingPalette(style, 7)
  dirCols <- c(decrease = dv[2], increase = dv[6], none = "grey50")
  # marked: a dot just past the bar end, outside the bar, in the direction colour; kept inside the
  # ring, so at the full domain it sits on the bar end
  mk <- ch[ch$marked, , drop = FALSE]
  mk$xdot <- pmin(pmax(mk$xend + ifelse(mk$value < 0, -1, 1) * 0.15 * halfW, mk$xzero - halfW),
                  mk$xzero + halfW)
  zl <- data.frame(xzero = unname(zero), ring = rings)
  outer <- max(x0) + 2 * halfW

  # dotted guides from short tips out to the first ring
  short <- data.frame(x = unname(tipX), y = unname(tipY))
  short <- short[short$x < xmax - 1e-9 * xmax, , drop = FALSE]

  rb <- function(layer, name) { layer$name <- name; layer }
  p <- p0 +
    rb(ggplot2::geom_segment(data = short, ggplot2::aes(x = .data$x, xend = xmax, y = .data$y,
                             yend = .data$y), inherit.aes = FALSE, linetype = "dotted",
                             colour = refCol, linewidth = 0.2), "binTipGuides") +
    rb(ggplot2::geom_tile(data = ti, ggplot2::aes(x = x1 + w / 2, y = .data$y, fill = .data$class),
                          width = w, height = 1, inherit.aes = FALSE), "binTiles") +
    ggplot2::scale_fill_manual(name = "Class", values = clsCols, drop = FALSE,
                               guide = ggplot2::guide_legend(order = 1)) +
    rb(ggplot2::geom_rect(data = ba, ggplot2::aes(xmin = x2, xmax = .data$xend,
                          ymin = .data$y - hh, ymax = .data$y + hh), inherit.aes = FALSE,
                          fill = "grey35"), "binBars") +
    ggnewscale::new_scale_fill() +
    rb(ggplot2::geom_rect(data = st, ggplot2::aes(xmin = x3 + .data$lo * w, xmax = x3 + .data$hi * w,
                          ymin = .data$y - hh, ymax = .data$y + hh, fill = .data$part),
                          inherit.aes = FALSE), "binStacks") +
    ggplot2::scale_fill_manual(name = "Part", values = partCols, drop = FALSE,
                               guide = ggplot2::guide_legend(order = 2)) +
    ggnewscale::new_scale_fill() +
    rb(ggplot2::geom_segment(data = zl, ggplot2::aes(x = .data$xzero, xend = .data$xzero,
                             y = yr[1] - 0.5, yend = yr[2] + 0.5), inherit.aes = FALSE,
                             colour = refCol, linewidth = 0.15, alpha = 0.6), "binZeroLines") +
    rb(ggplot2::geom_rect(data = ch, ggplot2::aes(xmin = pmin(.data$xzero, .data$xend),
                          xmax = pmax(.data$xzero, .data$xend), ymin = .data$y - hh,
                          ymax = .data$y + hh, fill = .data$direction,
                          colour = I(.data$outline), linewidth = I(.data$lw)),
                          inherit.aes = FALSE), "binChanges") +
    rb(ggplot2::geom_point(data = mk, ggplot2::aes(x = .data$xdot, y = .data$y,
                           fill = .data$direction), inherit.aes = FALSE, shape = 21, size = 1.8,
                           colour = "grey10", stroke = 0.3, show.legend = FALSE), "binMarks") +
    ggplot2::scale_fill_manual(name = "Change", values = dirCols,
                               breaks = c("decrease", "increase"), drop = FALSE,
                               guide = ggplot2::guide_legend(order = 3)) +
    rb(ggplot2::geom_text(data = zl, ggplot2::aes(x = .data$xzero, y = yr[2] + 0.5,
                          label = .data$ring), inherit.aes = FALSE, size = 2.3, angle = 0,
                          hjust = 0.5, vjust = 0), "binRingLabels")

  if (isTRUE(tipLabels) && nTip <= 60) {
    lab <- td[td$isTip, c("label", "y", "angle")]
    flip <- lab$angle > 90 & lab$angle < 270
    lab$angle <- ifelse(flip, lab$angle + 180, lab$angle)
    lab$hjust <- ifelse(flip, 1, 0)
    p <- p + rb(ggplot2::geom_text(data = lab, ggplot2::aes(x = outer + gap, y = .data$y,
                                   label = .data$label, angle = .data$angle, hjust = .data$hjust),
                                   inherit.aes = FALSE, size = 3), "binTipLabels")
  }
  size <- rep(min(40, 8 + 0.6 * (3 + length(rings))), 2)
  p <- p + ggplot2::labs(caption = .appendCaption(caption, paste(
      paste0("Change rings, from the inside out: ", paste(rings, collapse = ", "), "."),
      "Bars go outward for an increase and inward for a decrease; colour shows only the direction.",
      "Bar length is the signed square root, sign(x) * sqrt(|x|), on one domain shared by all change",
      paste0("rings: a bar reaching the ring edge is \u00b1", .breakLabels(signif(m, 2)),
             ", half-way is \u00b1", .breakLabels(signif(m / 4, 2)), "."),
      "Outlined bars with a dot are marked."), size[1])) +
    ggplot2::theme(plot.caption = ggplot2::element_text(hjust = 0))
  attr(p, "ringZero") <- zero
  attr(p, "saveSize") <- size
  p
}
