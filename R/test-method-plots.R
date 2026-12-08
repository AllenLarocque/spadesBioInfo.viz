# Generic plots for comparing test methods (bootstrap vs permutation) and showing unit-level values.
# Column names are the only contract; no study names, levels or colours live here. Colours come from
# `style` only (qualitative palette, `groupPalette()`, `referenceLineColour()`).

#' Compare each setting's p-values with the reference setting's, on the -log10 scale.
#'
#' One panel per non-reference setting. x is -log10 of the reference setting's p doubled
#' (`min(1, 2p)`, two-sided) and floored at `bootFloor`; y is -log10 of the panel setting's p floored
#' at its row's `min_p`, so nothing is infinite. Rows with a missing p (not testable) are left out.
#' Dashed lines mark p = 0.05 on both axes and, on y, one floor per setting: the smallest `min_p` of
#' its plotted rows (the smallest p that setting can reach). Points are coloured by `scale`.
#' @param tests Long table with `key` (identifies one test across settings), `setting`, `scale`, `p`
#'   and `min_p`.
#' @param bootFloor Smallest doubled p of the reference setting (the module passes
#'   `2 / (randTime^2 + 1)`).
#' @param reference The `setting` plotted on x.
#' @param style A [projectPlotStyle()].
#' @return A ggplot.
#' @export
plotTestMethodComparison <- function(tests, bootFloor, reference = "bootstrap",
                                     style = projectPlotStyle()) {
  need <- c("key", "setting", "scale", "p", "min_p")
  if (!all(need %in% names(tests)))
    stop("`tests` needs columns: ", paste(need, collapse = ", "), call. = FALSE)
  tests$setting <- as.character(tests$setting)
  ref <- tests[tests$setting == reference, c("key", "p"), drop = FALSE]
  if (!nrow(ref)) stop("reference setting '", reference, "' is not in `tests`", call. = FALSE)
  names(ref)[2] <- "p_ref"
  ref <- ref[!duplicated(ref$key), , drop = FALSE]
  oth <- tests[tests$setting != reference, , drop = FALSE]
  d <- merge(oth, ref, by = "key")
  d <- d[!is.na(d$p) & !is.na(d$p_ref), , drop = FALSE]
  if (anyNA(d$min_p))
    stop("`min_p` is missing for a non-reference row with a p-value", call. = FALSE)
  d$x <- -log10(pmax(pmin(1, 2 * d$p_ref), bootFloor))
  d$y <- -log10(pmax(d$p, d$min_p))
  # min_p is per row (ties raise it); the floor line is the setting's smallest one
  lim <- stats::aggregate(min_p ~ setting, data = d, FUN = min)
  lim$y <- -log10(lim$min_p)
  ref_col <- referenceLineColour(style)
  cols <- qualitativePalette(style, sort(unique(as.character(d$scale))))
  ggplot2::ggplot(d, ggplot2::aes(x = .data$x, y = .data$y, colour = .data$scale)) +
    ggplot2::geom_abline(slope = 1, intercept = 0, colour = ref_col) +
    ggplot2::geom_hline(yintercept = -log10(0.05), linetype = "dashed", colour = ref_col) +
    ggplot2::geom_vline(xintercept = -log10(0.05), linetype = "dashed", colour = ref_col) +
    ggplot2::geom_hline(data = lim, ggplot2::aes(yintercept = .data$y), linetype = "dashed",
                        colour = ref_col) +
    ggplot2::geom_point(alpha = 0.8) +
    ggplot2::scale_colour_manual(values = cols) +
    ggplot2::facet_wrap(ggplot2::vars(.data$setting)) +
    ggplot2::labs(x = paste0("-log10 p, ", reference, " (doubled)"), y = "-log10 p, setting",
                  colour = "scale") +
    reviewTheme(style)
}

#' Group values with their intervals and one point per unit, optionally joined within a stratum.
#'
#' Per process, each group's importance with its interval (`ci_lower`, `ci_upper`) and one point per
#' unit. Unit points need not average to the group value: the group value may pool more pairs than the
#' unit values do. With `pairedBy` (the name of a `unitValues` column), a line joins the units that
#' share a value of that column across groups, drawn for each stratum (and process) in which every group
#' has exactly one unit; other strata keep their points and get no line.
#' @param groupValues `group` (factor; its levels set the order), `process`, `importance`, `ci_lower`,
#'   `ci_upper`.
#' @param unitValues `group`, `process`, `importance`, `unit`, and the `pairedBy` column if used.
#' @param pairedBy Name of the stratum column in `unitValues`, or `NULL`.
#' @param style A [projectPlotStyle()].
#' @param caption Optional caption.
#' @return A ggplot.
#' @export
plotGroupUnitValues <- function(groupValues, unitValues, pairedBy = NULL,
                                style = projectPlotStyle(), caption = NULL) {
  lv <- if (is.factor(groupValues$group)) levels(groupValues$group) else
    unique(as.character(groupValues$group))
  groupValues$group <- factor(as.character(groupValues$group), levels = lv)
  unitValues$group <- factor(as.character(unitValues$group), levels = lv)
  if (!is.null(pairedBy) && !pairedBy %in% names(unitValues))
    stop("`pairedBy` column '", pairedBy, "' is not in `unitValues`", call. = FALSE)
  cols <- groupPalette(style, lv)
  p <- ggplot2::ggplot(mapping = ggplot2::aes(x = .data$group, colour = .data$group))
  if (!is.null(pairedBy)) {
    ln <- unitValues[!is.na(unitValues[[pairedBy]]), , drop = FALSE]
    ln$.stratum <- paste(ln[[pairedBy]], ln$process, sep = "\r")
    cnt <- table(ln$.stratum, ln$group)
    ok <- rownames(cnt)[apply(cnt, 1, function(r) all(r == 1L))]
    ln <- ln[ln$.stratum %in% ok, , drop = FALSE]
    if (nrow(ln))
      p <- p + ggplot2::geom_line(data = ln, ggplot2::aes(y = .data$importance,
                                                         group = .data$.stratum),
                                  colour = referenceLineColour(style), alpha = 0.7)
  }
  pos <- if (is.null(pairedBy)) ggplot2::position_jitter(width = 0.12, height = 0, seed = 1) else
    "identity"
  p +
    ggplot2::geom_point(data = unitValues, ggplot2::aes(y = .data$importance), alpha = 0.6,
                        size = 1.5, position = pos) +
    ggplot2::geom_errorbar(data = groupValues,
                           ggplot2::aes(ymin = .data$ci_lower, ymax = .data$ci_upper), width = 0.25) +
    ggplot2::geom_point(data = groupValues, ggplot2::aes(y = .data$importance), size = 3,
                        shape = 18) +
    ggplot2::scale_colour_manual(values = cols, drop = FALSE) +
    ggplot2::facet_wrap(ggplot2::vars(.data$process), scales = "free_y") +
    ggplot2::labs(x = NULL, y = "importance", caption = caption) +
    reviewTheme(style) + ggplot2::theme(legend.position = "none")
}

#' Permutation null distributions with the observed value marked.
#'
#' A histogram of the draws per facet (`setting` x comparison x `process`); the first draw of each
#' facet is the observed value and is drawn as a vertical line.
#' @param draws `setting`, `process`, `group`, `group2`, `stat` (the observed value first within each
#'   setting x comparison x process).
#' @param style A [projectPlotStyle()].
#' @return A ggplot.
#' @export
plotPermNull <- function(draws, style = projectPlotStyle()) {
  draws$comparison <- paste(draws$group, "vs", draws$group2)
  draws$facet <- paste(draws$setting, draws$comparison, draws$process, sep = " | ")
  obs <- draws[!duplicated(draws$facet), , drop = FALSE]
  ggplot2::ggplot(draws, ggplot2::aes(x = .data$stat)) +
    ggplot2::geom_histogram(bins = 30, fill = qualitativePalette(style, "x")[[1]], alpha = 0.8) +
    ggplot2::geom_vline(data = obs, ggplot2::aes(xintercept = .data$stat),
                        colour = referenceLineColour(style), linewidth = 0.8) +
    ggplot2::facet_wrap(ggplot2::vars(.data$facet), scales = "free") +
    ggplot2::labs(x = "statistic", y = "count") +
    reviewTheme(style)
}
