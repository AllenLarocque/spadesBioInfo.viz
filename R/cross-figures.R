# Amplicon colours and the cross-amplicon comparison figures (tables from spadesBioInfo.core's
# compareAssembly / compareAlpha / compareResponse / compareCommunity).

#' Colours for amplicons: configured colours kept, gaps filled from the qualitative palette.
#'
#' @param amplicons character; the amplicons to colour.
#' @param configured named character vector (amplicon -> colour); `NA` entries and names outside
#'   `amplicons` are ignored.
#' @param style a [projectPlotStyle()].
#' @return named character vector, named by `amplicons` in order. Stops when the palette runs out, or
#'   (with 2 or more colours) when the result is not accessible.
#' @export
resolveAmpliconColours <- function(amplicons, configured, style) {
  amplicons <- as.character(amplicons)
  configured <- if (length(configured)) configured[!is.na(configured) & names(configured) %in% amplicons] else character()
  cols <- stats::setNames(rep(NA_character_, length(amplicons)), amplicons)
  cols[names(configured)] <- as.character(configured)
  free <- setdiff(style$qualitative, cols[!is.na(cols)])
  gaps <- names(cols)[is.na(cols)]
  if (length(gaps) > length(free))
    stop("No colours left for amplicons: ", paste(gaps, collapse = ", "),
         " (the qualitative palette has ", length(style$qualitative), ")", call. = FALSE)
  cols[gaps] <- free[seq_along(gaps)]
  if (length(cols) >= 2L) assertPaletteAccessible(unname(cols), "qualitative")
  cols
}

#' Amplicon colours from `style$amplicons` when set, else resolved from the qualitative palette.
#' @param style a [projectPlotStyle()], optionally with an `amplicons` named colour vector.
#' @param amplicons character; the amplicons to colour.
#' @export
ampliconColours <- function(style, amplicons) {
  resolveAmpliconColours(amplicons, if (is.null(style$amplicons)) character() else style$amplicons, style)
}

.crossAmplicons <- function(x) unique(as.character(x))

.crossSelected <- function(tbl) {
  if (is.null(tbl) || !nrow(tbl)) return(NULL)
  tbl <- tbl[!is.na(tbl$selected) & tbl$selected, , drop = FALSE]
  if (!nrow(tbl)) NULL else tbl
}

#' Assembly results across amplicons: value by group, facets engine ~ metric, colour = amplicon.
#'
#' Uses only `selected` rows; `NULL` when there are none. Between-group rows (`group2` set) are drawn at
#' `"<group> vs <group2>"`, after the within-group levels. iCAMP facets carry a text layer with `n` and
#' `signal_ra_sig_adj` per amplicon and subset.
#' @param tbl `assemblyAcross` table.
#' @param style a [projectPlotStyle()].
#' @param groupPositions named numeric vector (level -> position) ordering the groups, or `NULL` for
#'   order of first appearance. Levels not in it go last.
#' @return a ggplot, or `NULL`.
#' @export
plotAssemblyAcross <- function(tbl, style, groupPositions = NULL) {
  d <- .crossSelected(tbl)
  if (is.null(d)) return(NULL)
  d$group <- as.character(d$group)
  between <- !is.na(d$group2) & d$group2 != d$group
  within <- unique(d$group[!between])
  if (!is.null(groupPositions)) {
    pos <- groupPositions[within]
    within <- within[order(is.na(pos), pos, match(within, within))]
  }
  d$x <- ifelse(between, paste(d$group, "vs", d$group2), d$group)
  d$x <- factor(d$x, levels = c(within, unique(d$x[between])))
  amps <- .crossAmplicons(d$amplicon)
  cols <- ampliconColours(style, amps)
  d$amplicon <- factor(d$amplicon, levels = amps)
  ic <- d[d$engine == "icamp", , drop = FALSE]
  ann <- NULL
  if (nrow(ic)) {
    one <- !duplicated(paste(ic$engine, ic$metric, ic$amplicon, ic$subset, sep = "\r"))
    ic <- ic[one, , drop = FALSE]
    key <- paste(ic$engine, ic$metric, ic$subset, sep = "\r")
    nTxt <- ifelse(is.na(ic$n), "", paste0("n=", ic$n))
    raTxt <- ifelse(is.na(ic$signal_ra_sig_adj), "", paste0("ra_sig_adj=", round(ic$signal_ra_sig_adj, 3)))
    stat <- ifelse(nzchar(nTxt) & nzchar(raTxt), paste0(nTxt, ", ", raTxt), paste0(nTxt, raTxt))
    line <- paste0(ic$amplicon, "/", ic$subset, ifelse(nzchar(stat), paste0(": ", stat), ""))
    lab <- tapply(line, key, paste, collapse = "\n")
    first <- !duplicated(key)
    ann <- data.frame(engine = ic$engine[first], metric = ic$metric[first], subset = ic$subset[first],
                      label = unname(lab[key[first]]), stringsAsFactors = FALSE)
  }
  multiSubset <- length(unique(d$subset)) > 1L
  pd <- ggplot2::position_dodge(width = 0.5)
  p <- ggplot2::ggplot(d, ggplot2::aes(.data$x, .data$value, colour = .data$amplicon,
                                       group = .data$amplicon)) +
    ggplot2::geom_point(position = pd)
  bars <- d[!is.na(d$lower) & !is.na(d$upper), , drop = FALSE]
  if (nrow(bars))
    p <- p + ggplot2::geom_errorbar(data = bars, ggplot2::aes(ymin = .data$lower, ymax = .data$upper),
                                    width = 0.2, position = pd)
  if (!is.null(ann))
    p <- p + ggplot2::geom_text(data = ann, ggplot2::aes(x = -Inf, y = Inf, label = .data$label),
                                inherit.aes = FALSE, hjust = -0.05, vjust = 1.1, size = 2.5)
  p + (if (multiSubset) ggplot2::facet_grid(engine ~ metric + subset, scales = "free_y")
       else ggplot2::facet_grid(engine ~ metric, scales = "free_y")) +
    ggplot2::scale_colour_manual(values = cols) +
    ggplot2::labs(x = NULL, y = "value", colour = NULL) +
    style$theme
}

.rhoText <- function(label, rho, n, reason) {
  body <- if (is.na(rho)) paste0(if (is.na(reason)) "NA" else reason, " (n=", n, ")")
          else paste0("rho=", round(rho, 2), " (n=", n, ")")
  paste0(label, body)
}

#' Alpha diversity across amplicons: pairwise scatters and group means.
#'
#' `pairs` has one scatter per amplicon pair in `corr` (list names `"<a>_vs_<b>"`), drawn on finite
#' pairs, faceted by metric and annotated with pooled and within-group Spearman rho. `means` plots the
#' mean per amplicon x group x metric with +/-1 SE, from selected rows, groups ordered by
#' `names(groupColours)` when given. A `subsetPairs` label in `corr` (`"a:sub|b:sub"`) also gets a scatter
#' from those subsets' rows, selected or not. `NULL` when there are no selected rows and no pair rows.
#' @param alpha `alphaAcross` table.
#' @param corr `alphaAcrossCorrelation` table.
#' @param style a [projectPlotStyle()].
#' @param groupColours named character vector (group -> colour), or `NULL` for the qualitative palette.
#' @return `list(pairs = list of ggplot, means = ggplot)`, or `NULL`.
#' @export
plotAlphaAcross <- function(alpha, corr, style, groupColours = NULL) {
  A <- alpha
  d <- .crossSelected(alpha)
  hasPairs <- !is.null(corr) && nrow(corr) && any(grepl("|", corr$subset, fixed = TRUE))
  if (is.null(d) && !hasPairs) return(NULL)
  A$group <- as.character(A$group)
  grp <- unique(A$group[!is.na(A$group)])
  gcol <- if (is.null(groupColours)) qualitativePalette(style, grp) else groupColours
  amps <- .crossAmplicons(A$amplicon)
  acol <- ampliconColours(style, amps)
  prs <- if (is.null(corr) || !nrow(corr)) NULL else unique(corr[c("amplicon_a", "amplicon_b")])
  pairs <- list(); wAll <- list()
  for (i in seq_len(if (is.null(prs)) 0L else nrow(prs))) {
    a <- as.character(prs$amplicon_a[i]); b <- as.character(prs$amplicon_b[i])
    cr <- corr[corr$amplicon_a == a & corr$amplicon_b == b, , drop = FALSE]
    w <- NULL
    if (!is.null(d)) {
      xa <- d[d$amplicon == a, c("id", "subset", "metric", "group", "value")]
      xb <- d[d$amplicon == b, c("id", "subset", "metric", "value")]
      w <- merge(xa, xb, by = c("id", "subset", "metric"), suffixes = c(".a", ".b"))
    }
    for (lab in unique(cr$subset[grepl("|", cr$subset, fixed = TRUE)])) {
      parts <- strsplit(lab, "|", fixed = TRUE)[[1L]]
      pa <- parts[startsWith(parts, paste0(a, ":"))]; pb <- parts[startsWith(parts, paste0(b, ":"))]
      if (length(pa) != 1L || length(pb) != 1L) next
      sa <- substring(pa, nchar(a) + 2L); sb <- substring(pb, nchar(b) + 2L)
      xa <- A[A$amplicon == a & A$subset == sa, c("id", "metric", "group", "value")]
      xb <- A[A$amplicon == b & A$subset == sb, c("id", "metric", "value")]
      m <- merge(xa, xb, by = c("id", "metric"), suffixes = c(".a", ".b"))
      if (nrow(m)) { m$subset <- lab; w <- if (is.null(w)) m else rbind(w, m[names(w)]) }
    }
    if (is.null(w)) next
    w <- w[is.finite(w$value.a) & is.finite(w$value.b), , drop = FALSE]
    cr <- cr[paste(cr$subset, cr$metric) %in% paste(w$subset, w$metric), , drop = FALSE]
    if (!nrow(w)) next
    wAll[[length(wAll) + 1L]] <- w
    multi <- length(unique(w$subset)) > 1L
    p <- ggplot2::ggplot(w, ggplot2::aes(.data$value.a, .data$value.b, colour = .data$group)) +
      ggplot2::geom_point(alpha = 0.8)
    if (nrow(cr)) {
      key <- paste(cr$subset, cr$metric, sep = "\r")
      lab <- vapply(unique(key), function(k) {
        z <- cr[key == k, , drop = FALSE]
        pooled <- z[z$scope == "pooled", , drop = FALSE]
        within <- z[z$scope != "pooled", , drop = FALSE]
        paste(c(if (nrow(pooled)) .rhoText("pooled ", pooled$rho[1L], pooled$n[1L], pooled$reason[1L]),
                vapply(seq_len(nrow(within)), function(j)
                  .rhoText(paste0(within$group[j], ": "), within$rho[j], within$n[j], within$reason[j]),
                  character(1))), collapse = "\n")
      }, character(1))
      first <- !duplicated(key)
      ann <- data.frame(subset = cr$subset[first], metric = cr$metric[first], label = unname(lab[key[first]]),
                        stringsAsFactors = FALSE)
      p <- p + ggplot2::geom_text(data = ann, ggplot2::aes(x = -Inf, y = Inf, label = .data$label),
                                  inherit.aes = FALSE, hjust = -0.05, vjust = 1.1, size = 3)
    }
    pairs[[paste0(a, "_vs_", b)]] <- p +
      (if (multi) ggplot2::facet_grid(subset ~ metric, scales = "free")
       else ggplot2::facet_wrap(~ metric, scales = "free")) +
      ggplot2::scale_colour_manual(values = gcol) +
      ggplot2::labs(x = a, y = b, colour = NULL) + style$theme
  }
  if (is.null(d) && !length(pairs)) return(NULL)
  means <- NULL
  if (!is.null(d)) {
    d$group <- as.character(d$group)
    glev <- if (is.null(groupColours)) unique(d$group) else unique(c(names(groupColours)[names(groupColours) %in% d$group], d$group))
    agg <- stats::aggregate(value ~ amplicon + group + metric + subset, data = d[is.finite(d$value), ],
                            FUN = function(v) c(mean = mean(v), se = stats::sd(v) / sqrt(length(v))))
    m <- data.frame(agg[c("amplicon", "group", "metric", "subset")], mean = agg$value[, "mean"],
                    se = agg$value[, "se"], stringsAsFactors = FALSE)
    m$se[is.na(m$se)] <- 0
    m$amplicon <- factor(m$amplicon, levels = amps)
    m$group <- factor(m$group, levels = glev)
    pd <- ggplot2::position_dodge(width = 0.5)
    means <- ggplot2::ggplot(m, ggplot2::aes(.data$group, .data$mean, colour = .data$amplicon,
                                             group = .data$amplicon)) +
      ggplot2::geom_pointrange(ggplot2::aes(ymin = .data$mean - .data$se, ymax = .data$mean + .data$se),
                               position = pd) +
      (if (length(unique(m$subset)) > 1L) ggplot2::facet_grid(subset ~ metric, scales = "free")
       else ggplot2::facet_wrap(~ metric, scales = "free")) +
      ggplot2::scale_colour_manual(values = acol) +
      ggplot2::labs(x = NULL, y = "mean +/- 1 SE", colour = NULL) + style$theme
  }
  list(pairs = pairs, means = means)
}

#' Response-model effects across amplicons: estimate with confidence interval by term.
#'
#' Colour = amplicon. Strata (subset x response x structure x term) whose rows are all
#' `numerically_identical` are drawn once, in the reference colour, labelled `"identical"`.
#' Selected rows only; `NULL` when there are none.
#' @param tbl `responseEffectsAcross` table.
#' @param style a [projectPlotStyle()].
#' @return a ggplot, or `NULL`.
#' @export
plotResponseEffectsAcross <- function(tbl, style) {
  d <- .crossSelected(tbl)
  if (is.null(d)) return(NULL)
  amps <- .crossAmplicons(d$amplicon)
  cols <- ampliconColours(style, amps)
  ref <- referenceLineColour(style)
  key <- paste(d$subset, d$response, d$structure, d$term, sep = "\r")
  ident <- stats::ave(!is.na(d$numerically_identical) & d$numerically_identical, key, FUN = all)
  d$series <- as.character(d$amplicon)
  d$series[ident] <- "identical"
  d <- d[!(ident & duplicated(key)), , drop = FALSE]
  cols <- c(cols, identical = ref)
  d$series <- factor(d$series, levels = c(amps, "identical"))
  ggplot2::ggplot(d, ggplot2::aes(.data$estimate, .data$term, colour = .data$series)) +
    ggplot2::geom_vline(xintercept = 0, colour = ref, linetype = "dashed") +
    ggplot2::geom_pointrange(ggplot2::aes(xmin = .data$conf_low, xmax = .data$conf_high),
                             position = ggplot2::position_dodge(width = 0.5)) +
    ggplot2::facet_grid(response ~ subset + structure, scales = "free_y") +
    ggplot2::scale_colour_manual(values = cols, drop = TRUE) +
    ggplot2::labs(x = "estimate (95% CI)", y = NULL, colour = NULL) + style$theme
}

#' Community-level results across amplicons: model R2 and differential-abundance hits.
#'
#' `r2`: bars of PERMANOVA R2 and RDA adjusted R2 by amplicon. `da`: tiles by rank (x) and amplicon (y),
#' faceted by method and subset, labelled `"<hits>/<tested>"` (text colour chosen from the fill's luminance); a stratum an amplicon lacks has no tile, and
#' `tested == 0` is labelled `"0/0"`. Selected rows only; `NULL` when there are none.
#' @param tbl `communityAcross` table.
#' @param style a [projectPlotStyle()].
#' @return `list(r2 = ggplot or NULL, da = ggplot or NULL)`, or `NULL` when no selected rows.
#' @export
plotCommunityAcross <- function(tbl, style) {
  d <- .crossSelected(tbl)
  if (is.null(d)) return(NULL)
  amps <- .crossAmplicons(d$amplicon)
  cols <- ampliconColours(style, amps)
  r2 <- d[(d$analysis == "permanova" & d$statistic == "R2") | (d$analysis == "rda" & d$statistic == "adj_r2"), , drop = FALSE]
  r2p <- NULL
  if (nrow(r2)) {
    r2$amplicon <- factor(r2$amplicon, levels = amps)
    r2$what <- ifelse(r2$analysis == "rda", paste("RDA adj. R2:", r2$method, r2$distance),
                      paste("PERMANOVA R2:", r2$distance))
    r2p <- ggplot2::ggplot(r2, ggplot2::aes(.data$what, .data$value, fill = .data$amplicon)) +
      ggplot2::geom_col(position = ggplot2::position_dodge(width = 0.8), width = 0.7) +
      ggplot2::facet_wrap(~ subset) +
      ggplot2::scale_fill_manual(values = cols) +
      ggplot2::coord_flip() +
      ggplot2::labs(x = NULL, y = "variance explained", fill = NULL) + style$theme
  }
  da <- d[d$analysis == "da_hits", , drop = FALSE]
  dap <- NULL
  if (nrow(da)) {
    key <- c("subset", "amplicon", "method", "term_or_rank")
    h <- da[da$statistic == "hits", ]; t <- da[da$statistic == "tested", ]
    w <- merge(h[c(key, "value")], t[c(key, "value")], by = key, suffixes = c(".hits", ".tested"))
    w$label <- paste0(w$value.hits, "/", w$value.tested)
    w$frac <- ifelse(w$value.tested > 0, w$value.hits / w$value.tested, NA_real_)
    w$amplicon <- factor(w$amplicon, levels = amps)
    w$term_or_rank <- factor(w$term_or_rank, levels = unique(da$term_or_rank))
    pal <- sequentialPalette(style, 5)
    # Text colour approximates ggplot's gradient interpolation; it holds for the current sequential palette.
    rgbv <- grDevices::colorRamp(pal)(ifelse(is.na(w$frac), 0, w$frac)) / 255
    lin <- ifelse(rgbv <= 0.03928, rgbv / 12.92, ((rgbv + 0.055) / 1.055)^2.4)
    lum <- as.numeric(lin %*% c(0.2126, 0.7152, 0.0722))
    w$txt <- ifelse(is.na(w$frac) | lum > 0.179, "black", "white")
    dap <- ggplot2::ggplot(w, ggplot2::aes(.data$term_or_rank, .data$amplicon, fill = .data$frac)) +
      ggplot2::geom_tile(colour = "white") +
      ggplot2::geom_text(ggplot2::aes(label = .data$label, colour = .data$txt), size = 3) +
      ggplot2::scale_colour_identity() +
      ggplot2::facet_grid(method ~ subset) +
      ggplot2::scale_fill_gradientn(colours = pal, limits = c(0, 1),
                                    na.value = "grey90", name = "hit fraction") +
      ggplot2::labs(x = "rank", y = NULL) + style$theme
  }
  list(r2 = r2p, da = dap)
}
