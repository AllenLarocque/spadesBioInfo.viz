# spadesBioInfo.viz 0.5.0

Additive: amplicon colours and the cross-amplicon comparison figures.

* `resolveAmpliconColours()` / `ampliconColours()`: configured colours kept, gaps filled from the
  qualitative palette without reuse, checked with `assertPaletteAccessible()`; `style$amplicons` is read
  when set (`projectPlotStyle()` is unchanged).
* `plotAssemblyAcross()`, `plotAlphaAcross()` (pair scatters with rho annotations, group means),
  `plotResponseEffectsAcross()` (identical results drawn once in the reference colour) and
  `plotCommunityAcross()` (R2 bars, DA hits/tested tiles). Each uses `selected` rows only and returns
  `NULL` when there are none.

# spadesBioInfo.viz 0.4.1

Fixes to the bin figures; defaults unchanged except where noted.

* `plotBinHeatmap()`: new `fillTitle` argument for the legend title (default `"value"`, as before).
  Marked tiles get a black dot with a white outline (shape 21), visible on dark tiles. Stops with a
  clear message on a duplicate (row, column, panel) in `values` or duplicates in `rowOrder`.
* `plotBinCircle()`: the values ring is grey35 (it was the reference grey60, too close to the grey70
  of NA classes). A zero change has no direction colour (grey50, not in the legend). A marked bar's
  dot stays inside its ring at the full domain. Tip labels are slightly larger. Stops with a clear
  message on duplicate tips in `tiles` or `bars`, and on an empty `changes` (it gave a -Inf warning
  and a "±0" caption).
* Both keep empty factor levels: a column, ring, part or class whose values are all missing is drawn
  empty instead of dropped.
* Note: each circle's change domain is its own, so two circles are not comparable with each other;
  the heatmap shares one colour scale across its panels.

# spadesBioInfo.viz 0.4.0

Additive: a bin heatmap and a circular bin tree.

* New `plotBinHeatmap()`: rows by columns of signed values, one column panel per `panel`, rows top to
  bottom in `rowOrder` (else first appearance), row labels for 60 rows or fewer. Fill is the
  diverging palette on the signed square root, symmetric about 0, with untransformed legend labels; a
  dot marks each `marked` tile. The caption gets the transform sentence appended.
* New `plotBinCircle()`: an `ape` tree as a fan with rings keyed by tip label: class tiles (NA in
  grey70, named `naLabel`), bars, stacked parts, and one signed change ring per `ring` level. Change
  bars share one symmetric domain on the signed square root, start at each ring's zero line, point
  outward for increases and inward for decreases, and get a grey10 outline when marked. The rings are
  plain ggplot2 geoms in ggtree's fan data space (no ggtreeExtra), so equal values have equal lengths
  in every ring. Needs the Suggests packages ggtree and ggnewscale (clear error otherwise).
* Both set `attr(, "saveSize")`, the saved size in inches, which `spadesBioInfo.core::saveResult()`
  (0.1.57) uses; captions are wrapped to that width.

# spadesBioInfo.viz 0.3.0

Additive: generic plots for comparing test methods and showing unit-level values.

* New `plotTestMethodComparison()`: per setting, -log10 p of a reference setting (doubled, floored at
  `bootFloor`) against the setting's own -log10 p (floored at the row's `min_p`), coloured by scale,
  dashed lines at 0.05 and one floor line per setting at its smallest `min_p` (`min_p` varies per row,
  so drawing each distinct value gave dozens of lines per panel).
* New `plotGroupUnitValues()`: group values with intervals plus one point per unit; with `pairedBy`,
  lines join the units of a stratum that has exactly one unit per group.
* New `plotPermNull()`: permutation null histograms per setting, comparison and process, with the
  observed value (first draw) marked.

# spadesBioInfo.viz 0.2.2

Bug fix: `checkPalette(type = "diverging")` missed non-mirrored cross-arm collisions.

* The `mirrored_pair_delta_e` rows (which compared only `cols[i]` with `cols[n + 1 - i]`) are
  replaced by `cross_arm_delta_e`: every left-arm colour against every right-arm colour (the
  middle excluded for odd `n`), one row per vision type (normal, deutan, protan, tritan), Delta E
  >= `minDeltaE`. A palette such as `c("#0072B2", "#56B4E9", "#FFFFFF", "#0072B2", "#000000")`,
  whose entries 1 and 4 are identical, now fails. The default `divergingPalette(projectPlotStyle(), 7)`
  still passes (cross-arm minimum Delta E: normal 33.9, deutan 32.6, protan 25.8, tritan 41.2).

# spadesBioInfo.viz 0.2.1

Additive: reusable palette accessibility checks and an ordered default palette.

* New `simulateVision()`, `paletteDistinctness()`, `checkPalette()` and `assertPaletteAccessible()`:
  colour-vision-deficiency (deutan, protan, tritan, greyscale) checks on CIELAB Delta E 76, for any
  project to call from its own tests.
* `projectPlotStyle()` gains `sequential = "Batlow"`; new `sequentialPalette(style, n)`.
* `groupPalette(style, levels, ordered = FALSE)`: with `ordered = TRUE`, levels not fully named in
  `groupColours` get the sequential palette instead of the qualitative one.

# spadesBioInfo.viz 0.2.0

Breaking: the package no longer carries any study-specific names, colours or positions.

* `projectPlotStyle(groupColours = NULL)` takes the group colours from the caller. The list is now
  `theme`, `groupColours`, `qualitative`, `diverging`, `referenceLine`; `theme`, `qualitative`,
  `diverging` and `referenceLine` are unchanged.
* `groupPalette()` returns `style$groupColours[levels]` when every level is named in `groupColours`,
  otherwise the qualitative palette in level order (as before).
* Removed: `treatmentPalette()`, `treatmentPositions()` and the style fields `treatmentColours`,
  `treatmentGradient`, `treatmentPositions`. Disturbance positions move to the study config.
