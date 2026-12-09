# Extracted from test-bin-figures.R:123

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

# test -------------------------------------------------------------------------
v <- .heatValues()
v$column <- factor(as.character(v$column), levels = c("c3", "c1", "c2", "c4"))
v$panel <- factor(as.character(v$panel), levels = c("P1", "P2", "P3", "P4"))
b <- .builtQuiet(plotBinHeatmap(v))
expect_equal(b$layout$panel_scales_x[[1]]$get_limits(), c("c3", "c1", "c2", "c4"))
expect_equal(as.character(b$layout$layout$panel), c("P1", "P2", "P3", "P4"))
