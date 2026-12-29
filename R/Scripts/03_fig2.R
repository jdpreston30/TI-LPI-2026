#* 3: Figure 2
# Layout follows the SLAM deck pattern: panels from plot_* functions -> patchwork
# grid with a design string -> label_figure() (title + 0.5" margins + tags) ->
# fig_canvas() (8.5 x 11 page) -> print_to_png().
#! Requires 01_analysis.R (test_dedup).
#+ 3.1: Build panels
#- 3.1.1: Print-size text, shared by every panel
#! The plot functions' default (non-slide) sizes are 11-12 pt, which collide in a
#! one-third-page column. Applied per panel below so all four match.
#! Sets the .x/.y elements explicitly (the plot functions style axis.title.x etc.
#! directly, which outranks a plain axis.title), but skips any element a panel has
#! blanked on purpose (C's x title, D's y title), so they stay off.
fig2_text <- function(p) {
  sizes <- c(axis.text.x = 8, axis.text.y = 8, axis.title.x = 9, axis.title.y = 9,
             legend.text = 8, legend.title = 8.5)
  keep  <- !vapply(names(sizes), function(el) inherits(p$theme[[el]], "element_blank"), logical(1))
  els   <- lapply(sizes[keep], function(s) element_text(size = s))
  p + do.call(theme, els)
}
fig2_bar_label <- 2.8   # geom_text size (mm) of the % labels above bars, ~8 pt
#- 3.1.2: A — pulmonary AAST-OIS grade distribution (0-100% axis, matching B)
p2A <- plot_ordinal_distribution(
  test_dedup, "aast_lung_grade",
  x_title        = "Pulmonary AAST-OIS",
  roman_numerals = TRUE,
  uniform_color  = "#800017",
  label_size     = fig2_bar_label
) |> fig2_text()
#- 3.1.3: B — LPI type prevalence
p2B <- plot_injury_prevalence(test_dedup, uniform_color = "#113d6a",
                              label_size = fig2_bar_label) |> fig2_text()
#- 3.1.4: C — hemothorax vs irrigation volume (two-line x labels fit the column)
p2C <- (plot_volume_comparison(test_dedup) +
  scale_x_discrete(labels = c("HTX Volume" = "HTX\nVolume", "Irrigation Volume" = "Irrigation\nVolume"))) |>
  fig2_text()
#- 3.1.5: D — time from EMS activation to TI, vascular injuries highlighted
p2D <- plot_timing_vascular(test_dedup, version = 2) |> fig2_text()
#+ 3.2: Assemble
#- 3.2.1: Grid
#! Row 1 = A | B | C; B gets ~1.65x A's width because its three two-line category
#! labels ("Intrapulmonary Hemorrhage") need the room; C has two short bars and
#! gives some up. Row 2 = D, full width.
#! Row 3 (E) is an untagged spacer that holds the bottom of the page, so rows 1-2
#! keep a natural size instead of stretching to fill 11". HEIGHTS ARE RELATIVE:
#! patchwork divides by their sum, so changing one row resizes the others. To give
#! rows 1-2 more room, take it from E.
fig2 <- patchwork::wrap_plots(
  A = p2A, B = p2B, C = p2C,
  D = p2D,
  E = patchwork::plot_spacer(),
  design  = "ABC\nDDD\nEEE",
  widths  = c(1, 1.65, 0.85),
  heights = c(2.6, 2.8, 4.6)
)
#- 3.2.2: Title, page margins and panel letters
fig2 <- label_figure(fig2, "Figure 2")
#- 3.2.3: Place on the letter-size canvas (floated elements go here, in page inches)
fig2 <- fig_canvas(fig2)
#+ 3.3: Save
print_to_png(fig2, "Figure2", output_dir = config$paths$figures)
