# kiyonagalabviz

A ggplot2 theme, colour palettes, plot helpers and figure export in the
Kiyonaga Lab style.

## Installation

```r
# Requires R >= 4.1.0 and ggplot2 >= 4.0.0
install.packages("remotes")
remotes::install_github("vsc04/kiyonagalabviz")
install.packages("svglite")  # only needed to save .svg files
```

## Quick start

```r
library(kiyonagalabviz)
library(ggplot2)

sim <- simulate_lab_data()  # example pupil timecourses and accuracy

# 1) Timecourse, with the analysis window shaded
p <- plot_timecourse(sim$timecourse, "time", "pupil", group = "load",
                     palette = "skyblue_orange", window = c(3, 5)) +
  labs(x = "Time (s)", y = "Pupil size (mm)")
nice_save("timecourse.pdf", p, layout = "half col")

# 2) Bars: mean pupil size over 3-5 s, one row per subject and load
bars <- average_window(sim$timecourse, window = c(3, 5))
plot_bars(bars, "load", "pupil", group = "load", palette = "blue_yellow")

# 3) Scatter: pupil vs accuracy, with a linear fit per load
d <- merge(bars, sim$behavior, by = c("subject", "load"))
plot_scatter(d, "pupil", "accuracy", group = "load", fit = TRUE)
```

`average_window()` defaults (`value = "pupil"`, `time = "time"`,
`by = c("subject", "load")`) match the simulated data; set them for your own.

![Plot helper examples](man/figures/plot-types.svg)

## Core concepts

Column names are given as strings. Plot helpers return ggplots, so you can
add layers, labels and scales with `+`. `plot_layout()` assembles finished plots
into a gtable with fixed physical panel sizes.

| Argument | Controls | Examples |
|---|---|---|
| `group` | Colour | `group = "load"` |
| `subgroup` | Dark / light shade of each group colour | `subgroup = "session"` |
| `palette` | Colour set | `"accent"`, `"skyblue_orange"` |
| `error` | Error bars or ribbons | `"se"`, `"sd"`, `"ci"` (95%), `"none"` |
| `preset` | Panel shape (height / width) | `"bars"`, `"timecourse"`, `"scatter"` |
| `layout` (in `nice_save()`) | Exported figure size | `"half col"`, `"full col"`, `"slides"` |
| `point_preset` | Individual dots | `"grey_filled"`, `"colour_outlined"` |
| `legend` | Legend placement | `"inside"` (default), `"separate"`, `"none"` |

## Plot helpers

| Function | Draws | Default `preset` |
|---|---|---|
| `plot_timecourse()` | Mean lines with error ribbons; optional shaded `window` | `timecourse` |
| `plot_lines()` | Mean lines; optional `rolling_window` and `subject` averaging | `timecourse` |
| `plot_bars()` | Mean bars, error bars and individual dots | `bars` |
| `plot_means()` | Mean points, error bars; optional dots and `mean_line` | `bars` |
| `plot_connected_means()` | Mean points and error bars connected across discrete x values per group/subgroup | `scatter` |
| `plot_boxplots()` | Median, IQR, 1.5 IQR whiskers and individual dots | `bars` |
| `plot_paired()` | Each subject's means connected across conditions | `scatter` |
| `plot_scatter()` | One point per row; optional linear fit per group (`fit = TRUE`) | `scatter` |
| `plot_predictions()` | Fitted lines with confidence bands and binned means | `scatter` |
| `plot_histogram()` | Histogram; optional density curve | `distribution` |
| `plot_density()` | Weighted or precomputed densities, reference lines | `distribution` |
| `plot_heatmap()` | Borderless tiles with a continuous colour bar | `heatmap` |

- `error` defaults to `"se"`; `plot_predictions()` uses `"ci"`, and
  `plot_timecourse()` has no `"none"` option.
- `palette` defaults to `"accent"`; `plot_bars()` uses `"greys"`,
  `plot_heatmap()` uses `"blue_yellow_continuous"`.
- Without `group`, plots are drawn in grey and `palette` is ignored
  (except heatmaps).

```r
plot_means(bars, "load", "pupil", group = "load", show_points = TRUE,
           mean_line = TRUE)
plot_paired(bars, "load", "pupil", subject = "subject")
plot_lines(sim$timecourse, "time", "pupil", subject = "subject",
           group = "load", rolling_window = 0.1)
plot_predictions(mtcars, "wt", "mpg", group = "am", bins = 5)

# Heatmap: one row per x/y cell; group / subgroup become facet rows / columns
map <- expand.grid(x = -5:5, y = -5:5)
map$value <- with(map, x * exp(-(x^2 + y^2) / 8))
plot_heatmap(map, "x", "y", "value", palette = "blue_red_continuous",
             midpoint = 0)
```

![Heatmap examples](man/figures/heatmaps.svg)

`plot_connected_means()` uses the same point and error-bar style as `plot_means()`.
Each group/subgroup has its own connecting line. Numeric x values are ordered
from low to high and spaced equally; use a factor to set a custom order.
Lines join observed means without fitting or smoothing. `error`, `show_points`,
`point_preset`, `point_style` and `legend` work as in `plot_means()`.

```r
d <- expand.grid(subject = 1:6, time = c(0, 2, 5),
                 task = c("A", "B"), session = c("first", "second"))
d$value <- with(d, time + subject / 3 + (task == "B") + (session == "second"))
plot_connected_means(d, "time", "value", group = "task", subgroup = "session",
                palette = "blue_yellow_2", error = "ci")
```

## Colours

![Palettes](man/figures/color-palettes.svg)

- **Discrete:** `sunset`, `sunset_light`, `greys`, `accent`.
- **With light shades** (for `group` + `subgroup`): `accent_2`, `accent_3`,
  `green_purple`, `green_purple_2`, `green_purple_3`, `skyblue_orange`,
  `blue_yellow`, `blue_yellow_2`, `moss_stone`. Each has a `_light` variant;
  `accent_3` also has `_med`.
- **Continuous:** `blue_yellow_continuous` (sequential),
  `blue_red_continuous` (signed; use with `midpoint = 0`).

`group` picks the colour and `subgroup` the shade: the first subgroup level is
dark, the second light. This needs a palette with light shades and two
subgroup levels (three for `accent_3`).

```r
d2 <- expand.grid(task = c("A", "B"), session = c("first", "second"),
                  subject = 1:4)
d2$value <- seq_len(nrow(d2))
plot_bars(d2, "task", "value", group = "task", subgroup = "session",
          palette = "blue_yellow_2")
```

The theme and scales work with any ggplot:

```r
ggplot(mtcars, aes(wt, mpg, colour = factor(cyl))) +
  geom_point() +
  scale_colour_kiyonaga("accent") +   # discrete = FALSE for continuous
  theme_kiyonaga(preset = "scatter")
```

`preview_kiyonaga_palettes()` shows all palettes in R.

## Grouped densities and reference lines

![Grouped densities and reference lines](man/figures/density-references.svg)

`plot_density()` accepts observation weights and supplied reference positions.
Colour identifies the distribution group; line type identifies the reference.
This example shows two groups with a shared reference and group-specific references:

```r
set.seed(24)
d <- expand.grid(observation = 1:100, task = c("A", "B"))
d$task <- factor(d$task, levels = c("A", "B"))
d$value <- rnorm(nrow(d), sd = .65) + ifelse(d$task == "A", -.35, .8)
d$weight <- 1 + d$observation %% 3
references <- data.frame(
  xintercept = c(0, -.2, .9),
  label = c("Probed reward", rep("Mean sibling reward", 2)),
  group = c(NA, "A", "B"))
p <- plot_density(d, "value", group = "task", weight = "weight",
  palette = "skyblue_orange", references = references,
  reference_linetypes = c("Probed reward" = "dashed", "Mean sibling reward" = "dotted"),
  group_legend_title = "Task", reference_legend_nrow = 2) +
  ggplot2::labs(x = "Value", y = "Density")
figure <- plot_layout(list(p), panel_width = 45, panel_height = 30,
  legend = "shared", legend_position = "bottom")
nice_save("densities.pdf", figure)
nice_save("density-legend.pdf", plot_legend(figure))
```

- Reference positions are supplied explicitly. Missing `group` draws a shared
  black line; other values match the curves' group levels. Missing/omitted facet
  selectors repeat across panels. With subgroups, use combined levels such as
  `"A / first"`. Factor levels fix colours even when a group is absent.
- `reference_colour`, `reference_linewidth` and `reference_alpha` set line
  defaults; optional reference columns `linewidth` and `alpha` override per line.
  `linetypes = c(A = "solid", B = "dashed")` controls curve styles separately.
- `group_legend` and `reference_legend` toggle the two guides independently.
  Their `_title` and `_nrow` arguments set titles and row counts.
  `legend = "separate"` and `plot_legend()` also work on a single density plot.
- For custom estimates, use `plot_density(curves, "x", density_y = "density",
  group = "task")`. Values are drawn unchanged, including `NA` gaps; omit
  `weight`. Use `fill_alpha = 0` for outlines only.
- KDE weights are normalised within each group/facet. Automatic bandwidth
  selection ignores weights; `adjust` changes that bandwidth. Supply precomputed
  curves for other estimators. Reference lines leave estimation unchanged.
  Use `plot_zoom()` or coordinate limits for display changes; filtering or scale
  limits can change estimates and normalisation.


## Brackets, zooms and plot layouts

![Outside brackets and aligned panels](man/figures/annotations-layouts.svg)

`add_significance()` draws supplied comparisons above the panel without
extending the data scales. It performs no tests or p-value corrections.
`xmin`/`xmax` can be category names or numeric positions; `group1`/`group2`
identify dodged colour groups. With subgroups, use the combined legend names
(e.g. `"A / first"`). Facet columns select panels; omit them to repeat in all.

```r
p <- plot_means(mtcars, "cyl", "mpg")
p <- add_significance(p, data.frame(
  xmin = c("4", "4"), xmax = c("6", "8"), p = c(.03, .001)
))
```

Comparisons stack automatically. Use `label_format = "p"` for p-value labels,
or supply a `label` column for custom text. Optional comparison columns
`height`/`label_height` are mm above the panel; `label_x` sets horizontal label
position. `spacing`, `step`, `tip_length`, `linewidth` and `text_size` control
appearance (text size is in points). Lines are horizontal by default;
`tip_length > 0` adds short vertical tips. Add facets and scales before annotations.

Zoom helpers preserve the source data, statistics, ribbons and segment groups.
Limits change coordinates only, so rolling windows and fitted curves still use
the full source data. Existing scale limits/filtering cannot be undone.

```r
curve <- plot_lines(sim$timecourse, "time", "pupil", subject = "subject",
                    group = "load", rolling_window = .1)
main <- add_zoom_box(curve, xlim = c(3, 5), ylim = c(3, 4))
zoom <- plot_zoom(curve, xlim = c(3, 5), ylim = c(3, 4), yintercept = 3.5)
inset <- plot_zoom(curve, c(3, 5), c(3, 4), inset = c(.55, .55, .98, .98))
```

`colour`, `fill`, `alpha`, `linewidth` and `linetype` style the selection box;
zoom borders can match it. Both helpers accept reference-line positions.
Separate zoom panels support facets; insets require a single main panel.
Set `inset_aspect_ratio = height / width` to match the inner-panel shape of a
separate zoom; scale both dimensions of its inset bounds together.

`plot_layout()` combines independently created plots into one figure, including
different plot types. It accepts package plots and ordinary ggplots. Faceting
(in the next section) instead splits one plot’s data into subplots with the
same plot type and layers.

`panel_width` is one physical size or one per column; `panel_height` is one
or one per row.
These sizes apply to **inner plotting regions**, including each facet, rather
than labels or legends. The canvas grows to fit labels, legends and brackets.

```r
figure <- plot_layout(list(main, zoom), ncol = 2,
  panel_width = c(45, 30), panel_height = 35, units = "mm",
  legend = "shared", legend_position = "bottom", legend_nrow = 2,
  labels = c("A", "B"))
nice_save("figure.png", figure)
nice_save("figure.pdf", figure)
nice_save("legend.pdf", plot_legend(figure))
```

Use `design = matrix(c(1, 3, 2, 4), nrow = 2, byrow = TRUE)` for explicit
arrangements; each plot occupies one cell. `share_x`/`share_y` default to `FALSE`.
Sharing requires matching axis titles, scale types, transformations and
discrete category order; incompatible axes error. `axes = "collect"` hides
redundant interior axes only along shared dimensions. Statistics remain unchanged.

Shared legends keep distinct titles separate and reject conflicting guides with
the same title. `legend = "separate"` collects a legend for `plot_legend()`
without drawing it. Set fonts/themes on source plots before assembly. Facet
counts must match within layout rows/columns; fixed coordinate aspect ratios
must agree with the requested sizes. Zooms and brackets require unflipped
Cartesian coordinates. See each helper's help page for all arguments.

## Faceting rolling averages

![Rolling-average facet grid](man/figures/rolling-facets.svg)

Use `facet_grid()` to split one data frame into panels. Column labels appear
at the top and row labels at the right, without boxes. With `scales = "free"`,
x ranges are shared within each column and y ranges within each row. Only
outer axes are drawn, so the panels in a column use one bottom x axis and
those in a row use one left y axis.

```r
d <- expand.grid(subject = 1:8, time = 0:40,
                 task = c("A", "B"), session = c("Early", "Late"),
                 duration = c("Short", "Long"))
d$time <- d$time / 8 * ifelse(d$duration == "Short", 1, 2)
d$value <- with(d, 1 + .4 * sin(time / 2) + .25 * (task == "B") +
                  1.5 * (session == "Late") + .12 * sin(subject))

p <- plot_lines(d, "time", "value", subject = "subject", group = "task",
                rolling_window = .5, palette = "skyblue_orange") +
  ggplot2::labs(x = "Time", y = "Value", colour = "Task", fill = "Task") +
  ggplot2::facet_grid(rows = ggplot2::vars(session),
                     cols = ggplot2::vars(duration),
                     scales = "free", axes = "margins")
figure <- plot_layout(list(p), panel_width = 35, panel_height = 25,
                      legend = "shared", legend_position = "right")
nice_save("rolling_facets.pdf", figure)
```

Other arrangements use the same rolling-average helper:

| Arrangement | Facet specification | Example |
|---|---|---|
| One row | `facet_grid(cols = vars(duration), scales = "free_x")` | [Preview](man/figures/rolling-facets-row.svg) |
| One column | `facet_grid(rows = vars(session), scales = "free_y")` | [Preview](man/figures/rolling-facets-column.svg) |
| Grid | `facet_grid(rows = vars(session), cols = vars(duration), scales = "free")` | Shown above |

For the single-row example, select the Early session before plotting; for the
single-column example, select the Long duration. This avoids averaging over an
omitted condition. Rolling means and intervals are computed separately within
each facet and group, with the same subject weighting and window width.
`scales = "fixed"` instead shares both ranges across every panel. Factor levels
control row and column order. Facet sharing is independent of `plot_layout()`'s
`share_x`/`share_y`, which synchronise ranges across separate plot objects.


## Figure size and export

![Panel ratios and figure layouts](man/figures/plot-presets.svg)

| `preset` | Panel height / width |
|---|---|
| `bars` | 3.10 / number of bars, mean points or boxes |
| `bars_tall` | 6.16 / number of bars, mean points or boxes |
| `timecourse` | 0.68 |
| `scatter` | 0.92 |
| `distribution`, `heatmap` | 1 |

| `layout` | Fixed size (inches) | Base text |
|---|---|---|
| `"full col"` (default) | 3.6 wide | Plot's own (8 pt) |
| `"half col"` | 1.8 wide | Plot's own (8 pt) |
| `"full page"` | 7.2 wide | Plot's own (8 pt) |
| `"tiny"` | 1.0 wide | 6 pt |
| `"slides"` | 4.4 high | 14 pt |

`plot_means()` and `plot_boxplots()` use `preset = "bars"` by default; choose
`"bars_tall"` for a taller panel. Count means or boxes across x/group/subgroup
combinations, excluding individual dots. `nice_save()` uses the largest count per facet panel; `n_bars` overrides it.

- The other dimension follows from the panel ratio.
- Tick and legend labels are 85% of the base text size.
- `font_size` overrides the text size; `custom = c(width, height)` sets the
  size in inches.
- Point sizes and line widths are not rescaled between layouts.
- `.pdf` is the preferred format; `.svg` needs svglite.

## Legends

`legend = "separate"` hides the legend so it can be saved on its own:

```r
p <- plot_means(bars, "load", "pupil", group = "load", legend = "separate")
nice_save("means.svg", p, layout = "half col")
nice_save("means_legend.svg", plot_legend(p))
```

## Individual dots and ticks

| `point_preset` | Appearance | Size | Alpha |
|---|---|---|---|
| `"grey_filled"` (bars, means, boxplots default) | Solid grey | 1 | 0.6 |
| `"colour_outlined"` (scatter default) | Group colour, grey outline | 1.5 | 0.8 |
| `"colour_filled"` | Solid group colour | 1 | 0.6 |
| `"grey_small"` | Small, faint grey | 0.5 | 0.4 |
| `"colour_small"` | Small, faint group colour | 0.5 | 0.4 |
| `"charite"` | White fill, dark grey outline | 1 | 0.8 |

![Individual-dot presets](man/figures/point-presets.svg)

`point_style` overrides single settings (`size`, `shape`, `fill`, `colour`,
`alpha`, `stroke`). Ticks are off by default:

```r
plot_bars(bars, "load", "pupil", point_style = list(size = 1.5))
plot_bars(bars, "load", "pupil", ticks = "inside", tick_length = 2)
```

## Statistical notes

- Error bars and ribbons are computed across input rows. Average to one row
  per subject and condition first (e.g. with `average_window()`), or use
  `subject` in `plot_lines()` and `plot_paired()`.
- Fits in `plot_scatter()` and `plot_predictions()` are made separately per
  group, treat rows as independent and do not test interactions.
- For intervals from your own model (e.g. a mixed model), pass a data frame
  of predictions with `lower` and `upper` columns to
  `plot_predictions(predictions = ...)`.

## Other functions

- `kiyonaga_colors`, `kiyonaga_palettes`, `kiyonaga_palette_groups`,
  `make_kiyonaga_palette()`: raw colours and palette functions.
- `kiyonaga_plot_presets`, `kiyonaga_point_presets`: all preset settings.
- `mean_sd()`, `mean_ci()`: for `stat_summary(fun.data = ...)`.
- `simulate_lab_data()`, `average_window()`: example data and window
  averaging.

See each function's help page (e.g. `?plot_predictions`) for all arguments.

## Development

```r
# install.packages("devtools")
```

1. Open `kiyonagalabviz.Rproj`, so R starts in the right folder.
2. Edit files in `R/`.
3. Run `devtools::load_all()` to try your changes.
4. Run `devtools::document()` after changing any `#'` comments.
5. Run `devtools::test()`, then `devtools::check()` before you push.
6. Commit and push:

```bash
git add -A
git commit -m "Short description of the change"
git push
```

See [DEVELOPMENT.md](DEVELOPMENT.md) for setup, adding palettes and troubleshooting.

Package structure adapted from [`charite`](https://github.com/johannesjuliusm/charite)
by Johannes Julius Mohn (MIT licence).
