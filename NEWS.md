# adas.utils 1.5.1

* Fixed a bug in Pareto charts that wrongly ordered the categories labels.

# adas.utils 1.5.0

* `ggTukey()` on data frames now supports grouped tibbles and a `.by` argument, like `dplyr::summarise()`; further grouping variables become facets. The `splt` argument is deprecated.
* Added `geom_tukey()` and `stat_tukey()` for Tukey's HSD plots as ggplot2 layers.
* Added a cheatsheet.

# adas.utils 1.4.1

Fixed URL in `examples_url` function, after quarto.pub shutdown announcement.

# adas.utils 1.4.0

* Added GGPlot2 compatible geometries for half-normal plots and Pareto charts

# adas.utils 1.3.0

* Adedd functions that simplify the use of scaled units on plots
* Imported `add_residuals` and `add_predictions` (with improvements) from the superseded `modelr` library

# adas.utils 1.2.1

Fixed errors in fp_augment_* functions when using `rep` argument and with scaled factors.

# adas.utils 1.2.0

* Added `expand.formula`

# adas.utils 1.1.4

* `fp_augment_*` functions now update scaled units

# adas.utils 1.1.3

* Added `battery` and `cotton` data frames

# adas.utils 1.1.2

* Improved how ggTukey deals with `conf.level` argument

# adas.utils 1.1.1

* Added missing red line at 0 on ggTukey plot when working on split data.

# adas.utils 1.1.0

* Added `ggTukey` functions for plotting Tukey's HSD tests via GGPlot2.

# adas.utils 1.0.0

* Initial CRAN submission.
