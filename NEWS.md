# xmap (development version)

## Breaking changes

* `demo` has been rescoped to the objects the vignettes and the accompanying paper actually use. `demo$ctr_iso3c_pairs`, `demo$anzsco22_isco8_crosswalk` and `demo$anzsco22_stats` were removed; `demo$abc_links`, `demo$simple_links`, `demo$aus_state_pairs` and `demo$aus_state_pop_df` are unchanged (#61).

## New features

* New `xmap_link_types()` flattens an `xmap_tbl` into one row per link and classifies each link by weight type (unit or fractional), source out-degree, target in-degree and relation (one-to-one, one-to-many, many-to-one, many-to-many). It is the shared data-preparation step for the upcoming `plot_xmap_*()` helpers (#3).
* New `xmap_bigraph_data()` computes a two-column node-link (bigraph) layout for an `xmap_tbl` as one long tibble of node and link rows, without plotting it. Node order is pluggable via `order =`: a built-in (`order_appearance()`, `order_split_first()`, `order_barycentre()` for crossing reduction), your own ordering function, or an explicit list of codes. Selector helpers `xmap_nodes()`, `xmap_links()` and `xmap_weight_labels()` pick out rows for individual ggplot2 layers via their `data` argument (#3).
* New `plot_xmap_bigraph()` draws an `xmap_tbl` as a node-link diagram: arrows from each source to its targets, dashed for fractional weights, with split sources in italics and fractional weights labelled. Each visual element is a list argument (`.links`, `.nodes`, `.weights`, `.theme`, `.other`) with its default documented in full, so it can be restyled or dropped with `list()` without re-implementing the plot; `order =` is passed to `xmap_bigraph_data()`. ggplot2 is now in Imports; the default `.links` and `.weights` use ggforce and ggrepel (Suggests), prompting for installation only when used (#3).
* New `plot_xmap_matrix()` draws an `xmap_tbl` as an incidence matrix: sources as rows, targets as columns, link tiles filled by weight type and labelled with their weight, using the same list-argument design (`.tiles`, `.weights`, `.theme`, `.other`) and `order =` interface as `plot_xmap_bigraph()`. Its data step, `xmap_matrix_data()`, completes every source-by-target cell and marks it `"link"` or `"empty"`, so `xmap_links()` selects link cells here too (#3).
* New diagnostics plots draw what `diagnose_as_xmap_tbl()` and `diagnose_apply_xmap()` report, re-running the diagnosis from the same arguments. `plot_xmap_tbl_diagnosis()` shows candidate links as an incidence matrix with a row-sum column, outlining duplicate pairs, missing codes, missing or non-positive weights, and sources whose weights don't sum to one. `plot_apply_xmap_diagnosis()` draws the crossmap as a bigraph with data keys it doesn't cover added as unlinked source nodes, and keys with missing values marked. Their data steps are `xmap_tbl_diagnosis_data()` and `apply_xmap_diagnosis_data()`, with new selectors `xmap_problems()` and `xmap_row_sums()` (#3).
* New `autoplot()` method for `xmap_tbl` objects draws a bigraph (`type = "bigraph"`, the default) or incidence matrix (`type = "matrix"`), passing other arguments on to `plot_xmap_bigraph()` / `plot_xmap_matrix()`. `autoplot()` is re-exported, so it works without attaching ggplot2. This replaces the unmerged `autoplot` branch (#6) (#3).
* `demo$simple_stats` is a new part-to-whole array of counts over the `xcode` keys of `demo$simple_links`, so the two can be used together to demonstrate `apply_xmap()` end to end. Values are varied (100-700, totalling 2800) rather than flat, so that swapping the weight vectors between two source keys changes the output -- a flat-valued example cannot show that which source key carries which weights matters (#61).

## Bug fixes

* `apply_xmap()`, `validate_apply_xmap()` and `diagnose_apply_xmap()` now match `keys_from` against `.xmap$.from` by value only. Previously they also compared column names, so a key column named differently from the crossmap's source column (e.g. `keys_from = code` against `.from` named `xcode`) had every key reported as not covered. `keys_from` selecting more than one column is now an explicit error, pointing to `tidyr::pack()` for multi-column keys, rather than a misleading coverage failure (#66).

## Documentation

* New `vignette("visualising-crossmaps")` shows how to draw, untangle, check and restyle crossmap plots, and how the diagnostics plots locate problems before applying a crossmap. It replaces the visualisation vignette from the predecessor package, including its case for node-link diagrams over Sankey diagrams (#3).
* `vignette("applying-crossmaps")` now draws its node-link diagram with the exported `plot_xmap_bigraph()` instead of a hidden helper defined in the vignette (#3).
* The node-link diagram in `vignette("applying-crossmaps")` now draws each link as an arrow pointing from its `.from` key to its `.to` key, making the direction of the transformation explicit rather than leaving it to the left-to-right layout (#51).
* Added `inst/CITATION` so `citation("xmap")` and the pkgdown authors page cite the package with its CRAN DOI (<https://doi.org/10.32614/CRAN.package.xmap>), and added a DOI badge to the README (#60).
* `vignette("xmap")` renames *shared mass array* to **part-to-whole array**, matching the accompanying paper. No exported object carried the old term, so nothing is deprecated (#57).
* `vignette("xmap")` now states that values may be zero (a measured zero is an observation, distinct from a missing value), and explains why weights are restricted to `(0, 1]` rather than leaving it as an unexplained rule (#57).
* Removed bare GitHub issue references (e.g. `See #34.`) from roxygen docs, where they rendered as unresolvable plain text in `man/*.Rd`, on pkgdown, and on CRAN (#56).

# xmap 0.2.0

## New features

* `as_xmap_tbl()` gained a `matrix` method, so an adjacency matrix can be coerced directly into an `xmap_tbl` without first reshaping it to long format by hand. Column names default to `names(dimnames(x))`, falling back to `"rowname"`/`"colname"`/`"cell"`, and can be overridden via the new `from`/`to`/`weight_by` arguments (#32).
* `validate_as_xmap()` is a new generic (with `data.frame` and `matrix` methods) for cheaply checking whether links form a valid crossmap, without building a full diagnosis object.
* `validate_apply_xmap()` is the `apply_xmap()` equivalent of `validate_as_xmap()`: a cheap `TRUE`/`FALSE` check of whether data is conformable with an `xmap_tbl` (#45).
* `compose_xmap()` chains two crossmaps sharing an intermediate classification (`S -> M`, `M -> T`) directly into one (`S -> T`), without materialising intermediate values. Both inputs must already be valid crossmaps, and `xmap1`'s `.to` must be fully covered by `xmap2`'s `.from` (it aborts rather than silently dropping mass). Chain more than two crossmaps with `Reduce(compose_xmap, list(...))` (#32).
* New datasets:
  * `indstat` now covers 8 reporters (BRA, CHN, COL, DEU, JPN, ROU, USA, YEM; 17,365 rows, 1990-2013), chosen to illustrate both reconvergent splits (Colombia, imputed at 4 digits/exact at 3) and cross-boundary splits (Yemen, 95% crossing) once composed with `compose_xmap()` -- see `vignette("examine-compose-crossmaps")`.
  * `timor_occupn` is a ~1% sample (11,775 rows) of individual-level records from the Timor-Leste Population and Housing Census 2015, with original occupation codes (161 distinct values, ~67% missing) -- used in `vignette("extract-validate-existing")` to demonstrate recovering an implicit occupation-recoding script as an explicit crossmap.
* New vignettes:
  - `vignette("extract-validate-existing")`, on extracting and validating crossmaps from existing scripts, introducing the `timor_occupn` and `indstat` datasets.
  - `vignette("examine-compose-crossmaps")`, building on that to demonstrate grouped diagnostics and `compose_xmap()` across country/year groups (#32).
  - `vignette("applying-crossmaps")`, covering `apply_xmap()`'s coverage and missing-value guards (#43).

## Breaking changes

* `xmap_tbl()`, `as_xmap_tbl()`, `diagnose_as_xmap_tbl()`, and `validate_as_xmap()` now reject an individual `.weight_by` that is zero or negative, not just a `.from` whose weights fail to sum to one -- matching the crossmap definition's weight codomain of `(0, 1]` (#49).
* `xmap_tbl()`/`as_xmap_tbl()` now also check for missing `.from`/`.to` values (previously only `.weight_by` was checked), and abort with a single `abort_invalid_xmap` condition instead of four separate condition classes.
* `diagnose_as_xmap_tbl()` and `diagnose_apply_xmap()` now always return a single `xmap_diagnosis` object (`$valid`/`$details`), replacing inconsistent `TRUE`/`FALSE`/`invisible()`/side-effecting-message return contracts. Printing a diagnosis shows a readable pass/fail report.

## Minor improvements

* `compose_xmap()`'s docs note a known limitation: composed weights amplify floating-point drift relative to either input crossmap, so two individually-`tol`-valid crossmaps can compose into a result that fails that same `tol` (widen `tol` on the call if this happens).
* `validate_as_xmap()`'s `tol` argument is now visible on the generic itself, not just its methods.

# xmap 0.1.0

* Initial CRAN submission.

The `xmap` package implements the Crossmaps framework for transforming numeric data between statistical classifications.

Crossmap tibbles `xmap_tbl` encode instructions for transforming data associated with source classification codes to data indexed by target classification categories (e.g. agriculture (20%) -> fisheries) as `source`, `target` and `weight_by` links. There are two primary functions:

1. Creating crossmap tibbles from dataframes of links, and verifying they are valid transformations: 

`as_xmap_tbl(from = "source_classification", to = "target_codes" , weight_by = "distribution_shares)`

2. Using validated crossmaps to transform data:

`apply_xmap(.data = source_data, .xmap = source2target_crossmap, values_from = counts)`

This initial release also provides diagnostic functions to help debug any verification errors: `diagnose_as_xmap_tbl()` and `diagnose_apply_xmap()`
