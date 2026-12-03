# Plan: visualisation helpers for xmap (issue #3)

Status: **draft for discussion** — nothing implemented yet.

### Decisions so far (2026-12-04)
- **Naming:** `plot_xmap_<form>()` helpers; prep helpers `xmap_<form>_data()`, `xmap_link_types()` (§4 option C).
- **Dependencies:** plotting lives in xmap; **ggplot2 moves to Imports**. ggforce/ggrepel stay in **Suggests**, guarded by `rlang::check_installed()`; no ggraph/tidygraph.
- **Scope (#3):** bigraph + incidence matrix + diagnostics plot. Sequence/collection plots (B1–B3) → **follow-up issue**. Outgoing-weight bar (A7a) **dropped** — it only exists as agent output in `rb59-dashboard-ablation/arms/B`, not an author design.
- **List arguments:** **chart-focused** (grouped by what the reader sees), plus generic `.theme` / `.other`. `scale_y_reverse()` is fixed, not exposed.
- **Node ordering:** pluggable — `order =` takes a built-in name or a user function (§3.1).
- **Layer data binding:** **selector functions** (§5.2) — one long layout tibble; layers pick rows via exported selectors, e.g. `geom_label(data = xmap_nodes())`. Document that a bare `+ geom_text()` draws over all elements.
- **`autoplot` branch (#6):** close rather than rebase; lift ideas (matrix theme, multi-column key collapse, `plot_type` dispatch) into the new helpers.
Related: #3 (port vis vignette), #6 (autoplot branch), #22 (graph repr + deps), #38/#40 (sequences), #51 (bigraph arrows, done).

Design basis: SEPARATE / EXPOSE / DOCUMENT from
[*Design Principles for Plot Helper Functions*](https://www.cynthiahqy.com/posts/ggplot-helper-design/)
and the `ggplot2-refactor` skill (layer- vs chart-focused list arguments, removal semantics).

---

## 1. Inventory of existing crossmap plots

Sources searched: `collection_crossmap-images`, `TALKS/*`, `PUBLICATIONS/*`, `EXAMPLES/*`,
`SOFTWARE/{xmap-project, conformr-project, old-conformr-pkg, viz-panel-maps, ggtilematrix}`,
and xmap branches `autoplot`, `test-skill-{chart,layer,heatmaps}`, `examine-crossmaps-xmap-weight-type`.

xmap currently **exports no plotting function**. The only live helper is
`plot_xmap_bigraph()` in a hidden chunk of `vignettes/applying-crossmaps.Rmd`.

### A. Single crossmap (candidates for package helpers)

| # | Plot | Encodes | Tooling | Existing code | Input |
|---|---|---|---|---|---|
| A1 | **Bigraph, diagonal + arrows** (current) | sources left / targets right; dashed = fractional, solid = unit; alpha = weight; colour by `.from`; split weights labelled (ggrepel) | ggforce, ggrepel | `plot_xmap_bigraph()` (vignette); refactors `gg_link_xmap_nodes()` + `calc_bigraph_layout()` (test-skill-chart), `gg_diagonal_bigraph()` (test-skill-layer) | `xmap_tbl` |
| A2 | Bigraph, sigmoid (original) | as A1 + **italic = split source**, target fill = "contains split" vs "aggregation only" | ggbump | `plt_pm_sigmoid()`, `plt_pm_df()`, `plt_xmap_bigraph()` + `.bigraph_add_*` prep helpers (xmap-project `vis-xmaps.Rmd`); images in visxprov23, ASC poster | edge list |
| A3 | Bigraph, sugiyama | `ggraph` layout (reduces crossings); fill by connected component; target alpha = in-degree; `coord_flip` | ggraph, tidygraph | `autoplot.xmap(plot_type = "bigraph")` (`autoplot` branch, 7964efa — removed from main; deps never declared); 8 copies in talks | `tbl_graph` |
| A4 | **Incidence matrix** | `.from` rows × `.to` cols; fill = unit/fractional/none; weight as text | ggplot2 `geom_tile` | `autoplot(plot_type = "matrix")`, `plt_xmap_ggmatrix()`, `plt_inc_long_mtx()`, `ggtilematrix::gg_tilematrix.matrix()` (already `.geom/.scale_coord/.theme`) | `complete(from, to)` |
| A5 | Bigraph + description table | A2 with a side table of code labels | ggbump + table (hand-assembled) | none | edge list + labels |
| A6 | Matrix/bigraph + input data, offending row highlighted | validation failure (uncovered key, NA) | patchwork, gt/tinytable | `collection_crossmap-images/src/diagram_patchwork.R`, `plot_df_as_tilematrix()` | xmap + data |
| A7 | Outgoing-weight stacked bar; mass-preservation scatter; split histogram | weights sum to 1; source total vs allocated | `geom_col`, `geom_abline` | inline, agent-generated (`rb59-dashboard-ablation`, `paper_crossmap-def/examples/fairground-age-summary`) | xmap + counts |
| A8 | Alluvial / Sankey | ribbon width = weight | ggalluvial, ggsankey | `plot_xmap_alluvial()` (vignette, hard-coded axes); visxprov23 `_fig-blx.R` — **used as the counter-example** | edge list |

### B. Many crossmaps (sequences / collections)

| # | Plot | Tooling | Existing code |
|---|---|---|---|
| B1 | Sequential 3-column node-link (isiccomb → isic → isic3) + composed 2-column | D3/OJS | `crossmap-explorer/js/node-link.js` (`buildCrossmapNodeLink3Col`, `buildComposedNodeLink2Col`); Denver `buildBipartite` (orders sources by first target) |
| B2 | Collection country × year tile grid | ggplot2 | inline in `examine-compose-crossmaps.Rmd`; `gg_tile_isiccomb_shares()` (test-skill-heatmaps, example-specific) |
| B3 | Collection bars / waffle of link types | ggplot2 | inline in `examine-compose-crossmaps.Rmd` |

### C. Not code / out of scope
TikZ transform diagram (graph + matrix + list), grid console panels, hand-drawn/Keynote sketches.

### Conventions that recur across everything
- dashed = fractional weight, solid = unit weight
- italic (or emphasised) source label = split source
- target shading by in-degree (aggregation)
- rows in order of appearance; only ggraph-sugiyama and Denver's `buildBipartite` reduce crossings
- the vis-xmaps argument: bigraph > Sankey because variable link widths clutter crosswalks

---

## 2. Proposed scope for #3

**In:** A1 bigraph (absorbing A2/A3 encodings), A4 incidence matrix, B1 sequence node-link, B2/B3 collection overviews.
**Vignette only, not exported:** A8 alluvial (as the counter-example), A5/A6 composites via patchwork.
**Dropped:** A7a outgoing-weight bar (agent-generated, not an author design). A7c age-split histogram (paper_crossmap-def Fig. 3) is a *data-under-a-crossmap* plot — keep as a paper recipe for now.
**Caveats for B:** B1 currently exists only in D3 — an R version is new design work, and its input is an uncomposed sequence, i.e. it depends on #38's container. B2/B3 take a nested collection (`country, year, xmap`), not a single `xmap_tbl`, so they need their own input contract (and overlap #40).

---

## 3. Helper design per plot type (SEPARATE / EXPOSE / DOCUMENT)

### 3.0 Shared data-prep helper (SEPARATE)
One exported function that annotates links with everything every plot needs:

```r
<annotate>(.xmap)
#> .from .to .weight | link_type ("unit"/"fractional") | from_outdegree | to_indegree
#>                   | relation ("one-to-one", "one-to-many", "many-to-one", "many-to-many")
```
Reusable for summaries/tables, testable without plotting.

### 3.1 Bigraph
- **Data prep:** `xmap_bigraph_data(.xmap, order = "appearance")`
  → one long tibble (`element` = node/link/weight) with `x`, `y`, label face, link type.
- **Swappable ordering interface:** `order` accepts a string *or* a function.
  ```r
  # contract: takes the annotated links (xmap_link_types() output),
  # returns list(from = <.from codes in display order>, to = <.to codes in display order>)
  order_appearance(links)    # current behaviour (row order)
  order_split_first(links)   # split sources on top (vis-xmaps / visxprov23 convention)
  order_barycentre(links, sweeps = 4)  # base-R crossing reduction, no ggraph
  xmap_bigraph_data(x, order = "barycentre")            # by name
  xmap_bigraph_data(x, order = \(l) my_order(l))         # user-supplied
  xmap_bigraph_data(x, order = list(from = ..., to = ...))  # explicit manual order
  ```
  Exporting the built-ins lets users wrap/compose them; `plot_xmap_bigraph(order = )` passes through. The same contract can later serve the matrix (row/column order) and the sequence plots in the follow-up.
- **Fixed:** `aes()` on computed columns; `scale_y_reverse()` (moved to fixed — emptying it silently flips the diagram, the footgun both skill branches had to document).
- **Exposed scalars:** `arrow`/`arrow_gap`, `seed` (ggrepel).
- **List args (chart-focused proposal):**
  ```r
  .links   = list(ggforce::geom_diagonal(aes(linetype = link_type, alpha = .weight), arrow = ...)),
  .nodes   = list(geom_label(fill = "grey95")),
  .weights = list(ggrepel::geom_label_repel(size = 3)),   # split links only
  .theme   = list(theme_void(), theme(legend.position = "none")),
  .other   = list()
  ```
  Layer-focused alternative: `.geom`, `.scale_coord`, `.theme`, `.other`.

### 3.2 Incidence matrix
- **Data prep:** `<matrix layout>(.xmap)` = completed `.from × .to` grid + link type. (Could reuse/mirror `as_xmap_tbl.matrix()` as an `as.matrix.xmap_tbl()` round-trip.)
- **Fixed:** `aes(x = .to, y = .from)`, reversed y, x axis on top.
- **List args:** `.tiles`, `.weights` (geom_text), `.layout` (`coord_fixed()`), `.theme`, `.other`.
  Port from `ggtilematrix::gg_tilematrix.matrix()`, which already has this shape.

### 3.3 Outgoing-weight bar — DROPPED (kept for reference)
- **Data prep:** the shared annotate helper, filtered to split sources.
- **Fixed:** `aes(y = .from, x = .weight, fill = .to)`, `position_stack()`.
- **List args:** `.bars`, `.reference` (`geom_vline(xintercept = 1)`), `.theme`, `.other`.

### 3.3b Diagnostics plot (A6)
- `autoplot.xmap_diagnosis()` / `plot_xmap_diagnosis()`: matrix or bigraph with offending links/keys highlighted (uncovered key, NA, weights not summing to 1), optionally beside the input data (patchwork, Suggests).
- Data prep reuses `diagnose_*()` output — check what it currently returns per row before designing.
- List args: as matrix/bigraph plus `.highlight = list(...)`.

### 3.4 `autoplot.xmap_tbl(object, type = c("bigraph", "matrix", "weights"), ...)`
Thin dispatcher to the helpers, registered via `@exportS3Method ggplot2::autoplot`.

### DOCUMENT (all helpers)
Roxygen states: data-prep functions called; fixed components; default list contents verbatim (copy-pasteable); removal semantics of each list arg; how to add via `+` / `.other` (e.g. ggiraph).

---

## 4. Naming options

Existing exports are `verb_xmap()` (`apply_xmap`, `compose_xmap`, `validate_as_xmap`, `diagnose_*`).

| Option | Plot helpers | Data prep | Pros / cons |
|---|---|---|---|
| **A. `gg_<form>_xmap()`** | `gg_bigraph_xmap()`, `gg_matrix_xmap()`, `gg_weights_xmap()` | `layout_bigraph_xmap()`, `layout_matrix_xmap()`, `annotate_xmap_links()` | Matches `*_xmap` suffix; tab-completes by `gg_`; form-noun not verb |
| **B. `gg_<verb>_<noun>()`** (skill/ggtilecal convention) | `gg_link_xmap_nodes()`, `gg_tile_xmap_links()`, `gg_stack_xmap_weights()` | `calc_bigraph_layout()`, `calc_matrix_layout()`, `calc_link_types()` | Consistent with ggtilecal/talk; names describe the ggplot recipe; longer, less discoverable |
| **C. `plot_xmap_<form>()`** | `plot_xmap_bigraph()`, `plot_xmap_matrix()`, `plot_xmap_weights()` | `xmap_bigraph_data()`, `xmap_matrix_data()`, `xmap_link_types()` | Continues vignette name; `plot_` reads as base graphics |
| **D. `autoplot()` + prep only** | `autoplot(x, type = "bigraph")` only | `fortify`-style: `fortify_xmap_bigraph()` … | Smallest API; customisation only by `+`, can't expose list args cleanly through `...` |
| **E. ggplot2-extension style** | `geom_xmap_links()`, `geom_xmap_nodes()`, `stat_bigraph()` | — | Most composable; ggproto cost (the blogpost's "infinitely more elegant but hard" path) |

Possible mix: B or A for helpers **plus** `autoplot()` as the one-liner entry point.

---

## 5. Other implementation design considerations

1. **Dependencies.** ggplot2 → Imports or Suggests + `rlang::check_installed()`? ggforce/ggrepel in Suggests (already are). Avoid ggraph/tidygraph (ties into #22's dependency-scope decision). Or: separate companion package (`ggxmap`, à la ggtilematrix) to keep xmap's Imports lean for CRAN.
2. **Binding user layers to computed data.** Two prototypes exist:
   - test-skill-chart: internal `bind_layer_data()` copies ggproto layers and injects data/aes — users write plain `geom_label()`, but it pokes ggproto internals.
   - test-skill-layer: defaults carry `data = .layout$nodes` — user overrides must reproduce `data =`.
   - Third option: one long tibble with an `element` column and layers use ggplot2's function-data (`data = \(d) d[d$element == "node", ]`) via exported selector helpers (`xmap_nodes()`, `xmap_links()`).
3. **Node ordering / crossing reduction.** Appearance order is fine for toy examples; real crosswalks need split-first or a simple barycentre sweep (implementable in base R, no ggraph).
4. **Scaling to large crossmaps.** Rows grow linearly (bigraph) / quadratically (matrix); colour-by-`.from` breaks quickly. Consider a `filter`/component helper (plot one connected component, or the neighbourhood of chosen codes) and label truncation.
5. **Labels and descriptions.** Codes vs descriptive labels — accept a lookup table / `labels =` arg, or leave to the A5 patchwork recipe?
6. **Encoding defaults.** Adopt the recurring conventions (dashed = fractional, italic = split source, target shade = in-degree); weight label format (fraction vs percent); colour-blind-safe palette.
7. **Multi-column `.from` / `.to`.** autoplot branch collapsed keys with `"*"`; check against `multicol-support` branch.
8. **Theme functions.** Export `theme_xmap_bigraph()` / `theme_xmap_matrix()`, or just `theme_void()` defaults?
9. **Fate of the `autoplot` branch (#6).** Rebase vs cherry-pick ideas and close — 153 commits behind main.
10. **Testing.** vdiffr snapshot tests (Suggests) + unit tests on data-prep outputs.
11. **Vignette structure (Diátaxis).** Port `vis-xmaps.Rmd` as an explanation (why bigraph > Sankey) + how-to (customise via list args, add ggiraph); move `plot_xmap_bigraph()` out of `applying-crossmaps.Rmd`'s hidden chunk to the exported helper.
12. **Diagnostics link.** Should `diagnose_*()` output feed A6-style highlighting (e.g. `autoplot.xmap_diagnosis`)?

---

## 6. Proposed sequence

1. Decide naming + deps + layer-binding approach (this doc).
2. Shared annotate helper + bigraph layout helper + tests.
3. Bigraph helper (start from test-skill-chart / test-skill-layer) + replace vignette hidden chunk.
4. Matrix helper (port ggtilematrix shape).
5. Diagnostics plot + `autoplot.xmap_tbl()` / `autoplot.xmap_diagnosis()`.
6. Port vis vignette; NEWS bullet; close #6 with a pointer to this plan.
7. Open follow-up issue for sequence/collection plots (B1–B3), linked to #38/#40.
