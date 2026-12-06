# xmap_link_types() rejects non-xmap input

    Code
      xmap_link_types(demo$abc_links)
    Condition
      Error in `xmap_link_types()`:
      x `.xmap` must be an <xmap_tbl>, not a tibble.
      i Use `as_xmap_tbl()` to create one.

