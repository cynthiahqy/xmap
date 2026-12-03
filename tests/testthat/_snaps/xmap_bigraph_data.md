# invalid orders give informative errors

    Code
      xmap_bigraph_data(abc_xmap, order = "random")
    Condition
      Error in `xmap_bigraph_data()`:
      ! `order` must be one of "appearance", "split_first", or "barycentre", not "random".
    Code
      xmap_bigraph_data(abc_xmap, order = 1)
    Condition
      Error in `xmap_bigraph_data()`:
      ! `order` must be a string, a function, or a list, not a number.
    Code
      xmap_bigraph_data(abc_xmap, order = list(from = c("a", "b")))
    Condition
      Error in `xmap_bigraph_data()`:
      x `order`'s from must list every .from code exactly once.
      i Missing: "c" and "d".
    Code
      xmap_bigraph_data(abc_xmap, order = list(from = c("a", "b", "c", "zz"), to = c(
        "AA", "BB", "CC", "DD", "EE")))
    Condition
      Error in `xmap_bigraph_data()`:
      x `order`'s from must list every .from code exactly once.
      i Missing: "d".
      i Not in the crossmap: "zz".

