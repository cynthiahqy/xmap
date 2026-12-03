# xmap_matrix_data() validates order like the bigraph

    Code
      xmap_matrix_data(abc_xmap, order = list(from = "a", to = "AA"))
    Condition
      Error in `xmap_matrix_data()`:
      x `order`'s from must list every .from code exactly once.
      i Missing: "b", "c", and "d".

