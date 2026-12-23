# keys_from must select one column; multi-column keys are combined

    Code
      apply_xmap(two_keys, simple_xmap, values_from = xcode_mass, keys_from = c(xcode,
        code))
    Condition
      Error in `apply_xmap()`:
      x `keys_from` must select one column, not 2.
      i To match on several key columns, combine them into one first, e.g. with `tidyr::unite()`.
    Code
      validate_apply_xmap(two_keys, simple_xmap, values_from = xcode_mass, keys_from = c(
        xcode, code))
    Condition
      Error in `validate_apply_xmap()`:
      x `keys_from` must select one column, not 2.
      i To match on several key columns, combine them into one first, e.g. with `tidyr::unite()`.
    Code
      diagnose_apply_xmap(two_keys, simple_xmap, values_from = xcode_mass, keys_from = c(
        xcode, code))
    Condition
      Error in `diagnose_apply_xmap()`:
      x `keys_from` must select one column, not 2.
      i To match on several key columns, combine them into one first, e.g. with `tidyr::unite()`.

