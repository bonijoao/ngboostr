# lognormal error messages are stable

    Code
      d$check_y(c(1, 0, -2, 3))
    Condition
      Error:
      ! `y` must be positive for the lognormal distribution.
      x You supplied 2 values that are not positive (smallest: -2).

---

    Code
      d$check_y(c(2, 2, 2))
    Condition
      Error:
      ! `y` must not be constant for the lognormal distribution.
      x All 3 responses equal 2, so the scale is not identifiable.

