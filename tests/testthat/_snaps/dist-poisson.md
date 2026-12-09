# poisson error messages are stable

    Code
      d$check_y(c(1, 1.5, -1, 2))
    Condition
      Error:
      ! `y` must be a non-negative integer vector (counts) for the poisson distribution.
      x You supplied 2 values that are not a non-negative integer (first: 1.5).

---

    Code
      d$check_y(c(0, 0, 0))
    Condition
      Error:
      ! `y` must have a positive mean for the poisson distribution.
      x All 3 responses are zero, so the rate is not identifiable.

