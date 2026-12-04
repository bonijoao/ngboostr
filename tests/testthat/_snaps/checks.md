# error messages are informative

    Code
      check_number(-0.1, "learning_rate", min = 0, include_min = FALSE, max = 1)
    Condition
      Error:
      ! `learning_rate` must be a single number in (0, 1].
      x You supplied `-0.1`.

---

    Code
      check_choice("nromal", c("normal", "poisson"), "dist")
    Condition
      Error:
      ! `dist` must be one of "normal", "poisson".
      x You supplied "nromal".
      i Did you mean "normal"?

---

    Code
      check_data_frame(matrix(1:4, 2), "data")
    Condition
      Error:
      ! `data` must be a data frame or tibble.
      x You supplied a matrix with 2 rows and 2 columns.

