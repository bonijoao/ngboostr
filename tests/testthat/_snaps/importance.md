# importance error messages

    Code
      ngboostr_importance(list(1))
    Condition
      Error in `ngboostr_importance()`:
      ! `object` must be a fitted `ngboostr` model.
      x You supplied a list of length 1.
      i Fit one with `ngboost()`.

---

    Code
      ngboostr_importance(fit, n_iter = 16)
    Condition
      Error in `ngboostr_importance()`:
      ! `n_iter` must not exceed the number of iterations in the fit.
      x You supplied 16, but `object` has 15 iterations.
      i Use a value of at most 15.

