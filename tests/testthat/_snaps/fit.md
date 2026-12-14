# main error messages are stable

    Code
      ngboost(y ~ x, toy(), learning_rate = -0.1)
    Condition
      Error in `ngboost()`:
      ! `learning_rate` must be a single number in (0, 1].
      x You supplied `-0.1`.

---

    Code
      ngboost(y ~ nope, toy())
    Condition
      Error in `ngboost()`:
      ! `formula` could not be evaluated with `data`.
      x object 'nope' not found
      i Check that every variable in the formula is a column of `data`.

---

    Code
      ngboost(y ~ x, data.frame(x = 1:10, y = 5))
    Condition
      Error in `ngboost()`:
      ! `y` must not be constant for the normal distribution.
      x All 10 responses equal 5, so the scale is not identifiable.

---

    Code
      ngboost(y ~ x, toy(), dist = "norml")
    Condition
      Error in `ngboost()`:
      ! `dist` must be one of "normal", "lognormal", "poisson", "bernoulli".
      x You supplied "norml".
      i Did you mean "normal"?

# stopping on a gradient that is not finite gives a warning

    Code
      invisible(fake_engine("gradient"))
    Condition
      Warning:
      Boosting stopped before `n_estimators` iterations.
      x The gradient of iteration 4 is not finite.
      i The model keeps the 3 iterations before it.
      i This can happen when the fit is nearly perfect. Try fewer iterations or a smaller `learning_rate`.

