# main predict error messages are stable

    Code
      predict(fit, nd, type = "paramz")
    Condition
      Error in `predict()`:
      ! `type` must be one of "response", "params", "quantile", "interval", "dist", "prob", "class".
      x You supplied "paramz".
      i Did you mean "params"?

---

    Code
      predict(fit, nd, type = "quantile", probs = c(0.5, 1.2))
    Condition
      Error in `predict()`:
      ! `probs` must be a non-empty numeric vector with values in (0, 1).
      x You supplied a double vector of length 2.

---

    Code
      predict(fit, nd, type = "interval", level = 1)
    Condition
      Error in `predict()`:
      ! `level` must be a single number in (0, 1).
      x You supplied `1`.

---

    Code
      predict(fit, nd, n_iter = 20)
    Condition
      Error in `predict()`:
      ! `n_iter` must not exceed the number of iterations in the fit.
      x You supplied 20, but `object` has 8 iterations.
      i Use a value of at most 8.

---

    Code
      predict(fit)
    Condition
      Error in `predict()`:
      ! `newdata` is required.
      x You did not supply `newdata`.
      i Training data are not stored in the model, so `newdata` is required.

---

    Code
      predict(fit, 1:3)
    Condition
      Error in `predict()`:
      ! `newdata` must be a data frame or tibble.
      x You supplied an integer vector of length 3.

---

    Code
      predict(fit, nd[c("x", "g")])
    Condition
      Error in `predict()`:
      ! `newdata` is missing 1 column used by the model.
      x Missing: `z`.
      i Supply every column that was used for training.

---

    Code
      predict(fit, nd, type = "prob")
    Condition
      Error in `predict()`:
      ! `type = "prob"` is only available for classification distributions.
      x The model uses the "normal" distribution.
      i Use `type = "response"`, `"params"`, `"quantile"` or `"interval"`.

