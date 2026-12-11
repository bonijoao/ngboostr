# print and summary output is stable

    Code
      print(fits$normal)
    Output
      <ngboostr> NGBoost model
        Distribution:   Normal
        Iterations:     5 used of 5 fitted
        Learning rate:  0.1
        Train loss:     0.39063 (final)

---

    Code
      print(fits$bernoulli)
    Output
      <ngboostr> NGBoost model
        Distribution:   Bernoulli
        Iterations:     5 used of 5 fitted
        Learning rate:  0.1
        Train loss:     0.27919 (final)
        Classes:        no, yes

---

    Code
      print(with_validation())
    Output
      <ngboostr> NGBoost model
        Distribution:   Normal
        Iterations:     12 used of 12 fitted
        Learning rate:  0.1
        Train loss:     0.00571 (final)
        Val. loss:      0.34259 (at iteration 12)

---

    Code
      print(no_iterations())
    Output
      <ngboostr> NGBoost model
        Distribution:   Normal
        Iterations:     0 used of 0 fitted
        Learning rate:  0.01
        Train loss:     none (no iterations fitted)

---

    Code
      summary(fits$normal)
    Output
      <ngboostr> NGBoost model
        Distribution:   Normal
        Iterations:     5 used of 5 fitted
        Learning rate:  0.1
        Train loss:     0.39063 (final)
      
      Top variables by importance:
        loc
          x  0.986
          z  0.014
        log_scale
          x  0.874
          z  0.126

---

    Code
      summary(fits$poisson)
    Output
      <ngboostr> NGBoost model
        Distribution:   Poisson
        Iterations:     5 used of 5 fitted
        Learning rate:  0.1
        Train loss:     1.40727 (final)
      
      Top variables by importance:
        log_rate
          x  0.731
          z  0.269

# plot errors when there are no iterations

    Code
      plot(fit)
    Condition
      Error in `plot()`:
      ! There is no loss curve to plot.
      x The fit has no boosting iterations.
      i Lower `tol` or check the data and refit.

