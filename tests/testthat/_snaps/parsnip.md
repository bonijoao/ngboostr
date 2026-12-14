# ngboost_fit_xy() checks its input

    Code
      ngboost_fit_xy(x, mtcars$mpg, trees = 5)
    Condition
      Error in `ngboost.default()`:
      ! Unused arguments were supplied.
      x You supplied `trees`.
      i Check the spelling of the argument names.
    Code
      ngboost_fit_xy(x, mtcars$mpg, minibatch_frac = 20)
    Condition
      Error in `ngboost.default()`:
      ! `minibatch_frac` must be a single number in (0, 1].
      x You supplied `20`.

