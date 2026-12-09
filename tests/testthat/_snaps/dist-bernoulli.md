# bernoulli error messages are stable

    Code
      d$check_y(factor(c("a", "b", "c")))
    Condition
      Error:
      ! `y` must have exactly two classes for the bernoulli distribution.
      x You supplied a factor with 3 levels: "a", "b", "c".

---

    Code
      d$check_y(factor(c("a", "b", "a"), levels = c("a", "b", "c")))
    Condition
      Error:
      ! `y` must have exactly two classes for the bernoulli distribution.
      x You supplied a factor with 3 levels: "a", "b", "c".
      i Unused level: "c". Drop it with `droplevels()`.

---

    Code
      d$check_y(c(1, 1, 1))
    Condition
      Error:
      ! `y` must have exactly two classes for the bernoulli distribution.
      x Only one class is present: "1".

---

    Code
      d$check_y(c(0, 1, 2))
    Condition
      Error:
      ! A numeric `y` must contain only 0 and 1 for the bernoulli distribution.
      x You supplied 1 other value (first: 2).
      i Use a factor with two levels to name the classes.

---

    Code
      d$check_y(factor(c("no", "maybe")), levels = c("no", "yes"))
    Condition
      Error:
      ! The validation response has classes that were not seen in training.
      x Unseen: "maybe".
      i Training classes: "no", "yes".

