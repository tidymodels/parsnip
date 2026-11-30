# glmnet prediction reports missing columns after fit_xy()

    Code
      predict(model, incomplete)
    Condition
      Error in `prepare_data()`:
      ! `new_data` is missing predictors used for fitting.
      x Missing columns: "wt".
      i Expected columns: "hp", "wt", and "disp".

---

    Code
      predict(model, as.data.frame(incomplete))
    Condition
      Error in `prepare_data()`:
      ! `new_data` is missing predictors used for fitting.
      x Missing columns: "wt".
      i Expected columns: "hp", "wt", and "disp".

