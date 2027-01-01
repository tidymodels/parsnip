# bad input

    Code
      translate(set_engine(null_model(mode = "regression")))
    Condition
      Error in `set_engine()`:
      ! Missing engine. Possible mode/engine combinations are: classification {parsnip}, quantile regression {parsnip}, and regression {parsnip}.

---

    Code
      translate(set_engine(null_model(), "wat?"))
    Condition
      Error in `set_engine()`:
      x Engine "wat?" is not supported for `null_model()`.
      i See `show_engines("null_model")`.

# unsupported or invalid case weights

    Code
      fit(quant_spec, mpg ~ ., data = mtcars, case_weights = hardhat::importance_weights(
        mtcars$cyl))
    Condition
      Error in `fit()`:
      ! Case weights are not enabled by the underlying model implementation.

---

    Code
      nullmodel(y = 1:3, weights = 1:3, quantile_levels = 0.5)
    Condition
      Error in `nullmodel()`:
      ! `weights` cannot be used with `quantile_levels`.
    Code
      nullmodel(y = 1:3, weights = 1:2)
    Condition
      Error in `nullmodel()`:
      ! `weights` must be a numeric vector with 3 elements.
    Code
      nullmodel(y = 1:3, weights = letters[1:3])
    Condition
      Error in `nullmodel()`:
      ! `weights` must be a numeric vector with 3 elements.

# null_model printing

    Code
      print(null_model(mode = "classification"))
    Output
      Null Model Specification (classification)
      
      Computational engine: parsnip 
      

---

    Code
      print(translate(set_engine(null_model(mode = "classification"), "parsnip")))
    Output
      Null Model Specification (classification)
      
      Computational engine: parsnip 
      
      Model fit template:
      parsnip::nullmodel(x = missing_arg(), y = missing_arg(), weights = missing_arg())

