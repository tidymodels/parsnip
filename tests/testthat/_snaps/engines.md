# NULL engines

    Code
      set_engine(nearest_neighbor(), NULL)
    Condition
      Error in `set_engine()`:
      ! Missing engine. Possible mode/engine combinations are: classification {kknn} and regression {kknn}.

# missing and unsupported engines list mode/engine combinations

    Code
      set_engine(tree)
    Condition
      Error in `set_engine()`:
      ! Missing engine. Possible mode/engine combinations are: classification {rpart, C5.0, spark} and regression {rpart, spark}.

---

    Code
      set_engine(tree, "")
    Condition
      Error in `set_engine()`:
      x Engine "" is not supported for `decision_tree()`.
      i Possible mode/engine combinations are: classification {rpart, C5.0, spark} and regression {rpart, spark}.
      i See `show_engines("decision_tree")`.

---

    Code
      set_engine(tree, "unknown")
    Condition
      Error in `set_engine()`:
      x Engine "unknown" is not supported for `decision_tree()`.
      i Possible mode/engine combinations are: classification {rpart, C5.0, spark} and regression {rpart, spark}.
      i See `show_engines("decision_tree")`.

