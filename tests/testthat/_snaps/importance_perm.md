# compute metrics - derived predictors, censored regression

    Code
      important:::metric_iter(column = "moash", seed = ex_seed, type = "derived",
        wflow_fitted = srv_fit, dat = derived_predictors, metrics = srv_mtr, size = 20,
        outcome = "event_time", eval_time = srv_times, event_level = "first")
    Condition
      Error in `important:::metric_iter()`:
      ! Column moash was not in the data set. Existing columns are: event_time, year, and runtime.

# importance_perm() and predictions() thread call for postprocessor error

    Code
      importance_perm(wflow = w_post, data = CO2_ex, metrics = reg_mtr, type = "derived",
        size = 20, times = 1)
    Condition
      Error in `importance_perm()`:
      ! important does not currently support postprocessors.

---

    Code
      important:::predictions(w_post, derived_predictors, type = "derived",
        eval_time = NULL)
    Condition
      Error in `important:::predictions()`:
      ! important does not currently support postprocessors.

