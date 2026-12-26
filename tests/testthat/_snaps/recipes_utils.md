# Find score objects in an expression or quosure

    Code
      important:::extract_score_names(obj_4)
    Condition
      Error:
      ! No score objects were found in `score`.

---

    Code
      important:::extract_score_names(obj_5)
    Condition
      Error:
      ! `score` cannot be empty.

# recipe helpers thread caller call to errors

    Code
      important:::check_score_names("not_a_score")
    Condition
      Error:
      ! No score objects were found in `score`.

---

    Code
      caller_check_scores("not_a_score")
    Condition
      Error in `caller_check_scores()`:
      ! No score objects were found in `score`.

---

    Code
      caller_pull_outcome(tibble::tibble(variable = "x", role = "predictor"))
    Condition
      Error in `caller_pull_outcome()`:
      ! One column should have a role of "outcome".

