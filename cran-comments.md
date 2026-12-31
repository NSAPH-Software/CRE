## Submission (CRE 0.2.8)

This patch release includes the following corrections:

* Restore the intercept (average treatment effect) in `predict.cre()`
  when causal rules are selected.
* Report the ATE p-value, rather than its standard error, when `B = 1`.
* Evaluate prediction rules using the `intervention_vars` columns used
  during discovery, including support for an already restricted input.
* Correct T-Poisson offset handling through `hyper_params` and allow
  matrix covariates when an offset is supplied.
* Handle the case where only one candidate rule remains during
  correlated-rule filtering.
* Correct README Example 2 to supply the treatment-minus-control
  prediction contrast from a model with treatment-covariate interactions.

Regression tests cover the code corrections. Tests previously tied to
numerical outputs from older xgboost versions now check validity and
reproducibility, and CI runs the full test suite.

## Test environments

GitHub Actions:
* Ubuntu 24.04, R release
* Ubuntu 24.04, R devel
* macOS, R release
* Windows, R release

## R CMD check results

0 errors | 0 warnings | 0 notes

The full test suite runs with `NOT_CRAN=true` on all four platforms:
243 passed, 0 failed, 0 skipped. The test output contains three warnings
(one from randomForest on a response with few unique values and two from
a deliberately invalid T-Poisson input); R CMD check reports Status: OK.

## Reverse dependencies

There are currently no reverse dependencies.

Best regards,
Falco Joannes Bargagli Stoffi

---

Resubmission (October 17, 2024):

We would like to express our gratitude for your efforts in reviewing the CRE 0.2.7 package. Based on Kurt Hornik's recommendations, we have removed the affiliation from the Author field and rebuilt the package using the current version of R.

Additionally, please note that with this update, the maintainer role has been transitioned from Dr. Naeem Khoshnevis to Dr. Falco Joannes Bargagli Stoffi. All tests and checks have been completed successfully.

Best regards, 
Falco Joannes Bargagli Stoffi


Resubmission (September 12, 2024):

We appreciate your efforts in reviewing the CRE 0.2.7 package. We fixed the issues with URL in the README.md file. Please note that in this upgrade we transfer the maintainer role from Dr. Naeem Khoshnevis to Dr. Falco Joannes Bargagli Stoffi. All tests and checks have passed successfully.

Best regards, 
Falco Joannes Bargagli Stoffi

Submission (September 10, 2024):

We appreciate your efforts in reviewing the CRE 0.2.7 package. In this upgrade, we:

Transfer the maintainer role from Dr. Naeem Khoshnevis to Dr. Falco Joannes Bargagli Stoffi. All tests and checks have passed successfully.

Best regards, 
Falco Joannes Bargagli Stoffi
