# mlr3autoiml 0.4.1

* The package implements Claim-Scoped Diagnostic Gates for the mlr3 ecosystem, including claim specification, assessment, confirmation on new data, and reporting.
* `as_csdg_importance()` makes it possible to assess claims using held-out permutation scores and fitted learners from xplainfi.
* `csdg_check()` assigns an order to correlated predictors only when a single twofold contrast favors the predictor with higher, positive mean importance. This keeps the order open when both predictors have nonpositive mean importance.
