
<!-- README.md is generated from README.Rmd. Please edit that file -->

# mlr3autoiml

`mlr3autoiml` helps researchers decide whether the evidence supports a
conclusion that they draw from an explanation of a machine learning
model, such as “the model relies mainly on self-rated health.” It
implements **Claim-Scoped Diagnostic Gates (CSDG)** for the **mlr3
ecosystem**. An analysis runs in its usual order:

1.  **Fit** learners and a model without predictors on the same
    cross-validation splits with `mlr3::benchmark()` (`csdg_fit()`).
2.  **Look** at held-out permutation feature importance (PFI), also
    grouped and conditional (`csdg_importance()`), at
    leave-one-covariate-out (LOCO) importance (`csdg_loco()`), or at
    accumulated local effects (`csdg_effect()`).
3.  **State a claim** that the result suggests (`claim_relies_mainly()`,
    `claim_top_k()`, `claim_order()`, `claim_direction()`); the package
    writes the claim and its six scope elements (Steps 1 and 2 of the
    article).
4.  **Check it**: the package derives the properties that the claim
    requires from the 12 gates of the article and computes the default
    checks (`csdg_check()`; Steps 3 and 4).
5.  **Assess it** with a fixed decision rule (`csdg_assess()`; Step 5)
    and test it on new data with the same criteria (`csdg_confirm()`).

The package writes the claim, its scope, the criteria, and the
observations from the computations. Properties that cannot be computed
are judged by the researcher with `csdg_judge()`: always measurement and
data (G0b), which stays open until judged, and validity evidence when a
claim names constructs. Favorable results never offset a contradicted
property, and no aggregate score is computed. Every claim derived,
checked, assessed, or tested in a session is logged
(`csdg_claim_log()`), so that all claims checked can be reported.
Claims, scopes, and evidence can also be recorded by hand
(`csdg_claim()`, `csdg_evidence_record()`, `csdg_adjudicate_claim()`).

| Term | Values |
|----|----|
| Scope elements | quantity, model, procedure, data, meaning (model description, population claim, causal claim), use |
| How a result enters the assessment (field `role`) | required property, established counterevidence, unresolved threat, context |
| Status of a required property | supported, contradicted, open |
| Assessment of a claim | not met if a required property is contradicted; otherwise unresolved if one is open; otherwise met |
| Decision | a met claim is retained; a claim that is not met or unresolved is revised or withheld |

## Installation

To reproduce the article, unpack the code archive and run
`Rscript setup.R` from the analysis directory. The script installs the
bundled source package and the study dependencies. For the example
below, start a new R session and load `mlr3autoiml`, `mlr3`, and
`mlr3learners`.

## Quick start

A simulated survey of 1,000 respondents has 12 items and a binary
outcome. Two scale scores, `low_mood` and `fatigue`, predict it
strongly, with an interaction; `worry_a` and `worry_b` are two wordings
of one worry item; three items have weak effects and five none.

``` r
library(mlr3)
library(mlr3learners)
library(mlr3autoiml)
library(data.table)

simulate_survey = function(n, seed) {
  set.seed(seed)
  items = c("low_mood", "fatigue", "worry_a", "worry_b", "poor_sleep", "stress", "loneliness", "inactivity",
    "appetite", "concentration", "support", "optimism")
  x = as.data.table(matrix(rnorm(n * 12), n, 12, dimnames = list(NULL, items)))
  worry = rnorm(n)
  x[, worry_a := as.integer(cut(worry + rnorm(n, sd = 0.3), c(-Inf, -1.2, -0.4, 0.4, 1.2, Inf)))]
  x[, worry_b := pmin(5L, pmax(1L, worry_a + ifelse(runif(n) < 0.02, sample(c(-1L, 1L), n, TRUE), 0L)))]
  eta = -0.5 + 1.2 * x$low_mood + 1.1 * x$fatigue + 1.5 * x$low_mood * x$fatigue + 0.7 * worry +
    0.5 * x$poor_sleep + 0.2 * x$stress + 0.15 * x$loneliness
  x[, low_wellbeing := factor(rbinom(n, 1, plogis(eta)), levels = c(0, 1))]
  as_task_classif(x, target = "low_wellbeing", positive = "1", id = "survey")
}
task = simulate_survey(1000L, seed = 3L)
```

**Fit and look.** XGBoost and ridge logistic regression are fitted on
the same ten folds as a model without predictors; XGBoost predicts
better on held-out data, because it represents the interaction. Held-out
PFI is the increase in held-out log loss when one predictor is permuted,
here 500 times per predictor and fold: with fewer permutations,
`csdg_check()` leaves a comparison open while its Monte Carlo standard
error exceeds one tenth of its doubled standard error (the Monte Carlo
rule of the article). Common learners are labeled by their method in all
generated text.

``` r
learners = list(
  xgboost = lrn("classif.xgboost", nrounds = 100, eta = 0.1, max_depth = 3, predict_type = "prob"),
  ridge = lrn("classif.cv_glmnet", alpha = 0, nfolds = 5, predict_type = "prob")
)
fits = csdg_fit(task, learners, folds = 10, seed = 1)
fits
#> <CSDGFits> survey: binary classification, 1,000 rows, 12 predictors, outcome low_wellbeing (positive class 1)
#>   10-fold cross-validation; the same splits for all learners and the model without predictors (seed 1)
#>   Loss for PFI and improvement: log loss (classif.logloss)
#>   learner                    classif.logloss      classif.auc      classif.acc
#>   XGBoost                              0.480            0.830            0.779
#>   ridge logistic regression            0.551            0.796            0.755
#>   model without predictors             0.666            0.500            0.619
imp = csdg_importance(fits, repetitions = 500, batch_size = 500, seed = 2)
imp
#> <CSDGImportance> held-out PFI, increase in log loss; 10 folds x 500 permutations
#> XGBoost: held-out log loss 0.480; model without predictors 0.666
#>   improvement 0.186; minimum importance (1% of the improvement) 0.0019
#>   predictor    mean PFI   corrected 95% interval   folds in top 2
#>   fatigue         0.296           [0.207, 0.386]            10/10
#>   low_mood        0.245           [0.209, 0.282]            10/10
#>   worry_a        0.0237         [0.0106, 0.0367]             0/10
#>   poor_sleep     0.0140         [0.0040, 0.0240]             0/10
#>   appetite       0.0099         [0.0037, 0.0162]             0/10
#>   support        0.0038        [-0.0096, 0.0171]             0/10
#>   ... 6 more predictors
#> ridge logistic regression: held-out log loss 0.551; model without predictors 0.666
#>   improvement 0.115; minimum importance (1% of the improvement) 0.0012
#>   predictor    mean PFI   corrected 95% interval   folds in top 2
#>   fatigue        0.0936          [0.0654, 0.122]            10/10
#>   low_mood       0.0796         [0.0597, 0.0995]            10/10
#>   worry_a        0.0063         [0.0005, 0.0121]             0/10
#>   worry_b        0.0057         [0.0000, 0.0113]             0/10
#>   poor_sleep     0.0055         [0.0005, 0.0106]             0/10
#>   inactivity     0.0008        [-0.0024, 0.0040]             0/10
#>   ... 6 more predictors
#> Folds in top 2: folds in which the predictor has one of the 2 largest PFI
#> values (print(x, k = )).
#> Intervals are reported descriptively; csdg_check() doubles their standard
#> errors before it decides a property. The minimum importance, the default
#> criterion of csdg_check(), is given in log loss units, because PFI values are
#> not parts of the improvement.
```

``` r
plot(imp)
```

<img src="man/figures/README-quick-start-plot-1.png" alt="Bar chart of the mean held-out PFI of the leading predictors per learner, with fold values as points and the minimum importance as a dashed line." width="100%" />

**Claim, check, and assess.** The result suggests that XGBoost relies
mainly on `fatigue` and `low_mood`. `claim_relies_mainly()` states the
claim, `csdg_check()` computes the properties that it requires, and
`csdg_assess()` applies the decision rule. Whether the data cover what
the claim names (G0b) cannot be computed, so the researcher judges it,
here from the codebook; without the judgment, the claim stays
unresolved. Each comparison is judged by the corrected resampled
interval with its standard error doubled, or tripled for two predictors
that predict each other with R^2 of at least .16 (the interval rule of
the article); no item predicts `fatigue` or `low_mood` that well, so
every standard error here is doubled. A comparison of two such
predictors without a ratio margin of at least 2, as in an order or top-k
claim, is decided by the ratio criterion (the tie rule of the article).
The rule compares each predictor’s PFI with twice the other’s. Exactly
one contrast must pass, and the predictor it favors must have higher,
positive mean PFI. Otherwise the order stays open. This matters when
both means are negative, because both contrasts can then be positive.
Each comparison table of the check reports the holding factor of a
decided comparison (column `holding_factor`), the largest factor of the
standard error at which its status holds; the defaults are calibrated
for comparisons of two such predictors up to about 1,000 cases, so when
such a comparison decides a claim with more rows, the check prints a
one-line note with its holding factor. The same note appears at the end
of the assessment. If the holding factor falls below the factor needed
in a comparable simulation, treat the comparison as open. When no
simulation is comparable, report that the comparison falls outside the
calibrated range (Supplement C of the article). The analyst makes this
decision when reporting the result. For a learner with an L1 or
elastic-net penalty, which can keep one of two correlated predictors and
drop the other, `csdg_check()` applies the default for a sparse learner,
`dependence_scope = "all"`, with a message: a comparison of two
predictors with R^2 of at least .16 is then open in every claim type.
For a pipeline with a predictor selection estimated on the training
data, the analyst sets `csdg_check(..., dependence_scope = "all")`.

``` r
claim = claim_relies_mainly(imp, k = 2, factor = 2, learners = "xgboost")
g0b = csdg_judge("G0b", supported(), note = "Items and outcome coded as in the codebook; no missing values.")
chk = csdg_check(claim, imp, judgments = g0b)
chk
#> <CSDG check> XGBoost relies mainly on fatigue and low_mood.
#> Criteria (defaults, see ?csdg_check): minimum importance 1% of the improvement;
#> at least 9 of 10 folds; differences beyond Monte Carlo error; Monte Carlo rule;
#> corrected 95% interval with doubled (tripled for dependent pairs) standard
#> error must clear the smallest relevant difference.
#> gate  check                 status        observation
#> G0a   specification         supported     Generated from the analysis:
#>                                           quantity, model, procedure, data,
#>                                           meaning (model description), and use.
#> G0b   measurement           supported     Judged by the researcher: Items and
#>                                           outcome coded as in the codebook; no
#>                                           missing values.
#> G1    performance           context       Held-out log loss 0.480 versus 0.666
#>                                           for the model without predictors
#>                                           (improvement 0.186, a reduction by
#>                                           28%); 10 of 10 folds improve.
#> G2    extrapolation screen  context       R^2 on the other 11 predictors:
#>                                           fatigue .01 and low_mood .01; no
#>                                           named predictor reaches .50.
#> G2    content               supported     fatigue 0.296 and low_mood 0.245
#>                                           versus 0.0237 for worry_a, the
#>                                           largest other predictor (12.5 and
#>                                           10.4 times); margin (PFI minus 2 x
#>                                           PFI of worry_a) 0.249 [0.0638, 0.434]
#>                                           and 0.198 [0.0886, 0.308]; weakest of
#>                                           the 20 comparisons with other
#>                                           predictors: fatigue minus 2 x
#>                                           worry_a, 0.249 [0.0638, 0.434].
#>                                           Against the largest other predictor
#>                                           of each fold, which can differ
#>                                           between folds: 0.245 [0.0604, 0.429]
#>                                           and 0.194 [0.0915, 0.297]. Corrected
#>                                           95% intervals, with the standard
#>                                           errors doubled; weakest comparison:
#>                                           standard error doubled to 0.082,
#>                                           Monte Carlo standard error 0.0010.
#> G2    minimum importance    supported     fatigue 0.296 and low_mood 0.245
#>                                           versus the minimum importance 0.0019
#>                                           (1% of the improvement of 0.186, from
#>                                           0.666 to 0.480).
#> G2    procedure             supported     Held-out marginal PFI with log loss,
#>                                           500 permutations per fold in 10
#>                                           folds, as the scope names. No grouped
#>                                           or conditional comparison was
#>                                           requested.
#> G5    stability             supported     Selected anew in each fold: 10 of 10
#>                                           folds reproduce the result (cutoff 1:
#>                                           1 of 10; cutoff 3: 2 of 10).
#> G6a   other learner         context       ridge logistic regression: the result
#>                                           also holds (fatigue 0.0936 and
#>                                           low_mood 0.0796 versus 0.0063 for
#>                                           worry_a).
csdg_assess(chk)
#> <CSDG assessment> XGBoost relies mainly on fatigue and low_mood.
#>   Met (exploratory)
#>   Specification (G0a) supported | Measurement and data (G0b) supported |
#>   Content (G2) supported | Minimum importance (G2) supported | Procedure (G2)
#>   supported | Stability (G5) supported
#>   On average, fatigue and low_mood have 12.5 and 10.4 times the PFI of the
#>   largest other predictor, worry_a; the result recurs in 10 of 10 folds. The
#>   claim was formulated after the explanation was inspected; it is established
#>   only after a test on new data (csdg_confirm()).
#>   Decision options: retain
```

The claim was formulated after the explanation was inspected, so its
assessment is exploratory; `csdg_confirm(chk, new_task)` fits the same
learners to new data and applies the claim with the same criteria.

## Using PFI from xplainfi

If you already computed marginal PFI with xplainfi, pass the completed
object to `as_csdg_importance()`. It reuses the fitted models and checks
the loss for every permutation against the stored test predictions. It
fits a model without predictors on the same folds to measure the
improvement in prediction. Load xplainfi before creating the mlr3 task
so that pipeline operators recognize all column roles.

``` r
library(mlr3)
library(xplainfi)
library(mlr3autoiml)

set.seed(1)
task = as_task_regr(mtcars[, c("mpg", "wt", "hp", "qsec")], target = "mpg")
pfi = PFI$new(task, lrn("regr.rpart"), measure = msr("regr.mse"),
  resampling = rsmp("cv", folds = 3L), n_repeats = 20L)
pfi$compute()
imp = as_csdg_importance(pfi)
csdg_assess(csdg_check(claim_top_k(imp, k = 1L), imp))
```

Use loss differences for all individual predictors and at least two
permutations per predictor and fold. Fold means alone cannot show how
much the estimates vary across permutations. For grouped or conditional
PFI, start a fresh run with `csdg_importance(imp$fits, ...)`. For
confirmation on new data, import a second xplainfi result and pass it to
`csdg_confirm()`.

## Learn more

- **[From an explanation to a checked
  claim](https://stefancoors.de/mlr3autoiml/articles/exploratory_workflow.html)**
  (`vignette("exploratory_workflow", package = "mlr3autoiml")`) works
  through the five steps with the simulated survey on ten folds: a claim
  that is met, a claim about the two wordings of the worry item, which
  stays unresolved with marginal and with conditional PFI, a direction,
  the test on new data, and the claim log.
- **[The numerical example of the
  article](https://stefancoors.de/mlr3autoiml/articles/claim_scoped_diagnostic_gates.html)**
  (`vignette("claim_scoped_diagnostic_gates", package = "mlr3autoiml")`)
  assesses the two claims of the article’s numerical example and the
  unqualified variant that shows why the qualifier is needed.
- **[The function
  reference](https://stefancoors.de/mlr3autoiml/reference/index.html)**
  documents every function, including the diagnostics of `csdg_audit()`
  and the local surrogate described in `?csdg_diagnostics`.
- `csdg_claim_record_template()` returns the blank claim record of the
  article as a table to fill in, and `supported()`, `contradicted()`,
  and `open_status()` return the three property statuses.

## Diagnostics in an mlr3 workflow

`csdg_audit()` applies the criteria that the user supplies in
`csdg_config()`; for example, it judges the stability of held-out PFI
(G5) by the median pairwise top-k Jaccard agreement across resampling
iterations against a cutoff that the user sets. The default criteria of
the article are those of `csdg_check()` and `csdg_assess()`, and new
analyses start from the analysis-first interface of the quick start
above. `csdg_audit()` derives the gate plan and computes the diagnostics
of an mlr3 learner: held-out performance, dependence and support,
calibration, decision curves, cross-validated local fidelity, stability
of held-out PFI, comparisons with similarly accurate models,
leave-one-setting-out refits, and subgroup results. `csdg_report_card()`
lists the gates with the status of each required property, and
`csdg_claim_report()` applies the decision rule to the audit and to
evidence records that the researcher supplies. A numerical criterion
needs a source and a rationale; without them, the property remains open.
By default, `csdg_export()` omits fitted models and observation-level
predictions; review the generated bundle before sharing it.

## The accompanying article

The package accompanies the article *Which Conclusions Does an
Explanation Support? Claim-Scoped Diagnostic Gates for Interpretable
Machine Learning in Psychology* by Stefan Coors, Clara S. Vetter, Jonas
Hauck, Bernd Bischl, and Sven Hilbert. The scripts for both empirical
applications are in the [analysis
repository](https://github.com/coorsaa/csdg-analysis). To cite the
package, use `citation("mlr3autoiml")`.
