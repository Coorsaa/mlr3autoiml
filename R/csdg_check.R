#' Compute the default checks of a claim
#'
#' @description
#' Fourth step of the analysis-first interface: computes the properties that a claim derived with
#' [claim_relies_mainly()], [claim_top_k()], [claim_order()], or [claim_direction()] requires, with the default
#' criteria described in the article, and records each as a [csdg_evidence_record()].
#' [csdg_assess()] then applies the decision rule with [csdg_adjudicate_claim()].
#'
#' The checks are:
#' * G0a (specification): the claim and its six scope elements, generated from the analysis (supported).
#' * G0b (measurement and data): open until the researcher judges it with [csdg_judge()], for example
#'   `csdg_check(claim, imp, judgments = csdg_judge("G0b", supported(), note = "..."))`.
#'   Whether the variables were measured, coded, and sampled so that they cover what the claim names cannot be
#'   computed from the data, so an assessment stays unresolved until G0b is judged.
#'   A claim that names constructs (`refers_to = "constructs"`) also needs validity evidence for them, judged by the
#'   article's defaults for a construct (see [csdg_judge()]); a contradiction is the coverage rule, under which the
#'   claim is not met without being shown false.
#' * G1 (predictive performance, context): held-out loss of each covered learner versus the model without
#'   predictors.
#' * G2 (content): the claim's words translated into margins on the learner average.
#'   For [claim_relies_mainly()] and [claim_top_k()], each named predictor is compared with every predictor that the
#'   claim does not name, with the margin "PFI of the named predictor minus `factor` times the PFI of the other
#'   predictor" (`factor = 1` for [claim_top_k()]) and with its own Monte Carlo threshold and corrected interval.
#'   The content is supported only if every comparison is supported, contradicted if any is contradicted, and open
#'   otherwise, because a predictor with a smaller mean PFI than the largest other predictor can vary more across
#'   folds.
#'   The observation reports the ratios and margins against the other predictor with the largest mean PFI and the
#'   weakest comparison: a contradicted one before an open one before a supported one, and among these the one with
#'   the smallest lower bound of its corrected interval.
#'   A claim that covers several learners records its content under G6a instead, one row per learner.
#' * G2 (minimum importance): each named predictor has a mean PFI of at least `min_importance` times the learner's
#'   improvement over the model without predictors, in the same loss (under G6a for several learners).
#'   The observation compares the mean PFI with the minimum in loss units.
#' * G2 (procedure): the claim names marginal PFI; if grouped or conditional PFI was computed
#'   ([csdg_importance()] with `groups`, `conditional`, or `strata`), a reversal of the claim's content contradicts
#'   this property unless the claim was worded with `marginal_only = TRUE` ("Under marginal permutation").
#'   A comparison counts only if the marginal result holds for that learner; otherwise the perturbation changes
#'   nothing.
#'   For a ranking claim, as for the content, each named predictor is compared with every group of grouped PFI that
#'   contains no named predictor and, with conditional PFI, with every other predictor if either of the two is
#'   conditioned; the observation shows the weakest comparison of each named predictor.
#' * G2 (extrapolation screen; `check = "dependence"` in `table`): for each named predictor, the \eqn{R^2} of a linear
#'   regression of that predictor on all other predictors (factors one-hot encoded; for a factor predictor, the
#'   largest \eqn{R^2} over its level indicators), computed on the data of the importance (the rows of the task,
#'   complete cases).
#'   A named predictor is flagged if its \eqn{R^2} is at least `max_r2` or if it belongs to a group in
#'   `dependent_groups`, unless conditional or grouped PFI covers it; marginal PFI may then be redistributed between
#'   dependent predictors.
#'   Conditional PFI of the predictor covers it.
#'   Grouped PFI covers it only if its group also contains the predictors on which it depends: the \eqn{R^2} of the
#'   predictor on the predictors outside the group must stay below `max_r2`, and the group must contain the other
#'   members of its groups in `dependent_groups`.
#'   A group that leaves out such predictors permutes the predictor without them, so marginal PFI can still be
#'   redistributed to them, as with a block of indices that omits offsetting indices.
#'   A flag is an unresolved threat that leaves G2 open, or context with `marginal_only = TRUE`; without a flag, the
#'   \eqn{R^2} values are reported as context.
#'   Evidence on which the threat bears cannot contradict the claim: a comparison of a flagged predictor in the content
#'   that its interval contradicts, and a shortfall of a flagged predictor below the minimum importance, are open
#'   (reason `"extrapolation"`), because their marginal PFI rests on unrealistic inputs; a contradiction by other
#'   comparisons, a reversal under grouped or conditional PFI (procedure), or a judgment still contradicts G2.
#'   Unlike a pairwise correlation, the \eqn{R^2} also detects a predictor that other predictors determine jointly.
#' * G5 (stability): in each fold, the claim's selection rule is applied again (for example, the top `k` and the
#'   ratio are recomputed; ties at the cutoff do not count as reproduced), and the share of folds that reproduce the
#'   result must be at least `stability`; neighboring cutoffs are reported.
#'   For a direction claim, the change between the percentiles and, for a claim that the predictions rise or fall,
#'   the adjacent grid points of the ALE are checked in each fold (see below).
#'   The property is supported if enough folds hold and open otherwise: the fold results of a claim about a learner
#'   carry the sampling error of the held-out folds as well as the Monte Carlo error, so a shortfall of the share of
#'   folds leaves stability open and does not contradict the claim, as in the article.
#'   Stability is contradicted only by repetitions that differ by Monte Carlo error alone, such as new seeds for a
#'   fixed model and case; such a judgment is entered with [csdg_judge()] or [csdg_evidence_record()].
#'   The observation classifies each failing fold: it fails if it fails beyond Monte Carlo error (with a two-sided
#'   Holm adjustment when every fold is required) and by at least the smallest relevant difference, and it is
#'   undecided otherwise.
#' * G6a (models): when the claim covers several learners, its content and minimum importance are required for each;
#'   otherwise the other learners' results are reported as context.
#'
#' Every interval that decides a status is the corrected resampled t interval of the learner average
#' ([csdg_learner_pfi_interval()]; two-sided, `level = 0.95`) with its standard error multiplied by a factor, the
#' interval rule of the article: with K-fold cross-validation the corrected interval itself is still too lenient.
#' The factor is `se_factor` (default 2), except for a comparison of two predictors that predict each other with
#' \eqn{R^2} of at least `se_factor_r2` (default .16), whose factor is `se_factor_dependent` (default 3).
#' The \eqn{R^2} is the pairwise estimate of the tie rule (see below), so both rules read one number, and it sets the
#' factor whatever `dependence_scope`.
#' Comparisons of two predictors are the comparison of an order claim and the comparisons of a named with another
#' predictor of a ranking claim, in the content and with conditional PFI in the procedure, for PFI and for LOCO.
#' A comparison of a named predictor with a group of grouped PFI or LOCO in the procedure uses the largest pairwise
#' \eqn{R^2} between the predictor and a member of the group.
#' The properties of a single predictor (the minimum importance and the change of a direction claim) keep
#' `se_factor`.
#' In the article's simulations (Supplement C), the doubled interval held for uncorrelated predictors (XGBoost, the
#' random forest, and the lasso) and was at the nominal rate within Monte Carlo error at a correlation of .3 (least
#' squares); the factor 3 and the cutoff .16 were set in designs with correlation .5 at n = 1,000.
#' Within correlated pairs, the factor needed grew with n, so the tie rule decides the comparisons of such pairs
#' without a ratio margin of at least 2 by the ratio criterion, as a ratio comparison with the factor 3 (see below).
#' Within correlated pairs (pairwise \eqn{R^2} of at least .16), the defaults are calibrated by simulation up to about
#' 1,000 cases (see the range note below).
#' For a sparse learner, see the tie rule below.
#' `se_factor_dependent = se_factor` applies `se_factor` to every interval.
#' The rule holds for every claim type: the content of ranking, order, and direction claims, the grouped and
#' conditional comparisons of the procedure, and the shortfall of the minimum importance, which shows that a named
#' predictor matters less than the minimum.
#' Each content observation states the interval, its standard error after the factor, and the Monte Carlo standard
#' error next to it.
#' With r repetitions of K-fold cross-validation (Bouckaert and Frank, 2004; for example `mlr3::rsmp("repeated_cv")`
#' or [csdg_grouped_resampling()] with `repeats`), the learner average is the mean of all r K fold values, and
#' \eqn{s^2} is their variance; repetitions reduce the noise of the split but reuse the same observations, so the
#' variance keeps the factor 1/K of a single cross-validation, \eqn{(1/K + n_{test}/n_{train})\, s^2}, the t quantile
#' has K - 1 degrees of freedom, and the standard error is multiplied by its factor as before (`criteria$cv_variance`
#' records the variance; see [csdg_learner_pfi_interval()]).
#' The stability criterion then counts all r K fits.
#'
#' Status of a margin (content, and the grouped or conditional comparisons of the procedure): the margin is
#' supported if it holds beyond Monte Carlo error and, with `interval_rule = "open_if_inconclusive"`, the lower bound
#' of its interval is at least the smallest relevant difference; it is contradicted if it fails beyond Monte Carlo
#' error and the upper bound is at most minus the smallest relevant difference; otherwise it is open.
#' The rule is symmetric: the article treats a property that hinges on a difference whose interval includes zero, or
#' excludes it by less than the smallest relevant difference, as open, in either direction.
#' If the whole interval lies within the smallest relevant difference of zero, the difference is negligible: the
#' property stays open, because a negligible difference neither supports nor contradicts the claim, and the
#' observation notes "negligible difference" and the equivalence claim to which the claim can be revised, for
#' example "XGBoost relies about equally on a and b; the difference of their PFI lies within the smallest relevant
#' difference".
#' Such a revision is a new claim, whose criterion is that the interval lies within that margin, as in equivalence
#' testing (Lakens et al., 2018); [csdg_assess()] lists it among the options.
#' The equivalence revision of a comparison with a margin factor below 2 (for example "relies about equally") between
#' two predictors that predict each other with \eqn{R^2} of at least `dependence_r2` is a comparison without a ratio
#' margin of at least 2, which the ratio criterion does not decide, so the tie rule leaves it open (see below), and no
#' revision is suggested.
#' With `interval_rule = "report_only"`, the interval is only reported.
#' The minimum importance is supported if the mean PFI is at least the minimum beyond Monte Carlo error, open within
#' Monte Carlo error, and contradicted if it is below beyond Monte Carlo error and (by default) the upper bound of its
#' interval is below the minimum.
#' For direction claims, the change must reach `min_change` with its lower bound, and a contradiction needs a change
#' in the opposite direction whose upper bound is at most `-min_change`; a change whose whole interval lies within
#' `min_change` of zero is negligible.
#' A fold reproduces a claim that the predictions rise with a predictor ([claim_direction()] with `monotone = TRUE`,
#' the default) only if the change between the percentiles is at least `min_change` and no decrease of the ALE
#' between adjacent grid points in the range between the percentiles exceeds `min_change`, as the article's default
#' criterion for "rise" requires (for "fall", no increase exceeds it); the stability property counts the folds in
#' which both hold, and its observation reports the largest such decrease (or increase).
#' A claim that the predictions are higher (or lower) at the upper than at the lower percentile (`monotone = FALSE`)
#' needs only the change in each fold.
#'
#' A difference between PFI values counts only beyond Monte Carlo error: its absolute value must exceed the .975
#' quantile (for `level = 0.95`) of the t distribution with R - 1 degrees of freedom times its Monte Carlo standard
#' error ([csdg_pfi_mc_difference()]); a decisive difference within Monte Carlo error leaves the property open.
#' The Monte Carlo standard error of each comparison and its ratio to the standard error after `se_factor` are in
#' `details$content[[learner]]$comparisons` (`mc_se`, `se`, `mc_ratio`; `se_factor` holds the factor of the
#' comparison's interval).
#' The article fixes the number of permutations in advance (20 per fold and predictor) and adds the Monte Carlo rule
#' (`mc_precision`): if the Monte Carlo standard error of a decisive estimate exceeds one tenth of its sampling
#' standard error after `se_factor`, the property is open until PFI with 500 permutations per fold has been computed.
#' The rule uses `se_factor` also for a comparison whose interval uses `se_factor_dependent`.
#' By default (`mc_precision = 0.1`), the rule applies to every comparison of the content and of the procedure: with
#' fewer than `mc_repetitions` (500) permutations per fold, a comparison whose `mc_ratio` exceeds `mc_precision` is
#' open whatever its estimate, and the observation names its Monte Carlo standard error and says that PFI with 500
#' permutations per fold decides it (`csdg_importance(fits, repetitions = 500)`, then `csdg_check()` again); with at
#' least `mc_repetitions` permutations, the rule is fulfilled.
#' The minimum importance needs only a difference beyond Monte Carlo error.
#' `mc_precision = NULL` reports the ratios without applying the Monte Carlo rule.
#' Scale of the ratio: `mc_ratio` divides the Monte Carlo standard error by the standard error after `se_factor` (the
#' doubled standard error), whereas the article reports the ratio of the Monte Carlo standard error to its bound, one
#' tenth of the doubled standard error.
#' The article's ratio is therefore `mc_ratio / mc_precision`, ten times `mc_ratio` with the default
#' `mc_precision = 0.1` (an `mc_ratio` of 0.107 is the article's 1.07), and the rule requires 500 permutations when the
#' article's ratio exceeds 1, that is, when `mc_ratio` exceeds `mc_precision`.
#' When every fold is required, failing folds are compared in a two-sided Holm step-down, as in the article: ordered
#' by the ratio of the difference to its Monte Carlo standard error, the i-th failing fold is compared with
#' `qt(1 - (1 - level) / (2 * (K - i + 1)), R - 1)` times its standard error (with `level = 0.95`,
#' `qt(1 - 0.025 / K, R - 1)` for the largest reversal), and from the first fold within its threshold on, the
#' remaining failing folds count as within Monte Carlo error.
#' The classification of the failing folds is reported; it does not change the status of the stability property.
#'
#' Tie rule: two predictors that predict each other with \eqn{R^2} of at least `dependence_r2` (default .16) can be
#' exchangeable for the learner, which may favor either of them; because the fold models share most of their training
#' data, the folds do not show this, and the corrected interval understates the uncertainty of a comparison between
#' them.
#' A comparison between such predictors within the scope of the rule is therefore decided by the ratio criterion
#' (`tie_decision = "ratio"`, the default): its ratio comparison, the PFI of the first predictor minus twice that of
#' the second, is computed exactly as a comparison of a relies-mainly claim with factor 2, with the interval of the
#' interval rule (the standard error tripled for such a pair), the smallest relevant difference, the requirement of a
#' difference beyond Monte Carlo error, and the Monte Carlo rule.
#' To establish an order, exactly one of the two mirrored contrasts must pass,
#' and the predictor it favors must have positive mean PFI and higher mean PFI than its competitor.
#' The comparison is supported if that predictor is the first and contradicted if it is the second.
#' Otherwise it remains open (reason `"dependent_pair"`).
#' For example, if both predictors have negative mean PFI, both twofold contrasts can be positive.
#' The comparison's own interval does not decide it: the threat bears on that interval, and evidence on which an
#' unresolved threat bears cannot contradict a property, as in the article.
#' For a leader with positive mean PFI, a supported twofold lead within a correlated pair also supports its
#' top-k comparison on the same importance estimates.
#' New data settle an open comparison only if one of the two predictors has at least twice the other's PFI; the
#' observation names the pair, its \eqn{R^2}, and both ratio comparisons, and says that a claim about the pair
#' (grouped PFI) or about a fitted model does not need that margin; [csdg_assess()] lists the grouped PFI among the
#' options.
#' `details$content[[learner]]$comparisons` records the comparisons that the ratio criterion decided (`tie_rule` is
#' `"ratio"`, and `"open"` for a comparison that the rule leaves open) with both ratio comparisons (`ratio_*`, the
#' first minus twice the second, and `mirror_*`, the second minus twice the first), and the content observation and
#' its record name them.
#' `tie_decision = "open"` leaves every comparison in the scope open whatever its interval shows (the rule evaluated
#' in the article's validation simulation of the defaults in Supplement C, kept to reproduce it).
#' `dependence_scope = "no_ratio"` (default) applies the rule to every comparison of two predictors without a ratio
#' margin of at least 2: the comparison of an order claim, the comparisons of a top-k claim (including top-1) between
#' a named and another predictor, those of a relies-mainly claim with a factor below 2 (for example 1 or 1.5), and the
#' equivalence revision of such a comparison, which stays open, because the ratio criterion does not decide an
#' equivalence.
#' A comparison with a factor below 2 is decided like one without a ratio margin, by the ratio criterion with the
#' ratio 2, because its own interval would face the same threat.
#' The comparisons of a relies-mainly claim with a factor of at least 2 ("mainly", by default 2) are decided by their
#' own interval, with the standard error tripled for such a pair.
#' `"order"` applies the rule to the comparison of an order claim only (the scope of the plan of the article's
#' validation simulation of the defaults in Supplement C, kept to reproduce it), `"all"` to every comparison of two
#' predictors, each open whatever its interval shows (the default for a sparse learner), and `"none"` switches it off.
#' In each scope, the rule applies to these comparisons in the content and, with conditional PFI, in the procedure,
#' where the ratio criterion reads the conditional PFI.
#' The rule concerns two single predictors: a comparison that involves a group of grouped PFI (in the procedure) is
#' decided with the factor of the interval rule (3 if a member of the group and the predictor have \eqn{R^2} of at
#' least `se_factor_r2`) and is not subject to the tie rule.
#' The pairwise \eqn{R^2} of the tie rule and of the interval rule is the larger \eqn{R^2} of the two least-squares
#' regressions (with intercept) of one predictor on the other, computed on the rows of the task in which both
#' predictors are observed (the complete cases of the pair); a factor, character, or logical predictor is coded as one
#' indicator column per level, so as the regressor it enters with all its indicator columns, and as the outcome its
#' \eqn{R^2} is the largest over the regressions of its indicator columns.
#' [csdg_confirm()] computes it on the new data.
#' Because a categorical predictor enters with its indicator columns, ordered items entered as categories can fall below
#' the cutoff: for such items, this \eqn{R^2} can run well below the squared correlation of their codes, and the cutoff
#' was calibrated with continuous predictors; entered as numeric scores, they are covered (see the note on predictors
#' entered as categories below).
#' The extrapolation screen uses the same convention for a categorical named predictor, so for ordered items entered
#' as categories it errs toward no threat.
#'
#' Holding factor: each comparison table reports `holding_factor`, the largest factor at which the status of a
#' comparison holds.
#' For a comparison that its interval supports or contradicts, it is the distance of the estimate beyond the smallest
#' relevant difference in the decided direction divided by the t quantile times the corrected standard error before
#' any factor (`se`), that is, the factor of the standard error at which the bound of the interval reaches the
#' smallest relevant difference (for the minimum importance, the minimum; for a direction claim, the minimum change).
#' A comparison decided by the ratio criterion of the tie rule has the holding factor of the deciding ratio comparison.
#' An open comparison, and one whose status no interval decides (a supported minimum importance, which needs only a
#' mean beyond Monte Carlo error, or `interval_rule = "report_only"`), has `NA`; a decided comparison whose corrected
#' standard error is 0 has `Inf`.
#' A supported or contradicted comparison has a holding factor of at least the factor of its interval.
#'
#' Range note: within correlated pairs (pairwise \eqn{R^2} of at least .16), the defaults are calibrated by simulation
#' up to about 1,000 cases (Supplement C of the article).
#' If a comparison of two single predictors with pairwise \eqn{R^2} of at least `dependence_r2` decides the status of
#' a required property (it is supported in a supported content or procedure, or contradicted in a contradicted one;
#' PFI) and the task has more than 1,000 rows, `csdg_check()` and [csdg_confirm()] print a one-line note (a message):
#' it names the comparisons with their holding factors (up to three; with more, the three with the smallest holding
#' factors).
#' If a holding factor falls below the factor needed in a comparable simulation, treat the comparison as open.
#' When no simulation is comparable, report that the comparison falls outside the calibrated range (Supplement C).
#' The note changes no status.
#' `details$range_note` holds the note, and [csdg_assess()] adds it to the report of the assessment, which is printed
#' and exported.
#'
#' Note on predictors entered as categories: if a comparison of two categorical predictors (factor or character) with
#' three or more levels each whose pairwise \eqn{R^2} lies below the cutoff decides the status of a required property
#' (as for the range note, whatever the number of rows), `csdg_check()` and [csdg_confirm()] print a one-line note (a
#' message) that names the comparisons with their pairwise \eqn{R^2} (up to three; with more, the three with the
#' largest \eqn{R^2}).
#' For ordered items, this \eqn{R^2} can run well below the squared correlation of their codes, and the cutoff was
#' calibrated with continuous predictors; entered as numeric scores, items correlated .40 or more fall under the tie
#' rule and the factor 3 (for LOCO, under the factor 3).
#' Binary predictors are not named: their two indicator columns carry the same information, so their \eqn{R^2} is
#' exact.
#' The cutoff is `dependence_r2` (`se_factor_r2` for LOCO and under the scope `"none"`, which have no tie rule).
#' The note changes no status.
#' `details$category_note` holds the note, and [csdg_assess()] adds it to the report of the assessment, which is
#' printed and exported; with both notes, the note on the calibrated range comes first.
#'
#' Sparse learners: a learner with an L1 or elastic-net penalty can keep one of two correlated predictors and drop the
#' other.
#' Without `dependence_scope` in the call, `csdg_check()` and [csdg_confirm()] therefore apply the default for a sparse
#' learner, `"all"` with `dependence_r2 = 0.16`, when a covered learner has such a penalty: a glmnet learner with
#' `alpha > 0` (glmnet's default being 1; an alpha that is not fixed, such as a tuning token, counts), also inside a
#' graph learner or a wrapper, or, without a glmnet component, a learner whose name or id contains "lasso" or
#' "elastic".
#' They print a message, and the criteria record the source "default for a sparse learner".
#' Every comparison of two predictors with \eqn{R^2} of at least .16 is then open, unless a simulation of the planned
#' design supports a factor: a `dependence_scope` in the call overrides the default and is recorded as set by the
#' analyst, with a warning for such a learner if it is not `"all"`.
#' For a pipeline with a predictor selection estimated on the training data, the scope is the analyst's setting: the
#' package warns for a filter step (`PipeOpFilter`) under the default scope, and such a selection that it cannot
#' detect, such as one inside a custom learner, needs `dependence_scope = "all"` in the call.
#' A fixed selection of columns, such as `po("select")` with a fixed set, is not a sparse learner.
#' The rule applies to PFI (LOCO measures the information a predictor does not share with the others) and requires
#' the task data in the fits; the factor `se_factor_dependent`, which reads the same \eqn{R^2}, also requires the task
#' data and applies to PFI and LOCO.
#'
#' A claim derived from a [csdg_loco()] result is checked in the same way on LOCO: the content, the minimum
#' importance, and the stability use the LOCO fold values, the interval of a comparison of two predictors uses
#' `se_factor_dependent` as for PFI, and neither the Monte Carlo rule nor the requirement of a difference beyond Monte
#' Carlo error applies, because LOCO is computed once per fold.
#' Its wording names refits without single predictors, so grouped LOCO is reported with the procedure but does not
#' contradict it, and the extrapolation screen is context.
#'
#' Sources of the default criteria: 1% of the improvement (minimum importance), 9 of 10 folds (stability), and a
#' factor of 2 for "relies mainly on" are conventions of the article; the interval rule (the standard error doubled,
#' or tripled for two predictors that predict each other with \eqn{R^2} of at least .16), the tie rule (scope
#' `"no_ratio"`, \eqn{R^2} of at least .16, decided by the ratio criterion), and the Monte Carlo rule are its
#' recommendations; the scope `"all"` with \eqn{R^2} .16 is the default for a sparse learner (source "default for a
#' sparse learner"); `min_change` and `max_r2` are package defaults.
#' Each record states the source of its criterion; a criterion given in the call that differs from its default, and a
#' `dependence_scope` given in the call, are "set by the analyst".
#'
#' @references
#' Bouckaert, R. R., and Frank, E. (2004). Evaluating the replicability of significance tests for comparing learning
#' algorithms. In Advances in Knowledge Discovery and Data Mining (PAKDD 2004), Lecture Notes in Computer Science,
#' vol. 3056 (pp. 3-12). Springer.
#'
#' Lakens, D., Scheel, A. M., and Isager, P. M. (2018). Equivalence testing for psychological research: A tutorial.
#' Advances in Methods and Practices in Psychological Science, 1(2), 259-269.
#'
#' Nadeau, C., and Bengio, Y. (2003). Inference for the generalization error. Machine Learning, 52, 239-281.
#'
#' @param claim A claim from [claim_relies_mainly()], [claim_top_k()], [claim_order()], or [claim_direction()].
#' @param x For `csdg_check()`: a [csdg_importance()] result on the same data, with the same loss and the learners
#'   the claim covers, or a [csdg_loco()] result for a claim derived from LOCO.
#'   It may differ from the result the claim was derived from, for example by added conditional PFI.
#'   For direction claims, a [csdg_effect()] or [csdg_fit()] result also works.
#'   Use [csdg_confirm()] for new data.
#'   For the methods: a `CSDGCheck` object.
#' @param min_importance Minimum importance as a share of each covered learner's mean improvement over the model
#'   without predictors (default 1%).
#' @param stability Required share of folds; the criterion is "in at least `ceiling(stability * K)` of the K folds".
#' @param min_difference Smallest relevant difference in loss units; defaults to `min_importance` times each
#'   learner's improvement.
#' @param min_change For direction claims: smallest relevant change of the prediction between the two percentiles,
#'   which for a claim that the predictions rise (or fall) also bounds the decrease (or increase) between adjacent grid
#'   points; defaults to 0.02 on the probability scale (classification) or 0.1 times the standard deviation of the
#'   outcome (regression).
#' @param max_r2 \eqn{R^2} of a named predictor on all other predictors from which it is flagged by the extrapolation
#'   screen (default 0.5, a package default; for two predictors, it corresponds to an absolute correlation of about
#'   .71).
#'   The screen has its own cutoff; it does not read `dependence_r2` or `se_factor_r2`.
#' @param dependent_groups Optional named list of character vectors: groups of predictors that the researcher knows
#'   to be dependent (for example items of one scale or recodings of one variable).
#'   A named predictor in such a group is flagged whatever its \eqn{R^2}, unless conditional PFI covers it or grouped
#'   PFI of a group that contains the whole declared group covers it.
#' @param level Confidence level of the corrected interval and of the Monte Carlo quantile.
#' @param se_factor Factor (at least 1) by which the standard error of every corrected interval that decides a status
#'   is multiplied, except where `se_factor_dependent` applies; default 2, the interval rule of the article.
#'   `se_factor = 1` with `se_factor_dependent = 1` uses the corrected interval itself.
#' @param se_factor_dependent Factor (at least 1) for the interval of a comparison of two predictors that predict each
#'   other with \eqn{R^2} of at least `se_factor_r2`; default 3, the interval rule of the article.
#'   The factor 3 was set in the article's simulations with correlation .5 at n = 1,000 (Supplement C); with the
#'   defaults, it decides the ratio comparisons of relies-mainly claims, the comparisons with a group, and, through
#'   the ratio criterion of the tie rule, the comparisons of two such predictors without a ratio margin of at least 2.
#'   For a sparse learner, see `dependence_scope`.
#'   If it is smaller than `se_factor`, `se_factor` applies; `se_factor_dependent = se_factor` applies `se_factor` to
#'   every interval.
#' @param se_factor_r2 \eqn{R^2} of two predictors on each other from which their comparison uses
#'   `se_factor_dependent` (default 0.16; for two numeric predictors, an absolute correlation of .40).
#'   It is the pairwise \eqn{R^2} of the tie rule (`dependence_r2`); for a comparison with a group, the largest
#'   pairwise \eqn{R^2} between the predictor and a member of the group counts.
#' @param interval_rule `"open_if_inconclusive"` (default; see Description) or `"report_only"`.
#' @param mc_precision The article's Monte Carlo rule for the Monte Carlo error of PFI (see Description): the largest
#'   ratio of the Monte Carlo standard error of a comparison to its standard error after `se_factor`; default 0.1, as
#'   the article fixes it. `NULL` reports the ratios without applying the rule.
#' @param mc_repetitions Number of permutations per fold from which the Monte Carlo rule counts as fulfilled (default
#'   500, the next step that the article fixes).
#' @param dependence_scope Comparisons of two predictors to which the tie rule applies (see Description):
#'   `"no_ratio"` (default; every comparison without a ratio margin of at least 2: order, top-k, a relies-mainly claim
#'   with a factor below 2, and equivalence), `"order"` (the comparison of an order claim only, the scope of the plan
#'   of the article's validation simulation of the defaults in Supplement C, kept to reproduce it), `"all"`, or
#'   `"none"`.
#'   Without it in the call, the default is `"all"`, the default for a sparse learner, if a covered learner has an L1
#'   or elastic-net penalty (with a message), and `"no_ratio"` otherwise; under `"all"`, a comparison of two
#'   predictors with \eqn{R^2} of at least .16 is open in every claim type.
#'   A scope in the call overrides the default and is recorded as set by the analyst, for example `"all"` for a
#'   pipeline with a predictor selection estimated on the training data, or another scope when a simulation of the
#'   planned design supports a factor.
#' @param dependence_r2 \eqn{R^2} of two predictors on each other from which a comparison between them falls under
#'   the tie rule (default 0.16, the article's cutoff; for two numeric predictors, an absolute correlation of .40).
#'   The same \eqn{R^2} sets the factor of the interval (`se_factor_r2`): with the defaults, an order or top-k
#'   comparison, or a comparison of a relies-mainly claim with a factor below 2, of predictors with \eqn{R^2} of at
#'   least .16 is decided by the ratio criterion, and the comparisons of relies-mainly claims with a factor of at
#'   least 2 between such predictors are decided by their own interval with the standard error tripled.
#' @param tie_decision How the tie rule decides a comparison in its scope under the scopes `"no_ratio"` and `"order"`:
#'   `"ratio"` (default) requires exactly one twofold contrast to pass and its favored predictor to have
#'   positive mean PFI exceeding the other's mean PFI.
#'   `"open"` leaves every comparison in the scope open whatever its interval shows (the rule evaluated in
#'   the article's validation simulation of the defaults in Supplement C, kept to reproduce it).
#'   Under the scope `"all"`, every comparison in the scope is open.
#' @param judgments Optional [csdg_judge()] result or list of them, for properties that cannot be computed, such as
#'   G0b.
#' @param note Optional note stored with the check.
#'
#' @return A `CSDGCheck` list with `claim`, `criteria` (fixed values, their sources, and the date they were fixed),
#'   `table` (one row per property or context entry: `gate`, `gate_name`, `check`, `learner`, `role`, `property`,
#'   `criterion`, `observation`, `relevance`, `status`, and `summary`), `details` (the computed numbers per check;
#'   per learner, `details$content` holds every comparison of a named with another predictor in `comparisons`, the
#'   weakest comparison of each named predictor in `margins` (both with `estimate`, `lower`, `upper`, the corrected
#'   standard error `se` before the factor, `se_factor`, the factor of the interval (`se_factor`, or
#'   `se_factor_dependent` for two predictors with `pair_r2` of at least `se_factor_r2`), `mc_se`, `mc_threshold`,
#'   `mc_ratio` (the Monte Carlo standard error over the standard error after `se_factor`; the article's ratio is
#'   `mc_ratio / mc_precision`, see Description), `status`, and `reason`: `"interval"`, `"negligible"`, `"within_mc"`,
#'   `"mc_precision"`, `"dependent_pair"` (tie rule), or `"extrapolation"` (a reversal of a predictor that the
#'   extrapolation screen flags) for an open comparison, `holding_factor`, the largest factor at which its status
#'   holds (for a comparison that its interval supports or contradicts, the distance of `estimate` beyond the
#'   smallest relevant difference in the decided direction divided by the t quantile times `se`, so that the interval
#'   with the standard error multiplied by `holding_factor` reaches the smallest relevant difference; for a comparison
#'   decided by the ratio criterion, that of the deciding ratio comparison; `NA` for an open comparison and where no
#'   interval decides), `pair_r2`, the \eqn{R^2} of the two predictors on each other, computed with the task data,
#'   and the columns of the tie rule: `tie_rule` (`""` outside the rule, `"ratio"` for a comparison decided by the
#'   ratio criterion, `"open"` for one it leaves open), `ratio` (2), the ratio comparison of the predictor with the
#'   other predictor (`ratio_estimate`, `ratio_lower`, `ratio_upper`, `ratio_status`, `ratio_reason`), the mirrored
#'   one (`mirror_*`), and `ratio_mc` (only the Monte Carlo precision check prevents a decision)), and the
#'   other predictor with the largest mean PFI in `largest_other`; `details$minimum_importance` and
#'   `details$procedure` have `holding_factor` as well (for the minimum importance, against the minimum, and `NA` for
#'   a supported minimum importance, which needs no interval); `details$range_note` holds the note on the calibrated
#'   range (see Description) or is `NULL`, and `details$category_note` the note on predictors entered as categories or
#'   `NULL`; `details$dependence` holds the extrapolation screen, with the \eqn{R^2} of
#'   each named predictor on all other predictors, the group of grouped PFI that contains it with its \eqn{R^2} on the
#'   predictors outside the group (`r2_outside`), `covered`, and `flagged`), `records` (one [csdg_evidence_record()]
#'   per row),
#'   `plan` ([csdg_gate_plan()]), `measurement`, `explanation`, `judgments`, `note`, `origin`, and `source`.
#'   `print()` shows gate, check, status, and observation (`details = TRUE` adds criterion and relevance) and, below
#'   the criteria, one line that names the comparisons whose interval used `se_factor_dependent`; `plot()` draws the
#'   fold values against the criterion, and `as.data.table()` returns `table`.
#'   Each call is added to the claim log ([csdg_claim_log()]).
#' @seealso [csdg_assess()], [csdg_judge()], [csdg_confirm()]
#' @examples
#' set.seed(1)
#' n = 200
#' x = data.frame(a = rnorm(n), b = rnorm(n), c = rnorm(n))
#' x$y = 2 * x$a + x$b + rnorm(n)
#' task = mlr3::as_task_regr(x, target = "y", id = "toy")
#' fits = csdg_fit(task, list(tree = mlr3::lrn("regr.rpart")), folds = 3, seed = 1)
#' imp = csdg_importance(fits, repetitions = 5, seed = 2)
#' claim = claim_relies_mainly(imp, k = 1)
#' # G0b stays open until the researcher judges the measurement and the data
#' csdg_assess(csdg_check(claim, imp))
#' g0b = csdg_judge("G0b", supported(), note = "Simulated variables, measured without error.")
#' chk = csdg_check(claim, imp, judgments = g0b)
#' chk
#' csdg_assess(chk)
#' @export
csdg_check = function(claim, x, min_importance = 0.01, stability = 0.9, min_difference = NULL, min_change = NULL,
                      max_r2 = 0.5, dependent_groups = NULL, level = 0.95, se_factor = 2, se_factor_dependent = 3,
                      se_factor_r2 = 0.16, interval_rule = c("open_if_inconclusive", "report_only"), mc_precision = 0.1,
                      mc_repetitions = 500L, dependence_scope = c("no_ratio", "order", "all", "none"),
                      dependence_r2 = 0.16, tie_decision = c("ratio", "open"),
                      judgments = NULL, note = NULL) {
  assert_class(claim, "CSDGDerivedClaim", .var.name = "claim")
  imp = .csdg_check_input(x, claim)
  assert_number(min_importance, lower = 0, upper = 1, .var.name = "min_importance")
  if (min_importance <= 0 || min_importance >= 1) .csdg_stop("`min_importance` must lie strictly between 0 and 1.")
  assert_number(stability, lower = 0, upper = 1, .var.name = "stability")
  if (stability <= 0) .csdg_stop("`stability` must be greater than 0.")
  assert_number(min_difference, lower = 0, finite = TRUE, null.ok = TRUE, .var.name = "min_difference")
  assert_number(min_change, lower = 0, finite = TRUE, null.ok = TRUE, .var.name = "min_change")
  assert_number(max_r2, lower = 0, upper = 1, .var.name = "max_r2")
  dependent_groups = .csdg_resolve_dependent_groups(dependent_groups, imp$fits$features)
  assert_number(level, lower = 0, upper = 1, .var.name = "level")
  if (level <= 0 || level >= 1) .csdg_stop("`level` must lie strictly between 0 and 1.")
  assert_number(se_factor, lower = 1, finite = TRUE, .var.name = "se_factor")
  assert_number(se_factor_dependent, lower = 1, finite = TRUE, .var.name = "se_factor_dependent")
  assert_number(se_factor_r2, lower = 0, upper = 1, .var.name = "se_factor_r2")
  interval_rule = match.arg(interval_rule)
  assert_number(mc_precision, lower = 0, finite = TRUE, null.ok = TRUE, .var.name = "mc_precision")
  if (!is.null(mc_precision) && mc_precision <= 0) .csdg_stop("`mc_precision` must be greater than 0 or NULL.")
  assert_int(mc_repetitions, lower = 2L, .var.name = "mc_repetitions")
  # A scope given in the call is the analyst's setting; without one, the default depends on the learners.
  scope_given = !missing(dependence_scope)
  dependence_scope = match.arg(dependence_scope)
  assert_number(dependence_r2, lower = 0, upper = 1, .var.name = "dependence_r2")
  tie_decision = match.arg(tie_decision)
  judgments = .csdg_normalize_judgments(judgments)
  assert_string(note, min.chars = 1L, null.ok = TRUE, .var.name = "note")
  .csdg_check_compatible(claim, imp)
  scope = .csdg_resolve_dependence_scope(claim, imp, if (scope_given) dependence_scope, dependence_r2)
  dependence_scope = scope$scope
  direction = identical(claim$kind, "direction")
  is_default = function(value, default) isTRUE(all.equal(value, default))
  analyst = "set by the analyst"
  criteria = list(
    min_importance = min_importance,
    stability = stability,
    min_difference_supplied = !is.null(min_difference),
    min_difference_value = min_difference,
    min_change = if (direction) min_change %||% .csdg_default_min_change(imp$fits) else NULL,
    max_r2 = max_r2,
    dependent_groups = dependent_groups,
    factor = if (identical(claim$kind, "relies_mainly")) claim$factor,
    level = level,
    # The interval rule: the factor of the standard error, and for a comparison of two predictors that predict each
    # other with R^2 of at least se_factor_r2, the factor se_factor_dependent (see .csdg_comparison_se_factor()).
    se_factor = se_factor,
    se_factor_dependent = se_factor_dependent,
    se_factor_r2 = se_factor_r2,
    # Variance of the learner average with repeated cross-validation (see ?csdg_learner_pfi_interval).
    cv_variance = .csdg_repeated_cv_variance(),
    interval_rule = interval_rule,
    mc_precision = mc_precision,
    mc_repetitions = as.integer(mc_repetitions),
    dependence_scope = dependence_scope,
    dependence_r2 = dependence_r2,
    # How the tie rule decides a comparison in its scope: by the ratio comparison of the two predictors with the
    # ratio `tie_ratio` (the factor 2 of "mainly"), as a relies-mainly comparison ("ratio"), or not at all ("open").
    tie_decision = tie_decision,
    tie_ratio = .csdg_tie_ratio,
    fixed = format(Sys.Date()),
    sources = list(
      min_importance = if (is_default(min_importance, 0.01)) "article convention" else analyst,
      stability = if (is_default(stability, 0.9)) "article convention" else analyst,
      factor = if (identical(claim$kind, "relies_mainly")) {
        if (is_default(claim$factor, 2)) "article convention" else analyst
      },
      min_difference = if (is.null(min_difference)) "article recommendation (equal to the minimum importance)" else
        analyst,
      interval_rule = if (identical(interval_rule, "open_if_inconclusive") && is_default(level, 0.95)) {
        "article recommendation"
      } else {
        analyst
      },
      se_factor = if (is_default(se_factor, 2)) "article recommendation" else analyst,
      se_factor_dependent = if (is_default(se_factor_dependent, 3) && is_default(se_factor_r2, 0.16)) {
        "article recommendation"
      } else {
        analyst
      },
      mc_precision = if (!is.null(mc_precision)) {
        if (is_default(mc_precision, 0.1) && is_default(mc_repetitions, 500)) "article recommendation" else analyst
      },
      # The tie rule: without a scope in the call, the default scope "no_ratio" or, for a learner with an L1 or
      # elastic-net penalty, the default for a sparse learner, "all", with the cutoff .16; a scope in the call is set
      # by the analyst (see .csdg_resolve_dependence_scope()).
      dependence_scope = .csdg_dependence_scope_source(scope$source, dependence_scope, dependence_r2),
      tie_decision = if (identical(tie_decision, "ratio")) "article recommendation" else analyst,
      min_change = if (direction) if (is.null(min_change)) "package default" else analyst,
      max_r2 = if (is_default(max_r2, 0.5)) "package default" else analyst
    )
  )
  chk = .csdg_check_impl(claim, imp, criteria, judgments, note, origin = "retrospective_exploratory")
  .csdg_log_claim("csdg_check", claim, imp$fits, result = .csdg_status_summary(chk$table))
  chk
}

.csdg_resolve_dependent_groups = function(groups, features) {
  if (is.null(groups) || !length(groups)) return(NULL)
  assert_list(groups, types = "character", min.len = 1L, names = "unique", .var.name = "dependent_groups")
  unknown = setdiff(unlist(groups), features)
  if (length(unknown)) .csdg_stop("Unknown predictors in `dependent_groups`: %s.", paste(unknown, collapse = ", "))
  if (any(lengths(groups) < 2L)) .csdg_stop("Each group in `dependent_groups` needs at least two predictors.")
  lapply(groups, unique)
}

# Normalizes the results passed to csdg_check(): a CSDGImportance, or for direction claims also fits or effects.
.csdg_check_input = function(x, claim) {
  if (inherits(x, "CSDGImportance")) return(x)
  if (inherits(x, c("CSDGFits", "CSDGEffect"))) {
    if (!identical(claim$kind, "direction")) {
      .csdg_stop("A %s claim is checked on PFI; pass a csdg_importance() result.", gsub("_", " ", claim$kind))
    }
    return(.csdg_performance_only(if (inherits(x, "CSDGEffect")) x$fits else x))
  }
  .csdg_stop("`x` must be a csdg_importance() result%s.", if (identical(claim$kind, "direction")) {
    ", a csdg_effect() result, or a csdg_fit() result"
  } else "")
}

# An importance-like object without PFI, with the held-out losses and the improvement (for direction claims).
.csdg_performance_only = function(fits) {
  .csdg_check_fits(fits)
  learners = names(fits$resamples)
  losses = .csdg_all_fold_losses(fits)
  fold_of = unique(as.data.table(fits$resamples[[1L]]$fold_scores)[, .(iteration, fold)])
  tables = .csdg_performance_tables(fits, losses, learners, fold_of)
  structure(list(fits = fits, learners = learners, loss = fits$loss, measure = fits$measure$id,
    repetitions = NA_integer_, groups = NULL, strata_features = character(), strata_definition = character(),
    conditional_on = list(), pfi = NULL, conditional = NULL, performance = tables$performance, fold_pfi = NULL,
    summary = NULL, improvement = tables$improvement), class = c("CSDGPerformance", "list"))
}

#' Enter a judgment on a property that cannot be computed
#'
#' @description
#' Records the researcher's judgment on a property of a claim that the package cannot compute.
#' The most common one is G0b (measurement and data): whether the variables were measured, coded, and sampled so that
#' they cover what the claim names.
#' The data alone cannot show this, so [csdg_check()] leaves G0b open until it is judged, and the assessment stays
#' unresolved.
#' The judgment rests on the codebook, the data collection, and checks of the data, such as the coding of the outcome,
#' missing values, and out-of-range values; a claim that names constructs also needs validity evidence for them.
#' For a claim that names constructs (`refers_to = "constructs"`), the criterion of G0b states the article's defaults
#' for a construct: structure (documented indicators and a one-factor model, WLSMV for ordinal items, with CFI of at
#' least .95, SRMR and RMSEA with the upper limit of its 90% interval of at most .08, and no residual correlation above
#' .10; if it fails, a model with residual covariances that the item content documents (e.g., between reverse-keyed
#' items) is the baseline, and if none fits, G0b is contradicted); reliability of at least .70 for the form in which
#' the items enter (omega for a scale score, coefficient H for items entered separately and permuted jointly; a single
#' item leaves G0b open); and measurement invariance with respect to the outcome (the items relate to it only through
#' the construct) and across groups that differ in measurement or administration, judged by effect sizes with 95%
#' intervals: an intercept or loading effect beyond 0.20 standard deviations of the item's latent response with its
#' whole interval, Holm-adjusted across the invariance effects, contradicts G0b, and every interval within 0.20
#' supports invariance.
#' Invariance with respect to the outcome is decided, for an outcome that forms groups, by the intercept and loading
#' shifts of a multiple-group model; for a continuous outcome, the record states the criterion, such as the direct
#' effects of the outcome on the items in a multiple-indicators, multiple-causes (MIMIC) model and, for loadings, its
#' interaction with the factor (moderated nonlinear factor analysis; Bauer, 2017), per stated change of the outcome,
#' against the same margin.
#' Invariance across groups: scalar (thresholds and intercepts) if the learner uses item levels (as with item responses
#' as inputs) or if levels are compared; metric otherwise.
#' A ranking of constructs also holds with factor-score predictors, which removes the learner's separate use of the
#' items but not the scores' reliabilities or any noninvariance they inherit, so this criterion supports G0b only
#' together with invariance with respect to the outcome.
#' A contradicted G0b of such a claim is the coverage rule for constructs, a conservative rule: the claim is not met
#' without being shown false, and the observation of the judgment and the assessment say so.
#' Other judgments record, for example, a coding error found in the data.
#' Pass the result to [csdg_check()] (`judgments`); [csdg_confirm()] carries the judgments of the check over to new
#' data unless its `judgments` replace them.
#' A judgment on G0b replaces the package's G0b entry; a judgment on any other gate is added as a further required
#' property.
#' Because the decision rule keeps the worst status per gate, a judgment can make a computed property open or
#' contradicted but never offsets a computed contradiction.
#'
#' @references
#' Bauer, D. J. (2017). A more general model for testing measurement invariance and differential item functioning.
#' Psychological Methods, 22(3), 507-526.
#'
#' @param gate Gate identifier, for example `"G0b"`.
#' @param status `supported()`, `contradicted()`, or `open_status()`.
#' @param note The observation and its basis, for example "Items as in the codebook; outcome coded from item W3;
#'   no out-of-range values" or "Reliability .86 and scalar invariance across waves (Table S4)".
#' @param property Optional property text; defaults to the package's text for the gate.
#'
#' @return A `CSDGJudgment` list with `gate`, `status`, `note`, `property`, and `date`.
#' @examples
#' csdg_judge("G0b", supported(), note = "Items as in the codebook; no out-of-range values.")
#' csdg_judge("G0b", supported(), note = "Reliability .86 and scalar invariance across the two waves.")
#' @export
csdg_judge = function(gate, status, note, property = NULL) {
  assert_choice(gate, .csdg_requirement_ids, .var.name = "gate")
  assert_choice(status, .csdg_property_statuses, .var.name = "status")
  assert_string(note, min.chars = 1L, .var.name = "note")
  assert_string(property, min.chars = 1L, null.ok = TRUE, .var.name = "property")
  structure(
    list(gate = gate, status = status, note = note, property = property %||% .csdg_default_property(gate),
      date = format(Sys.Date())),
    class = c("CSDGJudgment", "list")
  )
}

#' @export
format.CSDGJudgment = function(x, ...) {
  sprintf("<CSDG judgment> %s %s: %s", x$gate, x$status, x$note)
}

#' @export
print.CSDGJudgment = function(x, ...) {
  cat(format(x, ...), sep = "\n")
  invisible(x)
}

.csdg_default_property = function(gate) {
  switch(gate,
    G0a = "The claim and its six scope elements are stated.",
    G0b = "The data cover what the claim names.",
    G1 = "The learner predicts adequately on held-out data.",
    G2 = "The procedure computes the named quantity, and the result shows what the claim says.",
    G5 = "The result persists when the same quantity is estimated again.",
    G6a = "The result holds for all learners the claim covers.",
    sprintf("The property of %s holds.", gate)
  )
}

.csdg_normalize_judgments = function(judgments) {
  if (is.null(judgments)) return(list())
  if (inherits(judgments, "CSDGJudgment")) return(list(judgments))
  assert_list(judgments, .var.name = "judgments")
  if (!all(vapply(judgments, inherits, logical(1L), what = "CSDGJudgment"))) {
    .csdg_stop("`judgments` must be a csdg_judge() result or a list of them.")
  }
  unname(judgments)
}

.csdg_default_min_change = function(fits) {
  if (identical(fits$task_type, "classif")) return(0.02)
  if (is.null(fits$task)) return(NA_real_)
  0.1 * stats::sd(fits$task$data(cols = fits$target)[[fits$target]], na.rm = TRUE)
}

.csdg_check_compatible = function(claim, imp, new_data = FALSE) {
  fits = imp$fits
  if (!identical(claim$kind, "direction")) {
    claim_quantity = claim$source$quantity %||% "pfi"
    if (!identical(claim_quantity, .csdg_quantity(imp))) {
      .csdg_stop("The claim was derived from %s; check it on a %s result.", toupper(claim_quantity),
        if (identical(claim_quantity, "loco")) "csdg_loco()" else "csdg_importance()")
    }
    if (.csdg_is_loco(imp)) .csdg_require_loco_units(imp, claim)
  }
  if (!new_data && !identical(fits$data_hash, claim$source$data_hash)) {
    .csdg_stop(paste(
      "`x` was computed on other data than the claim was derived from;",
      "use csdg_confirm() to apply the claim's criteria to new data."
    ))
  }
  if (!is.na(claim$source$loss) && !identical(imp$loss, claim$source$loss)) {
    .csdg_stop("`x` uses the loss %s; the claim was derived with %s.", imp$loss, claim$source$loss)
  }
  if (!new_data && !is.null(claim$source$learner_specs) &&
      !identical(claim$source$learner_specs, fits$learner_specs[claim$covered] %||%
        .csdg_learner_specs(fits$learners, claim$covered))) {
    .csdg_stop("The learner specification differs from the one used to derive the claim.")
  }
  missing_learners = setdiff(claim$covered, .csdg_learners(imp))
  if (length(missing_learners)) {
    .csdg_stop("`x` does not contain the learners the claim covers: %s.", paste(missing_learners, collapse = ", "))
  }
  named = c(claim$predictors, claim$first, claim$second, claim$feature)
  missing_features = setdiff(named, fits$features)
  if (length(missing_features)) {
    .csdg_stop("The predictors of the claim are not features of `x`: %s.", paste(missing_features, collapse = ", "))
  }
  if (identical(claim$kind, "direction") && length(setdiff(claim$covered, claim$effect$learner))) {
    .csdg_stop("The claim stores no ALE changes for the learners it covers.")
  }
  invisible(TRUE)
}

# Per-learner criteria derived from the fixed criteria and the improvement in `imp`.
.csdg_resolve_criteria = function(criteria, imp) {
  learners = .csdg_learners(imp)
  improvement = .csdg_improvement(imp, learners)
  criteria$need = as.integer(ceiling(criteria$stability * imp$fits$K - 1e-8))
  criteria$min_difference = stats::setNames(if (criteria$min_difference_supplied) {
    rep(criteria$min_difference_value, length(learners))
  } else {
    criteria$min_importance * pmax(improvement, 0)
  }, learners)
  criteria$tau = stats::setNames(criteria$min_importance * improvement, learners)
  criteria
}

# Split the raw permutation values of a csdg_fold_pfi() result into K x R matrices per feature group.
.csdg_raw_all = function(result) {
  raw = as.data.table(result$raw)
  groups = unique(raw$feature_group)
  stats::setNames(lapply(groups, function(group) {
    rows = raw[raw$feature_group == group]
    rows = rows[order(rows$iteration, rows$permutation_repetition)]
    iterations = sort(unique(rows$iteration))
    matrix(rows$importance, nrow = length(iterations), byrow = TRUE, dimnames = list(iterations, NULL))
  }), groups)
}

.csdg_view = function(imp, learner, criteria) {
  fits = imp$fits
  improvement_row = match(learner, imp$improvement$learner)
  has_pfi = !is.null(imp$pfi)
  P = if (has_pfi) .csdg_fold_matrix(imp, learner)
  raw_conditional = if (is.null(imp$conditional[[learner]])) list() else {
    lapply(imp$conditional[[learner]], function(result) .csdg_raw_all(result)[[1L]])
  }
  shape = .csdg_resampling_shape(fits)
  list(
    learner = learner,
    label = .csdg_learner_label(fits, learner),
    q = .csdg_quantity_label(imp),
    # LOCO: the factor of the interval rule reads the pairwise R^2, the tie rule does not apply.
    loco = .csdg_is_loco(imp),
    # Monte Carlo error exists only with at least two permutations per fold (not for LOCO).
    mc = has_pfi && !is.na(imp$repetitions) && imp$repetitions >= 2L,
    P = P, avg = if (has_pfi) colMeans(P),
    G = if (has_pfi) .csdg_fold_matrix(imp, learner, "grouped"),
    C = if (has_pfi) .csdg_fold_matrix(imp, learner, "conditional"),
    raw = if (has_pfi) .csdg_raw_all(imp$pfi[[learner]]),
    raw_conditional = raw_conditional,
    improvement = imp$improvement[improvement_row],
    I = .csdg_improvement(imp, learner),
    tau = criteria$tau[[learner]],
    delta = criteria$min_difference[[learner]],
    K = fits$K, R = imp$repetitions,
    # With r repetitions of K-fold cross-validation, the K - 1 degrees of freedom of the interval.
    repetitions = shape$repetitions, folds = shape$folds,
    n_train = fits$n_train, n_test = fits$n_test,
    level = criteria$level,
    se_factor = criteria[["se_factor"]],
    se_factor_dependent = criteria[["se_factor_dependent"]] %||% criteria[["se_factor"]],
    se_factor_r2 = criteria[["se_factor_r2"]] %||% 0.16,
    cv_variance = criteria$cv_variance,
    mc_precision = criteria$mc_precision,
    mc_repetitions = criteria$mc_repetitions %||% 500L,
    # The tie rule (for the texts of the procedure).
    dependence_scope = criteria$dependence_scope %||% "none",
    dependence_r2 = criteria$dependence_r2,
    tie_decision = criteria$tie_decision %||% "ratio",
    tie_ratio = criteria$tie_ratio %||% .csdg_tie_ratio,
    # Named predictors that the extrapolation screen flags as an unresolved threat (set in .csdg_check_impl()).
    screen_flagged = character()
  )
}

.csdg_q = function(level, R) stats::qt(1 - (1 - level) / 2, R - 1L)

# Monte Carlo error of a learner average: of a margin a - factor * b, or of a single value (b = NULL). With one value
# per fold (LOCO), there is no Monte Carlo error, and the threshold is 0.
.csdg_mc_average = function(raw_a, raw_b = NULL, factor = 1, level = 0.95) {
  K = nrow(raw_a)
  R = ncol(raw_a)
  if (R < 2L) return(list(se = 0, threshold = 0, se_k = rep(0, K)))
  se_k = vapply(seq_len(K), function(k) {
    if (is.null(raw_b)) {
      stats::sd(raw_a[k, ]) / sqrt(R)
    } else {
      csdg_pfi_mc_difference(raw_a[k, ], factor * raw_b[k, ], level = level)$se
    }
  }, numeric(1L))
  se = sqrt(sum(se_k^2)) / K
  list(se = se, threshold = .csdg_q(level, R) * se, se_k = se_k)
}

# Corrected resampled t interval of a learner average with the standard error multiplied by `se_factor` (by default
# that of the view, 2; see .csdg_comparison_se_factor() for comparisons of two predictors) and, with repeated
# cross-validation, the variance `cv_variance` and K - 1 degrees of freedom for K folds per repetition.
.csdg_interval = function(values, view, se_factor = view$se_factor %||% 1) {
  csdg_learner_pfi_interval(values, n_train = view$n_train, n_test = view$n_test, level = view$level,
    se_factor = se_factor, folds = if (isTRUE(view$repetitions > 1L)) view$folds, variance = view$cv_variance)
}

# Interval rule: the factor of the standard error of a comparison of two predictors (PFI or LOCO) whose R^2 on each
# other is `r2` (the pairwise R^2 of the tie rule; for a comparison with a group, the largest
# pairwise R^2 between the members of the two sets; NA without task data). From `se_factor_r2` on, the factor is
# `se_factor_dependent` (3 by default), at least `se_factor`; otherwise, and for single predictors, it is `se_factor`
# (2 by default).
.csdg_comparison_se_factor = function(view, r2) {
  base = view$se_factor %||% 1
  dependent = view$se_factor_dependent %||% base
  if (is.na(r2) || dependent <= base || r2 < (view$se_factor_r2 %||% Inf) - 1e-12) return(base)
  dependent
}

# The R^2 that sets the factor of a comparison between the predictors `a` and `b` (sets of predictors for a group of
# grouped PFI or LOCO): the largest pairwise R^2 between a member of `a` and a member of `b` (a single pair for two
# predictors); NA without task data or if no pair has an R^2.
.csdg_set_pair_r2 = function(view, a, b) {
  if (is.null(view$pair_r2)) return(NA_real_)
  values = unlist(lapply(a, function(x) vapply(setdiff(b, x), function(y) view$pair_r2(x, y), numeric(1L))))
  values = values[!is.na(values)]
  if (length(values)) max(values) else NA_real_
}

# Whether a check needs the pairwise R^2 of the predictors: for the tie rule (a scope other than
# "none") or for the factor `se_factor_dependent` (if it exceeds `se_factor`).
.csdg_needs_pair_r2 = function(criteria) {
  base = criteria[["se_factor"]] %||% 1
  !identical(criteria$dependence_scope %||% "none", "none") ||
    (criteria[["se_factor_dependent"]] %||% base) > base + 1e-12
}

# Status of one margin (see ?csdg_check): symmetric in the requirement of a difference beyond Monte Carlo error and in
# the interval rule. Under the Monte Carlo rule (`precise = FALSE`), the margin is open whatever its estimate.
.csdg_margin_status = function(estimate, lower, upper, mc_threshold, delta, rule, strict = FALSE, precise = TRUE) {
  if (!precise) return("open")
  point = if (strict) estimate > 0 else estimate >= 0
  beyond = is.na(mc_threshold) || abs(estimate) > mc_threshold
  interval = identical(rule, "open_if_inconclusive")
  if (!point && beyond && (!interval || upper <= -delta)) return("contradicted")
  if (point && beyond && (!interval || lower >= delta)) return("supported")
  "open"
}

# A negligible difference: the whole interval lies within the smallest relevant difference of zero (only under the
# interval rule, and only for a positive smallest relevant difference).
.csdg_negligible = function(lower, upper, delta, rule) {
  identical(rule, "open_if_inconclusive") && is.finite(delta) && delta > 0 && lower > -delta && upper < delta
}

# Why a margin is open: "mc_precision" (the Monte Carlo standard error is too large relative to the sampling standard
# error; Monte Carlo rule), "negligible" (the interval lies within the smallest relevant difference of zero),
# "within_mc", or "interval"; "" otherwise. Without Monte Carlo error (threshold 0), only the interval can leave a
# margin open.
.csdg_margin_reason = function(status, estimate, mc_threshold, negligible = FALSE, precise = TRUE) {
  if (!identical(status, "open")) return("")
  if (!precise) return("mc_precision")
  if (negligible) return("negligible")
  if (!is.na(mc_threshold) && mc_threshold > 0 && abs(estimate) <= mc_threshold) "within_mc" else "interval"
}

# Ratio of the Monte Carlo standard error of a learner average to its sampling standard error after `se_factor`; NA
# without Monte Carlo error.
.csdg_mc_ratio = function(mc_se, se, se_factor) {
  if (is.na(mc_se) || mc_se <= 0) return(if (is.na(mc_se)) NA_real_ else 0)
  if (se <= 0) return(Inf)
  mc_se / (se_factor * se)
}

# Monte Carlo rule (`mc_precision`, 0.1 by default): with fewer than `mc_repetitions` permutations per fold, the Monte
# Carlo standard error may be at most `mc_precision` times the sampling standard error after `se_factor`.
.csdg_mc_precise = function(ratio, view) {
  if (is.null(view$mc_precision) || !isTRUE(view$mc) || is.na(ratio)) return(TRUE)
  if (!is.na(view$R) && view$R >= view$mc_repetitions) return(TRUE)
  ratio <= view$mc_precision
}

# Status of a floor (minimum importance): open within Monte Carlo error; a shortfall must be established.
.csdg_floor_status = function(estimate, tau, mc_threshold, upper, rule, has_scale = TRUE) {
  if (!has_scale) return("open")
  if (abs(estimate - tau) <= mc_threshold) return("open")
  if (estimate >= tau) return("supported")
  if (!identical(rule, "open_if_inconclusive") || upper < tau) return("contradicted")
  "open"
}

.csdg_worst = function(statuses) {
  if (any(statuses == "contradicted")) "contradicted" else if (any(statuses == "open")) "open" else "supported"
}

# The t quantile of a two-sided interval of csdg_learner_pfi_interval() at `level` (K - 1 degrees of freedom).
.csdg_interval_q = function(interval, level) stats::qt(1 - (1 - level) / 2, interval$df)

# Holding factor of a status that an interval decides (see ?csdg_check): the largest factor of the corrected standard
# error `se` (before any factor) at which the status holds, that is, the factor at which the bound of the interval
# reaches its threshold in the decided direction: (estimate - support_at) / (q se) for a supported status and
# (contradict_at - estimate) / (q se) for a contradicted one, with q the t quantile of the interval. For a margin, the
# thresholds are the smallest relevant difference and its negative; for the minimum importance, NA (its support needs
# no interval) and the minimum; for a direction claim, the minimum change and its negative. NA for an open status and
# where no interval decides (`rule` "report_only"); Inf for a standard error of 0.
.csdg_holding_factor = function(status, estimate, se, q, support_at, contradict_at, rule) {
  if (!identical(rule, "open_if_inconclusive") || length(status) != 1L || is.na(status)) return(NA_real_)
  distance = if (identical(status, "supported")) {
    estimate - support_at
  } else if (identical(status, "contradicted")) {
    contradict_at - estimate
  } else {
    NA_real_
  }
  if (is.na(distance) || is.na(se) || is.na(q)) return(NA_real_)
  if (se <= 0) return(if (distance >= 0) Inf else NA_real_)
  distance / (q * se)
}

# One margin on the learner average: fold values va - factor * vb with permutation values ra, rb. `se` is the
# corrected standard error before the factor is applied; `se_factor` is the factor of the interval, which depends on
# the R^2 of the two predictors on each other (`pair_r2`; for a group, `versus_members` holds its predictors, and the
# largest pairwise R^2 counts); `mc_ratio` divides the Monte Carlo standard error by the standard error after
# `se_factor` of the view (the Monte Carlo rule is the same for every comparison, whatever the factor of its
# interval); `holding_factor` is the largest factor at which its status holds (.csdg_holding_factor()).
.csdg_margin = function(view, predictor, versus, va, vb, ra, rb, factor, strict, rule, versus_members = versus) {
  values = va - factor * vb
  estimate = mean(values)
  r2 = .csdg_set_pair_r2(view, predictor, versus_members)
  interval = .csdg_interval(values, view, se_factor = .csdg_comparison_se_factor(view, r2))
  mc = .csdg_mc_average(ra, rb, factor, view$level)
  ratio = if (isTRUE(view$mc)) .csdg_mc_ratio(mc$se, interval$se, view$se_factor %||% 1) else NA_real_
  precise = .csdg_mc_precise(ratio, view)
  status = .csdg_margin_status(estimate, interval$lower, interval$upper, mc$threshold, view$delta, rule, strict,
    precise = precise)
  negligible = .csdg_negligible(interval$lower, interval$upper, view$delta, rule)
  data.table(
    predictor = predictor, versus = versus, factor = factor, estimate = estimate, lower = interval$lower,
    upper = interval$upper, se = interval$se, se_factor = interval$se_factor, mc_se = mc$se,
    mc_threshold = mc$threshold, mc_ratio = ratio, beyond_mc = abs(estimate) > mc$threshold,
    point_holds = if (strict) estimate > 0 else estimate >= 0,
    status = status, reason = .csdg_margin_reason(status, estimate, mc$threshold, negligible, precise),
    holding_factor = .csdg_holding_factor(status, estimate, interval$se, .csdg_interval_q(interval, view$level),
      view$delta, -view$delta, rule),
    pair_r2 = r2
  )
}

# Order of margins from the weakest: contradicted before open before supported, then by the lower bound of the
# corrected interval and by the estimate.
.csdg_weakest_order = function(tab) {
  order(match(tab$status, c("contradicted", "open", "supported")), tab$lower, tab$estimate)
}

.csdg_weakest = function(tab) tab[.csdg_weakest_order(tab)[[1L]]]

# The default scope of the tie rule: the first choice of `dependence_scope` in csdg_check().
.csdg_default_dependence_scope = function() eval(formals(csdg_check)$dependence_scope)[[1L]]

# Whether the tie rule applies to comparisons of two single predictors with the margin factors `factor` (see
# ?csdg_check): with the scope "no_ratio" (default), to every comparison without a ratio margin of at least `ratio`
# (2, the ratio of the ratio criterion; a factor below it, with a tolerance of 1e-12: the comparison of an order claim,
# the comparisons of a top-k claim, those of a relies-mainly claim with a factor below 2, and the equivalence revision
# of such a comparison); with "order", to the comparison of an order claim only (`order_claim`; the scope of the plan
# of the article's validation simulation of the defaults, Supplement C); with "all", to every comparison of two
# predictors (the default for a sparse learner); with "none", to none. Margins with a factor of at least 2 ("relies
# mainly", factor 2 by default) are decided by their own interval with the factor of the interval rule. Comparisons
# with a group are never passed here.
.csdg_tie_rule_scope = function(scope, factor, order_claim = FALSE, ratio = .csdg_tie_ratio) {
  n = length(factor)
  switch(scope %||% "none",
    no_ratio = !is.na(factor) & factor < ratio - 1e-12,
    order = rep(isTRUE(order_claim), n),
    all = rep(TRUE, n),
    rep(FALSE, n)
  )
}

# The ratio of the ratio criterion of the tie rule: the factor 2 of "relies mainly on", the article's convention.
.csdg_tie_ratio = 2

# Whether the tie rule decides the comparisons in its scope by the ratio criterion: with `tie_decision = "ratio"`
# (default) and the scopes "no_ratio" and "order", whose comparisons have no ratio margin of at least 2. Under the
# scope "all" (the default for a sparse learner) and with `tie_decision = "open"`, every comparison in the scope is
# open.
.csdg_tie_ratio_applies = function(criteria) {
  (criteria$dependence_scope %||% "none") %in% c("no_ratio", "order") &&
    identical(criteria$tie_decision %||% "ratio", "ratio")
}

# Columns of the tie rule in a table of comparisons: `tie_rule` is "" outside the rule, "ratio" for a comparison
# decided by the ratio criterion, and "open" for one that the rule leaves open (reason "dependent_pair"); `ratio` is
# the ratio of the criterion; `ratio_*` hold the ratio comparison of the predictor with the other predictor (PFI of the
# predictor minus twice that of the other), `mirror_*` the mirrored one (PFI of the other minus twice that of the
# predictor), both computed as a relies-mainly comparison (NA where the criterion was not applied). `ratio_mc` is TRUE
# if the Monte Carlo rule alone prevents a decision, so that PFI with 500 permutations per fold can
# decide the comparison.
.csdg_tie_columns = function(tab) {
  n = nrow(tab)
  defaults = list(tie_rule = rep("", n), ratio = rep(NA_real_, n), ratio_estimate = rep(NA_real_, n),
    ratio_lower = rep(NA_real_, n), ratio_upper = rep(NA_real_, n), ratio_status = rep(NA_character_, n),
    ratio_reason = rep(NA_character_, n), mirror_estimate = rep(NA_real_, n), mirror_lower = rep(NA_real_, n),
    mirror_upper = rep(NA_real_, n), mirror_status = rep(NA_character_, n), mirror_reason = rep(NA_character_, n),
    ratio_mc = rep(NA, n))
  for (column in names(defaults)) if (is.null(tab[[column]])) tab[, (column) := defaults[[column]]]
  tab
}

# Tie rule (decision D1b of the article's workflow simulation, cutoff .16 after most results of its validation
# simulation of the defaults, Supplement C): two predictors that predict each other with R^2 of at least
# `dependence_r2` (default .16) can be exchangeable for the learner, which may favor either of them, and the folds,
# which share most of their training data, do not show it.
# A comparison between them in the scope of .csdg_tie_rule_scope() is therefore decided by the ratio criterion
# (`tie_decision = "ratio"`, scopes "no_ratio" and "order"): its ratio comparison, the PFI of the first predictor minus
# twice that of the second (`value_of()` and `raw_of()` give the fold values and the permutation values), is computed
# exactly as a comparison of a relies-mainly claim with factor 2 (.csdg_margin(): the interval of the interval rule,
# whose factor reads the same R^2, the smallest relevant difference, the requirement of a difference beyond Monte
# Carlo error, and the Monte Carlo rule). Exactly one contrast must pass, and its favored predictor must have
# a positive mean PFI exceeding the other's. Otherwise the comparison remains open (reason "dependent_pair").
# Under the scope "all" and with `tie_decision = "open"`, a comparison in
# the scope is open whatever its interval shows. The threat bears on the interval of the comparison itself, so the
# interval of the comparison does not decide it: evidence on which an unresolved threat bears cannot contradict a
# property (the precedence of the article). PFI only: LOCO measures the information a predictor does not share with
# the others. `pair_r2` is the larger R^2 of the two least-squares regressions of one predictor on the other (factors
# one-hot encoded) on the rows of the task in which both are observed; the margins store it, because it also sets the
# factor of their interval (.csdg_comparison_se_factor()). A comparison with a margin factor below the ratio 2 (for
# example a relies-mainly claim with factor 1.5) is decided like one without a ratio margin. The holding factor of a
# comparison decided by the ratio criterion is that of the deciding ratio comparison; an open one has none.
.csdg_mark_dependent = function(tab, view, criteria, order_claim = FALSE, value_of = NULL, raw_of = NULL) {
  if (is.null(tab$pair_r2)) tab$pair_r2 = NA_real_
  if (is.null(tab$holding_factor)) tab$holding_factor = NA_real_
  tab = .csdg_tie_columns(tab)
  scope = criteria$dependence_scope %||% "none"
  if (identical(scope, "none") || is.null(view$pair_r2) || isTRUE(view$loco) || !nrow(tab)) return(tab)
  r2 = tab$pair_r2
  ratio = criteria$tie_ratio %||% .csdg_tie_ratio
  hit = .csdg_tie_rule_scope(scope, tab$factor, order_claim, ratio) & !is.na(r2) &
    r2 >= criteria$dependence_r2 - 1e-12
  if (!any(hit)) return(tab)
  decide = .csdg_tie_ratio_applies(criteria) && !is.null(value_of) && !is.null(raw_of)
  for (i in which(hit)) {
    tab$status[[i]] = "open"
    tab$reason[[i]] = "dependent_pair"
    tab$holding_factor[[i]] = NA_real_
    tab$tie_rule[[i]] = "open"
    if (!decide) next
    j = tab$predictor[[i]]
    l = tab$versus[[i]]
    # The ratio comparison and its mirror, each as a relies-mainly comparison (not strict, as for "mainly").
    first = value_of(j)
    second = value_of(l)
    forward = .csdg_margin(view, j, l, first, second, raw_of(j), raw_of(l), ratio, strict = FALSE,
      rule = criteria$interval_rule)
    mirror = .csdg_margin(view, l, j, second, first, raw_of(l), raw_of(j), ratio, strict = FALSE,
      rule = criteria$interval_rule)
    tab$ratio[[i]] = ratio
    tab$ratio_estimate[[i]] = forward$estimate
    tab$ratio_lower[[i]] = forward$lower
    tab$ratio_upper[[i]] = forward$upper
    tab$ratio_status[[i]] = forward$status
    tab$ratio_reason[[i]] = forward$reason
    tab$mirror_estimate[[i]] = mirror$estimate
    tab$mirror_lower[[i]] = mirror$lower
    tab$mirror_upper[[i]] = mirror$upper
    tab$mirror_status[[i]] = mirror$status
    tab$mirror_reason[[i]] = mirror$reason
    # Whether the Monte Carlo rule alone keeps a ratio comparison open: without it, the comparison would be supported.
    blocked = function(margin) {
      identical(margin$reason, "mc_precision") && identical(.csdg_margin_status(margin$estimate, margin$lower,
        margin$upper, margin$mc_threshold, view$delta, criteria$interval_rule, strict = FALSE), "supported")
    }
    # Both twofold contrasts can pass when both means are negative. Keep the contrast results for inspection.
    difference = mean(first - second)
    first_eligible = difference > 0 && mean(first) > 0 && mirror$status != "supported"
    second_eligible = difference < 0 && mean(second) > 0 && forward$status != "supported"
    tab$ratio_mc[[i]] = (first_eligible && blocked(forward)) || (second_eligible && blocked(mirror))
    decided = if (first_eligible && forward$status == "supported") {
      "supported"
    } else if (second_eligible && mirror$status == "supported") {
      "contradicted"
    } else {
      NA_character_
    }
    if (!is.na(decided)) {
      tab$status[[i]] = decided
      tab$reason[[i]] = ""
      tab$holding_factor[[i]] = if (identical(decided, "supported")) forward$holding_factor else mirror$holding_factor
      tab$tie_rule[[i]] = "ratio"
    }
  }
  tab
}

# Extrapolation screen (G2): a flagged named predictor (`view$screen_flagged`, set when the screen is an unresolved
# threat) has marginal PFI computed on unrealistic inputs. The threat bears on that evidence, so a contradicted
# comparison of such a predictor (as the named predictor or, for an order claim, either of its two predictors) is open
# with the reason "extrapolation": it cannot contradict a claim worded without "under marginal permutation". Other
# comparisons, and the grouped and conditional comparisons of the procedure, keep their status.
.csdg_mark_screen = function(tab, view) {
  flagged = view$screen_flagged
  if (!length(flagged) || is.null(tab) || !nrow(tab)) return(tab)
  hit = tab$status == "contradicted" & (tab$predictor %in% flagged | tab$versus %in% flagged)
  if (any(hit)) {
    tab$status[hit] = "open"
    tab$reason[hit] = "extrapolation"
    if (!is.null(tab$holding_factor)) tab$holding_factor[hit] = NA_real_
  }
  tab
}

# Sparse learners: a learner that can keep one of two correlated predictors and drop the other. Returns NULL or a list
# with `reason`, a short description, and `kind`: "penalty" for an L1 or elastic-net penalty (a glmnet learner with
# alpha > 0, glmnet's default alpha being 1, an alpha that is not a number, such as a tuning token, or glmnet without a
# readable alpha; or, without a glmnet component, a learner whose name or id contains "lasso" or "elastic"), and
# "selection" for a pipeline with a filter step (PipeOpFilter), a predictor selection estimated on the training data.
# Graph learners and wrapped learners (for example an AutoTuner) are searched for their component learners. csdg_check()
# applies the default for a sparse learner to the kind "penalty"; for a predictor selection estimated on the training
# data, the scope is the analyst's setting, and the package warns. A fixed selection of columns (po("select") with a
# fixed set) is not sparse.
.csdg_sparse_learner = function(learner, name) {
  found = function(reason, kind = "penalty") list(reason = reason, kind = kind)
  components = .csdg_learner_components(learner)
  ids = vapply(components, function(l) as.character(l$id %||% ""), character(1L))
  # alpha is read from the learners that fit the model (not from a graph or wrapper, whose ids contain theirs).
  leaf = vapply(components, function(l) {
    !inherits(l, "GraphLearner") && !inherits(tryCatch(l$learner, error = function(e) NULL), "Learner")
  }, logical(1L))
  glmnet = which(leaf & grepl("glmnet", ids, fixed = TRUE))
  for (i in glmnet) {
    alpha = tryCatch(components[[i]]$param_set$values$alpha, error = function(e) NULL)
    if (is.null(alpha)) return(found(sprintf("%s with glmnet's default alpha = 1", ids[[i]])))
    if (!is.numeric(alpha) || length(alpha) != 1L || is.na(alpha)) {
      return(found(sprintf("%s with alpha not fixed to 0", ids[[i]])))
    }
    if (alpha > 0) return(found(sprintf("%s with alpha = %s", ids[[i]], format(alpha))))
  }
  if (!length(glmnet) && any(grepl("glmnet", ids, fixed = TRUE))) {
    return(found(sprintf("%s, whose alpha could not be read", ids[grepl("glmnet", ids, fixed = TRUE)][[1L]])))
  }
  if (.csdg_has_filter_step(learner)) return(found("a pipeline with a filter step", "selection"))
  # A name is read only without a glmnet component, whose alpha decides (ridge regression with alpha = 0 is not
  # sparse, whatever its name).
  if (!length(glmnet)) {
    named = c(name, ids)
    hit = named[grepl("lasso|elastic", named, ignore.case = TRUE)]
    if (length(hit)) return(found(sprintf("its name or id %s", hit[[1L]])))
  }
  NULL
}

# The covered learners that are likely sparse, as a data.table with `label` ("lasso regression (regr.cv_glmnet with
# alpha = 1)") and `kind` ("penalty" or "selection"); empty for a direction claim or LOCO, to which the tie rule does
# not apply.
.csdg_sparse_covered = function(claim, imp) {
  empty = data.table(label = character(), kind = character())
  if (identical(claim$kind, "direction") || .csdg_is_loco(imp)) return(empty)
  fits = imp$fits
  learners = fits$learners %||% list()
  rows = lapply(claim$covered, function(l) {
    learner = learners[[l]]
    found = if (is.null(learner)) NULL else .csdg_sparse_learner(learner, l)
    if (is.null(found)) return(NULL)
    data.table(label = sprintf("%s (%s)", .csdg_learner_label(fits, l), found$reason), kind = found$kind)
  })
  out = rbindlist(rows)
  if (!nrow(out)) empty else out
}

# The scope of the tie rule (see ?csdg_check): `scope`, if the call sets it (the analyst's setting, also for a sparse
# learner, with a warning if it is not "all"); otherwise the default for a sparse learner, "all", if a covered learner
# has an L1 or elastic-net penalty (with a message), and the default "no_ratio" otherwise (with a warning for a
# pipeline with a filter step, a predictor selection estimated on the training data, whose scope is the analyst's
# setting). Returns `scope` and `source` ("set", "sparse", or "default").
.csdg_resolve_dependence_scope = function(claim, imp, scope = NULL, dependence_r2 = 0.16) {
  sparse = .csdg_sparse_covered(claim, imp)
  if (!is.null(scope)) {
    .csdg_warn_sparse_learners(sparse, scope, set = TRUE)
    return(list(scope = scope, source = "set"))
  }
  penalized = sparse[sparse$kind == "penalty"]
  if (nrow(penalized)) {
    .csdg_note(paste("%s can keep one of two correlated predictors and drop the other, so the check uses the",
      "default for a sparse learner, dependence_scope = \"all\": every comparison of two predictors with R^2 of at",
      "least %s is open. A dependence_scope set in the call overrides it, for example when a simulation of the",
      "planned design supports a factor."), .csdg_sentence(.csdg_and(penalized$label)), .csdg_cutoff(dependence_r2))
    return(list(scope = "all", source = "sparse"))
  }
  default = .csdg_default_dependence_scope()
  .csdg_warn_sparse_learners(sparse, default, set = FALSE)
  list(scope = default, source = "default")
}

# Source of the scope of the tie rule for the criteria.
.csdg_dependence_scope_source = function(source, scope, dependence_r2) {
  if (!isTRUE(all.equal(dependence_r2, 0.16))) return("set by the analyst")
  switch(source,
    default = "article recommendation",
    sparse = "default for a sparse learner",
    if (identical(scope, "all")) "set by the analyst (the article recommendation for a sparse learner)" else
      "set by the analyst"
  )
}

# The learner and the learners inside it: the learners of the PipeOps of a graph learner and the inner learner of a
# wrapper such as an AutoTuner, recursively (to a depth of 5).
.csdg_learner_components = function(learner, depth = 0L) {
  if (!inherits(learner, "Learner") || depth > 5L) return(list())
  out = list(learner)
  inner = tryCatch(learner$learner, error = function(e) NULL)
  if (inherits(inner, "Learner") && !identical(inner, learner)) {
    out = c(out, .csdg_learner_components(inner, depth + 1L))
  }
  graph = tryCatch(learner$graph, error = function(e) NULL)
  if (!is.null(graph) && !is.null(graph$pipeops)) {
    for (po in graph$pipeops) {
      component = tryCatch(po$learner, error = function(e) NULL)
      if (inherits(component, "Learner")) out = c(out, .csdg_learner_components(component, depth + 1L))
    }
  }
  out
}

.csdg_has_filter_step = function(learner, depth = 0L) {
  if (!inherits(learner, "Learner") || depth > 5L) return(FALSE)
  graph = tryCatch(learner$graph, error = function(e) NULL)
  if (!is.null(graph) && !is.null(graph$pipeops) &&
    any(vapply(graph$pipeops, inherits, logical(1L), what = "PipeOpFilter"))) {
    return(TRUE)
  }
  inner = tryCatch(learner$learner, error = function(e) NULL)
  inherits(inner, "Learner") && !identical(inner, learner) && .csdg_has_filter_step(inner, depth + 1L)
}

# One warning per call if a covered learner is likely sparse (`sparse`, from .csdg_sparse_covered()) and the tie rule
# does not cover every comparison (`scope` other than "all"): for a scope set in the call (`set = TRUE`), and for a
# pipeline with a filter step (a predictor selection estimated on the training data) under the default scope, to which
# the package does not apply the default for a sparse learner.
.csdg_warn_sparse_learners = function(sparse, scope, set = FALSE) {
  if (identical(scope, "all") || !nrow(sparse)) return(invisible(NULL))
  labels = sparse$label
  one = length(labels) == 1L
  .csdg_warn(paste("%s can keep one of two correlated predictors and drop the other. For such a sparse learner,",
    "the article recommends dependence_scope = \"all\" with dependence_r2 = 0.16: every comparison of two",
    "predictors with R^2 of at least .16 is then open, unless a simulation of the planned design supports a factor.",
    "This check uses dependence_scope = \"%s\"%s%s."), .csdg_sentence(.csdg_and(labels)), scope,
    if (one) "" else " for these learners", if (set) {
      ", set in the call"
    } else {
      paste(", because the package applies the default for a sparse learner only to an L1 or elastic-net penalty;",
        "for a predictor selection estimated on the training data, set dependence_scope")
    })
  invisible(labels)
}

# A function (j, l) -> the larger R^2 of j on l and of l on j on the rows of the task (complete cases), cached; NULL
# without task data. For LOCO, it sets only the factor of the interval rule.
.csdg_pair_r2_function = function(imp) {
  task = imp$fits$task
  if (is.null(task)) return(NULL)
  dat = task$data(cols = task$feature_names)
  columns = lapply(stats::setNames(task$feature_names, task$feature_names),
    function(feature) .csdg_indicator_columns(dat[[feature]]))
  cache = new.env(parent = emptyenv())
  function(j, l) {
    key = paste(sort(c(j, l)), collapse = "\r")
    if (!is.null(cache[[key]])) return(cache[[key]])
    value = if (is.null(columns[[j]]) || is.null(columns[[l]])) NA_real_ else {
      both = c(.csdg_r2(columns[[j]], columns[[l]])$r2, .csdg_r2(columns[[l]], columns[[j]])$r2)
      if (all(is.na(both))) NA_real_ else max(both, na.rm = TRUE)
    }
    assign(key, value, envir = cache)
    value
  }
}

# Content of a ranking or order claim on the learner average. A ranking claim compares every named predictor with
# every other predictor, each comparison with its own Monte Carlo threshold and corrected interval (`comparisons`), and
# its status is the worst over the comparisons: a predictor with a smaller average than the largest other predictor can
# vary more across folds. `margins` holds the weakest comparison of each named predictor; the averages and ratios
# against the other predictor with the largest average and the margins against the largest other predictor of each
# fold are reported.
.csdg_content = function(claim, view, criteria) {
  if (identical(claim$kind, "direction")) return(.csdg_content_direction(claim, view, criteria))
  P = view$P
  avg = view$avg
  rule = criteria$interval_rule
  # Fold and permutation values of a predictor, for the ratio criterion of the tie rule.
  value_of = function(j) P[, j]
  raw_of = function(j) view$raw[[j]]
  if (identical(claim$kind, "order")) {
    a = claim$first
    b = claim$second
    margins = .csdg_margin(view, a, b, P[, a], P[, b], view$raw[[a]], view$raw[[b]], 1, strict = TRUE, rule)
    margins = .csdg_mark_screen(.csdg_mark_dependent(margins, view, criteria, order_claim = TRUE, value_of = value_of,
      raw_of = raw_of), view)
    return(list(kind = "order", margins = margins, comparisons = margins, averages = avg[c(a, b)],
      largest_other = b, ratios = NULL, margins_per_fold_max = NULL, status = .csdg_worst(margins$status)))
  }
  S = claim$predictors
  f = if (identical(claim$kind, "relies_mainly")) claim$factor else 1
  others = setdiff(colnames(P), S)
  other_avg = avg[others]
  largest = others[order(-other_avg, seq_along(other_avg))][[1L]]
  strict = identical(claim$kind, "top_k")
  comparisons = rbindlist(lapply(S, function(j) {
    rbindlist(lapply(others, function(l) {
      .csdg_margin(view, j, l, P[, j], P[, l], view$raw[[j]], view$raw[[l]], f, strict, rule)
    }))
  }))
  comparisons = .csdg_mark_screen(.csdg_mark_dependent(comparisons, view, criteria, value_of = value_of,
    raw_of = raw_of), view)
  margins = rbindlist(lapply(S, function(j) .csdg_weakest(comparisons[comparisons$predictor == j])))
  fold_max = apply(P[, others, drop = FALSE], 1L, max)
  # The largest other predictor of each fold; the margin against it takes the largest factor of the comparisons of j
  # with these predictors, so that it equals the comparison with the largest other predictor if that leads every fold.
  fold_largest = unique(others[apply(P[, others, drop = FALSE], 1L, which.max)])
  per_fold = rbindlist(lapply(S, function(j) {
    values = P[, j] - f * fold_max
    used = comparisons$se_factor[comparisons$predictor == j & comparisons$versus %in% fold_largest]
    interval = .csdg_interval(values, view, se_factor = if (length(used)) max(used) else view$se_factor %||% 1)
    data.table(predictor = j, estimate = mean(values), lower = interval$lower, upper = interval$upper,
      se_factor = interval$se_factor)
  }))
  list(kind = claim$kind, margins = margins, comparisons = comparisons, averages = avg[c(S, largest)],
    largest_other = largest,
    ratios = if (avg[[largest]] > 0) avg[S] / avg[[largest]] else stats::setNames(rep(NA_real_, length(S)), S),
    margins_per_fold_max = per_fold, status = .csdg_worst(comparisons$status))
}

.csdg_direction_values = function(claim, learner) {
  rows = which(claim$effect$learner == learner)
  effect = claim$effect[rows][order(iteration)]
  (if (identical(claim$direction, "rise")) 1 else -1) * effect$change
}

# Per fold, the largest change of the ALE against the claimed direction between adjacent grid points in the range
# between the two percentiles: the largest decrease for "rise", the largest increase for "fall".
.csdg_direction_reversals = function(claim, learner) {
  rows = which(claim$effect$learner == learner)
  effect = claim$effect[rows][order(iteration)]
  if (identical(claim$direction, "rise")) effect$max_decrease else effect$max_increase
}

.csdg_content_direction = function(claim, view, criteria) {
  values = .csdg_direction_values(claim, view$learner)
  interval = .csdg_interval(values, view)
  estimate = mean(values)
  minimum = criteria$min_change
  check_interval = identical(criteria$interval_rule, "open_if_inconclusive")
  status = if (estimate >= minimum && (!check_interval || interval$lower >= minimum)) {
    "supported"
  } else if (estimate < minimum && (!check_interval || interval$upper <= -minimum)) {
    "contradicted"
  } else {
    "open"
  }
  negligible = .csdg_negligible(interval$lower, interval$upper, minimum, criteria$interval_rule)
  margins = data.table(predictor = claim$feature, versus = NA_character_, factor = 1, estimate = estimate,
    lower = interval$lower, upper = interval$upper, se = interval$se, se_factor = interval$se_factor,
    mc_se = NA_real_, mc_threshold = NA_real_, mc_ratio = NA_real_, beyond_mc = TRUE,
    point_holds = estimate >= minimum, status = status,
    reason = if (!identical(status, "open")) "" else if (negligible) "negligible" else "interval",
    # The thresholds of a direction claim: the minimum change, and its negative for a reversal.
    holding_factor = .csdg_holding_factor(status, estimate, interval$se, .csdg_interval_q(interval, criteria$level),
      minimum, -minimum, criteria$interval_rule))
  list(kind = "direction", margins = margins, comparisons = margins, averages = NULL, largest_other = NULL,
    ratios = NULL, margins_per_fold_max = NULL, status = status, values = values)
}

# Minimum importance of the named predictors.
.csdg_minimum_importance = function(claim, view, criteria) {
  named = if (identical(claim$kind, "order")) claim$first else claim$predictors
  has_scale = view$I > 0
  tab = rbindlist(lapply(named, function(j) {
    mc = .csdg_mc_average(view$raw[[j]], NULL, 1, view$level)
    estimate = view$avg[[j]]
    interval = .csdg_interval(view$P[, j], view)
    status = .csdg_floor_status(estimate, view$tau, mc$threshold, interval$upper, criteria$interval_rule,
      has_scale)
    # A shortfall of a predictor that the extrapolation screen flags rests on marginal PFI on unrealistic inputs, on
    # which the screen's threat bears; it leaves the property open (see .csdg_mark_screen()).
    screened = identical(status, "contradicted") && j %in% view$screen_flagged
    status = if (screened) "open" else status
    data.table(predictor = j, mean_importance = estimate, share = estimate / view$I, tau = view$tau,
      lower = interval$lower, upper = interval$upper, se = interval$se, se_factor = interval$se_factor,
      mc_se = mc$se, mc_threshold = mc$threshold, holds = estimate >= view$tau,
      beyond_mc = abs(view$tau - estimate) > mc$threshold, status = status,
      reason = if (screened) "extrapolation" else "",
      # Only a shortfall is decided by an interval: its upper bound must lie below the minimum.
      holding_factor = .csdg_holding_factor(status, estimate, interval$se, .csdg_interval_q(interval, view$level),
        NA_real_, view$tau, criteria$interval_rule))
  }))
  status = if (!has_scale) "open" else .csdg_worst(tab$status)
  list(table = tab, status = status, no_scale = !has_scale)
}

# Two-sided Holm step-down over failing folds when every fold is required: the i-th largest reversal (by its ratio
# to its standard error) is compared with the 1 - (1 - level) / (2 (K - i + 1)) quantile, as in the article
# (t(1 - .025 / K, R - 1) for the largest reversal at level .95); otherwise the unadjusted two-sided quantile.
.csdg_classify_failing = function(folds, view, criteria) {
  failing = which(!folds$holds & !is.na(folds$se))
  folds[, beyond := NA]
  if (!length(failing)) return(folds)
  if (!isTRUE(view$mc)) {
    # Without Monte Carlo error (LOCO), a failing fold fails by its difference alone.
    folds[failing, `:=`(threshold = 0, beyond = abs(d) > 0)]
    return(folds)
  }
  K = view$K
  q = .csdg_q(view$level, view$R)
  d = abs(folds$d[failing])
  se = folds$se[failing]
  if (criteria$need >= K) {
    ratio = ifelse(se > 0, d / se, ifelse(d > 0, Inf, 0))
    ordering = order(-ratio)
    beyond_new = logical(length(failing))
    threshold_new = numeric(length(failing))
    still = TRUE
    for (i in seq_along(ordering)) {
      idx = ordering[[i]]
      q_i = stats::qt(1 - (1 - view$level) / (2 * (K - i + 1L)), view$R - 1L)
      threshold_new[[idx]] = q_i * se[[idx]]
      if (still && d[[idx]] > threshold_new[[idx]]) beyond_new[[idx]] = TRUE else still = FALSE
    }
  } else {
    threshold_new = q * se
    beyond_new = d > threshold_new
  }
  folds[failing, `:=`(threshold = threshold_new, beyond = beyond_new)]
  folds
}

# The selection rule in one fold: the named predictors must be the top |S| without a tie at the cutoff.
.csdg_fold_ranking = function(Pk, S, f, kind) {
  ordered = names(Pk)[order(-Pk, seq_along(Pk))]
  top = ordered[seq_along(S)]
  others = setdiff(names(Pk), S)
  j = S[which.min(Pk[S])]
  l = others[which.max(Pk[others])]
  separated = min(Pk[S]) > max(Pk[others])
  holds = setequal(top, S) && separated &&
    (!identical(kind, "relies_mainly") || min(Pk[S]) >= f * max(Pk[others]))
  list(holds = holds, j = j, l = l, selected = paste(top, collapse = ", "))
}

# Selection stability (G5): the claim's selection rule applied again in each fold. For a claim that the predictions
# rise or fall, a fold holds only if the change reaches the minimum change and no change against the claimed direction
# between adjacent grid points exceeds it. The property is supported if at least `need` folds hold and open otherwise:
# the fold results carry the held-out sampling error, so a shortfall does not contradict a claim about a learner. The
# failing folds are classified (fails beyond Monte Carlo error and by the smallest relevant difference, or undecided)
# for the observation only.
.csdg_stability = function(claim, view, criteria) {
  P = view$P
  K = view$K
  kind = claim$kind
  if (identical(kind, "direction")) {
    values = .csdg_direction_values(claim, view$learner)
    monotone = .csdg_is_monotone(claim)
    reversals = if (monotone) .csdg_direction_reversals(claim, view$learner) else rep(NA_real_, K)
  }
  rows = lapply(seq_len(K), function(k) {
    if (identical(kind, "direction")) {
      v = values[[k]]
      change_holds = v >= criteria$min_change
      shape_holds = !monotone || reversals[[k]] <= criteria$min_change
      return(data.table(iteration = k, holds = change_holds && shape_holds, selected = NA_character_, d = v,
        se = NA_real_, threshold = NA_real_, change_holds = change_holds, reversal = reversals[[k]],
        shape_holds = shape_holds))
    }
    Pk = P[k, ]
    mc_difference = function(a, b) {
      if (!isTRUE(view$mc)) return(list(se = 0, threshold = 0))
      csdg_pfi_mc_difference(a, b, level = view$level)
    }
    if (identical(kind, "order")) {
      a = claim$first
      b = claim$second
      holds = Pk[[a]] > Pk[[b]]
      mc = mc_difference(view$raw[[a]][k, ], view$raw[[b]][k, ])
      return(data.table(iteration = k, holds = holds, selected = if (holds) a else b, d = Pk[[a]] - Pk[[b]],
        se = mc$se, threshold = mc$threshold))
    }
    f = if (identical(kind, "relies_mainly")) claim$factor else 1
    fr = .csdg_fold_ranking(Pk, claim$predictors, f, kind)
    f_eff = if (identical(kind, "relies_mainly") && Pk[[fr$l]] >= 0) f else 1
    mc = mc_difference(view$raw[[fr$j]][k, ], f_eff * view$raw[[fr$l]][k, ])
    data.table(iteration = k, holds = fr$holds, selected = fr$selected, d = Pk[[fr$j]] - f_eff * Pk[[fr$l]],
      se = mc$se, threshold = mc$threshold)
  })
  folds = rbindlist(rows)
  if (!identical(kind, "direction")) folds[, iteration := as.integer(rownames(P) %||% seq_len(K))]
  if (!identical(kind, "direction")) folds = .csdg_classify_failing(folds, view, criteria)
  if (identical(kind, "direction")) folds[, beyond := !holds]
  folds[, class := fifelse(holds, "holds", fifelse(beyond %in% TRUE & abs(d) >= view$delta, "fails", "undecided"))]
  if (identical(kind, "direction")) folds[, class := fifelse(holds, "holds", "fails")]
  n_h = sum(folds$class == "holds")
  n_u = sum(folds$class == "undecided")
  status = if (n_h >= criteria$need) "supported" else "open"
  list(folds = folds, neighbors = .csdg_neighbors(claim, view), n_holds = n_h, n_undecided = n_u,
    n_fails = sum(folds$class == "fails"), need = criteria$need, K = K, status = status)
}

.csdg_neighbors = function(claim, view) {
  if (!claim$kind %in% c("relies_mainly", "top_k")) return(data.table())
  P = view$P
  p = ncol(P)
  m = length(claim$predictors)
  cutoffs = intersect(c(m - 1L, m + 1L), seq_len(p - 1L))
  f = if (identical(claim$kind, "relies_mainly")) claim$factor else 1
  rbindlist(lapply(cutoffs, function(cutoff) {
    S_c = .csdg_top(view$avg, cutoff)
    n = sum(vapply(seq_len(nrow(P)), function(k) .csdg_fold_ranking(P[k, ], S_c, f, claim$kind)$holds,
      logical(1L)))
    data.table(cutoff = cutoff, predictors = paste(S_c, collapse = ", "), folds = n, K = nrow(P))
  }))
}

# Outcome of a grouped or conditional comparison: it counts only if the marginal result holds.
.csdg_outcome = function(status, marginal_holds) {
  if (!marginal_holds) return("unchanged")
  switch(status, supported = "holds", contradicted = "reversed", "inconclusive")
}

# Procedure (G2): does grouped or conditional PFI change the conclusion?
.csdg_procedure = function(claim, imp, view, criteria, content, mi) {
  kind = claim$kind
  rule = criteria$interval_rule
  comparisons = list()
  context = character()
  add = function(...) comparisons[[length(comparisons) + 1L]] <<- data.table(...)
  f = if (identical(kind, "relies_mainly")) claim$factor else 1
  strict = !identical(kind, "relies_mainly")
  marginal_comparisons = content$comparisons %||% content$margins
  marginal_holds = function(j) {
    row = marginal_comparisons[marginal_comparisons$predictor == j]
    nrow(row) > 0L && all(row$point_holds)
  }
  add_margin = function(perturbation, j, versus, value, versus_value, m) {
    m = .csdg_tie_columns(m)
    add(perturbation = perturbation, comparison = "content", predictor = j, versus = versus, value = value,
      versus_value = versus_value, estimate = m$estimate, lower = m$lower, upper = m$upper,
      threshold = m$mc_threshold, status = m$status, outcome = .csdg_outcome(m$status, marginal_holds(j)),
      reason = m$reason, holding_factor = m$holding_factor, se_factor = m$se_factor, pair_r2 = m$pair_r2,
      tie_rule = m$tie_rule,
      ratio_estimate = m$ratio_estimate, ratio_lower = m$ratio_lower, ratio_upper = m$ratio_upper,
      ratio_status = m$ratio_status, mirror_estimate = m$mirror_estimate, mirror_lower = m$mirror_lower,
      mirror_upper = m$mirror_upper, mirror_status = m$mirror_status)
  }
  groups = imp$groups
  if (length(groups) && kind %in% c("relies_mainly", "top_k")) {
    S = claim$predictors
    free = names(groups)[vapply(groups, function(g) !length(intersect(g, S)), logical(1L))]
    # Each named predictor against every group without named predictors; its comparisons with single predictors are
    # those of the content.
    for (j in S) {
      for (g in free) {
        # The factor of the interval reads the largest pairwise R^2 between j and the members of the group; the tie
        # rule, which concerns two single predictors, does not apply to a comparison with a group.
        m = .csdg_margin(view, j, g, view$P[, j], view$G[, g], view$raw[[j]], view$raw[[g]], f, strict, rule,
          versus_members = groups[[g]])
        add_margin("grouped", j, g, view$avg[[j]], mean(view$G[, g]), m)
      }
    }
    for (g in setdiff(names(groups), free)) {
      context = c(context, sprintf(paste("grouped %s of %s (%s) %s measures reliance on the group, which contains",
        "named predictors, so it is not compared with single predictors"), view$q, g,
        paste(groups[[g]], collapse = ", "), .csdg_num(mean(view$G[, g]))))
    }
  }
  if (length(groups) && identical(kind, "order")) {
    for (g in names(groups)) {
      if (length(intersect(groups[[g]], c(claim$first, claim$second)))) {
        context = c(context, sprintf(
          "grouped %s of %s (%s) %s measures reliance on the group; it does not order its members",
          view$q, g, paste(groups[[g]], collapse = ", "), .csdg_num(mean(view$G[, g]))
        ))
      }
    }
  }
  conditioned = imp$strata_features
  if (length(conditioned) && !identical(kind, "direction")) {
    value_of = function(j) if (j %in% conditioned) view$C[, j] else view$P[, j]
    raw_of = function(j) if (j %in% conditioned) view$raw_conditional[[j]] else view$raw[[j]]
    named = if (identical(kind, "order")) claim$first else claim$predictors
    if (identical(kind, "order")) {
      a = claim$first
      b = claim$second
      if (a %in% conditioned && b %in% conditioned) {
        m = .csdg_margin(view, a, b, value_of(a), value_of(b), raw_of(a), raw_of(b), 1, strict = TRUE, rule)
        # The tie rule applies to a conditional comparison of two predictors as to the content, with the ratio
        # criterion on the conditional values.
        m = .csdg_mark_dependent(m, view, criteria, order_claim = TRUE, value_of = value_of, raw_of = raw_of)
        add_margin("conditional", a, b, mean(value_of(a)), mean(value_of(b)), m)
      }
    } else if (length(intersect(c(claim$predictors, colnames(view$P)), conditioned))) {
      # Each named predictor against every other predictor if either of the two is conditioned; the other comparisons
      # are those of the content.
      S = claim$predictors
      others = setdiff(colnames(view$P), S)
      for (j in S) {
        for (l in others) {
          if (!j %in% conditioned && !l %in% conditioned) next
          m = .csdg_margin(view, j, l, value_of(j), value_of(l), raw_of(j), raw_of(l), f, strict, rule)
          m = .csdg_mark_dependent(m, view, criteria, value_of = value_of, raw_of = raw_of)
          add_margin("conditional", j, l, mean(value_of(j)), mean(value_of(l)), m)
        }
      }
    }
    for (j in intersect(named, conditioned)) {
      mc = .csdg_mc_average(raw_of(j), NULL, 1, view$level)
      value = mean(value_of(j))
      interval = .csdg_interval(value_of(j), view)
      status = .csdg_floor_status(value, view$tau, mc$threshold, interval$upper, rule, view$I > 0)
      marginal = mi$table[mi$table$predictor == j]
      add(perturbation = "conditional", comparison = "minimum_importance", predictor = j, versus = NA_character_,
        value = value, versus_value = view$tau, estimate = value - view$tau, lower = interval$lower,
        upper = interval$upper, threshold = mc$threshold, status = status,
        outcome = .csdg_outcome(status, nrow(marginal) > 0L && all(marginal$holds)), reason = "",
        holding_factor = .csdg_holding_factor(status, value, interval$se, .csdg_interval_q(interval, view$level),
          NA_real_, view$tau, rule),
        se_factor = interval$se_factor, pair_r2 = NA_real_)
    }
  }
  # The rows of the minimum importance have no columns of the tie rule.
  comparisons = rbindlist(comparisons, fill = TRUE)
  if (nrow(comparisons) && !is.null(comparisons$tie_rule)) {
    comparisons$tie_rule[is.na(comparisons$tie_rule)] = ""
  }
  counted = if (nrow(comparisons)) comparisons$outcome[comparisons$outcome != "unchanged"] else character()
  # The wording of a LOCO claim names refits without single predictors, as marginal_only names the permutation.
  status = if (!length(counted) || isTRUE(claim$marginal_only) || .csdg_is_loco(imp)) {
    "supported"
  } else if (any(counted == "reversed")) {
    "contradicted"
  } else if (any(counted == "inconclusive")) {
    "open"
  } else {
    "supported"
  }
  list(comparisons = comparisons, context = context, status = status)
}

# Extrapolation screen (G2): for each named predictor, the R^2 of a linear regression on all other predictors (factors
# one-hot encoded) on the rows of the task; flagged if R^2 >= max_r2 or if the predictor is in a declared group, unless
# conditional or grouped PFI covers it. Conditional PFI of the predictor covers it. A group of grouped PFI covers it
# only if the group also contains the predictors on which it depends: its R^2 on the predictors outside the group stays
# below max_r2, and the group contains the other members of its declared groups. A group that leaves out such
# predictors permutes the predictor without them, so marginal PFI can still be redistributed to them.
.csdg_dependence_screen = function(claim, imp, max_r2, dependent_groups = NULL) {
  task = imp$fits$task
  if (is.null(task) || identical(claim$kind, "direction")) return(NULL)
  features = task$feature_names
  if (length(features) < 2L) return(NULL)
  named = unique(c(claim$predictors, claim$first, claim$second))
  dat = task$data(cols = features)
  columns = lapply(stats::setNames(features, features), function(feature) .csdg_indicator_columns(dat[[feature]]))
  rows = lapply(named, function(j) {
    fit = .csdg_r2_on_others(columns, j)
    declared_groups = Filter(function(g) j %in% g, dependent_groups %||% list())
    groups = .csdg_covering_groups(columns, j, imp$groups, setdiff(unlist(declared_groups), j), max_r2)
    # The group reported: the first that covers the predictor, otherwise the one with the smallest R^2 outside it.
    best = if (!length(groups)) NULL else if (any(groups$covers)) which(groups$covers)[[1L]] else
      order(groups$r2_outside, na.last = TRUE)[[1L]]
    conditional = j %in% imp$strata_features
    group_covers = !is.null(best) && groups$covers[[best]]
    data.table(predictor = j, r2 = fit$r2, factor = !is.null(columns[[j]]) && ncol(columns[[j]]) > 1L,
      partner = fit$partner, partner_r2 = fit$partner_r2, n_complete = fit$n, n_other = length(features) - 1L,
      conditional = conditional,
      group = if (is.null(best)) "" else groups$group[[best]],
      n_outside = if (is.null(best)) NA_integer_ else groups$n_outside[[best]],
      r2_outside = if (is.null(best)) NA_real_ else groups$r2_outside[[best]],
      partner_outside = if (is.null(best)) NA_character_ else groups$partner_outside[[best]],
      partner_outside_r2 = if (is.null(best)) NA_real_ else groups$partner_outside_r2[[best]],
      declared_missing = if (is.null(best)) "" else groups$declared_missing[[best]],
      covered = conditional || group_covers,
      covered_by = paste(c(if (conditional) "conditional PFI",
        if (group_covers) sprintf("grouped PFI of %s", groups$group[[best]])), collapse = " and "),
      declared = paste(names(declared_groups), collapse = ", "))
  })
  out = rbindlist(rows)
  out[, flagged := !covered & ((!is.na(r2) & r2 >= max_r2 - 1e-12) | nzchar(declared))]
  out[]
}

# The groups of grouped PFI that contain predictor j, with the R^2 of j on the predictors outside each group and
# whether the group covers j: the R^2 outside stays below max_r2 (it is 0 if no informative predictor is outside), and
# the group contains `partners`, the other members of the declared groups of j.
.csdg_covering_groups = function(columns, j, groups, partners, max_r2) {
  containing = Filter(function(g) j %in% g, groups %||% list())
  if (!length(containing)) return(NULL)
  rbindlist(lapply(names(containing), function(g) {
    members = containing[[g]]
    outside = .csdg_r2_on_others(columns, j, exclude = members)
    r2_outside = if (is.null(columns[[j]])) NA_real_ else if (!outside$n_used) 0 else outside$r2
    missing = setdiff(partners, members)
    data.table(group = g, n_outside = length(setdiff(names(columns), members)), r2_outside = r2_outside,
      partner_outside = outside$partner, partner_outside_r2 = outside$partner_r2,
      declared_missing = paste(missing, collapse = ", "),
      covers = !length(missing) && !is.na(r2_outside) && r2_outside < max_r2 - 1e-12)
  }))
}

# Numeric columns of one predictor: the value itself, or one indicator per level for factors, characters, and
# logicals (one-hot encoding); NULL for a constant predictor.
.csdg_indicator_columns = function(x) {
  if (is.logical(x) || is.character(x)) x = factor(x)
  if (is.factor(x)) {
    x = droplevels(x)
    if (nlevels(x) < 2L) return(NULL)
    out = vapply(levels(x), function(level) as.numeric(x == level), numeric(length(x)))
    return(matrix(out, nrow = length(x), dimnames = list(NULL, levels(x))))
  }
  matrix(as.numeric(x), ncol = 1L)
}

# R^2 of the least-squares regression of each column of `y` on `x` with an intercept; the largest over the columns of
# `y`. Rows with missing values are dropped; NA without enough complete rows or variation.
.csdg_r2 = function(y, x) {
  ok = stats::complete.cases(y, x)
  n = sum(ok)
  design = cbind(1, x[ok, , drop = FALSE])
  if (n <= ncol(design) + 1L) return(list(r2 = NA_real_, n = n))
  r2 = apply(y[ok, , drop = FALSE], 2L, function(v) {
    total = sum((v - mean(v))^2)
    if (total <= 0) return(NA_real_)
    fit = stats::lm.fit(design, v)
    1 - sum(fit$residuals^2) / total
  })
  r2 = r2[!is.na(r2)]
  list(r2 = if (length(r2)) min(1, max(0, max(r2))) else NA_real_, n = n)
}

# R^2 of predictor j on all other predictors except `exclude`, the other predictor with the largest R^2 alone, and the
# number of informative other predictors used (`n_used`; constant factors carry no information).
.csdg_r2_on_others = function(columns, j, exclude = character()) {
  y = columns[[j]]
  others = setdiff(names(columns)[!vapply(columns, is.null, logical(1L))], c(j, exclude))
  if (is.null(y) || !length(others)) {
    return(list(r2 = NA_real_, partner = NA_character_, partner_r2 = NA_real_, n = 0L, n_used = length(others)))
  }
  full = .csdg_r2(y, do.call(cbind, unname(columns[others])))
  single = vapply(others, function(m) .csdg_r2(y, columns[[m]])$r2, numeric(1L))
  partner = if (all(is.na(single))) NA_character_ else others[[which.max(single)]]
  list(r2 = full$r2, partner = partner, partner_r2 = if (is.na(partner)) NA_real_ else single[[partner]],
    n = full$n, n_used = length(others))
}

.csdg_check_order = c("specification", "measurement", "performance", "content", "minimum_importance", "models",
  "procedure", "dependence", "stability", "judgment")

# Short labels of the checks, used in printouts and reports.
.csdg_check_labels = c(specification = "specification", measurement = "measurement", performance = "performance",
  content = "content", minimum_importance = "minimum importance", models = "other learner",
  procedure = "procedure", dependence = "extrapolation screen", stability = "stability", judgment = "judgment")

# Label of a check; with `gate`, followed by the gate ("content (G2)"). A judgment on G0b is labeled "measurement",
# like the default G0b entry it replaces; `judged_gate` gives the gates for that without appending them. With the
# gate, the G0b entry carries the gate name of the article ("measurement and data (G0b)"); the table keeps the short
# label.
.csdg_check_label = function(check, gate = NULL, judged_gate = gate) {
  label = unname(.csdg_check_labels[check])
  label[is.na(label)] = check[is.na(label)]
  if (!is.null(judged_gate)) label[check == "judgment" & judged_gate == "G0b"] = "measurement"
  if (is.null(gate)) {
    label
  } else {
    label[label == "measurement" & gate == "G0b"] = "measurement and data"
    sprintf("%s (%s)", label, gate)
  }
}

.csdg_criterion_rationales = c(
  specification = "The article requires the claim and its six scope elements (G0a).",
  measurement = paste("The article requires measures, sample, and outcome coding that cover what the claim names",
    "(G0b); the package cannot compute this, so it stays open until the researcher judges it."),
  content = "Translates the claim's words into a margin on the learner average, as the article recommends.",
  minimum_importance = paste("Ranking criteria add a minimum importance relative to the improvement over a model",
    "without predictors, as the article recommends."),
  stability = "Selection stability with the share of folds, as the article recommends.",
  procedure = "The reported wording may not be broader than the scope.",
  dependence = paste("Dependence between predictors can redistribute marginal PFI between them; the R^2 of each named",
    "predictor on all other predictors screens for it, and its R^2 on the predictors outside its group shows whether",
    "grouped PFI accounts for it."),
  models = "A claim that covers several learners holds only if the result holds in each (G6a)."
)

.csdg_prefix = function(label, text) {
  if (grepl("^(Held-out|Selected|The|Change|Whether|No|Not|Once|With|On) ", text)) text = .csdg_lower_first(text)
  paste0(label, ": ", text)
}

.csdg_check_impl = function(claim, imp, criteria, judgments, note, origin) {
  fits = imp$fits
  criteria = .csdg_resolve_criteria(criteria, imp)
  learners = .csdg_learners(imp)
  covered = claim$covered
  several = length(covered) > 1L
  direction = identical(claim$kind, "direction")
  content_gate = if (several) "G6a" else "G2"
  views = lapply(stats::setNames(learners, learners), function(l) .csdg_view(imp, l, criteria))
  # Tie rule (D1b) and the factor of the interval rule: the R^2 of pairs of predictors on the task data,
  # shared by all learners.
  if (!direction && .csdg_needs_pair_r2(criteria)) {
    pair_r2 = .csdg_pair_r2_function(imp)
    for (l in names(views)) views[[l]]["pair_r2"] = list(pair_r2)
  }
  # Extrapolation screen (G2), computed first: if it is an unresolved threat, the threat bears on the marginal PFI of
  # the flagged predictors, which then cannot contradict the content or the minimum importance.
  screen = .csdg_dependence_screen(claim, imp, criteria$max_r2, criteria$dependent_groups)
  screen_mode = if (is.null(screen)) {
    NULL
  } else if (.csdg_is_loco(imp)) {
    "loco"
  } else if (!any(screen$flagged)) {
    "clear"
  } else if (isTRUE(claim$marginal_only)) {
    "qualified"
  } else {
    "threat"
  }
  if (identical(screen_mode, "threat")) {
    for (l in names(views)) views[[l]]$screen_flagged = screen$predictor[screen$flagged]
  }
  for (l in covered) {
    if (views[[l]]$I <= 0) {
      .csdg_warn("%s does not improve on the model without predictors; the minimum importance has no scale.",
        .csdg_sentence(views[[l]]$label))
    }
  }
  rows = list()
  add_row = function(gate, check, learner, role, texts, status, variation = NULL, judgment = NULL) {
    rows[[length(rows) + 1L]] <<- list(gate = gate, check = check, learner = learner, role = role,
      property = texts$property, criterion = texts$criterion, observation = texts$observation,
      relevance = texts$relevance, status = status, summary = texts$summary, variation = variation,
      judgment = judgment, source = texts$source)
  }
  details = list(content = list(), minimum_importance = list(), procedure = list(), stability = list(),
    models = list(), dependence = NULL, improvement = imp$improvement,
    fold_pfi = lapply(views, `[[`, "P"))

  add_row("G0a", "specification", NA_character_, "required_property", .csdg_text_specification(), "supported")
  # G0b cannot be computed: it is open until the researcher judges it with csdg_judge().
  if (!any(vapply(judgments, function(j) identical(j$gate, "G0b"), logical(1L)))) {
    add_row("G0b", "measurement", NA_character_, "required_property", .csdg_text_measurement(claim, fits), "open")
  }
  for (l in covered) {
    add_row("G1", "performance", l, "context", .csdg_text_performance(views[[l]], imp$loss, prefix = several),
      "context")
  }

  models_variation = list(varied_component = "learner", held_constant = c("data", "splits", "loss", "perturbation"),
    same_estimand = FALSE, invariance_claimed = TRUE, same_estimand_rationale = sprintf(
      "Each learner has its own %s; the claim asserts the result for every covered learner.",
      if (direction) "ALE" else "PFI"))
  content_holds = stats::setNames(logical(length(covered)), covered)
  for (l in covered) {
    view = views[[l]]
    content = .csdg_content(claim, view, criteria)
    details$content[[l]] = content
    content_holds[[l]] = all(content$comparisons$point_holds)
    texts = .csdg_text_content(claim, view, content, criteria, fits, origin)
    mi = if (direction) NULL else .csdg_minimum_importance(claim, view, criteria)
    details$minimum_importance[[l]] = mi
    mi_texts = if (is.null(mi)) NULL else .csdg_text_minimum(claim, view, mi, criteria, imp$loss)
    variation = NULL
    if (several) {
      texts$property = sprintf("The result holds for %s, which the claim covers.", view$label)
      texts$observation = .csdg_prefix(view$label, texts$observation)
      texts$summary = .csdg_prefix(view$label, texts$summary)
      texts$relevance = paste("Data, splits, and perturbation are fixed while the learner varies, and the claim",
        "covers each learner.")
      variation = models_variation
      if (!is.null(mi)) {
        mi_texts$observation = .csdg_prefix(view$label, mi_texts$observation)
        mi_texts$summary = .csdg_prefix(view$label, mi_texts$summary)
      }
    }
    add_row(content_gate, "content", l, "required_property", texts, content$status, variation = variation)
    if (!is.null(mi)) {
      add_row(content_gate, "minimum_importance", l, "required_property", mi_texts, mi$status, variation = variation)
    }
  }
  procedure_variation = list(varied_component = "perturbation (grouped or conditional)",
    held_constant = c("learner", "data", "splits", "loss"), same_estimand = FALSE, invariance_claimed = TRUE,
    same_estimand_rationale = paste("Grouped and conditional PFI compute other quantities; a wording without the",
      "qualifier asserts the result independently of the perturbation."))
  evaluated = if (several) covered[content_holds] else covered
  for (l in covered) {
    view = views[[l]]
    if (!l %in% evaluated) {
      text = sprintf("%s: not evaluated, because the result does not hold on average for this learner (see G6a).",
        view$label)
      add_row("G2", "procedure", l, "context", list(property = NA_character_, criterion = NA_character_,
        observation = text, relevance = "The content (G6a) decides; the failure is not counted twice.",
        summary = sub("\\.$", "", text)), "context")
      next
    }
    proc = .csdg_procedure(claim, imp, view, criteria, details$content[[l]], details$minimum_importance[[l]])
    details$procedure[[l]] = proc
    texts = .csdg_text_procedure(claim, imp, view, proc)
    if (several) {
      texts$observation = .csdg_prefix(view$label, texts$observation)
      texts$summary = .csdg_prefix(view$label, texts$summary)
    }
    add_row("G2", "procedure", l, "required_property", texts, proc$status,
      variation = if (identical(proc$status, "contradicted")) procedure_variation)
  }
  if (several && !length(evaluated)) {
    add_row("G2", "procedure", NA_character_, "required_property", list(
      property = "The procedure computes the named quantity, and the wording is not broader than the scope.",
      criterion = "Held-out marginal PFI as named in the scope.",
      observation = paste("Held-out marginal PFI, as the scope names; no learner satisfies the claim on average, so",
        "no grouped or conditional comparison bears on the wording."),
      relevance = "The content (G6a) decides.",
      summary = "held-out marginal PFI as the scope names"), "supported")
  }
  details$dependence = screen
  if (!is.null(screen)) {
    mode = screen_mode
    threat = identical(mode, "threat")
    add_row("G2", "dependence", NA_character_, if (threat) "unresolved_threat" else "context",
      .csdg_text_dependence(claim, screen, criteria, mode), if (threat) "open" else "context")
  }
  stability_variation = list(
    varied_component = if (direction) "training and held-out folds" else c("training and held-out folds",
      "permutations"),
    held_constant = c("learner settings", if (direction) "ALE intervals" else c("loss", "perturbation")),
    same_estimand = TRUE,
    same_estimand_rationale = sprintf("Refits on other folds%s estimate the same learner %s again.",
      if (direction) "" else " and new permutations", if (direction) "ALE" else "PFI"))
  for (l in covered) {
    view = views[[l]]
    if (!l %in% evaluated) {
      text = sprintf("%s: not evaluated, because the result does not hold on average for this learner (see G6a).",
        view$label)
      add_row("G5", "stability", l, "context", list(property = NA_character_, criterion = NA_character_,
        observation = text, relevance = "The content (G6a) decides; the failure is not counted twice.",
        summary = sub("\\.$", "", text)), "context")
      next
    }
    st = .csdg_stability(claim, view, criteria)
    details$stability[[l]] = st
    texts = .csdg_text_stability(claim, view, st, criteria, origin)
    if (several) {
      texts$observation = .csdg_prefix(view$label, texts$observation)
      texts$summary = .csdg_prefix(view$label, texts$summary)
    }
    add_row("G5", "stability", l, "required_property", texts, st$status, variation = stability_variation)
  }
  if (several && !length(evaluated)) {
    add_row("G5", "stability", NA_character_, "required_property", list(
      property = "The result recurs when the learners are refitted on other folds, with the selection repeated.",
      criterion = sprintf("Selected anew in each fold, in at least %d of %d folds.", criteria$need, fits$K),
      observation = "Not evaluated: the result does not hold on average for any covered learner; see G6a.",
      relevance = "Stability is evaluated only for learners whose average satisfies the claim.",
      summary = "not evaluated, because the result does not hold on average for any covered learner"), "open")
  }
  for (l in setdiff(learners, covered)) {
    view = views[[l]]
    content = .csdg_content(claim, view, criteria)
    mi = if (direction) NULL else .csdg_minimum_importance(claim, view, criteria)
    details$models[[l]] = list(content = content, minimum_importance = mi)
    add_row("G6a", "models", l, "context", .csdg_text_models_context(claim, view, content, mi), "context")
  }
  # Range note: a comparison within a correlated pair that decides a status with more rows than the range in which
  # the defaults are calibrated (a message, also stored with the details).
  details$range_note = .csdg_range_note(claim, imp, details, criteria)
  if (!is.null(details$range_note)) .csdg_note("%s", details$range_note)
  # Note on predictors entered as categories: a deciding comparison of two such predictors whose pairwise R^2 lies
  # below the cutoff (a message, also stored with the details; it changes no status).
  details$category_note = .csdg_category_note(claim, imp, details, criteria)
  if (!is.null(details$category_note)) .csdg_note("%s", details$category_note)
  .csdg_finish_check(claim, imp, criteria, rows, details, judgments, note, origin)
}

# The comparisons of two single predictors that decide the status of a required property: a comparison of the content
# of a covered learner that is supported in a supported content or contradicted in a contradicted content, or a
# conditional comparison of the procedure (claims without the qualifier "under marginal permutation") that holds in a
# supported procedure or reverses in a contradicted one. One row per comparison, in the order of the tables, with its
# learner, its predictors, whether it is conditional, its holding factor, and its pairwise R^2; used by the notes on
# the calibrated range and on predictors entered as categories.
.csdg_deciding_comparisons = function(claim, details) {
  decided = c("supported", "contradicted")
  rows = list()
  add = function(tab, hit, learner, conditional) {
    hit = which(hit)
    if (!length(hit)) return(invisible(NULL))
    holding = tab$holding_factor %||% rep(NA_real_, nrow(tab))
    rows[[length(rows) + 1L]] <<- data.table(learner = learner, predictor = tab$predictor[hit],
      versus = tab$versus[hit], conditional = conditional, holding_factor = holding[hit], pair_r2 = tab$pair_r2[hit])
  }
  for (l in claim$covered) {
    content = details$content[[l]]
    tab = content$comparisons
    if (!is.null(tab) && nrow(tab) && !is.null(tab$pair_r2) && content$status %in% decided) {
      add(tab, tab$status == content$status, l, FALSE)
    }
    proc = details$procedure[[l]]
    tab = proc$comparisons
    if (!is.null(tab) && nrow(tab) && !is.null(tab$pair_r2) && !isTRUE(claim$marginal_only) &&
      proc$status %in% decided) {
      outcome = if (identical(proc$status, "supported")) "holds" else "reversed"
      add(tab, tab$perturbation == "conditional" & tab$comparison == "content" & tab$outcome == outcome, l, TRUE)
    }
  }
  unique(rbindlist(rows))
}

# Range of the defaults (see ?csdg_check): within correlated pairs (pairwise R^2 of at least .16), the defaults are
# calibrated by simulation up to about `max_n` = 1,000 cases. Returns a one-line note, or NULL, for an analysis of PFI
# with more than `max_n` rows of the task in which a comparison of two single predictors with pairwise R^2 of at least
# `dependence_r2` decides the status of a required property (.csdg_deciding_comparisons()). The note names up to three
# such comparisons with their holding factors (with more, the three with the smallest holding factors, in the order of
# the tables); for a claim that covers several learners, each comparison names its learner, and a conditional
# comparison of the procedure says "with conditional PFI". The note explains how to interpret the holding factor
# using the simulations in Supplement C. The researcher applies this guidance when reporting the comparison.
.csdg_range_note = function(claim, imp, details, criteria, max_n = 1000L) {
  if (identical(claim$kind, "direction") || .csdg_is_loco(imp)) return(NULL)
  n = imp$fits$n %||% if (!is.null(imp$fits$task)) imp$fits$task$nrow
  if (is.null(n) || is.na(n) || n <= max_n) return(NULL)
  cutoff = criteria$dependence_r2 %||% 0.16
  rows = .csdg_deciding_comparisons(claim, details)
  if (!nrow(rows)) return(NULL)
  rows = rows[!is.na(rows$pair_r2) & rows$pair_r2 >= cutoff - 1e-12]
  if (!nrow(rows)) return(NULL)
  lab = function(v) .csdg_feature_label(claim, v)
  learner_text = if (length(claim$covered) > 1L) {
    sprintf(" for %s", vapply(rows$learner, function(l) unname(claim$labels_learner[l]) %||% l, character(1L)))
  } else {
    ""
  }
  pairs = sprintf("%s versus %s%s%s", lab(rows$predictor), lab(rows$versus), learner_text,
    ifelse(rows$conditional, " with conditional PFI", ""))
  shown = if (length(pairs) > 3L) sort(order(rows$holding_factor, seq_along(pairs))[1:3]) else seq_along(pairs)
  more = length(pairs) - length(shown)
  one = length(pairs) == 1L
  factors = sprintf("%s %s%s", if (one) "holding factor" else "holding factors",
    .csdg_and(.csdg_holding_num(rows$holding_factor[shown])), if (more > 0L) ", the three smallest" else "")
  sprintf(paste("%s of two predictors with pairwise R^2 of at least %s (%s) %s this claim with n = %s (%s).",
    "The defaults are calibrated for such comparisons up to about %s cases. If %s falls below the factor needed",
    "in a comparable simulation, treat %s as open. If no simulation is comparable, report that the comparison",
    "falls outside the calibrated range (Supplement C of the article)."), if (one) "A comparison" else "Comparisons",
    .csdg_cutoff(cutoff), .csdg_and(c(pairs[shown], if (more > 0L) sprintf("%d more", more))),
    if (one) "decides" else "decide", .csdg_count(n), factors, .csdg_count(max_n),
    if (one) "the holding factor" else "a holding factor", if (one) "the comparison" else "that comparison")
}

# Number of levels of each categorical predictor (factor, ordered factor, character, or logical) over all rows of the
# task, as the pairwise R^2 counts its indicator columns (0 for a constant one); NA for a numeric predictor.
.csdg_category_levels = function(task, features) {
  out = stats::setNames(rep(NA_integer_, length(features)), features)
  if (is.null(task) || !length(features)) return(out)
  dat = task$data(cols = features)
  for (j in features) {
    x = dat[[j]]
    if (is.factor(x) || is.character(x) || is.logical(x)) {
      columns = .csdg_indicator_columns(x)
      out[[j]] = if (is.null(columns)) 0L else ncol(columns)
    }
  }
  out
}

# Note on predictors entered as categories (see ?csdg_check): a categorical predictor enters the pairwise R^2 with
# one indicator column per level, so for ordered items entered as categories, the R^2 can run well below the squared
# correlation of their codes and below the cutoff, which was calibrated with continuous predictors. Returns a one-line
# note, or NULL, if a comparison of two categorical predictors with three or more levels each (a binary predictor has
# one indicator column of information, so its R^2 is exact) whose pairwise R^2 lies below the cutoff decides the status
# of a required property (.csdg_deciding_comparisons(), whatever the number of rows). Each pair is named once (the
# pairwise R^2 is shared by the learners and the perturbations), up to three (with more, the three with the largest
# R^2, in the order of the tables). The cutoff is `dependence_r2` for PFI under a scope of the tie rule, and
# `se_factor_r2` for LOCO and under the scope "none", which have no tie rule; the note names the rules that would
# apply to such a pair entered as numeric scores, and is NULL if none reads the pairwise R^2. It changes no status.
.csdg_category_note = function(claim, imp, details, criteria) {
  if (identical(claim$kind, "direction")) return(NULL)
  base = criteria[["se_factor"]] %||% 1
  dependent = criteria[["se_factor_dependent"]] %||% base
  factor_r2 = if (dependent > base + 1e-12) criteria[["se_factor_r2"]] %||% 0.16 else NA_real_
  tie = !.csdg_is_loco(imp) && !identical(criteria$dependence_scope %||% "none", "none")
  cutoff = if (tie) criteria$dependence_r2 %||% 0.16 else factor_r2
  if (is.na(cutoff)) return(NULL)
  rules = c(if (tie) "the tie rule",
    if (!is.na(factor_r2) && factor_r2 <= cutoff + 1e-12) sprintf("the factor %s", format(dependent)))
  rows = .csdg_deciding_comparisons(claim, details)
  if (!nrow(rows)) return(NULL)
  rows = rows[!is.na(rows$pair_r2) & rows$pair_r2 < cutoff - 1e-12]
  if (!nrow(rows)) return(NULL)
  features = intersect(unique(c(rows$predictor, rows$versus)), imp$fits$task$feature_names)
  n_levels = .csdg_category_levels(imp$fits$task, features)
  categorical = function(v) !is.na(n_levels[v]) & n_levels[v] >= 3L
  rows = rows[categorical(rows$predictor) & categorical(rows$versus)]
  if (!nrow(rows)) return(NULL)
  pair_key = vapply(seq_len(nrow(rows)), function(i) paste(sort(c(rows$predictor[[i]], rows$versus[[i]])),
    collapse = "\r"), character(1L))
  rows = rows[!duplicated(pair_key)]
  lab = function(v) .csdg_feature_label(claim, v)
  pairs = sprintf("%s versus %s", lab(rows$predictor), lab(rows$versus))
  shown = if (length(pairs) > 3L) sort(order(-rows$pair_r2, seq_along(pairs))[1:3]) else seq_along(pairs)
  more = length(pairs) - length(shown)
  one = length(pairs) == 1L
  sprintf(paste("%s of two predictors entered as categories (%s; pairwise R^2 %s%s, below %s) %s this claim; for",
    "ordered items, %s can run well below the squared correlation of their codes, and the cutoff was calibrated with",
    "continuous predictors. Entered as numeric scores, items correlated %s or more fall under %s."),
    if (one) "A comparison" else "Comparisons", .csdg_and(c(pairs[shown], if (more > 0L) sprintf("%d more", more))),
    .csdg_and(.csdg_r2_below(rows$pair_r2[shown], cutoff)), if (more > 0L) ", the three largest" else "",
    .csdg_cutoff(cutoff), if (one) "decides" else "decide", if (one) "this R^2" else "the pairwise R^2",
    .csdg_r(sqrt(cutoff)), .csdg_and(rules))
}

.csdg_check_cards = function(claim, imp) {
  fits = imp$fits
  direction = identical(claim$kind, "direction")
  missing_features = .csdg_missing_features(fits)
  measurement = csdg_measurement(
    outcome = fits$target,
    predictors = fits$features,
    data_source = paste("mlr3 task", fits$task_id),
    sample_definition = sprintf("all %s rows of the task", .csdg_count(fits$n)),
    unit = "row of the task",
    outcome_scale = if (identical(fits$task_type, "classif")) sprintf("binary, positive class %s", fits$positive) else
      "continuous",
    missingness = if (length(missing_features)) {
      sprintf("missing values in %s, handled by the learners", .csdg_and(missing_features))
    } else {
      "none"
    },
    preprocessing = "as defined in the learners"
  )
  loco = !direction && .csdg_is_loco(imp)
  explanation = csdg_explanation(
    method_ids = if (direction) "ale" else if (loco) "loco" else "pfi",
    scope = "global",
    target = if (!direction) {
      sprintf("held-out %s", .csdg_loss_label(imp$loss))
    } else if (identical(fits$task_type, "classif")) {
      "predicted probability"
    } else {
      "prediction"
    },
    feature_groups = imp$groups,
    perturbation = if (loco) {
      list(type = "refit without the predictor", distribution = "training fold")
    } else {
      list(type = "marginal", distribution = "held-out fold")
    }
  )
  list(measurement = measurement, explanation = explanation)
}

.csdg_finish_check = function(claim, imp, criteria, rows, details, judgments, note, origin) {
  fits = imp$fits
  cards = .csdg_check_cards(claim, imp)
  plan = csdg_gate_plan(claim$record, cards$measurement, cards$explanation)
  required_gates = plan$gate_id[plan$required %in% TRUE]
  constructs = identical(claim$refers_to, "constructs")
  for (j in judgments) {
    required = j$gate %in% required_gates
    if (!required) {
      .csdg_warn("The judgment on %s is reported as context: the claim does not require %s.", j$gate, j$gate)
    }
    # For a claim that names constructs, the criterion of G0b states the article's defaults for a construct, and a
    # contradiction is the coverage rule, which does not show the claim false.
    construct_g0b = constructs && identical(j$gate, "G0b")
    coverage = construct_g0b && required && identical(j$status, "contradicted")
    rows[[length(rows) + 1L]] = list(gate = j$gate, check = "judgment", learner = NA_character_,
      role = if (required) "required_property" else "context", property = j$property,
      criterion = if (construct_g0b) {
        paste("Judged by the researcher with csdg_judge().", .csdg_construct_criterion)
      } else {
        "Judged by the researcher with csdg_judge()."
      },
      observation = paste(c(paste("Judged by the researcher:", j$note), if (coverage) .csdg_coverage_note),
        collapse = " "),
      relevance = "Recorded by the researcher with csdg_judge().",
      status = if (required) j$status else "context",
      summary = if (coverage) paste0(j$note, "; coverage rule for constructs (conservative), not shown false") else
        j$note,
      variation = NULL, judgment = j, source = "judgment of the researcher")
  }
  learner_order = c(NA_character_, claim$covered, setdiff(.csdg_learners(imp), claim$covered))
  ordering = order(
    match(vapply(rows, `[[`, character(1L), "gate"), .csdg_requirement_ids),
    match(vapply(rows, `[[`, character(1L), "learner"), learner_order),
    match(vapply(rows, `[[`, character(1L), "check"), .csdg_check_order)
  )
  rows = rows[ordering]
  registry = .gate_registry()
  table = rbindlist(lapply(rows, function(row) {
    data.table(gate = row$gate, gate_name = registry$gate_name[match(row$gate, registry$gate_id)] %||% NA_character_,
      check = row$check, learner = row$learner, role = row$role, property = row$property,
      criterion = row$criterion, observation = row$observation, relevance = row$relevance, status = row$status,
      summary = row$summary)
  }))
  records = lapply(rows, .csdg_row_record, criteria = criteria)
  structure(
    list(
      claim = claim,
      criteria = criteria,
      table = table,
      details = details,
      records = records,
      plan = plan,
      measurement = cards$measurement,
      explanation = cards$explanation,
      judgments = judgments,
      note = note,
      origin = origin,
      refit = list(learners = fits$learners, resampling = fits$resampling_template, measure = fits$measure,
        labels = fits$labels, seed = fits$seed %||% NA_integer_),
      source = list(task_id = fits$task_id, n = fits$n, K = fits$K, R = imp$repetitions, loss = imp$loss,
        features = fits$features, outcome = list(target = fits$target, positive = fits$positive),
        learner_specs = fits$learner_specs[claim$covered] %||% .csdg_learner_specs(fits$learners, claim$covered),
        data_hash = fits$data_hash, row_hashes = fits$row_hashes, groups = imp$groups,
        imported_from = imp$imported_from,
        strata_features = imp$strata_features, conditional_on = imp$conditional_on,
        strata_definition = imp$strata_definition, batch_size = imp$batch_size, seed = imp$seed,
        resampling_label = fits$resampling_label, quantity = .csdg_quantity(imp),
        loco_predictors = if (.csdg_is_loco(imp)) imp$predictors)
    ),
    class = c("CSDGCheck", "list")
  )
}

# Source of the criterion of one row, from the per-criterion sources.
.csdg_row_source = function(row, criteria) {
  s = criteria$sources
  parts = switch(row$check,
    content = c(if (!is.null(s$factor)) sprintf("factor %s: %s", format(criteria$factor), s$factor),
      if (!is.null(s$min_change)) sprintf("minimum change: %s", s$min_change),
      sprintf("corrected interval rule: %s", s$interval_rule),
      if (!is.null(s$se_factor)) sprintf("standard error factor %s: %s", format(criteria$se_factor), s$se_factor),
      # The factor for two predictors that predict each other (not for direction claims, which compare none).
      if (!is.null(s$se_factor_dependent) && is.null(s$min_change)) {
        sprintf("standard error factor %s from R^2 %s between two predictors: %s",
          format(criteria$se_factor_dependent), .csdg_cutoff(criteria$se_factor_r2), s$se_factor_dependent)
      },
      if (!is.null(s$mc_precision)) {
        sprintf("Monte Carlo rule %s up to %d permutations per fold: %s", format(criteria$mc_precision),
          criteria$mc_repetitions, s$mc_precision)
      },
      if (!is.null(s$dependence_scope)) {
        sprintf("tie rule (R^2 %s, scope %s): %s", .csdg_cutoff(criteria$dependence_r2),
          criteria$dependence_scope, s$dependence_scope)
      },
      # How the tie rule decides its comparisons (not under the scopes "all" and "none").
      if (!is.null(s$dependence_scope) && (criteria$dependence_scope %||% "none") %in% c("no_ratio", "order")) {
        if (.csdg_tie_ratio_applies(criteria)) {
          sprintf("tie rule decided by the ratio criterion (ratio %s, as a relies-mainly comparison): %s",
            format(criteria$tie_ratio %||% .csdg_tie_ratio), s$tie_decision %||% "article recommendation")
        } else {
          sprintf("tie rule open whatever the interval (tie_decision \"open\"): %s",
            s$tie_decision %||% "set by the analyst")
        }
      },
      sprintf("smallest relevant difference: %s", s$min_difference)),
    minimum_importance = sprintf("minimum importance %s: %s", .csdg_pct_value(criteria$min_importance),
      s$min_importance),
    stability = c(sprintf("share of folds: %s", s$stability),
      if (!is.null(s$min_change)) sprintf("minimum change: %s", s$min_change)),
    procedure = "the scope of the claim (article recommendation)",
    measurement = "article requirement (G0b); judged by the researcher",
    "package default"
  )
  paste(parts, collapse = "; ")
}

.csdg_row_record = function(row, criteria) {
  if (identical(row$role, "context")) {
    return(csdg_evidence_record(row$gate, TRUE, "context", result_direction = "descriptive",
      rationale = row$observation))
  }
  if (identical(row$role, "unresolved_threat")) {
    # The extrapolation screen: csdg_check() has already left open the contradictions on which it bears (those from
    # the marginal PFI of the flagged predictors); a contradiction that remains, such as a reversal under grouped or
    # conditional PFI or a judgment, rests on evidence on which it does not bear and still contradicts the property.
    return(csdg_evidence_record(row$gate, TRUE, "unresolved_threat", rationale = row$observation,
      required_property = row$property, observation = row$observation, relevance_to_proposition = row$relevance,
      bears_on_contrary_evidence = FALSE))
  }
  if (!is.null(row$judgment)) {
    return(csdg_evidence_record(row$gate, TRUE, "required_property", status = row$status, rationale = row$observation,
      required_property = row$property, observation = row$observation,
      relevance_to_proposition = row$relevance))
  }
  variation = row$variation %||% list()
  csdg_evidence_record(
    row$gate, TRUE, "required_property",
    status = row$status,
    criterion = list(value = row$criterion, direction = "qualitative"),
    criterion_source = row$source %||% .csdg_row_source(row, criteria),
    criterion_rationale = unname(.csdg_criterion_rationales[[row$check]]),
    rationale = row$observation,
    varied_component = variation$varied_component,
    held_constant = variation$held_constant,
    same_estimand = variation$same_estimand %||% NA,
    same_estimand_rationale = variation$same_estimand_rationale,
    invariance_claimed = variation$invariance_claimed %||% NA,
    required_property = row$property,
    observation = row$observation,
    relevance_to_proposition = row$relevance
  )
}

.csdg_criteria_text = function(criteria, claim, K) {
  sources = unique(unlist(criteria$sources))
  source = if (all(sources %in% c("article convention", "article recommendation", "package default",
    "article recommendation (equal to the minimum importance)", "default for a sparse learner"))) {
    "defaults, see ?csdg_check"
  } else
    "partly set by the analyst"
  first = if (identical(claim$kind, "direction")) {
    sprintf("minimum change %s%s", .csdg_crit(criteria$min_change), if (.csdg_is_monotone(claim)) {
      sprintf(", with no %s beyond it between adjacent grid points", .csdg_reversal_word(claim))
    } else {
      ""
    })
  } else {
    sprintf("minimum importance %s of the improvement", .csdg_pct_value(criteria$min_importance))
  }
  widened = .csdg_criteria_widened(criteria, claim)
  interval = if (identical(criteria$interval_rule, "report_only")) {
    sprintf("corrected %s interval%s reported only", .csdg_pct_value(criteria$level), widened)
  } else {
    sprintf("corrected %s interval%s must clear the smallest relevant difference", .csdg_pct_value(criteria$level),
      widened)
  }
  mc = !identical(claim$kind, "direction") && !identical(claim$source$quantity, "loco")
  monte_carlo = if (!mc) "" else if (is.null(criteria$mc_precision)) " differences beyond Monte Carlo error;" else
    " differences beyond Monte Carlo error; Monte Carlo rule;"
  sprintf("Criteria (%s): %s; at least %d of %d folds;%s %s.", source, first, criteria$need, K, monte_carlo,
    interval)
}

# How the corrected interval is widened, for the criteria line of a printed check: " with doubled standard error",
# and with a larger factor for two predictors that predict each other with R^2 of at least `se_factor_r2`
# (`se_factor_dependent`, not for direction claims, which compare no predictors), " with doubled (tripled for
# dependent pairs) standard error".
.csdg_criteria_widened = function(criteria, claim) {
  base = criteria[["se_factor"]] %||% 1
  widened = .csdg_se_factor_text(base)
  dependent = criteria[["se_factor_dependent"]] %||% base
  if (identical(claim$kind, "direction") || dependent <= base + 1e-12) return(widened)
  pairs = sprintf("%s for dependent pairs", .csdg_factor_phrase(dependent))
  if (isTRUE(all.equal(base, 1))) return(sprintf(" (standard error %s)", pairs))
  if (isTRUE(all.equal(base, 2))) return(sprintf(" with %s (%s) standard error", .csdg_factor_phrase(base), pairs))
  sprintf("%s (%s)", widened, pairs)
}

# The comparisons of two predictors whose interval used a factor other than `se_factor` (by default, the standard
# error tripled for predictors with R^2 of at least .16 on each other), for print(): one line, such as "Standard error
# tripled (R^2 of at least .16): a versus b (R^2 = .25)", listing up to three pairs of the covered learners by their
# R^2; NULL if there are none.
.csdg_dependent_factor_line = function(x, n_max = 3L) {
  base = x$criteria[["se_factor"]] %||% 1
  tables = unlist(lapply(x$claim$covered, function(l) {
    list(x$details$content[[l]]$comparisons, x$details$procedure[[l]]$comparisons)
  }), recursive = FALSE)
  rows = rbindlist(lapply(tables, function(tab) {
    if (is.null(tab) || !nrow(tab) || is.null(tab$se_factor) || is.null(tab$pair_r2)) return(NULL)
    keep = !is.na(tab$se_factor) & tab$se_factor > base + 1e-12 & !is.na(tab$pair_r2)
    data.table(predictor = tab$predictor[keep], versus = tab$versus[keep], se_factor = tab$se_factor[keep],
      pair_r2 = tab$pair_r2[keep])
  }))
  if (!nrow(rows)) return(NULL)
  rows = rows[order(-rows$pair_r2, rows$predictor, rows$versus)]
  pair = vapply(seq_len(nrow(rows)), function(i) paste(sort(c(rows$predictor[[i]], rows$versus[[i]])),
    collapse = "\r"), character(1L))
  rows = rows[!duplicated(pair)]
  lab = function(v) .csdg_feature_label(x$claim, v)
  factors = sort(unique(rows$se_factor))
  widened = if (length(factors) == 1L && isTRUE(all.equal(factors, 3))) "tripled" else
    sprintf("multiplied by %s", .csdg_and(format(factors)))
  shown = rows[seq_len(min(n_max, nrow(rows)))]
  pairs = sprintf("%s versus %s (R^2 = %s)", lab(shown$predictor), lab(shown$versus), .csdg_r(shown$pair_r2))
  more = nrow(rows) - nrow(shown)
  sprintf("Standard error %s (R^2 of at least %s): %s.", widened, .csdg_cutoff(x$criteria$se_factor_r2 %||% 0.16),
    .csdg_and(c(pairs, if (more > 0L) sprintf("%d more %s", more, .csdg_verb(more, "pair", "pairs")))))
}

# Rows of the printed table.
.csdg_print_rows = function(table) {
  data.table(gate = table$gate, check = .csdg_check_label(table$check, judged_gate = table$gate), status = table$status,
    observation = table$observation)
}

# Worst status per required gate, for the claim log: "open: G0b; supported: G0a, G2, G5".
.csdg_status_summary = function(table) {
  required = table[table$role %in% c("required_property", "unresolved_threat")]
  if (!nrow(required)) return(NA_character_)
  gates = unique(required$gate)
  worst = vapply(gates, function(g) .csdg_worst(required$status[required$gate == g]), character(1L))
  parts = vapply(c("contradicted", "open", "supported"), function(status) {
    if (!any(worst == status)) return(NA_character_)
    sprintf("%s: %s", status, paste(gates[worst == status], collapse = ", "))
  }, character(1L))
  paste(parts[!is.na(parts)], collapse = "; ")
}

#' @rdname csdg_check
#' @param width For `print()`: line width.
#' @param details For `print()`: if `TRUE`, also prints the criterion and the relevance of each row.
#' @param ... Ignored.
#' @export
format.CSDGCheck = function(x, width = getOption("width", 80L), details = FALSE, ...) {
  assert_flag(details, .var.name = "details")
  rows = .csdg_print_rows(x$table)
  factor_line = .csdg_dependent_factor_line(x)
  lines = c(
    .csdg_wrap(sprintf("<CSDG check> %s", x$claim$statement), width = width),
    .csdg_wrap(.csdg_criteria_text(x$criteria, x$claim, x$source$K), width = width),
    if (!is.null(factor_line)) .csdg_wrap(factor_line, width = width)
  )
  check_width = max(nchar(rows$check), 5L) + 2L
  status_width = 14L
  exdent = 6L + check_width + status_width
  lines = c(lines, sprintf("%-6s%-*s%-*s%s", "gate", check_width, "check", status_width, "status", "observation"))
  full = x$table
  for (i in seq_len(nrow(rows))) {
    row = rows[i]
    body = strwrap(row$observation, width = max(20L, width - exdent))
    prefix = c(sprintf("%-6s%-*s%-*s", row$gate, check_width, row$check, status_width, row$status),
      rep(strrep(" ", exdent), length(body) - 1L))
    lines = c(lines, paste0(prefix, body))
    if (details) {
      match_row = which(full$gate == row$gate & .csdg_check_label(full$check, judged_gate = full$gate) == row$check &
        full$observation == row$observation)
      for (field in c("criterion", "relevance")) {
        value = if (length(match_row)) full[[field]][[match_row[[1L]]]] else NA_character_
        if (!is.na(value)) {
          lines = c(lines, strwrap(sprintf("%s: %s", .csdg_sentence(field), value), width = max(20L, width - 2L),
            indent = exdent, exdent = exdent + 2L))
        }
      }
    }
  }
  lines
}

#' @rdname csdg_check
#' @export
print.CSDGCheck = function(x, width = getOption("width", 80L), details = FALSE, ...) {
  cat(format(x, width = width, details = details, ...), sep = "\n")
  invisible(x)
}

#' @rdname csdg_check
#' @param keep.rownames Ignored.
#' @export
as.data.table.CSDGCheck = function(x, keep.rownames = FALSE, ...) {
  copy(x$table)
}

#' @rdname csdg_check
#' @param object A `CSDGCheck` object.
#' @export
summary.CSDGCheck = function(object, ...) {
  out = object$table[, .(gate, check, learner, role, status)]
  out[]
}

#' @rdname csdg_check
#' @export
plot.CSDGCheck = function(x, ...) {
  folds = rbindlist(lapply(names(x$details$stability), function(l) {
    st = x$details$stability[[l]]
    st$folds[, .(learner = l, iteration, d, class)]
  }))
  if (!nrow(folds)) .csdg_stop("The check has no fold values to plot (stability was not evaluated).")
  labels = x$claim$labels_learner %||% stats::setNames(unique(folds$learner), unique(folds$learner))
  folds[, learner_label__ := factor(unname(labels[learner]), levels = unique(unname(labels[learner])))]
  folds[, class := factor(class, levels = c("holds", "undecided", "fails"))]
  direction = identical(x$claim$kind, "direction")
  reference = if (direction) x$criteria$min_change else 0
  q = toupper(x$source$quantity %||% "pfi")
  ylab = switch(x$claim$kind,
    direction = sprintf("Change in the claimed direction (%s)", .csdg_direction_word(x$claim)),
    order = sprintf("%s of %s minus %s of %s", q, x$claim$first, q, x$claim$second),
    relies_mainly = sprintf("Smallest named %s minus %s x largest other %s", q, format(x$claim$factor), q),
    sprintf("Smallest named %s minus largest other %s", q, q)
  )
  subtitle = if (direction && .csdg_is_monotone(x$claim)) {
    sprintf("A fold holds if the change reaches the dashed line and no %s between adjacent grid points exceeds it.",
      .csdg_reversal_word(x$claim))
  }
  colors = autoiml_palette()$metric
  ggplot(folds, aes(x = factor(iteration), y = d, color = class)) +
    ggplot2::geom_hline(yintercept = reference, linetype = "dashed", linewidth = 0.3) +
    geom_point(size = 2) +
    facet_wrap(~learner_label__) +
    ggplot2::scale_color_manual(values = c(holds = colors[["primary"]], undecided = "grey60",
      fails = colors[["secondary"]]), drop = FALSE, name = NULL) +
    labs(x = "Fold", y = ylab, title = sprintf("Stability (G5): at least %d of %d folds must hold", x$criteria$need,
      x$source$K), subtitle = subtitle)
}
