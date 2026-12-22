property = function(gate_id = "G2", status = "supported", ...) {
  csdg_evidence_record(gate_id, TRUE, "required_property", status = status,
    rationale = "The recorded observation bears on the stated required property.", ...)
}

test_that("evidence records store role, status, and observation fields", {
  record = property("G6a", "contradicted",
    criterion = list(value = "strict ordering in both models", direction = "qualitative"),
    criterion_source = "Translated from the claim",
    criterion_rationale = "The claim asserts the ordering in each model.",
    required_property = "Item 1 has the larger marginal PFI in A and in B.",
    observation = "2 versus 0 in A, 0 versus 2 in B.",
    relevance_to_proposition = "Only the model differs, and the claim covers both models.")

  expect_s3_class(record, "CSDGEvidenceRecord")
  expect_named(
    record,
    c(
      "gate_id", "applicable", "role", "availability", "result_direction", "criterion",
      "criterion_source", "criterion_rationale", "adjudication_basis",
      "rationale", "varied_component", "held_constant", "same_estimand",
      "same_estimand_rationale", "invariance_claimed", "required_property", "observation",
      "relevance_to_proposition", "status", "bears_on_contrary_evidence", "variation_status",
      "proposition_linkage"
    )
  )
  expect_identical(record$status, "contradicted")
  expect_identical(record$result_direction, "challenges")
  expect_identical(record$availability, "complete")
  expect_identical(record$proposition_linkage, "documented_not_verified")
  expect_identical(mlr3autoiml:::.csdg_evidence_roles, c(
    "required_property", "established_counterevidence", "unresolved_threat", "context"
  ))

  schema_path = system.file("schema", "csdg-evidence-record.schema.json", package = "mlr3autoiml")
  schema = jsonlite::read_json(schema_path, simplifyVector = FALSE)
  roles = unlist(schema$properties$role$enum, use.names = FALSE)
  expect_identical(roles, .csdg_evidence_roles)
  expect_setequal(names(record), names(schema$properties))
  expect_identical(unlist(schema$properties$status$enum[1:3], use.names = FALSE), c("supported", "contradicted", "open"))
  expect_true("CD" %in% unlist(schema$properties$gate_id$enum, use.names = FALSE))
  expect_true(all(
    c("criterion", "criterion_source", "criterion_rationale") %in% unlist(schema$required, use.names = FALSE)
  ))
  expect_identical(schema$allOf[[1L]]$then$properties$criterion_source$type, "string")
  expect_identical(schema$allOf[[1L]]$then$properties$criterion_rationale$type, "string")
})

test_that("status defaults and agreement with the observation fields", {
  expect_identical(property(status = "open")$result_direction, "not_evaluated")
  expect_identical(property(status = "supported")$result_direction, "supports")
  derived = csdg_evidence_record("G2", TRUE, "required_property", result_direction = "supports",
    rationale = "Complete supporting evidence.")
  expect_identical(derived$status, "supported")
  expect_identical(csdg_evidence_record("G2", TRUE, "required_property", result_direction = "challenges",
    rationale = "Complete challenging evidence.")$status, "contradicted")
  expect_identical(csdg_evidence_record("G2", TRUE, "required_property", availability = "incomplete",
    result_direction = "supports", rationale = "Incomplete evidence.")$status, "open")
  expect_error(property(status = "supported", availability = "incomplete"), "supported property")
  expect_error(property(status = "supported", result_direction = "challenges"), "supported property")
  expect_error(property(status = "contradicted", result_direction = "supports"), "contradicted property")
  expect_error(csdg_evidence_record("G2", TRUE, "context", status = "supported", rationale = "Context."),
    "Only a required property")
  expect_error(csdg_evidence_record("G2", FALSE, "required_property", status = "supported",
    rationale = "Not applicable."), "no property status")
  expect_error(csdg_evidence_record("G9", TRUE, "required_property", rationale = "Unknown gate."), "gate_id")
  expect_identical(property("CD")$gate_id, "CD")
})

test_that("a contradicted property is not offset by favorable evidence", {
  result = csdg_adjudicate_claim(list(property("G1", "contradicted"), property("G5")), claim_applicable = TRUE)
  expect_identical(result$assessment, "not_met")
  schema_path = system.file("schema", "csdg-claim-adjudication.schema.json", package = "mlr3autoiml")
  schema = jsonlite::read_json(schema_path)
  expect_setequal(names(result), names(schema$properties))
  expect_setequal(names(result), unlist(schema$required))
  expect_identical(unlist(schema$properties$assessment$enum), .csdg_claim_decisions)
  expect_identical(names(result)[[1L]], "assessment")
  expect_identical(result$contradicted_gate_ids, "G1")
  expect_identical(result$decision_options, c("revise", "withhold"))
  expect_match(result$rationale, "never offset")
})

test_that("established counterevidence contradicts the property it bears on", {
  counterevidence = csdg_evidence_record("G2", TRUE, "established_counterevidence",
    rationale = "A verified coding error changes the reported values.",
    required_property = "The procedure computes the named quantity.",
    observation = "Two items were swapped before the computation.",
    relevance_to_proposition = "The swap changes which item each value refers to.")
  expect_null(counterevidence$status)
  expect_identical(counterevidence$result_direction, "challenges")
  result = csdg_adjudicate_claim(list(property("G0a"), property("G2"), counterevidence), claim_applicable = TRUE)
  expect_identical(result$assessment, "not_met")
  expect_identical(result$counterevidence_gate_ids, "G2")
  expect_identical(result$properties[gate_id == "G2", source], "counterevidence")
  alone = csdg_adjudicate_claim(list(counterevidence), claim_applicable = TRUE)
  expect_identical(alone$assessment, "not_met")
  expect_error(csdg_evidence_record("G2", TRUE, "established_counterevidence",
    rationale = "No chain."), "requires required_property")
  expect_error(csdg_evidence_record("G2", TRUE, "established_counterevidence", availability = "incomplete",
    rationale = "Incomplete.", required_property = "p", observation = "o", relevance_to_proposition = "r"),
    "complete evidence")
})

test_that("evidence on which an unresolved threat bears cannot contradict the threatened property", {
  threat = csdg_evidence_record("G1", TRUE, "unresolved_threat",
    rationale = "The optimism was not quantified; a nested analysis would resolve it.",
    required_property = "Held-out performance is not inflated by predictor selection.",
    observation = "Predictors were selected on the same data outside the cross-validation.")
  expect_identical(threat$availability, "incomplete")
  expect_true(threat$bears_on_contrary_evidence)
  result = csdg_adjudicate_claim(list(property("G1"), threat), claim_applicable = TRUE)
  expect_identical(result$assessment, "unresolved")
  expect_identical(result$open_gate_ids, "G1")
  expect_identical(result$threat_gate_ids, "G1")
  expect_identical(result$properties[gate_id == "G1", source], "threat")
  # By default, the threat bears on the evidence against the property: a contradicting entry leaves it open (the
  # precedence of the article), whatever the order of the records.
  for (records in list(list(property("G1", "contradicted"), threat), list(threat, property("G1", "contradicted")))) {
    contradicted = csdg_adjudicate_claim(records, claim_applicable = TRUE)
    expect_identical(contradicted$assessment, "unresolved")
    expect_identical(contradicted$properties[gate_id == "G1", status], "open")
    expect_identical(contradicted$properties[gate_id == "G1", source], "threat")
  }
  # A threat to the property alone (bears_on_contrary_evidence = FALSE): the contrary evidence still contradicts it.
  property_only = csdg_evidence_record("G1", TRUE, "unresolved_threat",
    rationale = "The optimism was not quantified; it cannot explain a poor held-out performance.",
    required_property = "Held-out performance is not inflated by predictor selection.",
    observation = "Predictors were selected on the same data outside the cross-validation.",
    bears_on_contrary_evidence = FALSE)
  expect_false(property_only$bears_on_contrary_evidence)
  stands = csdg_adjudicate_claim(list(property("G1", "contradicted"), property_only), claim_applicable = TRUE)
  expect_identical(stands$assessment, "not_met")
  expect_identical(stands$properties[gate_id == "G1", status], "contradicted")
  expect_identical(csdg_adjudicate_claim(list(property("G1"), property_only), claim_applicable = TRUE)$assessment,
    "unresolved")
  # Established counterevidence always contradicts its property.
  counter = csdg_evidence_record("G1", TRUE, "established_counterevidence", rationale = "Leakage shown.",
    required_property = "p", observation = "o", relevance_to_proposition = "r")
  shown = csdg_adjudicate_claim(list(property("G1"), counter, threat), claim_applicable = TRUE)
  expect_identical(shown$assessment, "not_met")
  expect_identical(shown$properties[gate_id == "G1", status], "contradicted")
  # The field belongs to threats only, survives revalidation, and is checked.
  expect_null(property("G1")$bears_on_contrary_evidence)
  expect_false(mlr3autoiml:::.csdg_revalidate_evidence_record(property_only)$bears_on_contrary_evidence)
  expect_error(csdg_evidence_record("G1", TRUE, "required_property", status = "supported", rationale = "r",
    bears_on_contrary_evidence = TRUE), "Only an unresolved threat")
  expect_error(csdg_evidence_record("G1", TRUE, "unresolved_threat", rationale = "r", required_property = "p",
    observation = "o", bears_on_contrary_evidence = NA), "bears_on_contrary_evidence")

  claim = csdg_claim(statement = "A model description.", claim_type = "global_explanation",
    quantity = "marginal PFI", model = "fitted_model")
  plan = csdg_gate_plan(claim, csdg_measurement(), csdg_explanation(method_ids = "pfi"))
  records = lapply(plan$gate_id[plan$required], property)
  expect_warning(
    { with_plan = csdg_adjudicate_claim(c(records, list(threat)), claim_applicable = TRUE, plan = plan) },
    "not required"
  )
  expect_identical(with_plan$assessment, "met")
  expect_identical(with_plan$context_gate_ids, "G1")
  expect_warning(
    { without_plan = csdg_adjudicate_claim(list(property("G2"), threat), claim_applicable = TRUE) },
    "added as an open required property"
  )
  expect_identical(without_plan$assessment, "unresolved")
  expect_error(csdg_evidence_record("G1", TRUE, "unresolved_threat", rationale = "No property."),
    "threatened property")
})

test_that("context never changes the assessment", {
  context = csdg_evidence_record("G7a", TRUE, "context", result_direction = "challenges",
    rationale = "Descriptive subgroup variation was observed.")
  expect_identical(csdg_adjudicate_claim(list(property(), context), claim_applicable = TRUE)$assessment, "met")
  expect_identical(csdg_adjudicate_claim(list(property(status = "open"), context))$assessment, "unresolved")
  expect_identical(csdg_adjudicate_claim(list(property(status = "contradicted"), context))$assessment, "not_met")
  expect_identical(csdg_adjudicate_claim(list(context), claim_applicable = TRUE)$assessment, "unresolved")
})

test_that("the plan adds required gates without evidence and the causal design", {
  claim = csdg_claim(statement = "Both models rely more on item 1.", claim_type = "global_explanation",
    quantity = "marginal PFI", model = "several_models")
  plan = csdg_gate_plan(claim, csdg_measurement(), csdg_explanation(method_ids = "pfi"))
  result = csdg_adjudicate_claim(lapply(c("G0a", "G0b", "G2", "G5"), property), claim_applicable = TRUE, plan = plan)
  expect_identical(result$assessment, "unresolved")
  expect_identical(result$open_gate_ids, "G6a")
  expect_identical(result$properties[gate_id == "G6a", source], "plan")

  causal = csdg_claim(statement = "Improving item 1 would increase the outcome.", claim_type = "global_explanation",
    quantity = "marginal PFI", meaning = "causal_claim")
  causal_plan = csdg_gate_plan(causal, csdg_measurement(), csdg_explanation(method_ids = "pfi"))
  expect_true(attr(causal_plan, "causal_design_required"))
  gates = causal_plan$gate_id[causal_plan$required]
  without = csdg_adjudicate_claim(lapply(gates, property), claim_applicable = TRUE, plan = causal_plan)
  expect_identical(without$assessment, "unresolved")
  expect_identical(without$open_gate_ids, "CD")
  with_design = csdg_adjudicate_claim(lapply(c(gates, "CD"), property), claim_applicable = TRUE, plan = causal_plan)
  expect_identical(with_design$assessment, "met")
})

test_that("new CSDG objects expose no score or IEL fields", {
  adjudication = csdg_adjudicate_claim(list(property()))
  names_all = c(names(property()), names(adjudication))
  expect_false(any(grepl("IEL|score|grade|readiness", names_all, ignore.case = TRUE)))
  expect_false(adjudication$assessment %in% c("partial", "partly_supported", "partly supported"))
})

test_that("claim scope is distinct from gate applicability and is explicit in results", {
  irrelevant = csdg_evidence_record("G2", FALSE, "context", rationale = "The gate does not apply to the claim.")
  in_scope = csdg_adjudicate_claim(list(irrelevant), claim_applicable = TRUE)
  default = csdg_adjudicate_claim(list(irrelevant))
  outside = csdg_adjudicate_claim(list(irrelevant), claim_applicable = FALSE,
    applicability_rationale = "The claim is outside the evaluation.")
  expect_identical(in_scope$assessment, "unresolved")
  expect_true(in_scope$claim_applicable)
  expect_identical(in_scope$applicability_source, "explicit")
  expect_identical(default$assessment, "unresolved")
  expect_identical(default$applicability_source, "default")
  expect_match(default$applicability_rationale, "in scope by default")
  expect_identical(outside$assessment, "not_applicable")
  expect_length(outside$decision_options, 0L)
  expect_false(outside$claim_applicable)
  expect_error(csdg_adjudicate_claim(list(), claim_applicable = FALSE), "applicability_rationale")
  expect_error(csdg_adjudicate_claim(list(property()), claim_applicable = FALSE,
    applicability_rationale = "Outside scope."), "out-of-scope")
  expect_error(csdg_adjudicate_claim(list(), claim_applicable = NA), "claim_applicable")
})

test_that("empty, missing, and incomplete evidence cannot produce met", {
  expect_identical(csdg_adjudicate_claim()$assessment, "unresolved")
  expect_match(csdg_adjudicate_claim()$rationale, "No required property")
  expect_identical(csdg_adjudicate_claim()$proposition_linkage, "not_recorded_for_all_evidence")
  expect_error(csdg_adjudicate_claim(NULL), "evidence")
  expect_error(csdg_adjudicate_claim(list(list())), "CSDGEvidenceRecord")
  unexpected = property()
  unexpected$unexpected_field = "No silently ignored metadata."
  expect_error(csdg_adjudicate_claim(list(unexpected)), "unsupported field")
  for (field in c("role", "availability", "adjudication_basis", "criterion")) {
    damaged = property()
    damaged[[field]] = NULL
    expect_error(csdg_adjudicate_claim(list(damaged)), "missing required field")
  }
  for (availability in c("incomplete", "unavailable")) {
    result = csdg_adjudicate_claim(list(property(status = "open", availability = availability)))
    expect_identical(result$assessment, "unresolved")
    expect_identical(result$open_gate_ids, "G2")
  }
  expect_identical(csdg_adjudicate_claim(list(property(), property(status = "open")))$assessment, "unresolved")
  expect_identical(csdg_adjudicate_claim(list(property()))$assessment, "met")
  expect_match(csdg_adjudicate_claim(list(property()))$rationale, "relative to the listed required properties")
})

test_that("a change in the quantity can contradict only a claim that requires invariance", {
  variation = function(invariant, status = "contradicted") {
    property("G2", status, varied_component = "reference distribution", held_constant = "fitted model",
      same_estimand = FALSE, same_estimand_rationale = "The reference distribution defines the contrast.",
      invariance_claimed = invariant, required_property = "The ordering holds under both distributions.",
      observation = "The ordering reverses under the second distribution.",
      relevance_to_proposition = "The claim covers both reference distributions.")
  }
  expect_error(variation(FALSE), "explicit claimed invariance")
  expect_error(variation(NA), "explicit claimed invariance")
  result = variation(TRUE)
  expect_identical(result$variation_status, "documented_not_verified")
  expect_identical(csdg_adjudicate_claim(list(result))$assessment, "not_met")
  expect_identical(csdg_adjudicate_claim(list(variation(FALSE, "open")))$assessment, "unresolved")
  expect_error(property(varied_component = "learner"), "Variation requires")
  expect_error(property(required_property = "A specified ordering."), "full required_property")
})

test_that("a criterion requires its source and rationale", {
  rule = list(value = 0.8, direction = "minimum")
  expect_error(property(criterion = rule), "criterion_source")
  expect_error(property(criterion = rule, criterion_source = "Protocol"), "criterion_rationale")
  expect_error(property(adjudication_basis = "prespecified_claim_specific_criterion"), "complete `criterion`")
  record = property(criterion = rule, criterion_source = "Protocol",
    criterion_rationale = "The claim requires the ordering in at least four of five folds.",
    adjudication_basis = "prespecified_claim_specific_criterion")
  expect_identical(.csdg_revalidate_evidence_record(record), record)
})

test_that("counterevidence on a gate that the plan does not require warns and still contradicts it", {
  claim = csdg_claim(id = "plan_ce", statement = "The learner relies on x1.", claim_type = "global_explanation",
    quantity = "held-out PFI", model = "learner", procedure = "3-fold CV", data = "synthetic",
    meaning = "model_description", use = "description")
  plan = csdg_gate_plan(claim, csdg_measurement(), csdg_explanation(method_ids = "pfi"))
  expect_false(plan[gate_id == "G4", required])
  counterevidence = csdg_evidence_record("G4", TRUE, "established_counterevidence",
    rationale = "A verified defect of the local surrogate.",
    required_property = "The local surrogate reproduces the model.",
    observation = "The surrogate was fitted to the wrong model.",
    relevance_to_proposition = "Illustration of a misattached record.")
  expect_warning(
    { result = csdg_adjudicate_claim(list(counterevidence), claim_applicable = TRUE, plan = plan) },
    "does not require"
  )
  expect_identical(result$assessment, "not_met")
  expect_identical(result$counterevidence_gate_ids, "G4")
})
