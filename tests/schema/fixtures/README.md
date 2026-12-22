# Claim assessment fixtures

These examples adapt two cases from the independent review of September 12, 2026 to the current evidence record.
In `module_inapplicable.json`, a gate does not apply to a claim that remains in scope.
In `support_with_unresolved.json`, an observation favors the claim but leaves the required property open.
The R script exports each assessment together with the evidence and the version of the package that produced it.

Run these commands from the package root with `pkgload` in R and `jsonschema` in Python.

```sh
output=$(mktemp -d)
Rscript tests/schema/export_claim_contract.R --source . "$output"
python3 tests/schema/test_claim_contract.py . "$output/claim_contract_cases.json"
```

Use `--library LIBRARY` in place of `--source .` to test an installed package in the named R library.
