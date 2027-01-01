# @lisp packages — 本地质量门禁
.PHONY: audit catalog analyze orchestrate optimize test-analysis lint validate mucad-check compile-check fas clean

audit:
	python3 scripts/audit_packages.py

catalog:
	python3 scripts/gen_catalog.py

analyze:
	python3 scripts/analyze_project.py --md-out docs/project-analysis-$$(date +%Y%m%d).md --json-out docs/project-analysis-$$(date +%Y%m%d).json

orchestrate:
	python3 scripts/orchestrate_optimization.py --md-out docs/optimization-plan-$$(date +%Y%m%d).md --json-out docs/optimization-plan-$$(date +%Y%m%d).json

optimize: analyze
	python3 scripts/orchestrate_optimization.py --analysis docs/project-analysis-$$(date +%Y%m%d).json --json-out docs/optimization-plan-$$(date +%Y%m%d).json --md-out docs/optimization-plan-$$(date +%Y%m%d).md

test-analysis:
	python3 scripts/test_analyze_project.py
	python3 scripts/test_orchestrate_optimization.py

lint:
	./validate-all.sh --no-audit

validate: mucad-check
	./validate-all.sh

mucad-check:
	python3 scripts/validate_schemas.py
	python3 scripts/eval_mucad.py --validate-only
	python3 scripts/eval_mucad.py --self-test
	python3 scripts/test_eval_mucad.py
	python3 scripts/test_analyze_project.py
	python3 scripts/test_orchestrate_optimization.py
	python3 scripts/gen_capability_registry.py --check

compile-check:
	python3 scripts/check_compile.py

fas:
	./scripts/build_fas.sh $(PKG)

clean:
	./scripts/clean_workspace.sh
