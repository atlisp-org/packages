# @lisp packages — 本地质量门禁
.PHONY: audit catalog lint validate mucad-check compile-check fas clean

audit:
	python3 scripts/audit_packages.py

catalog:
	python3 scripts/gen_catalog.py

lint:
	./validate-all.sh --no-audit

validate: mucad-check
	./validate-all.sh

mucad-check:
	python3 scripts/validate_schemas.py
	python3 scripts/eval_mucad.py --validate-only
	python3 scripts/eval_mucad.py --self-test
	python3 scripts/test_eval_mucad.py
	python3 scripts/gen_capability_registry.py --check

compile-check:
	python3 scripts/check_compile.py

fas:
	./scripts/build_fas.sh $(PKG)

clean:
	./scripts/clean_workspace.sh
