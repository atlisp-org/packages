# @lisp packages — 本地质量门禁
.PHONY: audit catalog lint validate compile-check fas clean

audit:
	python3 scripts/audit_packages.py

catalog:
	python3 scripts/gen_catalog.py

lint:
	./validate-all.sh --no-audit

validate:
	./validate-all.sh

compile-check:
	python3 scripts/check_compile.py

fas:
	./scripts/build_fas.sh $(PKG)

clean:
	./scripts/clean_workspace.sh
