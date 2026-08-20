.DEFAULT_GOAL := help
PYTHON ?= python3

.PHONY: help validate check ready doctor resources review-status goal-list goal-next hashes clean

help: ## Show documented targets
	@awk 'BEGIN {FS = ":.*## "; printf "GHC-JVM handoff targets:\n"} /^[a-zA-Z0-9_.-]+:.*## / {printf "  %-18s %s\n", $$1, $$2}' $(MAKEFILE_LIST)

validate: ## Validate handoff structure, goals, links, schemas, and manifest
	@$(PYTHON) scripts/validate_handoff.py

check: validate ## Run all checks currently available in the handoff scaffold
	@echo "check: handoff validation passed"

ready: check review-status resources ## Verify the scaffold is ready for the next goal
	@echo "ready: all scaffold gates passed"

doctor: ## Report required host commands for bootstrapping
	@$(PYTHON) scripts/doctor.py

resources: ## Show conservative resource guidance and current filesystem usage
	@$(PYTHON) scripts/resources.py

review-status: ## Report commits since the most recent review-* tag when in Git
	@$(PYTHON) scripts/review_status.py

goal-list: ## List goals and dependency states
	@$(PYTHON) scripts/next_goal.py --list

goal-next: ## Print the next dependency-satisfied goal
	@$(PYTHON) scripts/next_goal.py

hashes: ## Regenerate MANIFEST.json and SHA256SUMS
	@$(PYTHON) scripts/update_hashes.py

clean: ## Remove only disposable local scaffold caches
	rm -rf .cache
