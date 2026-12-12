#!/usr/bin/env bash
# team-solve verdict for template-backend-mustache T3 (brief: cl-stack
# docs/capabilities/template.md). Run from the checkout root. Dependencies come
# from GHCR through cl-repo; the test-op runs template-backend-mustache/tests (Rove).
set -euo pipefail
cd "$(dirname -- "$0")"
exec cl-repo test --system template-backend-mustache "$@"
