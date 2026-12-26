#!/usr/bin/env bash
# test.sh — the suites of the accounting grid, under .NET (they are not compiled to WebAssembly GC yet; the compiled modules are tested in the browser, tests/e2e).
#
#   bash build/test.sh
set -euo pipefail
ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
cd "$ROOT"
dotnet run --project tests/Accounting.Tests/Accounting.Tests.fsproj -c Release --nologo -v q
