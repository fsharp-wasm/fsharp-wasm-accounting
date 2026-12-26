#!/usr/bin/env bash
# build.sh — compile the accounting browser modules to WebAssembly GC:  dist/AccountingGrid.wasm (the single page) and dist/AccountingWorkbench.wasm (the shell with the tree of projects)
#
#   bash build/build.sh [--out dist] [grid|workbench ...]       no name: both
#
# The compiler is the .NET tool of .config/dotnet-tools.json (FSharp.Wasm.Cli, command `fsharp-wasm`), restored here; FW_WASM names another one (tools/fw/latest.sh of the core does).
# `wasm-tools` must be on the PATH.  The pages that run the modules: web/index.html and web/workbench.html (bash build/serve.sh).
set -euo pipefail

ROOT="$(cd "$(dirname "$0")/.." && pwd)"
OUT="$ROOT/dist"
WHAT=()
while [[ $# -gt 0 ]]; do
  case $1 in
    --out) mkdir -p "$2"; OUT="$(cd "$2" && pwd)"; shift 2 ;;
    grid|workbench) WHAT+=("$1"); shift ;;
    *) echo "unknown argument: $1" >&2; exit 1 ;;
  esac
done
[[ ${#WHAT[@]} -gt 0 ]] || WHAT=(grid workbench)
command -v wasm-tools >/dev/null || { echo "wasm-tools not found (cargo install wasm-tools)" >&2; exit 1; }

mkdir -p "$OUT"
cd "$ROOT"
dotnet tool restore >/dev/null
# the compiler wants the reference assemblies of the project references on disk
dotnet build "$ROOT/src/Accounting/Accounting.fsproj" -c Release --nologo -v q >/dev/null

compile() {   # <project directory> <module name>
  local project="$ROOT/src/$1"
  ${FW_WASM:-dotnet fsharp-wasm} "$project" --outDir "$OUT" --noCache
  wasm-tools validate "$OUT/$2.wasm" --features all
  echo "built: $OUT/$2.wasm ($(wc -c < "$OUT/$2.wasm") bytes)"
}

for w in "${WHAT[@]}"; do
  case $w in
    grid) compile Accounting.Browser AccountingGrid ;;
    workbench) compile Accounting.Workbench.Browser AccountingWorkbench ;;
  esac
done
