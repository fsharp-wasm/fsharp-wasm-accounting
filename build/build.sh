#!/usr/bin/env bash
# build.sh — compile the accounting browser modules to WebAssembly GC:  dist/AccountingGrid.wasm (the single page) and dist/AccountingWorkbench.wasm (the shell with the tree of projects)
#
#   bash build/build.sh [--out dist] [grid|workbench ...]       no name: both
#
# The compiler is not part of this repository; first hit wins:
#   FSHARP_WASM_BIN   the self-contained `fsharp-wasm` executable of a release (it carries FSharp.Wasm.Core beside it)
#   FSHARP_WASM_DIR   a checkout of fsharp-wasm: its CLI runs through `dotnet run`, and needs FSHARP_COMPILER = the patched
#                     fsc.dll built from the checkout's vendor/fsharp (the compiler's README has the details)
# `wasm-tools` must be on the PATH.  The pages that run the modules: web/index.html and web/workbench.html (bash build/serve.sh).
set -euo pipefail

ROOT="$(cd "$(dirname "$0")/.." && pwd)"
source "$ROOT/build/env.sh"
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
# the compiler wants the reference assemblies of the project references on disk
dotnet build "$ROOT/src/Accounting/Accounting.fsproj" -c Release --nologo -v q >/dev/null

compile() {   # <project directory> <module name>
  local project="$ROOT/src/$1"
  if [[ -n "${FSHARP_WASM_BIN:-}" ]]; then
    "$FSHARP_WASM_BIN" "$project" --outDir "$OUT" --noCache
  elif [[ -n "${FSHARP_WASM_DIR:-}" ]]; then
    dotnet run -c Release --project "$FSHARP_WASM_DIR/tools/FSharp.Wasm.Cli" -- "$project" --outDir "$OUT" --noCache
  else
    echo "no compiler: set FSHARP_WASM_BIN (a release binary) or FSHARP_WASM_DIR (a fsharp-wasm checkout)" >&2
    exit 1
  fi
  wasm-tools validate "$OUT/$2.wasm" --features all
  echo "built: $OUT/$2.wasm ($(wc -c < "$OUT/$2.wasm") bytes)"
}

for w in "${WHAT[@]}"; do
  case $w in
    grid) compile Accounting.Browser AccountingGrid ;;
    workbench) compile Accounting.Workbench.Browser AccountingWorkbench ;;
  esac
done
