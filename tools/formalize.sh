#!/usr/bin/env bash
# formalize.sh <library-dir> — one command, to fixpoint:
# infer every leaf -> LLM corrects the complete effect set -> write DATA ->
# re-census (unknown must be 0) -> emit the .fizz contract.
# Host is detected from the directory's source files: python (.py) or
# javascript/typescript (.js/.mjs/.ts/.tsx).
set -euo pipefail

DIR="${1:?usage: formalize.sh <library-dir>}"
HERE="$(cd "$(dirname "$0")" && pwd)"
ROOT="$(cd "$HERE/.." && pwd)"
export PLTCOLLECTS="$ROOT:$ROOT/effervesce:"

host=python
if find "$DIR" -type f \
     \( -name '*.js' -o -name '*.mjs' -o -name '*.ts' -o -name '*.tsx' \) \
     -not -path '*/node_modules/*' 2>/dev/null | head -1 | grep -q .; then
  host=javascript
fi

echo "host: $host"
python3 "$HERE/formalize.py" "$DIR"

if [ "$host" = "javascript" ]; then
  racket "$HERE/js-ts-unknown-census.rkt" "$DIR" 2>/dev/null | grep -E 'unknown functions|unknown files' || true
  echo '--- fizz ---'
  racket "$HERE/js-ts-emit-fizz.rkt" "$DIR" 2>/dev/null | sed -n '/^system /,$p' > /tmp/_f.fizz
else
  racket "$HERE/unknown-census.rkt" "$DIR" --tsv /tmp/_formalize.tsv >/dev/null 2>&1
  racket "$HERE/unknown-census.rkt" "$DIR" 2>/dev/null | grep -E 'unknown functions|unknown files' || true
  echo '--- fizz ---'
  racket "$HERE/emit-fizz.rkt" "$DIR" 2>/dev/null | sed -n '/^system /,$p' > /tmp/_f.fizz
fi

echo '--- gherkin ---'
racket "$HERE/emit-gherkin.rkt" /tmp/_f.fizz 2>/dev/null | grep -vE 'WARNING|accumulator'
