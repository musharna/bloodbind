#!/bin/sh
# Compiles the Blood code in src/blood into src/libblood_code.a. Called by Makevars, in src.
set -eu

# What the generated C and R code depends on: the C signatures, and the lines bloodbind reads.
signatures() {
  sed -n '/^extern [^"]/p; /^typedef struct/,/^}/p' "$1"
  find blood -type f -name '*.blood' ! -name package.blood ! -path '*/.blood/*' | LC_ALL=C sort |
    while IFS= read -r f; do
      LC_ALL=C grep -E '^[[:space:]]*///[[:space:]]?@r|@export\(|MutPtr' "$f" || :
    done
}
if [ "${1:-}" = signatures ]; then signatures "$2"; exit; fi

if [ -n "${BLOOD_BIN:-}" ]; then blood=$BLOOD_BIN
elif command -v blood >/dev/null 2>&1; then blood=blood
elif [ -x "$HOME/.blood/bin/blood" ]; then blood=$HOME/.blood/bin/blood
else echo "Blood is not installed. See https://github.com/anomalyco/blood, or set BLOOD_BIN." >&2; exit 1
fi
# Blood's own default needs a CPU with AVX2.
BLOOD_CPU=${BLOOD_CPU:-generic}; export BLOOD_CPU
out=$(pwd)
(cd blood && "$blood" build @PKG@ --emit staticlib --emit-header "$out/blood_now.h" -o "$out/libblood_code.a")
# Calling a function whose signature has changed would corrupt memory, so refuse it.
signatures blood_now.h > blood_now.txt
if ! cmp -s blood/signatures.txt blood_now.txt; then
  rm -f libblood_code.a blood_now.h blood_now.txt
  echo "The exported Blood functions changed. Run bloodbind::blood_register()." >&2; exit 1
fi
rm -f blood_now.h blood_now.txt
