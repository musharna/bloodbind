#!/bin/sh
# Compiles the Blood code in src/blood into libblood_code.a. Called by Makevars.
set -eu
if [ -n "${BLOOD_BIN:-}" ]; then blood=$BLOOD_BIN
elif command -v blood >/dev/null 2>&1; then blood=blood
elif [ -x "$HOME/.blood/bin/blood" ]; then blood=$HOME/.blood/bin/blood
else echo "Blood is not installed. See https://github.com/anomalyco/blood, or set BLOOD_BIN." >&2; exit 1
fi
# Blood's own default needs a CPU with AVX2.
BLOOD_CPU=${BLOOD_CPU:-generic}; export BLOOD_CPU
out=$(pwd)
(cd blood && "$blood" build @PKG@ --emit staticlib --emit-header "$out/blood_now.h" -o "$out/libblood_code.a")
# The C code was generated from blood_api.h. A changed signature would corrupt memory, so refuse it.
sed -n '/^extern [^"]/p; /^typedef struct/,/^}/p' blood_api.h > blood_api.sig
sed -n '/^extern [^"]/p; /^typedef struct/,/^}/p' blood_now.h > blood_now.sig
if ! cmp -s blood_api.sig blood_now.sig; then
  rm -f libblood_code.a blood_now.h blood_api.sig blood_now.sig
  echo "The exported Blood functions changed. Run bloodbind::blood_register()." >&2; exit 1
fi
rm -f blood_now.h blood_api.sig blood_now.sig
