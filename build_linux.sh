#!/usr/bin/env bash
set -euo pipefail

optimization=-O0
if [ "${1:-}" = "release" ]; then
    optimization=-O2
fi

clang src/main.c $optimization -fdeclspec -fms-extensions -mcx16 -mavx2 -msse4 -g -D_Debug -o hlc -Wno-enum-conversion -Wno-incompatible-pointer-types -Wno-trigraphs -Wno-multichar -Wno-microsoft-anon-tag
