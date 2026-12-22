#!/usr/bin/env bash
# Run from the parent of the six checkouts, with side2d already built.
set -euo pipefail
root=$PWD
SIDE2D="${SIDE2D:-$root/side2d/build/side2d}"
export CL_SIDE2_DIR="$root/cl-side2" GLISH_DIR="$root/glish" GLISP_DIR="$root/glisp"
[[ -x $SIDE2D ]] || { echo "Missing executable: $SIDE2D" >&2; exit 1; }
SIDE2D=$(realpath "$SIDE2D")
export SIDE2D
scratch=$(mktemp -d)
trap 'rm -rf -- "$scratch"' EXIT
export HOME="$scratch" XDG_RUNTIME_DIR="$scratch/run" XDG_CONFIG_HOME="$scratch/config"
export XDG_CACHE_HOME="$scratch/cache" PYTHONDONTWRITEBYTECODE=1
mkdir -m 700 "$XDG_RUNTIME_DIR" "$XDG_CONFIG_HOME" "$XDG_CACHE_HOME"

export XDG_STATE_HOME="$scratch/state" XDG_DATA_HOME="$scratch/data"
# Older main branches lack the capture helper during a rolling upgrade.
if [[ -f side2d/tests/capture_v2_fixture.py ]]; then
  export SIDE2_FIXTURES="$scratch"
  python3 side2d/tests/capture_v2_fixture.py "$SIDE2D" --out "$scratch/wide-glyph.s2f2"
else
  unset SIDE2_FIXTURES
fi
python3 side2d/tests/ws_v2_test.py "$SIDE2D"
# These tests depend on the matching daemon checkout. Keep the original
# C++ compatibility run usable when checking out a pre-port revision.
if [[ -f side2d/rust/Cargo.toml ]]; then
  python3 side2d/tests/ws_tls_test.py "$SIDE2D"
  python3 side2d/tests/mcp_server.py "$SIDE2D"
  "${CXX:-c++}" -std=c++17 side2d/tests/agent_pty_fixture.cpp -o "$scratch/inert"
  python3 side2d/tests/agent_ws_test.py "$SIDE2D" "$scratch/inert"
fi
make -C cl-side2 test
make -C glish build-shim
(cd cadrlet && python3 tests/side2-integration.py)
make -C generix SIDE2_REQUIRE_NATIVE=1 test-side2
