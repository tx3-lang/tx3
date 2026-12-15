#!/usr/bin/env bash
#
# Renders one built-in template with `tx3c codegen --template <name>` and
# compiles the result against the published SDK release the template pins.
#
# Each tx3c release carries its templates together with the SDK version range
# they target, so this job checks that pairing: the SDK release must already
# exist before the templates may target it.
#
# Usage: codegen-compile-check.sh <rust-client|ts-client|python-client|go-client|java-client|swift-client> [path/to/tx3c]
# Needs the matching toolchain on PATH: cargo, node/npm, python3, go, a JDK
# with Maven (mvn), or swift.
set -euo pipefail

template="$1"
tx3c="${2:-tx3c}"
repo_root="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"
fixtures_dir="$repo_root/bin/tx3c/tests/codegen/fixtures"
template_dir="$repo_root/bin/tx3c/templates/$template"
work="$(mktemp -d)"
trap 'rm -rf "$work"' EXIT

# Fixtures that model real protocols. `edge.tii` deliberately collides names
# with SDK types and is covered by the golden tests instead. `hostile.tii`
# holds values that close raw-string literals; a template joins it here once
# it embeds them as escaped data, with a smoke check under
# `<template>-smoke/hostile/` that reads them back. `escapes.tii` carries
# interface values with quotes, backslashes and control characters; the
# Python check asserts the client embeds them verbatim.
fixtures="transfer complex"
case "$template" in
  rust-client | go-client) fixtures="$fixtures hostile" ;;
  python-client) fixtures="$fixtures escapes" ;;
esac

for fixture in $fixtures; do
  gen="$work/$fixture"
  "$tx3c" codegen --tii "$fixtures_dir/$fixture.tii" --template "$template" --output "$gen"
  echo "--- $template/$fixture"

  case "$template" in
    rust-client)
      cargo check --quiet --manifest-path "$gen/Cargo.toml"
      smoke="$repo_root/.github/scripts/rust-client-smoke/$fixture/smoke.rs"
      if [ -f "$smoke" ]; then
        cp "$smoke" "$gen/smoke.rs"
        printf '\n#[cfg(test)]\nmod smoke;\n' >>"$gen/lib.rs"
        TX3_FIXTURE="$fixtures_dir/$fixture.tii" cargo test --quiet --manifest-path "$gen/Cargo.toml"
      fi
      ;;
    ts-client)
      # The TypeScript client emits package.json only in standalone mode, so read
      # the SDK range from the template and build a throwaway consumer.
      range="$(sed -n 's/.*"tx3-sdk": "\(.*\)".*/\1/p' "$template_dir/package.json.hbs")"
      (
        cd "$gen"
        npm init -y >/dev/null
        npm pkg set type=module >/dev/null
        npm install --no-audit --no-fund --silent "tx3-sdk@$range" typescript @types/node
        ./node_modules/.bin/tsc \
          --noEmit --strict --exactOptionalPropertyTypes \
          --target ES2022 --module nodenext --moduleResolution nodenext \
          --skipLibCheck \
          protocol.ts
      )
      ;;
    python-client)
      python3 -m venv "$gen/.venv"
      "$gen/.venv/bin/pip" install --quiet -r "$gen/requirements.txt"
      "$gen/.venv/bin/python" - "$gen/__init__.py" "$fixtures_dir/$fixture.tii" <<'PY'
import importlib.util, json, sys
spec = importlib.util.spec_from_file_location("tx3_generated_protocol", sys.argv[1])
module = importlib.util.module_from_spec(spec)
sys.modules[spec.name] = module
spec.loader.exec_module(module)
assert module.TARGET_TII_VERSION == "v1beta0", module.TARGET_TII_VERSION

# The embedded interface values must equal the TII's.
with open(sys.argv[2], encoding="utf-8") as source:
    tii = json.load(source)
if "environment" in tii:
    assert module.ENVIRONMENT_SCHEMA == tii["environment"]
for name, profile in tii.get("profiles", {}).items():
    embedded = getattr(module, f"_{name.upper()}_PROFILE")
    assert embedded.environment == profile["environment"], name
    assert embedded.parties == profile["parties"], name
PY
      ;;
    go-client)
      (cd "$gen" && go mod tidy && go build ./...)
      smoke="$repo_root/.github/scripts/go-client-smoke/$fixture/smoke_test.go"
      if [ -f "$smoke" ]; then
        cp "$smoke" "$gen/"
        (cd "$gen" && TX3_FIXTURE="$fixtures_dir/$fixture.tii" go test ./...)
      fi
      ;;
    java-client)
      # Compile the generated Maven project, then run a smoke consumer inside
      # it: the rendered files are the only thing in the directory, so the
      # client runs without its source TII.
      mkdir -p "$gen/src/main/java/smoke"
      cp "$repo_root/.github/scripts/java-client-smoke/$fixture/Smoke.java" "$gen/src/main/java/smoke/"
      mvn -B -ntp -q -f "$gen/pom.xml" verify
      mvn -B -ntp -q -f "$gen/pom.xml" \
        dependency:build-classpath -Dmdep.outputFile="$gen/classpath.txt"
      java -cp "$gen/target/classes:$(cat "$gen/classpath.txt")" smoke.Smoke
      ;;
    swift-client)
      swift build --package-path "$gen"
      ;;
    *)
      echo "unknown template: $template" >&2
      exit 1
      ;;
  esac
done

echo "codegen compile check passed for $template"
