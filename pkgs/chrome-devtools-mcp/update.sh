#!/usr/bin/env bash
set -euo pipefail

manifest="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)/manifest.json"

release=$(curl -fsSL https://registry.npmjs.org/chrome-devtools-mcp/latest)

tmp=$(mktemp)
jq -e '{
  version: (.version // error("missing version")),
  hash: (.dist.integrity // error("missing integrity hash")),
}' <<<"$release" > "$tmp"

mv "$tmp" "$manifest"
echo "Updated manifest.json to $(jq -r .version "$manifest")"
