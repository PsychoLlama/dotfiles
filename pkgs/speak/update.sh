#!/usr/bin/env bash
set -euo pipefail

manifest="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)/manifest.json"
repo=$(jq -r .repo "$manifest")
tag=$(jq -r .tag "$manifest")
model=$(jq -r .model "$manifest")

# Models are assets of one long-lived release, replaced in place. There is no
# version to follow, only the hash of what is there now.
url="https://github.com/$repo/releases/download/$tag/$model.tar.bz2"
hash=$(nix store prefetch-file --unpack --json "$url" | jq -er .hash)

tmp=$(mktemp)
jq --arg hash "$hash" '.hash = $hash' "$manifest" > "$tmp"

mv "$tmp" "$manifest"
echo "Updated manifest.json to $hash"
