# Uses the prebuilt npm bundle. Source builds need a full Chromium DevTools checkout.
{
  lib,
  stdenvNoCC,
  fetchurl,
  jq,
  makeBinaryWrapper,
  nodejs,
}:

let
  manifest = lib.importJSON ./manifest.json;
in

stdenvNoCC.mkDerivation (finalAttrs: {
  pname = "chrome-devtools-mcp";
  inherit (manifest) version;

  src = fetchurl {
    url = "https://registry.npmjs.org/chrome-devtools-mcp/-/chrome-devtools-mcp-${finalAttrs.version}.tgz";
    inherit (manifest) hash;
  };

  dontBuild = true;
  strictDeps = true;

  nativeBuildInputs = [
    jq
    makeBinaryWrapper
  ];

  installPhase = ''
    runHook preInstall

    root=$out/lib/chrome-devtools-mcp
    mkdir -p "$root"
    cp -r . "$root"

    entrypoint=$(jq -er '.bin["chrome-devtools-mcp"]' package.json)
    test -f "$root/$entrypoint"
    makeWrapper ${lib.getExe nodejs} $out/bin/chrome-devtools-mcp \
      --add-flags "$root/$entrypoint"

    runHook postInstall
  '';

  passthru.updateScript = ./update.sh;

  meta = {
    description = "Chrome DevTools MCP server for AI coding assistants";
    homepage = "https://github.com/ChromeDevTools/chrome-devtools-mcp";
    changelog = "https://github.com/ChromeDevTools/chrome-devtools-mcp/blob/main/CHANGELOG.md";
    license = lib.licenses.asl20;
    mainProgram = "chrome-devtools-mcp";
  };
})
