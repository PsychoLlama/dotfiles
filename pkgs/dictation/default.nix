# `dictation`: speech to text from the microphone, offline.
{
  lib,
  fetchzip,
  makeWrapper,
  pipewire,
  python3,
  stdenvNoCC,
}:

let
  manifest = lib.importJSON ./manifest.json;
  inherit (manifest) repo tag;

  # NVIDIA's Parakeet TDT 0.6B v2: English, punctuated and cased. The int8
  # export that sherpa-onnx publishes.
  model = fetchzip {
    url = "https://github.com/${repo}/releases/download/${tag}/${manifest.model}.tar.bz2";
    inherit (manifest) hash;
  };

  libraries =
    ps: with ps; [
      numpy
      sherpa-onnx
    ];

  python = python3.withPackages libraries;
in

stdenvNoCC.mkDerivation {
  name = "dictation";

  src = lib.fileset.toSource {
    root = ./.;

    fileset = lib.fileset.unions [
      ./dictation.py
      ./pyproject.toml
    ];
  };

  nativeBuildInputs = [ makeWrapper ];
  nativeCheckInputs = [ (python3.withPackages (ps: libraries ps ++ [ ps.mypy ])) ];

  dontBuild = true;
  doCheck = true;

  checkPhase = ''
    runHook preCheck
    mypy dictation.py
    runHook postCheck
  '';

  installPhase = ''
    runHook preInstall

    install -D --mode=444 dictation.py $out/libexec/dictation.py

    makeWrapper ${python.interpreter} $out/bin/dictation \
      --add-flags "$out/libexec/dictation.py --model ${model}" \
      --prefix PATH : ${lib.makeBinPath [ pipewire ]}

    runHook postInstall
  '';

  meta.mainProgram = "dictation";
}
