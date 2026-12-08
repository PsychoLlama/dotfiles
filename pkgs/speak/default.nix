# `speak`: text to speech through the speakers, offline.
{
  lib,
  fetchzip,
  makeWrapper,
  pipewire,
  python3,
  stdenvNoCC,

  # One of Kokoro's voices by name, such as `bm_lewis`. Null leaves the
  # program's own default.
  voice ? null,
}:

let
  manifest = lib.importJSON ./manifest.json;
  inherit (manifest) repo tag;

  # Kokoro v1.0, 82M parameters. At full precision: the int8 export is a
  # third the size and four times slower on a CPU.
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

  flags = [
    "--model ${model}"
  ]
  ++ lib.optional (voice != null) "--voice ${voice}";
in

stdenvNoCC.mkDerivation {
  name = "speak";

  src = lib.fileset.toSource {
    root = ./.;

    fileset = lib.fileset.unions [
      ./speak.py
      ./pyproject.toml
    ];
  };

  nativeBuildInputs = [ makeWrapper ];
  nativeCheckInputs = [ (python3.withPackages (ps: libraries ps ++ [ ps.mypy ])) ];

  dontBuild = true;
  doCheck = true;

  checkPhase = ''
    runHook preCheck
    mypy speak.py
    runHook postCheck
  '';

  installPhase = ''
    runHook preInstall

    install -D --mode=444 speak.py $out/libexec/speak.py

    makeWrapper ${python.interpreter} $out/bin/speak \
      --add-flags "$out/libexec/speak.py ${toString flags}" \
      --prefix PATH : ${lib.makeBinPath [ pipewire ]}

    runHook postInstall
  '';

  meta.mainProgram = "speak";
}
