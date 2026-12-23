{ lib, vimUtils }:

vimUtils.buildVimPlugin {
  pname = "picker.nvim";
  version = "latest";
  src = lib.fileset.toSource {
    root = ./.;
    fileset = lib.fileset.difference ./. (
      lib.fileset.unions [
        (lib.fileset.fileFilter (f: lib.hasSuffix "_spec.lua" f.name) ./.)
        ./lua/picker/tests
      ]
    );
  };
}
