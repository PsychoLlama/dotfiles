# Dictation: speech to text from the microphone, offline.
{
  user,
  root,
  define,
  ...
}:

let
  inherit (user) home-manager;
in

{
  unit = define.component {
    uses = { inherit (root.pkgs) custom; };

    provides =
      { custom }:
      [
        (home-manager.module { home.packages = [ custom.dictation ]; })
      ];
  };
}
