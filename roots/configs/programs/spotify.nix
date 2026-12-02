{
  nixpkgs,
  platform,
  self,
  define,
  ...
}:

let
  spotify = self;
  inherit (platform) programs;
in

{
  unit = define.group {
    includes = [
      (programs.package "spotify")
      spotify.main
    ];
  };

  main = define.component {
    provides = [
      # To be replaced with a libre alternative.
      (nixpkgs.config { allowUnfreePackages = [ "spotify" ]; })
    ];
  };
}
