{
  nixpkgs,
  platform,
  self,
  define,
  ...
}:

let
  inherit (platform) programs;
in

{
  unit = define.group {
    includes = [
      (programs.package "spotify")
      self.main
    ];
  };

  main = define.component {
    provides = [
      # To be replaced with a libre alternative.
      (nixpkgs.config.allow-unfree-packages "spotify")
    ];
  };
}
