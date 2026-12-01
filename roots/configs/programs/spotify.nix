{
  nixpkgs,
  platform,
  define,
  ...
}:

let
  inherit (platform) programs;
in

{
  unit = define.component {
    provides = [
      (programs.lib.package "spotify")

      # To be replaced with a libre alternative.
      (nixpkgs.config.allow-unfree-packages "spotify")
    ];
  };
}
