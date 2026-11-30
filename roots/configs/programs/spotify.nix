{
  nixpkgs,
  platform,
  define,
  ...
}:

{
  unit = define.unit {
    provides = [
      (platform.programs.lib.package "spotify")

      # To be replaced with a libre alternative.
      (nixpkgs.config.allow-unfree-packages "spotify")
    ];
  };
}
