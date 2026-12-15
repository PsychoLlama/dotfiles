{
  host,
  flake,
  define,
  ...
}:

let
  inherit (host) nixos;
in

{
  unit = define.component {
    uses = { inherit (flake) inputs; };

    provides = { inputs }: [
      (nixos.module (
        { lib, pkgs, ... }:

        {
          nix = {
            package = pkgs.nixVersions.latest;

            registry = {
              dotfiles.flake = inputs.self;
              unstable.flake = inputs.nixpkgs-unstable;
            };

            settings = {
              experimental-features = [
                "nix-command"
                "flakes"
              ];
              allow-import-from-derivation = false; # Evaluation never waits on a build.
              flake-registry = null; # Disable default listings.

              # Defaults to every thread for both, so up to 12 x 12.
              max-jobs = 4;
              cores = 6;

              # Unpacking is CPU and disk work the scheduler cannot throttle.
              max-substitution-jobs = 6;
            };
          };

          # Builds get a slice of their own so the desktop outweighs them.
          # Priorities set on the daemon only rank it against itself.
          systemd = {
            slices.builds.sliceConfig.CPUWeight = 20;
            services.nix-daemon.serviceConfig.Slice = "builds.slice";
          };

          # Pin `<nixpkgs>` and `flake:nixpkgs` to match system packages.
          nixpkgs.flake = {
            source = lib.mkForce inputs.nixpkgs-unstable; # Stable is dumb. Live a little.
            setNixPath = lib.mkForce true;
            setFlakeRegistry = true;
          };
        }
      ))
    ];
  };
}
