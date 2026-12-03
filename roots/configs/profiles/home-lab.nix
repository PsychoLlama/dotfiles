# Membership in my home lab: its network, its storage, the keys to it, and
# where this machine reports to.
# See: https://github.com/PsychoLlama/home-lab/
{
  flake,
  root,
  define,
  ...
}:

{
  # What the lab tells machines outside it.
  lab = define.derived {
    uses = { inherit (flake) inputs; };

    value =
      { inputs }:
      let
        inherit (inputs.home-lab) rhizome;
      in
      rhizome.evaluations.flake.collect rhizome.roots.nova.client.lab;
  };

  unit = define.group {
    includes = [
      root.services.restic.unit
      root.services.syncthing.unit
      root.services.tailscale.unit
      root.system.home-lab-admin.unit
      root.system.observability.unit
    ];
  };
}
