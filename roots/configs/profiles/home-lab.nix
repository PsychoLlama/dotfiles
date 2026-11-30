# Membership in my home lab: its network, its storage, and the keys to it.
# See: https://github.com/PsychoLlama/home-lab/
{ root, define, ... }:

{
  unit = define.group {
    includes = [
      root.services.restic.unit
      root.services.syncthing.unit
      root.services.tailscale.unit
      root.system.home-lab-admin.unit
    ];
  };
}
