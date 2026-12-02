# What every package set allows. Goes beside the hosts in a
# `nixpkgs.instance`, never inside one: hosts on one system share the set.
{
  nixpkgs,
  define,
  ...
}:

{
  unit = define.component {
    provides = [
      # Installed by `programs.claude`. Stated here because the flake offers
      # the package too, with no machine around it.
      (nixpkgs.config { allowUnfreePackages = [ "claude-code-bin" ]; })
    ];
  };
}
