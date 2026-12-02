# The flake's `rhizome` output: the roots this flake is written in, and
# each evaluation made of them.
{
  rhizome,
  flake,
  platform,
  configs,
  hosts,
  root,
  self,
  define,
  ...
}:

let
  inherit (self.vars) evaluations;
in

{
  # Every machine and every output.
  vars.evaluations.flake = rhizome.eval { name = "dotfiles"; } [ root.unit ];

  unit = define.component {
    provides = [
      (flake.export.rhizome.roots {
        inherit platform configs hosts;
        flake = root;
      })

      (flake.export.rhizome.evaluations evaluations)
    ];
  };
}
