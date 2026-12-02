{
  user,
  platform,
  define,
  ...
}:

let
  inherit (user) home-manager;
in

{
  unit = define.component {
    uses = { inherit (platform.pkgs) unstable; };

    provides = { unstable }: [
      (home-manager.module (
        { lib, pkgs, ... }:

        let
          # The bash bridge runs a bare `bash`. In a dev shell that is stdenv's,
          # which has no `complete` builtin, so the bridge produces nothing.
          withBridgeBash =
            carapace:
            pkgs.symlinkJoin {
              name = "carapace-bridge-bash";
              paths = [ carapace ];
              nativeBuildInputs = [ pkgs.makeWrapper ];
              postBuild = ''
                wrapProgram $out/bin/carapace \
                  --prefix PATH : ${lib.makeBinPath [ pkgs.bashInteractive ]}
              '';
              meta.mainProgram = "carapace";
            };
        in

        {
          programs.carapace = {
            enable = lib.mkDefault true;
            package = lib.mkDefault (withBridgeBash unstable.carapace);
          };

          # Bash completions for commands carapace has no spec for. The bridge's
          # bash sources `/etc/bashrc`, which loads bash-completion.
          home.sessionVariables.CARAPACE_BRIDGES = "bash";
        }
      ))
    ];
  };
}
