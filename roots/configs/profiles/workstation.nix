# The tools I work with, for a user on any machine.
{
  platform,
  root,
  self,
  define,
  ...
}:

let
  workstation = self;
  inherit (platform.programs) enable package;
  inherit (root) programs;
  inherit (platform) home-manager;
in

{
  main = define.component {
    provides = [
      (home-manager.module (
        { pkgs, ... }:

        {
          home.packages = [
            pkgs.binutils
            pkgs.duf
            pkgs.hexyl
            pkgs.lsof
            pkgs.onefetch
            pkgs.rage
            pkgs.tokei
          ];

          programs = {
            nh.enable = true;
            ripgrep.enable = true;
          };
        }
      ))
    ];
  };

  unit = define.group {
    includes = [
      workstation.main

      (map enable [
        "fzf"
        "jq"
        "zoxide"
      ])

      (map package [
        "dive"
        "dix"
        "doggo"
        "miniserve"
        "nix-output-monitor"
        "python3"
        "termshark"
        "viddy"
        "whois"
      ])

      root.agents.unit
      root.neovim.unit
      programs.bat.unit
      programs.bottom.unit
      programs.carapace.unit
      programs.claude.unit
      programs.delta.unit
      programs.direnv.unit
      programs.fd.unit
      programs.gh.unit
      programs.git.unit
      programs.glow.unit
      programs.nushell.unit
      programs.nushell.swizzle.unit
      programs.starship.unit
      programs.tmux.unit
      programs.viu.unit
      programs.wezterm.unit
      root.services.ssh-agent.unit
    ];
  };
}
