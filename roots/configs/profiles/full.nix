{
  platform,
  root,
  self,
  define,
  ...
}:

let
  inherit (platform) home-manager nixos;
in

{
  main = define.unit {
    provides = [

      (nixos.module (
        { lib, ... }:

        let
          inherit (lib) mkDefault;
        in

        {
          services = {
            automatic-timezoned.enable = mkDefault true;
            printing.enable = mkDefault true;
          };
        }
      ))

      (home-manager.module (
        { lib, pkgs, ... }:

        let
          inherit (lib) mkDefault;
        in

        {
          # The Linux man pages aren't a program, so there's no `enable` to reach
          # for. They're what makes section 2 and 3 lookups resolve.
          home.packages = [
            pkgs.man-pages

            pkgs.binutils
            pkgs.duf
            pkgs.hexyl
            pkgs.lsof
            pkgs.onefetch
            pkgs.rage
            pkgs.tokei
          ];

          programs = {
            nh.enable = mkDefault true;
            ripgrep.enable = mkDefault true;
          };
        }
      ))
    ];
  };

  unit = define.group {
    includes = [
      self.main
      root.agents.unit
      root.profiles.agent-skills.unit
      root.programs.bat.unit
      root.programs.bottom.unit
      root.programs.carapace.unit
      root.programs.claude-code.unit
      root.programs.codex.unit
      root.programs.delta.unit
      root.programs.dictation.unit
      root.programs.direnv.unit
      (home-manager.lib.package "dive")
      (home-manager.lib.package "dix")
      (home-manager.lib.package "doggo")
      root.neovim.unit
      root.neovim.profiles.full.unit
      root.programs.fd.unit
      (home-manager.lib.program "fzf")
      root.programs.gh.unit
      root.programs.git.unit
      root.programs.glow.unit
      (home-manager.lib.program "jq")
      (home-manager.lib.package "miniserve")
      (home-manager.lib.package "nix-output-monitor")
      root.programs.nushell.unit
      root.programs.nushell.swizzle.unit
      (home-manager.lib.package "python3")
      root.programs.spotify.unit
      root.programs.starship.unit
      root.programs.sway.unit
      (home-manager.lib.package "termshark")
      root.programs.tmux.unit
      root.programs.viu.unit
      (home-manager.lib.package "viddy")
      root.programs.wezterm.unit
      (home-manager.lib.package "whois")
      root.programs.wireshark.unit
      (home-manager.lib.program "zoxide")
      root.services.agenix.unit
      root.services.avahi.unit
      root.services.greetd.unit
      root.services.pipewire.unit
      root.services.podman.unit
      root.services.restic.unit
      root.services.ssh-agent.unit
      root.services.syncthing.unit
      root.services.tailscale.unit
      root.services.zfs.unit
      root.system.fonts.unit
      root.system.observability.unit
      root.system.zram.unit
    ];
  };
}
