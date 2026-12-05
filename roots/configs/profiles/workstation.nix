# The tools I work with, for a user on any machine.
{
  platform,
  root,
  define,
  ...
}:

let
  inherit (platform.programs) enable package;
  inherit (root) programs;
in

{
  unit = define.group {
    includes = [
      (map enable [
        "fzf"
        "jq"
        "nh"
        "ripgrep"
        "zoxide"
      ])

      (map package [
        "binutils"
        "dive"
        "dix"
        "doggo"
        "duf"
        "hexyl"
        "lsof"
        "miniserve"
        "nix-output-monitor"
        "onefetch"
        "python3"
        "rage"
        "termshark"
        "tokei"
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
      programs.unlock.unit
      programs.viu.unit
      programs.wezterm.unit
      root.services.ssh-agent.unit
    ];
  };
}
