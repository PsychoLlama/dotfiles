{
  user,
  platform,
  self,
  define,
  ...
}:

let
  starship = self;
  inherit (platform) programs;
  inherit (user) home-manager;
in

{
  unit = define.group {
    includes = [
      (programs.enable "starship")
      starship.main
    ];
  };

  main = define.component {
    provides = [
      (home-manager.module (
        { lib, ... }:

        {
          programs.starship.settings = {
            "$schema" = "https://starship.rs/config-schema.json";

            add_newline = false;

            format = lib.concatStrings [
              "$directory"
              "$git_branch"
              "$git_state"
              "$git_status"
              "$character"
            ];

            directory = {
              format = "[$path](blue) ";
              truncation_length = 1;
            };

            git_branch = {
              format = "[$branch]($style) ";
              style = "none";
            };

            git_state.format = "\\([$state( $progress_current/$progress_total)]($style)\\) ";

            git_status = {
              format = "([\\($all_status$ahead_behind\\)]($style) )";
              stashed = "";
            };

            character.format = "[$symbol]($style) ";
          };
        }
      ))
    ];
  };
}
