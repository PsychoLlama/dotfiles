{
  user,
  platform,
  self,
  define,
  ...
}:

let
  fd = self;
  inherit (platform) programs;
  inherit (user) home-manager;
in

{
  unit = define.group {
    includes = [
      (programs.enable "fd")
      fd.main
    ];
  };

  main = define.component {
    provides = [
      (home-manager.module ({
        # `.git/` isn't covered by any .gitignore (git special-cases it), so
        # `fd --hidden` would otherwise descend the entire internal object tree.
        # The global ignore file keeps it out of every git-visible listing.
        programs.fd.ignores = [ ".git/" ];
        programs.fzf.defaultCommand = "fd --hidden --type f";
      }))
    ];
  };
}
