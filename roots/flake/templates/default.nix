# Scaffolds for other projects: `nix flake init -t dotfiles#rust`.
{ flake, define, ... }:

{
  unit = define.component {
    provides = [
      (flake.export.templates {
        project = {
          description = "Flake environment with no assumptions";
          path = ./_project;
        };

        typescript = {
          description = "Flake environment for building TypeScript projects";
          path = ./_typescript;
        };

        rust = {
          description = "Flake environment for building Rust projects";
          path = ./_rust;
        };

        nvim = {
          description = "Flake environment for building Neovim plugins";
          path = ./_nvim;
        };
      })
    ];
  };
}
