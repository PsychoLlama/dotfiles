# Scaffolds for other projects: `nix flake init -t dotfiles#rust`.
{ flake, define, ... }:

{
  unit = define.unit {
    provides = [
      (flake.template {
        project = {
          description = "Flake environment with no assumptions";
          path = ./_templates/project;
        };

        typescript = {
          description = "Flake environment for building TypeScript projects";
          path = ./_templates/typescript;
        };

        rust = {
          description = "Flake environment for building Rust projects";
          path = ./_templates/rust;
        };

        nvim = {
          description = "Flake environment for building Neovim plugins";
          path = ./_templates/nvim;
        };
      })
    ];
  };
}
