{
  description = "NixOS modules supporting my development environments";

  inputs = {
    nixpkgs-unstable.url = "github:NixOS/nixpkgs/nixpkgs-unstable";
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-26.05";
    systems.url = "github:nix-systems/default";

    nixos-hardware = {
      url = "github:nixos/nixos-hardware";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    home-manager = {
      url = "github:nix-community/home-manager/release-26.05";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    alternaut-nvim = {
      url = "github:PsychoLlama/alternaut.nvim";
      inputs = {
        nixpkgs.follows = "nixpkgs-unstable";
        systems.follows = "systems";
      };
    };

    navitron-nvim = {
      url = "github:PsychoLlama/navitron.nvim";
      inputs = {
        nixpkgs.follows = "nixpkgs-unstable";
        systems.follows = "systems";
      };
    };

    deja-view-nvim = {
      url = "github:PsychoLlama/deja-view.nvim";
      inputs = {
        nixpkgs.follows = "nixpkgs-unstable";
        systems.follows = "systems";
      };
    };

    gutenberg-nvim = {
      url = "github:PsychoLlama/gutenberg.nvim";
      inputs = {
        nixpkgs.follows = "nixpkgs-unstable";
        systems.follows = "systems";
      };
    };

    teleport-vim = {
      url = "github:PsychoLlama/teleport.vim";
      inputs = {
        nixpkgs.follows = "nixpkgs-unstable";
        systems.follows = "systems";
      };
    };

    rhizome = {
      url = "github:PsychoLlama/rhizome.nix";
      inputs = {
        nixpkgs.follows = "nixpkgs";
        systems.follows = "systems";
      };
    };

    agenix = {
      url = "github:ryantm/agenix";
      inputs.nixpkgs.follows = "nixpkgs";
    };
  };

  outputs =
    {
      nixpkgs,
      rhizome,
      systems,
      ...
    }@inputs:

    let
      inherit (nixpkgs) lib;

      shipped = { inherit (rhizome.roots) flake nixpkgs; };

      # Each directory of `roots/`. Later ones build on earlier ones, and
      # all of them on the roots rhizome ships.
      roots = {
        platform = rhizome.lib.load { name = "dotfiles/platform"; } ./roots/platform (
          shipped // { inherit inputs lib; }
        );

        configs = rhizome.lib.load { name = "dotfiles/configs"; } ./roots/configs (
          shipped
          // {
            inherit inputs lib;
            inherit (roots) platform;
          }
        );

        hosts = rhizome.lib.load { name = "dotfiles/hosts"; } ./roots/hosts (
          shipped
          // {
            inherit inputs lib;
            inherit (roots) platform configs;
          }
        );

        flake = rhizome.lib.load { name = "dotfiles/flake"; } ./roots/flake (
          shipped
          // {
            inherit lib;
            inherit (roots) platform configs;
          }
        );
      };

      hosts = lib.attrValues roots.hosts;

      # Every output, stated by units.
      flake = rhizome.lib.eval { name = "dotfiles"; } [
        (rhizome.roots.flake.inputs inputs)
        (rhizome.roots.flake.root roots)
        (roots.flake.per-system.graph.routes flake.routes)

        rhizome.roots.flake.unit
        roots.flake.unit

        (map (
          system:
          rhizome.roots.flake.per-system.instance
            {
              source = nixpkgs;
              inherit system;
            }
            [
              roots.configs.system.package-set.unit
              roots.flake.per-system.unit

              # Machines on one system share its package set.
              (map (host: host.unit) (lib.filter (host: host.vars.system == system) hosts))
            ]
        ) (import systems))
      ];
    in

    flake.collect rhizome.roots.flake.output;
}
