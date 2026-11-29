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

      # Each directory of `roots/`. Later ones build on earlier ones.
      roots = {
        nixpkgs = rhizome.lib.load ./roots/nixpkgs { inherit lib; };

        flake = rhizome.lib.load ./roots/flake {
          inherit lib;
          inherit (roots) nixpkgs;
        };

        dotfiles = rhizome.lib.load ./roots/dotfiles {
          inherit inputs lib;
          inherit (roots) nixpkgs flake;
        };
      };

      inherit (roots) dotfiles;
      hosts = lib.attrValues dotfiles.hosts;

      # Every output, stated by units.
      flake = rhizome.lib.eval { name = "dotfiles"; } [
        (roots.flake.inputs inputs)
        (roots.flake.root roots)
        (dotfiles.outputs.graph.routes flake.routes)

        roots.flake.unit
        dotfiles.outputs.overlays.unit
        dotfiles.outputs.templates.unit

        (map (
          system:
          roots.nixpkgs.instance
            {
              source = nixpkgs;
              inherit system;
            }
            [
              roots.flake.system
              dotfiles.system.package-set.unit
              dotfiles.outputs.unit

              # Machines on one system share its package set.
              (map (host: host.unit) (lib.filter (host: host.values.system == system) hosts))
            ]
        ) (lib.unique (import systems ++ map (host: host.values.system) hosts)))
      ];
    in

    flake.collect roots.flake.output;
}
