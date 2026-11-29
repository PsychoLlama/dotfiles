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
    inputs:

    let
      inherit (inputs.nixpkgs) lib;

      rhizome = inputs.rhizome.lib;
      nixpkgs = rhizome.load ./roots/nixpkgs { inherit lib; };
      flake = rhizome.load ./roots/flake { inherit lib nixpkgs; };
      units = rhizome.load ./roots/dotfiles {
        inherit
          inputs
          lib
          nixpkgs
          flake
          ;
      };

      # Every output, stated by units.
      project = rhizome.eval { name = "dotfiles"; } [
        (flake.inputs inputs)
        (units.outputs.graph.routes project.routes)

        flake.unit
        units.outputs.machines.unit
        units.outputs.overlays.unit
        units.outputs.templates.unit

        # One tree per machine in `roots/dotfiles/hosts`.
        (lib.mapAttrsToList (_: host: host.unit) units.hosts)

        (map (
          system:
          nixpkgs.instance
            {
              source = inputs.nixpkgs;
              inherit system;
            }
            [
              flake.system
              units.outputs.unit
            ]
        ) (import inputs.systems))
      ];
    in

    project.collect flake.output
    // {
      # Each `rhizome.load` root, for other flakes to build on.
      rhizome.roots = {
        inherit flake nixpkgs;
        dotfiles = units;
      };
    };
}
