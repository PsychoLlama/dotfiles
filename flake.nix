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

      # Each directory of `roots/`. Later ones build on earlier ones.
      roots = {
        nixpkgs = rhizome.load ./roots/nixpkgs { inherit lib; };

        flake = rhizome.load ./roots/flake {
          inherit lib;
          inherit (roots) nixpkgs;
        };

        dotfiles = rhizome.load ./roots/dotfiles {
          inherit inputs lib;
          inherit (roots) nixpkgs flake;
        };
      };

      inherit (roots.dotfiles) hosts outputs;

      # Every output, stated by units.
      flake = rhizome.eval { name = "dotfiles"; } [
        (roots.flake.inputs inputs)
        (outputs.graph.routes flake.routes)

        roots.flake.unit
        outputs.machines.unit
        outputs.overlays.unit
        outputs.templates.unit

        # One tree per machine in `roots/dotfiles/hosts`.
        (lib.mapAttrsToList (_: host: host.unit) hosts)

        (map (
          system:
          roots.nixpkgs.instance
            {
              source = inputs.nixpkgs;
              inherit system;
            }
            [
              roots.flake.system
              outputs.unit
            ]
        ) (import inputs.systems))
      ];
    in

    flake.collect roots.flake.output
    // {
      # For other flakes to build on.
      rhizome = { inherit roots; };
    };
}
