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
      inherit (inputs) self;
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

      # One tree per machine in `roots/dotfiles/hosts`.
      hosts = lib.mapAttrs (
        _: host:
        rhizome.eval { name = "dotfiles"; } [
          units.outputs.overlays.unit
          host.unit
        ]
      ) units.hosts;

      # What the graph prints for a box or an edge: the name without what is
      # the same everywhere. `platform.host.instance[nas-001]` is
      # `host[nas-001]`, and `services.ntfy.unit` is `services.ntfy`. What is
      # loaded from another root leads with its name: `nixpkgs.set`.
      display =
        { address, label }:
        let
          root = baseNameOf (toString address.namespace);

          parts =
            lib.optional (
              !lib.elem root [
                ""
                "dotfiles"
              ]
            ) root
            ++ lib.remove "platform" address.path
            ++ lib.optional (
              !lib.elem address.name [
                "unit"
                "instance"
              ]
            ) address.name;

          name = lib.concatStringsSep "." parts;
        in
        if label == null then name else "${name}[${label}]";

      # Everything but the machines.
      project = rhizome.eval { name = "dotfiles"; } [
        (flake.inputs inputs)
        flake.unit
        units.outputs.overlays.unit
        units.outputs.templates.unit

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

      nixosConfigurations = lib.mapAttrs (
        _: host:
        lib.nixosSystem {
          modules = lib.concatMap (machine: machine.modules) (host.collect units.platform.nixos.machine);
        }
      ) hosts;

      # Who writes what to whom, as Graphviz. See `just graph`.
      graphs = lib.mapAttrs (_: host: rhizome.render.dot { inherit display; } host.routes) hosts;
    };
}
