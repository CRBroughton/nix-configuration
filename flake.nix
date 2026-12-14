{
  description = "NixOS configuration for laptop, gaming PC, and home server";

  inputs = {
    # Vex modules on this config (hosts/<name>/vex.json, edited with the vex CLI)
    vex = {
      url = "github:CRBroughton/Vex/feat/fleet-platform";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    nixpkgs.url = "github:nixos/nixpkgs/nixos-26.05";

    home-manager = {
      url = "github:nix-community/home-manager/release-26.05";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    import-tree.url = "github:vic/import-tree";

    disko = {
      url = "github:nix-community/disko";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    # CachyOS kernel and optimizations
    chaotic.url = "github:chaotic-cx/nyx/nyxpkgs-unstable";

    # VSCode extensions from marketplace
    nix-vscode-extensions.url = "github:nix-community/nix-vscode-extensions";

    # Declarative flatpak
    nix-flatpak.url = "github:gmodena/nix-flatpak";

    # Zen Browser Flatpak Configuration
    zen-flatpak-config = {
      url = "github:crbroughton/nix-flakes?dir=zen-flatpak-config";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    # Firefox addons for Zen Browser extensions
    firefox-addons = {
      url = "gitlab:rycee/nur-expressions?dir=pkgs/firefox-addons";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    # Podman user socket/service for rootless containers
    podman-flake = {
      url = "github:CRBroughton/nix-flakes?dir=podman-flake";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    # Claude Desktop (Debian-based wrapper for NixOS)
    claude-desktop = {
      url = "github:aaddrick/claude-desktop-debian/a4fa9c8b24b42ebcee56b995bd57a93b69dc8de5";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    # Dev tooling (nixfmt, statix, deadnix, etc.)
    nix-format = {
      url = "github:crbroughton/nix-flakes?dir=nix-format";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    # Shared home-manager modules (helix, zellij, etc.)
    nix-modules = {
      url = "github:crbroughton/nix-modules";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    # Secrets management
    agenix = {
      url = "github:ryantm/agenix";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    # jjui fork with conventional commits support
    jjui = {
      url = "github:CRBroughton/jjui/implement-conventional-commits-support";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    # Trove — self-hosted save-file sync for Anbernic handhelds
    trove = {
      url = "git+ssh://git@github.com/CRBroughton/trove?ref=master";
      inputs.nixpkgs.follows = "nixpkgs";
    };
  };

  outputs =
    { self, import-tree, ... }@inputs:
    let
      myLib = import ./lib { inherit inputs; };

      # Auto-imports all .nix files in ./modules as NixOS modules
      modules = import-tree ./modules;

      stateVersion = "26.05";
    in
    {
      nixosConfigurations = {
        laptop = myLib.mkHost {
          hostname = "laptop";
          users = [ "craig" ];
          inherit stateVersion;
          extraModules = [
            modules
            inputs.trove.nixosModules.default
          ];
        };

        gaming-pc = myLib.mkHost {
          hostname = "gaming-pc";
          users = [ "craig" ];
          inherit stateVersion;
          extraModules = [ modules ];
        };

        brighton-pc = myLib.mkHost {
          hostname = "brighton-pc";
          users = [ "craig" ];
          inherit stateVersion;
          extraModules = [ modules ];
        };

        mum-pc = myLib.mkHost {
          hostname = "mum-pc";
          users = [ "mum" ];
          inherit stateVersion;
          extraModules = [ modules ];
        };

        mums-laptop = myLib.mkHost {
          hostname = "mums-laptop";
          users = [ "mum" ];
          inherit stateVersion;
          extraModules = [ modules ];
        };

        moons-pc = myLib.mkHost {
          hostname = "moons-pc";
          users = [ "moon" ];
          inherit stateVersion;
          extraModules = [ modules ];
        };

        nixos-server = myLib.mkHost {
          hostname = "nixos-server";
          users = [ "craig" ];
          inherit stateVersion;
          extraModules = [
            modules
            inputs.trove.nixosModules.default
          ];
        };

        pi-monitor = myLib.mkPi {
          hostname = "pi-monitor";
          user = "craig";
          inherit stateVersion;
          extraModules = [ ];
        };
      };
      images.pi-monitor = self.nixosConfigurations.pi-monitor.config.system.build.sdImage;

      inherit (inputs.nix-format) devShells;
      inherit (inputs.nix-format) apps;
    };
}
