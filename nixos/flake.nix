{
  inputs = {
    nixpkgs.url = "github:nixos/nixpkgs/nixos-26.11";

    home-manager = {
      url = "github:nix-community/home-manager/release-26.11";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    nixgl = {
      url = "github:nix-community/nixGL";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    niri.url = "github:epireyn/niri-flake";

    stylix = {
      url = "github:nix-community/stylix";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    fenix = {
      url = "github:nix-community/fenix";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    sops-nix = {
      url = "github:Mic92/sops-nix";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    secrets-folder = {
      url = "path:./secrets";
      flake = false;
    };

    disko = {
      url = "github:nix-community/disko";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    helium = {
      url = "github:AlvaroParker/helium-nix";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    blender-bin = {
      url = "https://flakehub.com/f/edolstra/blender-bin/*";
      inputs.nixpkgs.follows = "nixpkgs";
    };
  };

  outputs =
    inputs:
    let
      lib = inputs.nixpkgs.lib;
      forAllSystems = lib.genAttrs lib.systems.flakeExposed;
      util = import ./util inputs;
    in
    {
      nixosConfigurations.laptop = util.mk-home-system {
        system = "x86_64-linux";
        nixos-config = ./configurations/laptop/configuration.nix;
        home-config = ./configurations/laptop/home.nix;
        user = "pavel";
      };

      nixosConfigurations.desktop = util.mk-system "x86_64-linux" ./configurations/desktop/configuration.nix;
      homeConfigurations."pavel@desktop" = util.mk-home "x86_64-linux" ./configurations/desktop/home.nix;

      nixosConfigurations.xray = util.mk-system "x86_64-linux" ./configurations/xray/configuration.nix;

      nixosModules.default = { config, ... }: {
        imports = util.gen-modules-in-dir config [ "my-nixos" ] ./nixos-modules;
      };
      home-modules.default = { config, ... }: {
        imports = util.gen-modules-in-dir config [ "my" ] ./home-modules;
      };

      devShells = forAllSystems (
        system:
        let
          pkgs = import inputs.nixpkgs {
            inherit system;
            config.allowUnfree = true;
          };
        in
        {
          default = pkgs.mkShell {
            packages = [ pkgs.just ];
          };
        }
      );
    };
}
