{
  description = "Flake for my multisystem NixOS configuration";

  inputs = {
    nixpkgs.url = "github:nixos/nixpkgs?ref=nixos-unstable";
    home-manager = {
      url = "github:nix-community/home-manager";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    # hermes' patchelfFixed patch only applies to patchelf 0.19.x, and
    # nixos-unstable went back to 0.15.2. Drop when hermes adapts.
    nixpkgs-hermes.url = "github:nixos/nixpkgs/02c087f3fe673c9e317f206a627cb6b910336dbe";
    hermes-agent = {
      url = "github:NousResearch/hermes-agent";
      inputs.nixpkgs.follows = "nixpkgs-hermes";
      inputs.home-manager.follows = "home-manager";
    };
    nixos-hardware = {
      url = "github:nixos/nixos-hardware/master";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    flake-utils.url = "github:numtide/flake-utils";
    opengym = {
      url = "github:DuarteSantos8/openGym?dir=contrib/nix";
      inputs.nixpkgs.follows = "nixpkgs";
      inputs.flake-utils.follows = "flake-utils";
    };
    nix-index-database = {
      url = "github:nix-community/nix-index-database";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    sops-nix = {
      url = "github:Mic92/sops-nix";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    # neovim-nightly-overlay.url = "github:nix-community/neovim-nightly-overlay";
  };

  outputs =
    inputs@{
      self,
      nixpkgs,
      home-manager,
      ...
    }:
    let
      lib = nixpkgs.lib;

      forAllSystems =
        let
          systems = [
            "x86_64-linux"
            "aarch64-linux"
          ];
        in
        function: pkgs:
        lib.genAttrs systems (
          system:
          let
            syspkgs = import pkgs {
              inherit system;
              config.allowUnfree = true;
            };
          in
          function syspkgs syspkgs.stdenv.hostPlatform.system
        );

      sde = rec {
        flakeRoot = ../.;
        nixosPrefix = "${flakeRoot}/nix";
        scripts = "${flakeRoot}/dotfiles/.local/scripts";
        pkgs = forAllSystems (pkgs: system: import ./pkgs pkgs system) nixpkgs;

        # Private config: the nix/ folder of a local clone of s4izh/sde-private
        # at private/, or null if there is none. Same layout as this folder,
        # entry points modules/sde/nixos/default.nix, home/sergio/home.nix and
        # an optional hosts/<host>/default.nix per host. private/ is gitignored,
        # so it is not in the flake's source and has to be read by absolute
        # path, which needs --impure (the Makefile always passes it); in pure
        # eval (no builtins.currentSystem) it is skipped.
        private =
          let
            dir = "/home/sergio/personal/sde/private/nix";
          in
          if builtins ? currentSystem && builtins.pathExists dir then /. + dir else null;

        # The given paths of the private config that exist, as modules.
        privateModules =
          paths:
          lib.optionals (private != null) (
            lib.filter builtins.pathExists (map (p: private + "/${p}") paths)
          );
      };

      sdeDocs = pkgs:
        let
          eval = lib.evalModules {
            modules = [
              { _module.check = false; }
              self.nixosModules.sde
            ];
          };
          # Strip the nix store path prefix to get a relative path like
          # "nix/modules/sde/nixos/base.nix", then build a GitHub URL.
          repoUrl = "https://github.com/s4izh/sde";
          transformDecl = decl:
            let
              rel = lib.removePrefix "${toString self}/" (toString decl);
              isLocal = rel != toString decl;
            in
            if isLocal then {
              url = "${repoUrl}/blob/main/nix/${rel}";
              name = "nix/${rel}";
            } else {
              url = toString decl;
              name = toString decl;
            };
        in
        pkgs.nixosOptionsDoc {
          options = eval.options.sde;
          transformOptions = opt: opt // {
            declarations = map transformDecl opt.declarations;
          };
        };

    in
    {
      packages = forAllSystems (pkgs: system:
        (import ./pkgs pkgs system) // {
          docs = (sdeDocs pkgs).optionsCommonMark;
          docs-json = (sdeDocs pkgs).optionsJSON;
        }
      ) nixpkgs;
      devShells = forAllSystems (pkgs: system: {
        default = import "${sde.nixosPrefix}/shell.nix" { inherit pkgs; } // {
          nativeBuildInputs = self.packages.${pkgs.stdenv.hostPlatform.system};
        };
      }) nixpkgs;
      overlays = import ./overlays { inherit inputs; };
      # nixosModules = let
      #   moduleDefaults = [
      #     ./modules/nixos
      #     ./modules/sde/nixos
      #   ];

      # nixosModules.default = [ ];
      nixosModules.sde = import ./modules/sde/nixos;

      #   allModules = map (path: import path) moduleDefaults;
      #   in
      #     allModules;

      # nixosModules = import ./modules/sde/nixos;

      homeManagerModules = {
        default = import ./modules/sde/home-manager;
        sde = import ./modules/sde/home-manager;
      };

      nixosConfigurations =
        let
          mkHostConfig =
            { host, arch }:
            {
              name = host;
              value = lib.nixosSystem {
                system = arch;
                specialArgs = {
                  inherit self inputs sde;
                };
                modules = [
                  self.nixosModules.sde
                  inputs.nix-index-database.nixosModules.nix-index
                  inputs.opengym.nixosModules.default
                  inputs.sops-nix.nixosModules.sops
                ]
                ++ sde.privateModules [
                  "modules/sde/nixos"
                  "hosts/${host}"
                ]
                ++ [
                  "${sde.nixosPrefix}/hosts/${host}"
                  {
                    nix.registry.nixpkgs.flake = inputs.nixpkgs; # nix shell to use system flake
                  }
                ];
              };
            };
          hosts = [
            {
              host = "rx";
              arch = "x86_64-linux";
            }
            {
              host = "zen";
              arch = "x86_64-linux";
            }
            {
              host = "dell";
              arch = "x86_64-linux";
            }
            {
              host = "jsc";
              arch = "x86_64-linux";
            }
          ];
          autoMachineConfigs = map mkHostConfig hosts;

          machineConfigs = autoMachineConfigs ++ [ ];
        in
        builtins.listToAttrs machineConfigs;

      hosts = builtins.attrNames self.nixosConfigurations;

      homeManagerConfigurations = {
        sergio = home-manager.lib.homeManagerConfiguration {
          pkgs = import nixpkgs {
            system = "x86_64-linux";
            config.allowUnfree = true;
          };
          # same args the hosts give home-manager through extraSpecialArgs
          extraSpecialArgs = { inherit inputs sde; };
          modules = [
            "${sde.nixosPrefix}/home/sergio/home.nix"
            {
              home = {
                username = "sergio";
                homeDirectory = "/home/sergio";
                stateVersion = "23.11";
              };
            }
          ];
        };
      };
    };
}
