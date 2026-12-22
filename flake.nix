{
  inputs = {
    nixpkgs.url = "github:nixos/nixpkgs/nixos-unstable";

    nur.url = "github:nix-community/NUR";
    home-manager = {
      url = "github:nix-community/home-manager/master";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    stylix = {
      url = "github:nix-community/stylix";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    my-home-modules = {
      url = "github:huuff/nix-home-modules";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    paintings = {
      url = "github:huuff/paintings";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    nix-index-database = {
      url = "github:Mic92/nix-index-database";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    sops-nix = {
      url = "github:Mic92/sops-nix";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    disko = {
      url = "github:nix-community/disko/latest";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    elephant.url = "github:abenz1267/elephant";
    walker = {
      url = "github:abenz1267/walker";
      inputs.nixpkgs.follows = "nixpkgs";
      inputs.elephant.follows = "elephant";
    };

    opencode = {
      url = "github:sst/opencode?ref=v1.4.2";
    };

    claude-code = {
      url = "github:sadjow/claude-code-nix";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    playwright-cli-src = {
      url = "github:microsoft/playwright-cli";
      flake = false;
    };

    opendesign-src = {
      url = "tarball+https://github.com/nexu-io/open-design/archive/refs/tags/open-design-v0.27.4.tar.gz";
      flake = false;
    };

    # Node 24.19.0 aborts in better-sqlite3's cleanup hooks; this rev has 24.18.0.
    opendesign-node-nixpkgs.url = "github:NixOS/nixpkgs/624af665418d3c65d544145b4d34ad696439570e";

    # HACK: the hyprland lua config only accepts `hl.dsp.*` dispatches, and waybar 0.15.0
    # (the latest release) still sends hyprlang ones, so workspace clicks fail. Master has the fix.
    waybar = {
      url = "github:Alexays/Waybar";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    good-vibes-only = {
      url = "github:huuff/good-vibes-only";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    agent-skills = {
      url = "github:huuff/nix-agent-skills";
      inputs.nixpkgs.follows = "nixpkgs";
    };
  };

  outputs =
    {
      nixpkgs,
      home-manager,
      my-home-modules,
      nur,
      nix-index-database,
      sops-nix,
      disko,
      paintings,
      stylix,
      walker,
      opencode,
      claude-code,
      playwright-cli-src,
      opendesign-src,
      opendesign-node-nixpkgs,
      waybar,
      good-vibes-only,
      agent-skills,
      ...
    }:
    let
      system = "x86_64-linux";

      pkgs = import nixpkgs { inherit system; };

      mkConfig =
        host: user: extraModules:
        nixpkgs.lib.nixosSystem rec {
          inherit system;

          specialArgs = {
            inherit user nur good-vibes-only;

            # TODO: Maybe it should be in an overlay?
            derivations = {
              opencode = opencode.packages.x86_64-linux.default;
              claude-code = claude-code.packages.x86_64-linux.default;
              nono = pkgs.nono;
              # upstream's nix packaging lags its cava wrap; cava is unused here anyway
              waybar = waybar.packages.${system}.default.override {
                waybar = pkgs.waybar.override { cavaSupport = false; };
              };
              playwright-cli = pkgs.callPackage ./pkgs/playwright-cli.nix {
                src = playwright-cli-src;
              };
              opendesign = import ./pkgs/opendesign {
                inherit pkgs;
                daemonPkgs = opendesign-node-nixpkgs.legacyPackages.${system};
                source = opendesign-src;
              };
            };
          };

          modules = [
            host

            # For using comma (,) TODO: Maybe put it somewhere else?
            # TODO: The official example (https://github.com/nix-community/nix-index-database ) puts nix-index in home-manager
            nix-index-database.nixosModules.nix-index
            {
              programs.nix-index-database.comma.enable = true;
              # XXX: Can't build it without it
              programs.command-not-found.enable = false;
            }

            {
              # Set the registry nixpkgs to the one currently in use
              # This means that when you do `nix run nixpkgs#something` you're running from the same
              # nixpkgs as you've set in the system-wide config
              nix.registry.nixpkgs.flake = nixpkgs;

              # The netrc file can contain credentials for sources from which to download
              # nix derivations
              nix.extraOptions = ''
                netrc-file = /etc/nix/netrc
              '';
            }

            ./nixos/user.nix
            ./nixos/wayland.nix
            ./nixos/keyring.nix
            ./nixos/audio.nix
            ./nixos/java.nix
            ./nixos/llm.nix
            ./nixos/nixconf.nix
            ./nixos/ssh.nix
            ./nixos/virtualization.nix
            ./nixos/scanner.nix
            ./nixos/printing.nix
            ./nixos/vpn.nix

            sops-nix.nixosModules.sops
            ./nixos/secrets.nix

            disko.nixosModules.disko
            stylix.nixosModules.stylix

            ./nixos/android.nix

            {
              # XXX: I have it enabled in home-manager but that seems to not be enough
              # because of an assertion somewhere
              programs.zsh.enable = true;
            }

            home-manager.nixosModules.home-manager
            {
              home-manager.useUserPackages = true;
              home-manager.extraSpecialArgs = specialArgs;
              home-manager.users.${user} =
                { lib, ... }:
                {
                  imports = [
                    ./home/home.nix
                    stylix.homeModules.stylix
                    walker.homeManagerModules.default
                    good-vibes-only.homeManagerModules.nono
                    good-vibes-only.homeManagerModules.playwright-cli
                    good-vibes-only.homeManagerModules.ccstatusline
                    good-vibes-only.homeManagerModules.orca
                    agent-skills.homeManagerModules.default
                    ./modules/open-design.nix
                  ]
                  ++ lib.attrValues my-home-modules.homeManagerModules
                  # TODO: actually I should get only the main module right? not all
                  ++ lib.attrValues sops-nix.homeManagerModules
                  ++ lib.attrValues paintings.homeManagerModules;
                };
            }

            {
              boot.supportedFilesystems = [ "ntfs" ];
            }
          ]
          ++ extraModules;
        };
    in
    {

      nixosConfigurations = {
        evo = mkConfig ./nixos/hosts/evo/configuration.nix "haf" [
          ./nixos/wireless.nix
          ./nixos/bluetooth.nix
          ./nixos/battery.nix
        ];

      };
    };
}
