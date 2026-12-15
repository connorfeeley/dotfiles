# SPDX-FileCopyrightText: 2023 Connor Feeley
#
# SPDX-License-Identifier: BSD-3-Clause

{ self, config, inputs, moduleWithSystem, withSystem, ... }:

let
  inherit (config.flake.modules) generic nixos;
  thirdPartyHomeManager = config.flake.modules.nixos."third-party/home-manager";
in
{
  config = {
    flake = rec {
      nixosConfigurations = {
        workstation = withSystem "x86_64-linux" (ctx@{ self', inputs', config, ... }:
          let
            system = "x86_64-linux";
          in
          inputs.nixpkgs.lib.nixosSystem {
            # system is not needed with freshly generated hardware-configuration.nix
            # system = "x86_64-linux";  # or set nixpkgs.hostPlatform in a module.
            specialArgs = {
              inherit self' self inputs' inputs;
              primaryUser.authorizedKeys = import ../../secrets/authorized-keys.nix;
            };
            modules = [
              inputs.agenix.nixosModules.age
              thirdPartyHomeManager
              (import "${inputs.nixos-vscode-server}/modules/vscode-server")
              inputs.nurpkgs.nixosModules.mellanox

              nixos."profiles/core"
              nixos."profiles/xorg"
              nixos."profiles/wine"
              # collective.profiles.nixos.emacs
              # collective.profiles.nixos.pulseaudio
              # collective.profiles.nixos.virtualization.nixos-vm-host
              generic."profiles/core"
              generic."modules/hm-shared-modules"

              nixosModules.workstation
              ({ ... }: {
                nixpkgs.hostPlatform = system;
                nixpkgs.overlays = self.pkgsets.overlays;
                nixpkgs.config = self.pkgsets.config;
                home-manager.extraSpecialArgs = {
                  inherit self self' inputs';
                  flake-lib = self.flake-lib;
                };
              })
            ]
            ++ [ nixos."roles/graphical" ]
            ++ [ nixos."roles/server" ]
            ++ [ nixos."roles/tangible" ]
            ++ [ nixos."roles/virt" ]
            ++ [ nixos."roles/fpgadev" ]
            ++ [
              # "profiles/core" already imported above; a deferredModule loses
              # the raw-path key-based dedup a second reference relied on.
              nixos."profiles/hardware/amd"
              nixos."profiles/nvidia"
              nixos."profiles/virtualisation/vm-variant"
              nixos."profiles/hidpi"
              nixos."profiles/smart"

              nixos."profiles/builder"
              # binary-cache

              nixos."profiles/mail"

              nixos."profiles/workstations/flatpak"
              nixos."profiles/games"

              # "profiles/desktop/common" already imported via "roles/graphical"
              # above; see the "profiles/core" note.
              nixos."profiles/desktop/input-leap"
              nixos."profiles/sunshine"
              # "profiles/xorg" already imported above; see the "profiles/core" note.
              # nixos."profiles/hm-xmonad"
              nixos."profiles/kde"
              # nixos."profiles/xfce"
              # nixos."profiles/pantheon"

              nixos."profiles/grafana"

              # nixos."profiles/virtualisation/arion"

              # nixos."profiles/hardware/machine-check-exception"

              nixos."profiles/login/sddm"
              # nixos."profiles/login/gdm"
              # nixos."profiles/gnome-desktop"
            ];
          });

        h8tsner = withSystem "x86_64-linux" (ctx@{ self', inputs', config, ... }:
          let
            system = "x86_64-linux";
          in
          inputs.nixpkgs.lib.nixosSystem {
            # system is not needed with freshly generated hardware-configuration.nix
            # system = "x86_64-linux";  # or set nixpkgs.hostPlatform in a module.
            specialArgs = {
              inherit self' self inputs' inputs;
              primaryUser.authorizedKeys = import ../../secrets/authorized-keys.nix;
            };
            modules = [
              generic."modules/dotfiles/guardian"
              thirdPartyHomeManager
              generic."modules/hm-shared-modules"
              generic."modules/fup-options"
              nixos."profiles/core"
              generic."profiles/core"
              generic."profiles/secrets"

              nixos."machines/h8tsner"
              ({ ... }: {
                nixpkgs.hostPlatform = system;
                nixpkgs.overlays = self.pkgsets.overlays;
                nixpkgs.config = self.pkgsets.config;
                home-manager.extraSpecialArgs = {
                  inherit self self' inputs';
                  flake-lib = self.flake-lib;
                };
              })
            ];
          });

        proxmox-builder = withSystem "x86_64-linux" (ctx@{ self', inputs', config, ... }:
          let
            system = "x86_64-linux";
          in
          inputs.nixpkgs.lib.nixosSystem {
            specialArgs = {
              inherit self' self inputs' inputs;
              primaryUser.authorizedKeys = import ../../secrets/authorized-keys.nix;
            };
            modules = [
              generic."modules/dotfiles/guardian"
              generic."modules/nix/caches"
              nixos."modules/cache"
              inputs.agenix.nixosModules.age
              thirdPartyHomeManager
              generic."modules/hm-shared-modules"
              generic."modules/fup-options"
              nixos."profiles/core"
              generic."profiles/core"
              generic."profiles/secrets"
              generic."profiles/networking/tailscale"
              nixos."profiles/builder"
              nixos."modules/substituter"

              nixos."machines/proxmox-builder"
              ({ ... }: {
                nixpkgs.hostPlatform = system;
                nixpkgs.overlays = self.pkgsets.overlays;
                nixpkgs.config = self.pkgsets.config;
                home-manager.extraSpecialArgs = {
                  inherit self self' inputs';
                  flake-lib = self.flake-lib;
                };
              })
            ];
          });
      };

      nixosModules.workstation =
        (moduleWithSystem (
          _perSystem:
          { ... }:
          {
            imports = [
              generic."lib/system"

              generic."profiles/core"
              generic."profiles/secrets"
              generic."modules/dotfiles/guardian"
              generic."modules/nix/caches"

              nixos."machines/workstation"

              generic."modules/nixos-vm"
              generic."modules/fup-options"

              nixos."modules/remote-unlock"
              nixos."modules/input-leap"
              nixos."modules/substituter"
              nixos."modules/audio"
              nixos."modules/cache"
            ];
          }
        ));

    };
    perSystem = { system, ... }:
      {
        _module.args = {
          flake-lib = import ../../lib {
            lib = (self.pkgsets.pkgs' system).lib;
          };
        };
      };
  };
}
