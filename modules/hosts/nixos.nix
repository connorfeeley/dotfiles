# SPDX-FileCopyrightText: 2023 Connor Feeley
#
# SPDX-License-Identifier: BSD-3-Clause

{ self, config, lib, inputs, flake-parts-lib, moduleWithSystem, withSystem, ... }:

let
  inherit (flake-parts-lib)
    mkPerSystemOption;
  inherit (lib)
    mkOption
    mkPackageOption
    types;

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
            specialArgs = rec {
              inherit self' self inputs' inputs;
              pkgs = self.pkgsets.pkgs' "x86_64-linux";
              primaryUser.authorizedKeys = import ../../secrets/authorized-keys.nix;

              # flake-lib = import ../../lib {
              #   inherit collective;
              #   lib = pkgs.lib;
              # };
            };
            modules = [
              inputs.agenix.nixosModules.age
              thirdPartyHomeManager
              inputs.nur.modules.nixos.default
              inputs.nixos-vscode-server.nixosModules.default
              inputs.nurpkgs.nixosModules.mellanox

              nixos."profiles/core"
              nixos."profiles/xorg"
              nixos."profiles/wine"
              # collective.profiles.nixos.emacs
              # collective.profiles.nixos.pulseaudio
              # collective.profiles.nixos.virtualization.nixos-vm-host
              generic."profiles/core"

              nixosModules.workstation
              ({ ... }: {
                nixpkgs.hostPlatform = system;
                nixpkgs.config.allowUnfree = true;
                home-manager.extraSpecialArgs = rec {
                  inherit self self' inputs';

                  pkgs = self.pkgsets.pkgs' system;

                  flake-lib = self.flake-lib;

                  imports = [
                    self.inputs.nur.modules.homeManager.default
                  ];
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
            specialArgs = rec {
              inherit self' self inputs' inputs;
              pkgs = self.pkgsets.pkgs' "x86_64-linux";
              primaryUser.authorizedKeys = import ../../secrets/authorized-keys.nix;

              # flake-lib = import ../../lib {
              #   inherit collective;
              #   lib = pkgs.lib;
              # };
            };
            modules = [
              generic."modules/dotfiles/guardian"
              thirdPartyHomeManager
              generic."modules/fup-options"
              nixos."profiles/core"
              generic."profiles/core"

              nixos."machines/h8tsner"
              ({ ... }: {
                nixpkgs.hostPlatform = system;
                nixpkgs.config.allowUnfree = true;
                home-manager.extraSpecialArgs = rec {
                  inherit self self' inputs';

                  pkgs = self.pkgsets.pkgs' system;

                  flake-lib = self.flake-lib;

                  imports = [
                    self.inputs.nur.modules.homeManager.default
                  ];
                };
              })
            ];
          });

        proxmox-builder = withSystem "x86_64-linux" (ctx@{ self', inputs', config, ... }:
          let
            system = "x86_64-linux";
          in
          inputs.nixpkgs.lib.nixosSystem {
            specialArgs = rec {
              inherit self' self inputs' inputs;
              pkgs = self.pkgsets.pkgs' "x86_64-linux";
              primaryUser.authorizedKeys = import ../../secrets/authorized-keys.nix;
            };
            modules = [
              generic."modules/dotfiles/guardian"
              generic."modules/nix/caches"
              nixos."modules/cache"
              inputs.agenix.nixosModules.age
              thirdPartyHomeManager
              generic."modules/fup-options"
              nixos."profiles/core"
              generic."profiles/core"
              generic."profiles/networking/tailscale"
              nixos."profiles/builder"
              nixos."modules/substituter"

              nixos."machines/proxmox-builder"
              ({ ... }: {
                nixpkgs.hostPlatform = system;
                nixpkgs.config.allowUnfree = true;
                home-manager.extraSpecialArgs = rec {
                  inherit self self' inputs';

                  pkgs = self.pkgsets.pkgs' system;

                  flake-lib = self.flake-lib;

                  imports = [
                    self.inputs.nur.modules.homeManager.default
                  ];
                };
              })
            ];
          });
      };

      nixosModules.workstation =
        (moduleWithSystem (
          perSystem@{ system, config, inputs, pkgs, lib, self }:
          { ... }:
          {
            nixpkgs.config.allowUnfree = true;
            nixpkgs.config.cudaSupport = true;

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

      nixosModules.media-dl =
        (moduleWithSystem (
          perSystem@{ system, config, inputs, pkgs, lib, self }:
          { ... }:
          {
            nixpkgs.config.allowUnfree = true;
            imports = [
              generic."lib/system"

              generic."profiles/secrets"
              ../nixos/modules/_derivations/media-dl.nix

              ({ config, ... }:
                let inherit (config.lib.dotfiles.secrets) secretsDir secretsGroup;
                in {
                  age.secrets = {
                    openvpn-auth-file = {
                      file = "${secretsDir}/openvpn-auth-file.txt.age";
                      group = secretsGroup;
                    };
                  };
                })
            ];
          }
        ));
    };
    perSystem = { system, collective, ... }:
      {
        _module.args = {
          flake-lib = import ../../lib {
            inherit collective;
            lib = (self.pkgsets.pkgs' system).lib;
          };
        };
      };
  };
}
