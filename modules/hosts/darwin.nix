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

  inherit (config.flake.modules) generic darwin;
  thirdPartyHomeManager = config.flake.modules.darwin."third-party/home-manager";
in
{
  config = {
    flake = rec {
      darwinConfigurations = {
        MacBook-Pro = withSystem "aarch64-darwin" (ctx@{ self', inputs', config, ... }:
          let
            system = "aarch64-darwin";
          in
          inputs.darwin.lib.darwinSystem {
            # system is not needed with freshly generated hardware-configuration.nix
            # system = "x86_64-linux";  # or set nixpkgs.hostPlatform in a module.
            specialArgs = rec {
              inherit self' self inputs' inputs;
              pkgs = self.pkgsets.pkgs' "aarch64-darwin";

              # flake-lib = import ../../lib {
              #   inherit collective;
              #   lib = pkgs.lib;
              # };
            };
            modules = [
              inputs.agenix.nixosModules.age # `nixosModules` is correct, even for darwin
              thirdPartyHomeManager

              darwin."modules/amphetamine"
              darwin."modules/tailscale"
              darwin."modules/input-leap"
              darwin."modules/hammerspoon"

              darwin."profiles/core"
              # darwin."profiles/emacs"
              darwin."profiles/pulseaudio"
              darwin."profiles/postgres"
              darwin."profiles/virtualization/nixos-vm-host"
              darwin."profiles/networking/tools"
              generic."profiles/core"

              nixosModules.MacBook-Pro
              ({ ... }: {
                nixpkgs.hostPlatform = system;
                nixpkgs.config.allowUnfree = true;
                home-manager.extraSpecialArgs = rec {
                  inherit self self' inputs';

                  pkgs = self.pkgsets.pkgs' system;

                  flake-lib = self.flake-lib;

                  imports = [
                    # self.inputs.nur.modules.homeManager.default
                  ];
                };
              })
            ] ++ [ darwin."roles/workstation" ];
          });
      };

      nixosModules.MacBook-Pro =
        (moduleWithSystem (
          perSystem@{ system, config, inputs, pkgs, lib, self }:
          { ... }:
          {
            nixpkgs.config.allowUnfree = true;
            imports = [
              generic."lib/system"

              generic."profiles/core"
              generic."profiles/secrets"

              generic."modules/nix-config-defaults"
              generic."modules/dotfiles/guardian"
              generic."modules/fup-options"
              generic."modules/nix/caches"

              # Attic
              darwin."modules/attic"
              generic."modules/cache"

              darwin."machines/MacBook-Pro"
            ];
          }
        ));
    };
  };
}
