# SPDX-FileCopyrightText: 2023 Connor Feeley
#
# SPDX-License-Identifier: BSD-3-Clause

{ self, config, inputs, withSystem, ... }:

let
  inherit (config.flake.modules) generic darwin;
  thirdPartyHomeManager = config.flake.modules.darwin."third-party/home-manager";
in
{
  config = {
    flake = {
      darwinConfigurations = {
        MacBook-Pro = withSystem "aarch64-darwin" ({ self', inputs', ... }:
          let
            system = "aarch64-darwin";
          in
          inputs.darwin.lib.darwinSystem {
            specialArgs = {
              inherit self' self inputs' inputs;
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
              # darwin."profiles/postgres"
              # darwin."profiles/virtualization/nixos-vm-host"
              darwin."profiles/networking/tools"

              generic."lib/system"
              generic."profiles/core"
              generic."profiles/secrets"
              generic."modules/hm-shared-modules"
              generic."modules/dotfiles/guardian"
              generic."modules/fup-options"
              generic."modules/nix/caches"

              # Attic
              darwin."modules/attic"
              generic."modules/cache"

              darwin."machines/MacBook-Pro"
              darwin."roles/workstation"
              ({ ... }: {
                nixpkgs.hostPlatform = system;
                nixpkgs.pkgs = self.pkgsets.pkgs' system;
                home-manager.extraSpecialArgs = {
                  inherit self self' inputs';
                  flake-lib = self.flake-lib;
                };
              })
            ];
          });
      };
    };
  };
}
