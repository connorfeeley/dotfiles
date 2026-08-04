# SPDX-FileCopyrightText: 2023 Connor Feeley
#
# SPDX-License-Identifier: BSD-3-Clause

{ self, lib, inputs, flake-parts-lib, moduleWithSystem, withSystem, ... }:

let
  importers = import ../../lib/importers.nix { inherit lib; };

  collective = {
    peers = import ../../ops/metadata/peers.nix;

    modules = {
      global = importers.rakeLeaves ../global/_collective/modules;
      nixos = importers.rakeLeaves ../../nixos/modules;
      darwin = importers.rakeLeaves ../../darwin/modules;
    };

    profiles = {
      global = importers.rakeLeaves ../global/_collective/profiles;
      nixos = importers.rakeLeaves ../../nixos/profiles;
      darwin = importers.rakeLeaves ../../darwin/profiles;
    };

    roles = {
      nixos = import ../../nixos/roles { inherit (self) collective; };
      darwin = import ../../darwin/roles { inherit (self) collective; };
      home = import ../../home/roles { inherit (self) collective; };
    };

    machines = {
      nixos = importers.rakeLeaves ../../nixos/machines;
      darwin = importers.rakeLeaves ../../darwin/machines;
    };

    hmArgs = {
      profiles = importers.rakeLeaves ../../home/profiles;
      roles = import ../../home/roles { inherit (self) collective; };
      modules = builtins.attrValues (importers.flattenTree (importers.rakeLeaves ../../home/modules));
    };
  };
in
{
  config = {
    flake = {
      inherit collective;

      flake-lib = import ../../lib { inherit collective; lib = inputs.nixpkgs.lib; };

      specialArgs = {
        rosettaPkgs = import inputs.nixpkgs { system = "x86_64-darwin"; };
      };
    };
  };
}
