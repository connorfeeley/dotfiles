# SPDX-FileCopyrightText: 2023 Connor Feeley
#
# SPDX-License-Identifier: BSD-3-Clause

{ self, lib, inputs, flake-parts-lib, moduleWithSystem, withSystem, ... }:
let
  importers = import ../../lib/importers.nix { inherit lib; };

  collective = {
    peers = import ../../ops/metadata/peers.nix;

    modules = { };

    profiles = { };

    roles = {
      home = import ../../home/roles { inherit (self) collective; };
    };

    machines = { };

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
