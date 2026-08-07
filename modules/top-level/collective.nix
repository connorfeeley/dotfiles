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

    roles = { };

    machines = { };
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
