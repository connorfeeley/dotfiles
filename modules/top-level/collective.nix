# SPDX-FileCopyrightText: 2023 Connor Feeley
#
# SPDX-License-Identifier: BSD-3-Clause

{ inputs, ... }:
{
  config = {
    flake = {
      flake-lib = import ../../lib { lib = inputs.nixpkgs.lib; };

      specialArgs = {
        rosettaPkgs = import inputs.nixpkgs { system = "x86_64-darwin"; };
      };
    };
  };
}
