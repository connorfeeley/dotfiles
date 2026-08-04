# SPDX-FileCopyrightText: 2023 Connor Feeley
#
# SPDX-License-Identifier: BSD-3-Clause

{ inputs, ... }:
{
  systems = inputs.nixpkgs.lib.systems.flakeExposed;
  debug = true;
  imports = [
    inputs.flake-parts.flakeModules.easyOverlay
    inputs.devshell.flakeModule
  ];
}
