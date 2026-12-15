# SPDX-FileCopyrightText: 2023 Connor Feeley
#
# SPDX-License-Identifier: BSD-3-Clause

{ inputs, ... }:
{
  systems = [
    "aarch64-darwin"
    "x86_64-linux"
    "aarch64-linux"
  ];
  imports = [
    inputs.flake-parts.flakeModules.easyOverlay
    inputs.devshell.flakeModule
  ];
}
