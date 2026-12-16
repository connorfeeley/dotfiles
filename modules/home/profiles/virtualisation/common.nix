# SPDX-FileCopyrightText: 2023 Connor Feeley
#
# SPDX-License-Identifier: BSD-3-Clause


{ ... }:
{
  flake.modules.homeManager."profiles/virtualisation/common" = { lib, pkgs, ... }:

{
  home.packages = with pkgs;
    (lib.optionals pkgs.stdenv.hostPlatform.isLinux [ distrobox ]) ++
    [ arion ];
}
  ;
}
