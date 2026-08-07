# SPDX-FileCopyrightText: 2023 Connor Feeley
#
# SPDX-License-Identifier: BSD-3-Clause


{ ... }:
{
  flake.modules.homeManager."profiles/virtualisation/podman" = { pkgs, ... }:

{
  home.packages = with pkgs; [ podman podman-compose ];
}
  ;
}
