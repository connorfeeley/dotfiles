# SPDX-FileCopyrightText: 2023 Connor Feeley
#
# SPDX-License-Identifier: BSD-3-Clause


{ ... }:
{
  flake.modules.homeManager."profiles/desktop/gui" = { pkgs, lib, ... }: {
  home.packages = [ ] ++ lib.optionals pkgs.stdenv.hostPlatform.isLinux [
    pkgs.dbeaver-bin # <- GUI database manager
    pkgs.element-desktop # <- Matrix client
  ];
}
  ;
}
