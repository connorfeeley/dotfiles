# SPDX-FileCopyrightText: 2023 Connor Feeley
#
# SPDX-License-Identifier: MIT


{ ... }:
{
  flake.modules.homeManager."profiles/jetbrains" = { config, lib, pkgs, ... }: {
  home.packages =
    lib.mkIf (with pkgs.stdenv.hostPlatform; (isLinux && isx86_64) || (isDarwin))
      (with pkgs.jetbrains; [
        clion
        datagrip
        # FIXME(2023-02-27): broken - download missing
        # gateway
        goland
        idea-ultimate
        pycharm-professional
        webstorm
      ]);
}
  ;
}
