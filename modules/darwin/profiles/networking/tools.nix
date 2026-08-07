# SPDX-FileCopyrightText: 2024 Connor Feeley
#
# SPDX-License-Identifier: BSD-3-Clause

{ ... }:
{
  flake.modules.darwin."profiles/networking/tools" = { pkgs, ... }: {
    environment.systemPackages = [ pkgs.wakeonlan ];
  };
}
