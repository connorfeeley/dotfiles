# SPDX-FileCopyrightText: 2023 Connor Feeley
#
# SPDX-License-Identifier: BSD-3-Clause


{ ... }:
{
  flake.modules.homeManager."modules/development/rust" = { inputs', config, lib, pkgs, ... }:

let
  inherit (lib) mkEnableOption;

  cfg = config.development.rust;
in
{
  options.development.rust = {
    enable = mkEnableOption "Rust development tools";
  };
  config = lib.mkIf cfg.enable {
    home.packages = [
      pkgs.cargo
      pkgs.rust-analyzer
      pkgs.rustfmt
    ] ++ (lib.optionals pkgs.stdenv.hostPlatform.isLinux [
      pkgs.clippy
    ]);
  };
}
  ;
}
