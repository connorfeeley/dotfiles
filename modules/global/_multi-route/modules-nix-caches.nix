# SPDX-FileCopyrightText: 2024 Connor Feeley
#
# SPDX-License-Identifier: BSD-3-Clause

{ config, lib, pkgs, ... }:
let
  cfg = config.nix.caches;
in
{
  options.nix.caches = {
    enable = lib.mkEnableOption "Use personal caches as Nix substituters.";
    attic.enable = lib.mkEnableOption "Use personal private Attic cache as Nix substituter.";
    attic.upload.enable = lib.mkEnableOption "Set post-build-hook to automatically upload to Attic cache.";
    attic.upload.target = lib.mkOption {
      type = lib.types.str;
      default = "workstation:cfeeley";
      description = "Attic push target (server:cache) used by the post-build-hook.";
    };
    cachix.enable = lib.mkEnableOption "Use personal public Cachix cache as Nix substituter." // { default = true; };
  };

  config = lib.mkIf cfg.enable {
    # Client tools
    environment.systemPackages =
      lib.optionals cfg.attic.enable [ pkgs.attic-client ] ++
      lib.optionals cfg.cachix.enable [ pkgs.cachix ];

    # Use personal caches
    nix.settings = {
      extra-substituters =
        lib.optionals cfg.attic.enable [ "https://workstation.elephant-vibes.ts.net/cfeeley" ] ++
        lib.optionals cfg.cachix.enable [ "https://cfeeley.cachix.org" ];
      extra-trusted-public-keys =
        lib.optionals cfg.attic.enable [ "cfeeley:42CV0l4NnVzAhk7xGYuLUgvKY6fjwfQplH77eH+PBmI=" ] ++
        lib.optionals cfg.cachix.enable [ "cfeeley.cachix.org-1:b+RrHsy/4WWys2o6T4YyF66OhdiZUF/R/N46JcS0HJU=" ];
    };
  };
}
