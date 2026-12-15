# SPDX-FileCopyrightText: 2023 Connor Feeley
#
# SPDX-License-Identifier: BSD-3-Clause


{ config, ... }:
let
  inherit (config.flake.modules) generic;
in
{
  flake.modules.nixos."modules/cache" = { inputs, config, lib, pkgs, ... }:

# TODO: https://github.com/zhaofengli/attic/issues/114
let
  inherit (config.lib.dotfiles.secrets) secretsDir;

  cfg = config.services.cache;
  uploadCfg = config.nix.caches.attic.upload;

  attic-config-toml = {
    file = "${secretsDir}/attic-config.toml.age";
    owner = "cfeeley";
    group = "nixbld";
  };
in
{
  imports = [
    # Upstream attic module
    inputs.attic.nixosModules.atticd

    # Flake-local global module (sets services.cache options)
    generic."modules/cache"

    # Cross-platform nix.caches options (substituters + upload toggle)
    generic."modules/nix/caches"

    # Queued build hook
    inputs.queued-build-hook.nixosModules.queued-build-hook
  ];

  # nixpkgs >= 24.11 ships its own atticd module that collides with the
  # upstream one above. Suppress the bundled module; the upstream module is
  # the one the rest of this file targets.
  disabledModules = [ "services/networking/atticd.nix" ];

  options.services.cache = {
    enablePostgres = lib.mkEnableOption "Use PostgreSQL as the atticd metadata database";
  };

  config = lib.mkMerge [
    (lib.mkIf cfg.enable {
      environment.systemPackages = [ pkgs.attic ];
      services.postgresql = lib.mkIf cfg.enablePostgres {
        # Configure a PostgreSQL database for attic
        enable = true;
        ensureDatabases = [ "attic" ];
        ensureUsers = [{
          name = "attic";
          ensureDBOwnership = true;
        }];
      };
    })

    # Push built paths to the workstation attic cache via queued-build-hook.
    # Independent of `services.cache.enable` so non-server hosts (e.g.
    # proxmox-builder) can upload without running atticd themselves.
    (lib.mkIf uploadCfg.enable {
      age.secrets = { inherit attic-config-toml; };

      systemd.services.async-nix-post-build-hook.serviceConfig = {
        User = lib.mkForce "cfeeley";
        Group = lib.mkForce "users";
      };

      queued-build-hook = {
        enable = true;
        postBuildScriptContent =
          let
            uploadPathsScript = pkgs.writeShellApplication {
              name = "upload-paths";
              runtimeInputs = [ pkgs.attic pkgs.openssh ];
              text = ''
                set -eu
                set -f # disable globbing
                export IFS=' '

                # shellcheck disable=SC2086 # intentional word splitting
                exec ${pkgs.attic}/bin/attic push --config-path ${config.age.secrets.attic-config-toml.path} ${uploadCfg.target} $OUT_PATHS # $DRV_PATH
              '';
            };
          in
          "${uploadPathsScript}/bin/upload-paths";
      };
    })
  ];
}
  ;
}
