# SPDX-FileCopyrightText: 2023 Connor Feeley
#
# SPDX-License-Identifier: BSD-3-Clause

{ self, inputs, ... }:

let
  inherit (inputs) deploy;

  # mkDeploy takes a hostname and an architecture and returns the deploy configuration for that host.
  mkDeploy = hostname: arch: {
    inherit hostname;
    sshUser = "cfeeley";
    remoteBuild = true;
    fastConnection = true;
    autoRollback = true;
    magicRollback = true;
    profiles = {
      system = {
        user = "root";
        path = deploy.lib.${arch}.activate.nixos
          self.nixosConfigurations.${hostname};
      };
    } // (if self.homeConfigurations ? "cfeeley@${hostname}" then {
      cfeeley = {
        user = "cfeeley";
        path = deploy.lib.${arch}.activate.home-manager
          self.homeConfigurations."cfeeley@${hostname}";
      };
    } else { });
  };

  # A node is deployable only once its nixosConfiguration exists; the home
  # profile above is likewise conditional on its homeConfiguration existing.
  # Both predicates are name-only, so a dropped host's config body is never
  # forced and the node set self-heals if the config returns.
  allNodes = {
    workstation = mkDeploy "workstation" "x86_64-linux";
    workstation-wsl = mkDeploy "workstation-wsl" "x86_64-linux";
    rosy = mkDeploy "rosy" "aarch64-linux";
    h8tsner = mkDeploy "h8tsner" "x86_64-linux";
    proxmox-builder = mkDeploy "proxmox-builder" "x86_64-linux";

    # cfeeley-laptop deploy is disabled: depends on
    # self.homeConfigurationsPortable.x86_64-linux."cfeeley@cfeeley-laptop",
    # which is no longer produced by any flake-module. Re-enable by defining
    # that output (digga used to provide homePortable wiring) before
    # uncommenting. The former cfeeley-laptop home config lived in the
    # now-deleted home/default.nix (removed Phase 7); host metadata still
    # lives in ops/metadata/hosts.toml.
  };
in
{
  config.flake = {
    homeConfigurations."cfeeley@proxmox-builder" =
      inputs.home-manager.lib.homeManagerConfiguration {
        pkgs = self.pkgsets.pkgs' "x86_64-linux";
        modules = [
          {
            home.username = "cfeeley";
            home.homeDirectory = "/home/cfeeley";
            home.stateVersion = "23.11";
          }
        ];
      };

    deploy.nodes = builtins.intersectAttrs self.nixosConfigurations allNodes;
  };
}
