# SPDX-FileCopyrightText: 2023 Connor Feeley
#
# SPDX-License-Identifier: BSD-3-Clause


{ ... }:
{
  flake.modules.homeManager."profiles/virtualisation/docker" = moduleArgs@{ config, lib, pkgs, ... }:

let
  inherit (config.lib.dag) entryAfter;
  dockerEnabled = moduleArgs.osConfig.virtualisation.docker.enable or false;
in {
  # Setup docker CLI plugins:
  home.activation.setupDockerCLI = entryAfter [ "writeBoundary" ] ''
    DOCKER_CONFIG=''${DOCKER_CONFIG:-$HOME/.docker}
    $DRY_RUN_CMD mkdir -p "$DOCKER_CONFIG/cli-plugins"
    ${lib.optionalString dockerEnabled ''
      $DRY_RUN_CMD ln -sf "${pkgs.docker-compose}/bin/docker-compose" "$DOCKER_CONFIG/cli-plugins/docker-compose"
    ''}
    $DRY_RUN_CMD ln -sf "${pkgs.docker-buildx}/bin/docker-buildx" "$DOCKER_CONFIG/cli-plugins/docker-buildx"
  '';
  home.packages = with pkgs;
    [ docker-buildx docker-credential-helpers buildkit ] ++ lib.optionals
      dockerEnabled [
      # docker
      docker-compose
    ];

  # Aliases
  programs.zsh.shellAliases = {
    dcr = "docker compose run --rm";
  };
}
  ;
}
