{ config, lib, pkgs, ... }:
lib.mkIf pkgs.stdenv.hostPlatform.isLinux {
  users.groups.secrets.members =
    [ "root" ]
    ++ lib.optional (config.dotfiles.guardian.enable or false) config.dotfiles.guardian.username;
}
