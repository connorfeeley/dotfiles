{ ... }:
{
  flake.modules.nixos."profiles/pantheon" = { config, lib, pkgs, ... }: {
  services.pantheon = {
    apps.enable = true;
    contractor.enable = true;
  };

  programs.pantheon-tweaks.enable = true;
  services.xserver.desktopManager.pantheon.enable = true;
}
  ;
}
