{ ... }:
{
  flake.modules.nixos."profiles/workstations/flatpak" = { ... }: {
  services.flatpak.enable = true;
  xdg.portal.enable = true;
}
  ;
}
