{ ... }:
{
  flake.modules.homeManager."profiles/sync" = { ... }: {
  services.syncthing = {
    enable = true;
    tray.enable = false;
  };
}
  ;
}
