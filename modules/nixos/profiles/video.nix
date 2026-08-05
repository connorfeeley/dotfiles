{ ... }:
{
  flake.modules.nixos."profiles/video" = { pkgs, ... }: { environment.systemPackages = with pkgs; [ mpv vlc ]; }
  ;
}
