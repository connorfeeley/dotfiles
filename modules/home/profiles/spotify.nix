{ ... }:
{
  flake.modules.homeManager."profiles/spotify" = { lib, pkgs, ... }:
lib.mkIf pkgs.stdenv.hostPlatform.isLinux {
  home.packages = with pkgs; [ spotify ncspot ];
}
  ;
}
