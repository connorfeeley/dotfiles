{ ... }:
{
  flake.modules.homeManager."profiles/foot" = { lib, pkgs, ... }:
lib.mkIf (!pkgs.stdenv.hostPlatform.isDarwin) {
  programs.foot = {
    enable = true;
    server.enable = true;
    settings = {
      main = {
        font = "Iosevka Extended:size=13";
        dpi-aware = true;
      };
      cursor.blink = true;
      cursor.style = "beam";
    };
  };
}
  ;
}
