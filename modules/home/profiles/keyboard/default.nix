{ ... }:
{
  flake.modules.homeManager."profiles/keyboard" = { lib, pkgs, ... }:
lib.mkMerge [
  (lib.mkIf pkgs.stdenv.hostPlatform.isDarwin {
    xdg.configFile."karabiner/karabiner.json".source = ./karabiner.json;
  })
]
  ;
}
