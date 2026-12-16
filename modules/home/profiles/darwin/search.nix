{ ... }:
{
  flake.modules.homeManager."profiles/darwin/search" = { lib, pkgs, ... }:
lib.mkIf pkgs.stdenv.hostPlatform.isDarwin { targets.darwin.search = "Google"; }
  ;
}
