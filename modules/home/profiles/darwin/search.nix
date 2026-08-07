{ ... }:
{
  flake.modules.homeManager."profiles/darwin/search" = { lib, pkgs, ... }:
lib.mkIf pkgs.stdenv.isDarwin { targets.darwin.search = "Google"; }
  ;
}
